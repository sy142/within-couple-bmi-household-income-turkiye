ts_ilk_buyuk <- function(x) paste0(toupper(substr(x, 1, 1)), substring(x, 2))

ts_et <- function(x) ts_sabit(ts_ilk_buyuk(x))

ts_grup_etiketi <- function(g, tum = "tum_ciftler") {
  vapply(g, function(x) {
    if (x == "all") return(TL("ortak_etiket", tum))
    ts_gelir_etiketi("quintile", sub("^q", "", x))
  }, character(1), USE.NAMES = FALSE)
}

ts_m_satir <- function(d, i, etiket, girinti = 1L, boot = TRUE, lo = "ci_lower", hi = "ci_upper", mdd = "min_detectable_diff",
                       deff = "overturn_factor", dec = 2) {
  if ("estimand" %in% names(d) && !is.na(d$estimand[i]) && d$estimand[i] == "crossover" && !is.na(d$boot_lower[i])) {
    return(ts_blok(list(ts_tek(etiket), ts_sutun(d, "cross", c("estimate", "boot_lower", "boot_upper"), 3, 1, i), ts_bos(1), ts_bos(1), ts_bos(1),
                        ts_bos(1), ts_int(d, "n_couples", i), ts_int(d, "n_households", i)), girinti = girinti))
  }
  ts_blok(c(list(ts_tek(etiket)), ts_kats(d, i, lo = lo, hi = hi, blo = if (boot) "boot_lower" else NULL, bhi = if (boot) "boot_upper" else NULL,
                                           mdd = mdd, deff = deff, dec = dec)), girinti = girinti)
}

ts_m_satirlari <- function(d, idx, etiketler, ...) {
  ek <- list(...)
  do.call(ts_birlestir, lapply(seq_along(idx), function(k) {
    i <- idx[k]
    if (is.null(ek$dec)) {
      log_birim <- "unit" %in% names(d) && !is.na(d$unit[i]) && d$unit[i] == "log units"
      do.call(ts_m_satir, c(list(d, i, etiketler[k]), ek, list(dec = if (log_birim) 4L else 2L)))
    } else {
      do.call(ts_m_satir, c(list(d, i, etiketler[k]), ek))
    }
  }))
}

ts_j_cikti_mi <- function(ifade) grepl("spouse with obesity is the wife|changes sign", ifade)

ts_birim_kisa <- function(u) ifelse(is.na(u) | u == "", "", ifelse(grepl("(", u, fixed = TRUE), paste0(", ", u), paste0(" (", u, ")")))

ts_t22_yanitlayan <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("M1_typa_respondent_estimates")
  bloklar <- c(bloklar, list(ts_bolum(TL("t22", "bolumler", "tahmin"), nsut)))
  for (s in unique(d$sample)) {
    idx <- which(d$sample == s & !ts_j_cikti_mi(paste(d$outcome, d$estimand)))
    etk <- vapply(idx, function(i) paste0(ts_ilk_buyuk(d$outcome[i]), ", ", d$estimand[i], ts_birim_kisa(d$unit[i])), character(1))
    bloklar <- c(bloklar, list(ts_grup(s, nsut), ts_m_satirlari(d, idx, etk, boot = TRUE)))
  }
  dq <- ts_ek("M1_typa_respondent_by_quintile")
  bloklar <- c(bloklar, list(ts_bolum(TL("t22", "bolumler", "beslik"), nsut)))
  for (s in unique(dq$sample)) for (q in unique(dq$quantity[dq$sample == s][!ts_j_cikti_mi(dq$quantity[dq$sample == s])])) {
    idx <- which(dq$sample == s & dq$quantity == q)
    etk <- ts_grup_etiketi(dq$group[idx])
    pay <- identical(dq$unit[idx[1]], "percent")
    satirlar <- if (pay) ts_m_satirlari(dq, idx, etk, boot = FALSE, mdd = NULL, deff = NULL, dec = 1L) else ts_m_satirlari(dq, idx, etk, boot = FALSE)
    bloklar <- c(bloklar, list(ts_grup(paste0(s, ": ", q, ts_birim_kisa(dq$unit[idx[1]])), nsut), satirlar))
  }
  ts_tablo_tanimla("yanitlayan", TL("t22", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(4.6, 1.9, 1.7, 1.2, 1.3, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t22", "dipnotlar", "yanitlayan"), TL("t22", "dipnotlar", "donus"), ts_not("ci", "boot", "mdd", "deff", "excl", "boy_kilo")),
                   kaynak_csv = c("Results/Supplementary/M1_typa_respondent_estimates.csv", "Results/Supplementary/M1_typa_respondent_by_quintile.csv"),
                   sayilar_onekleri = c("M1."), kod = "Codes/R/60_M.R")
}

ts_t23_kilo_boy <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("M2_bmi_contrast_decomposition")
  bloklar <- c(bloklar, list(ts_bolum(TL("t23", "bolumler", "ayrisma"), nsut),
                             ts_kolon(c(TL("t23", "sutun", "nicelik"), TL("t23", "sutun", "tahmin"), TL("sutun", "boot"), "", "", "", "", ""))))
  for (k in unique(d$contrast)) for (g in unique(d$group[d$contrast == k])) {
    idx <- which(d$contrast == k & d$group == g)
    etk <- vapply(idx, function(i) paste0(ts_ilk_buyuk(d$quantity[i]), ts_birim_kisa(d$unit[i])), character(1))
    bloklar <- c(bloklar, list(ts_grup(paste0(ts_ilk_buyuk(k), ": ", g), nsut),
                               ts_blok(list(ts_sabit(etk), ts_num(d, "estimate", 2, 1, idx), ts_rng(d, "boot_lower", "boot_upper", 2, 1, idx),
                                            ts_bos(length(idx)), ts_bos(length(idx)), ts_bos(length(idx)), ts_bos(length(idx)), ts_bos(length(idx))),
                                       girinti = 1L)))
  }
  dh <- ts_ek("M2_weight_height_slopes")
  bloklar <- c(bloklar, list(ts_bolum(TL("t23", "bolumler", "egimler"), nsut), ts_kolon(c(TL("sutun", "olcut"), ts_kats_basliklari()))))
  for (s in unique(dh$sample)) {
    idx <- which(dh$sample == s)
    etk <- vapply(idx, function(i) {
      birincil <- dh$outcome[i] == "BMI" && dh$exposure[i] == "household income rank" && grepl("all couples", s, fixed = TRUE)
      paste0(ts_ilk_buyuk(dh$outcome[i]), ts_birim_kisa(dh$unit[i]), ", ", dh$exposure[i], ": ", dh$estimand[i],
             if (birincil) paste0(" (", etiket("ortak.terimler.birincil_model"), ")") else "")
    }, character(1))
    bloklar <- c(bloklar, list(ts_grup(s, nsut), ts_m_satirlari(dh, idx, etk, boot = TRUE)))
  }
  ts_tablo_tanimla("kilo_boy", TL("t23", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(5, 1.9, 1.7, 1.2, 1.3, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t23", "dipnotlar", "ayrisma"), TL("t23", "dipnotlar", "egim"), ts_not("ci", "boot", "mdd", "deff", "excl", "boy_kilo", "ogun")),
                   kaynak_csv = c("Results/Supplementary/M2_bmi_contrast_decomposition.csv", "Results/Supplementary/M2_weight_height_slopes.csv"),
                   sayilar_onekleri = c("M2."), kod = "Codes/R/60_M.R")
}

ts_t24_kaydirma <- function() {
  deg <- ts_kayd_etiketleri()
  nsut <- 8L
  ust <- list(list(metin = "", span = 1L), list(metin = etiket("ortak.terimler.kaydirma"), span = 6L), list(metin = "", span = 1L))
  bloklar <- list()
  d <- ts_ek("M3_constant_shift")
  kv <- ts_kayd_degerleri()
  anketler <- unique(d$sample)
  satir_tanimlari <- function(s) {
    out <- list()
    ekle <- function(an, es, gr, etk, dec, tur = "ci") {
      if (any(d$sample == s & d$analysis == an & d$estimand == es & d$group == gr)) out[[length(out) + 1L]] <<- list(an = an, es = es, gr = gr, etk = etk, dec = dec, tur = tur)
    }
    ekle("M3 (A0)", "slope (within-couple difference, wife minus husband)", "all", TL("t24", "satirlar", "a0"), 2L)
    for (g in c("all", paste0("q", 1:5))) ekle("M3 (J1)", "share", g, paste0(TL("t24", "satirlar", "j1_pay"), ": ", ts_grup_etiketi(g)), 1L)
    ekle("M3 (J1)", "slope", "all", TL("t24", "satirlar", "j1_egim"), 2L)
    for (g in c("all", paste0("q", 1:5))) ekle("M3 (J2)", "share", g, paste0(TL("t24", "satirlar", "j2_pay"), ": ", ts_grup_etiketi(g)), 1L)
    ekle("M3 (J2)", "slope", "all", TL("t24", "satirlar", "j2_egim"), 2L)
    ekle("M3 (J2)", "crossover", "all", TL("t24", "satirlar", "j2_donus"), 3L, "donus")
    out
  }
  bloklar <- c(bloklar, list(ts_bolum(TL("t24", "bolumler", "sabit"), nsut)))
  for (s in anketler) {
    bloklar <- c(bloklar, list(ts_grup(s, nsut)))
    for (r in satir_tanimlari(s)) {
      kosul <- d$sample == s & d$analysis == r$an & d$estimand == r$es & d$group == r$gr
      i0 <- which(kosul & abs(as.numeric(d$shift) - 0) < 1e-9)
      hu <- ts_kayd_hucreler(d, kosul, "shift", function(i) {
        if (r$tur == "donus") {
          if (d$status[i] == "hep_pozitif") ts_tek(TL("t24", "hucre", "donussuz")) else ts_num(d, "estimate", r$dec, 1, i)
        } else ts_ci(d, "estimate", "ci_lower", "ci_upper", r$dec, 1, i)
      })
      bloklar <- c(bloklar, list(ts_blok(c(list(ts_tek(r$etk)), hu, list(ts_int(d, "n_couples", i0))), girinti = 1L)))
    }
  }
  dd <- ts_ek("M3_income_dependent_shift")
  bloklar <- c(bloklar, list(ts_bolum(TL("t24", "bolumler", "gelire_bagli"), nsut)))
  for (sc in unique(dd$scenario)) for (kf in unique(dd$coefficient[dd$scenario == sc])) {
    sel <- which(dd$scenario == sc & dd$coefficient == kf)
    sel <- sel[order(as.numeric(dd$parameter[sel]))]
    bloklar <- c(bloklar, list(ts_grup(paste0(ts_ilk_buyuk(sc), "; ", kf), nsut),
                               ts_kolon(c(TL("t24", "sutun", "parametre"), ts_kats_basliklari()))))
    satirlar <- lapply(sel, function(i) {
      v <- as.numeric(dd$parameter[i])
      ts_blok(c(list(ts_sutun(dd, "num", "parameter", if (v == round(v)) 0 else 1, 1, i)),
                ts_kats(dd, i, lo = "ci_lower", hi = "ci_upper", blo = NULL, mdd = "min_detectable_diff", deff = "overturn_factor", dec = 2)), girinti = 1L)
    })
    bloklar <- c(bloklar, satirlar)
  }
  dt <- ts_ek("M3_tipping_points")
  bloklar <- c(bloklar, list(ts_bolum(TL("t24", "bolumler", "esik"), nsut),
                             ts_kolon(c(TL("t24", "sutun", "senaryo"), TL("t24", "sutun", "kaydirmasiz"), TL("t24", "sutun", "kok_tahmin"),
                                        TL("t24", "sutun", "kok_sinir"), TL("t24", "sutun", "arama_alt"), TL("t24", "sutun", "arama_ust"),
                                        TL("t24", "sutun", "tahmin_bulundu"), TL("t24", "sutun", "sinir_bulundu")))))
  etk <- vapply(seq_len(nrow(dt)), function(i) paste0(ts_ilk_buyuk(dt$scenario[i]), "; ", dt$coefficient[i]), character(1))
  bloklar <- c(bloklar, list(ts_blok(list(ts_sabit(etk), ts_num(dt, "estimate_without_shift", 2), ts_num(dt, "root_estimate_zero", 2),
                                          ts_num(dt, "root_ci_limit_nearest_zero_reaches_zero", 2), ts_num(dt, "search_range_lower", 0),
                                          ts_num(dt, "search_range_upper", 0), ts_sutun(dt, "yn", "root_estimate_found", 0, 1),
                                          ts_sutun(dt, "yn", "root_ci_limit_found", 0, 1)), girinti = 1L)))
  ts_tablo_tanimla("kaydirma", TL("t24", "baslik"), bloklar, ust = ust,
                   alt = c(TL("sutun", "olcut"), deg, TL("sutun", "cift_n")),
                   agirlik = c(5.2, rep(1.9, 6), 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t24", "dipnotlar", "sabit"), TL("t24", "dipnotlar", "gelire_bagli"), TL("t24", "dipnotlar", "esik"),
                                 ts_not("ci", "mdd", "deff", "excl", "boy_kilo", "kucuk")),
                   kaynak_csv = c("Results/Supplementary/M3_constant_shift.csv", "Results/Supplementary/M3_income_dependent_shift.csv",
                                  "Results/Supplementary/M3_tipping_points.csv"),
                   sayilar_onekleri = c("M3."), kod = "Codes/R/60_M.R")
}

ts_t25_basamak <- function() {
  nsut <- 8L
  gr <- c("all", paste0("q", 1:5))
  baslik <- c(TL("sutun", "olcut"), vapply(gr, function(g) ts_grup_etiketi(g, "tum_kisiler"), character(1)), TL("t25", "sutun", "n"))
  bloklar <- list(ts_bolum(TL("t25", "bolumler", "basamak"), nsut))
  d <- ts_ek("M4_digit_preference")
  for (s in unique(d$sample)) {
    bloklar <- c(bloklar, list(ts_grup(s, nsut)))
    for (sx in unique(d$sex[d$sample == s])) for (m in unique(d$measure[d$sample == s & d$sex == sx])) {
      kosul <- d$sample == s & d$sex == sx & d$measure == m
      hu <- lapply(gr, function(g) ts_ci(d, "share", "ci_lower", "ci_upper", 1, 1, which(kosul & d$income_group == g)))
      i0 <- which(kosul & d$income_group == "all")
      bloklar <- c(bloklar, list(ts_blok(c(list(ts_tek(paste0(ts_ilk_buyuk(sx), ": ", m))), hu, list(ts_int(d, "n", i0))), girinti = 1L)))
    }
  }
  kolon_kats <- ts_kolon(c(TL("sutun", "olcut"), ts_kats_basliklari()))
  d2 <- ts_ek("M4_without_heaped_weights")
  idx <- seq_len(nrow(d2))
  etk <- vapply(idx, function(i) paste0(ts_ilk_buyuk(d2$estimand[i])), character(1))
  bloklar <- c(bloklar, list(ts_bolum(TL("t25", "bolumler", "yigilmasiz"), nsut), kolon_kats))
  for (s in unique(d2$sample)) {
    ii <- which(d2$sample == s)
    bloklar <- c(bloklar, list(ts_grup(s, nsut), ts_m_satirlari(d2, ii, etk[ii], boot = TRUE)))
  }
  d3 <- ts_ek("M5_indirect_checks")
  bloklar <- c(bloklar, list(ts_bolum(TL("t25", "bolumler", "dolayli"), nsut), kolon_kats))
  for (s in unique(d3$sample)) {
    ii <- which(d3$sample == s)
    etk3 <- vapply(ii, function(i) ts_ilk_buyuk(d3$estimand[i]), character(1))
    bloklar <- c(bloklar, list(ts_grup(s, nsut), ts_m_satirlari(d3, ii, etk3, boot = TRUE)))
  }
  ts_tablo_tanimla("basamak", TL("t25", "baslik"), bloklar, alt = baslik,
                   agirlik = c(5, 1.6, 1.6, 1.6, 1.6, 1.6, 1.6, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t25", "dipnotlar", "basamak"), TL("t25", "dipnotlar", "dolayli"), TL("t25", "dipnotlar", "yas_bilesimi"),
                                 ts_not("ci", "boot", "mdd", "deff", "excl", "boy_kilo")),
                   kaynak_csv = c("Results/Supplementary/M4_digit_preference.csv", "Results/Supplementary/M4_without_heaped_weights.csv",
                                  "Results/Supplementary/M5_indirect_checks.csv"),
                   sayilar_onekleri = c("M4.", "M5."), kod = "Codes/R/60_M.R")
}

ts_t26_bolgesel <- function() {
  d <- ts_ek("M6_regional_comparison")
  baslik <- c(TL("t26", "sutun", "bolge"), TL("t26", "sutun", "erkek"), TL("t26", "sutun", "kadin"), TL("t26", "sutun", "fark"),
              TL("t26", "sutun", "olc_erkek"), TL("t26", "sutun", "olc_kadin"), TL("t26", "sutun", "olc_fark"), TL("t26", "sutun", "n_erkek"),
              TL("t26", "sutun", "n_kadin"))
  nsut <- length(baslik)
  bloklar <- list(ts_bolum(TL("t26", "bolumler", "bolge"), nsut),
                  ts_blok(list(ts_etiket_sutunu(d, "region"),
                               ts_ci(d, "self_reported_men", "self_reported_men_ci_lower", "self_reported_men_ci_upper", 1),
                               ts_ci(d, "self_reported_women", "self_reported_women_ci_lower", "self_reported_women_ci_upper", 1),
                               ts_num(d, "self_reported_difference", 1), ts_num(d, "measured_men", 1), ts_num(d, "measured_women", 1),
                               ts_num(d, "measured_difference", 1), ts_int(d, "n_men"), ts_int(d, "n_women")), girinti = 1L))
  dc <- ts_ek("M6_regional_correlations")
  bloklar <- c(bloklar, list(ts_bolum(TL("t26", "bolumler", "korelasyon"), nsut),
                             ts_kolon(c(TL("t26", "sutun", "karsilastirma"), TL("t26", "sutun", "korelasyon"), TL("t26", "sutun", "aralik"),
                                        TL("t26", "sutun", "bolge_n"), TL("t26", "sutun", "yetiskin_n"), "", "", "", ""))))
  etk <- vapply(seq_len(nrow(dc)), function(i) paste0(ts_ilk_buyuk(dc$comparison[i]), ", ", dc$method[i]), character(1))
  bloklar <- c(bloklar, list(ts_blok(list(ts_sabit(etk), ts_num(dc, "correlation", 2), ts_rng(dc, "boot_lower", "boot_upper", 2), ts_num(dc, "n_regions", 0),
                                          ts_int(dc, "n_adults"), ts_bos(nrow(dc)), ts_bos(nrow(dc)), ts_bos(nrow(dc)), ts_bos(nrow(dc))), girinti = 1L)))
  ts_tablo_tanimla("bolgesel", TL("t26", "baslik"), bloklar, alt = baslik,
                   agirlik = c(3.2, 1.9, 1.9, 1.1, 1.1, 1.1, 1.1, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t26", "dipnotlar", "bolge"), TL("t26", "dipnotlar", "korelasyon"), ts_not("ci", "boot")),
                   kaynak_csv = c("Results/Supplementary/M6_regional_comparison.csv", "Results/Supplementary/M6_regional_correlations.csv"),
                   sayilar_onekleri = c("M6."), kod = "Codes/R/60_M.R")
}

ts_t27_dislanan <- function() {
  d <- ts_ek("M8_excluded_versus_retained_couples")
  baslik <- c(TL("t27", "sutun", "ozellik"), TL("t27", "sutun", "dislanan"), TL("t27", "sutun", "alinan"), TL("t27", "sutun", "fark"),
              TL("t27", "sutun", "n_dislanan"), TL("t27", "sutun", "n_alinan"), TL("t27", "sutun", "n_toplam"))
  nsut <- length(baslik)
  bloklar <- list(ts_bolum(TL("t27", "bolumler", "karsilastirma"), nsut))
  for (s in unique(d$sample)) {
    bloklar <- c(bloklar, list(ts_grup(s, nsut)))
    for (k in unique(d$characteristic[d$sample == s])) {
      kosul <- d$sample == s & d$characteristic == k
      ig <- function(g) { i <- which(kosul & d$group == g); if (length(i) == 0L) NA_integer_ else i }
      ie <- ig("excluded"); ir <- ig("retained"); id <- ig("excluded minus retained")
      u <- d$unit[which(kosul)[1]]
      dec <- if (is.na(u) || u == "") 1L else if (grepl("rank", u)) 3L else 1L
      ek <- function(i) if (is.na(i)) ts_bos(1) else ts_ci(d, "estimate", "ci_lower", "ci_upper", dec, 1, i)
      nn <- function(i, kol) if (is.na(i)) ts_bos(1) else ts_int(d, kol, i)
      etk <- ts_ilk_buyuk(sub(" \\(share\\)", ", %", k))
      if (!grepl("(", k, fixed = TRUE)) etk <- paste0(etk, ts_birim_kisa(u))
      bloklar <- c(bloklar, list(ts_blok(list(ts_tek(etk), ek(ie), ek(ir), ek(id), nn(ie, "n_couples"), nn(ir, "n_couples"), nn(id, "n_couples")), girinti = 1L)))
    }
  }
  dm <- ts_ek("M8_missing_implausible_height_weight")
  bloklar <- c(bloklar, list(ts_bolum(TL("t27", "bolumler", "eksik"), nsut),
                             ts_kolon(c(TL("t27", "sutun", "gelir"), TL("t27", "sutun", "degerlendirilen"), TL("t27", "sutun", "vaka"),
                                        TL("t27", "sutun", "pay"), "", "", ""))))
  for (s in unique(dm$sample)) for (sx in unique(dm$sex[dm$sample == s])) for (tp in unique(dm$type[dm$sample == s & dm$sex == sx])) {
    idx <- which(dm$sample == s & dm$sex == sx & dm$type == tp)
    iq <- idx[dm$income_group[idx] != "all"]
    ia <- idx[dm$income_group[idx] == "all"]
    if (length(ia) != 1L || length(iq) == 0L) stop("Dışlanan tablosu: beşlik ya da tüm kişiler satırı eksik (", s, ", ", sx, ", ", tp, ")")
    if (!all(dm$n_cases[iq] == MASKE_METNI)) stop("Dışlanan tablosu: beşlik satırlarında maskesiz sayım var (", s, ", ", sx, ", ", tp, ")")
    bloklar <- c(bloklar, list(ts_grup(paste0(s, ": ", ts_ilk_buyuk(sx), ", ", tp), nsut),
                               ts_blok(list(ts_sabit(TL("ortak_etiket", "her_beslik")), ts_sabit(TL("ortak_etiket", "gizli")), ts_int(dm, "n_cases", iq[1]),
                                            ts_ci(dm, "share", "ci_lower", "ci_upper", 1, 1, iq[1]), ts_bos(1), ts_bos(1), ts_bos(1)), girinti = 1L),
                               ts_blok(list(ts_sabit(ts_grup_etiketi(dm$income_group[ia], "tum_kisiler")), ts_int(dm, "n_assessed", ia), ts_int(dm, "n_cases", ia),
                                            ts_ci(dm, "share", "ci_lower", "ci_upper", 1, 1, ia), ts_bos(1), ts_bos(1), ts_bos(1)), girinti = 1L)))
  }
  ts_tablo_tanimla("dislanan", TL("t27", "baslik"), bloklar, alt = baslik,
                   agirlik = c(5, 1.9, 1.9, 2, 0.9, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t27", "dipnotlar", "karsilastirma"), TL("t27", "dipnotlar", "eksik"), ts_not("ci", "kucuk")),
                   kaynak_csv = c("Results/Supplementary/M8_excluded_versus_retained_couples.csv", "Results/Supplementary/M8_missing_implausible_height_weight.csv"),
                   sayilar_onekleri = c("M8."), kod = "Codes/R/60_M.R")
}
