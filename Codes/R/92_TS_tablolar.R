TS_NOT_ORTAK <- c(ci = "ci_dipnot", boot = "bootstrap_dipnot", mdd = "mdd_dipnot", deff = "deff_dipnot", ogun = "ogun_dipnot",
                  boy_kilo = "boy_kilo_dipnot", gyka_yanit = "gyka_yanitlayan_dipnot", agirlik = "agirlik_dipnot",
                  kucuk = "n_kucuk_dipnot")

ts_not <- function(...) {
  k <- c(...)
  unlist(lapply(k, function(x) {
    if (x %in% names(TS_NOT_ORTAK)) etiket(paste0("tablolar.ortak.", TS_NOT_ORTAK[[x]])) else TL("notlar", x)
  }), use.names = FALSE)
}

ts_tek <- function(metin) list(metin = metin, iz = "")

ts_satir <- function(..., tur = "veri", girinti = 0L) ts_blok(list(...), tur = tur, girinti = girinti)

ts_kats_basliklari <- function() {
  c(TL("sutun", "est_ci"), TL("sutun", "boot"), etiket("alan_adlari.etiket.mdd"), etiket("alan_adlari.etiket.deff_overturn"),
    etiket("alan_adlari.etiket.excluded_magnitude"), TL("sutun", "cift_n"), TL("sutun", "hane_n"))
}

ts_bos <- function(n) list(metin = rep("", n), iz = rep("", n))

ts_kats <- function(d, idx = seq_len(nrow(d)), e = "estimate", lo = "ci_lower", hi = "ci_upper", blo = NULL, bhi = NULL,
                    mdd = "mdd", deff = "deff_overturn", exc = "excluded_magnitude", nc = "n_couples", nh = "n_households",
                    dec = 2, scale = 1, bdec = dec) {
  n <- length(idx)
  list(
    ts_ci(d, e, lo, hi, dec, scale, idx),
    if (is.null(blo)) ts_bos(n) else ts_rng(d, blo, bhi, bdec, scale, idx),
    if (is.null(mdd)) ts_bos(n) else ts_num(d, mdd, dec, scale, idx),
    if (is.null(deff)) ts_bos(n) else ts_num(d, deff, 1, 1, idx),
    if (is.null(exc)) ts_bos(n) else ts_num(d, exc, dec, scale, idx),
    if (is.null(nc)) ts_bos(n) else ts_int(d, nc, idx),
    if (is.null(nh)) ts_bos(n) else ts_int(d, nh, idx)
  )
}

ts_gelir_etiketi <- function(tur, kod) {
  anahtar <- c(quintile = "beslik", decile = "ondalik")[[tur]]
  on <- c(quintile = "q", decile = "d")[[tur]]
  vapply(kod, function(g) if (grepl("\u2013", g)) TL("ortak_etiket", "ondalik_birlesik") else etiket(paste0("ortak.gelir.", anahtar, ".", on, g)), character(1))
}

ts_t01_akis <- function() {
  nsut <- 3L
  bloklar <- list()
  birim_et <- function(b) {
    x <- TL("t01", "birim")[[b]]
    if (is.null(x)) stop("Akış birimi için etiket yok: ", b)
    x
  }
  for (a in c("gyka", "tsa", "typa")) {
    d <- ts_den(c(gyka = "akis_gyka2025", tsa = "akis_tsa2022", typa = "akis_typa2023")[[a]])
    etk <- TL("t01", "adimlar", a)
    idx <- match(names(etk), d$adim)
    if (anyNA(idx) || anyNA(d$n[idx])) stop("Akış adımı bulunamadı ya da boş: ", a)
    bloklar <- c(bloklar, list(ts_bolum(TL("t01", "bolumler", a), nsut),
                               ts_blok(list(ts_sabit(unlist(etk, use.names = FALSE)), ts_int(d, "n", idx),
                                            ts_sabit(vapply(d$birim[idx], birim_et, character(1)))))))
  }
  d <- ts_den("orneklem_akisi")
  for (a in c("gyka", "tsa")) {
    ad <- paste(TS_ANKET_IC[[a]], "karde\u015f")
    etk <- TL("t01", "kardes", a)
    idx <- vapply(names(etk), function(s) which(d$anket == ad & d$adim == s), integer(1))
    if (anyNA(d$n[idx])) stop("Kardeş akışı adımı boş: ", a)
    bloklar <- c(bloklar, list(ts_bolum(TL("t01", "bolumler", paste0(a, "_kardes")), nsut),
                               ts_blok(list(ts_sabit(unlist(etk, use.names = FALSE)), ts_int(d, "n", idx),
                                            ts_sabit(vapply(d$birim[idx], birim_et, character(1)))))))
  }
  d <- ts_den("akis_tca2022")
  bloklar <- c(bloklar, list(ts_bolum(TL("t01", "bolumler", "tca_kardes"), nsut),
                             ts_blok(list(ts_etiket_sutunu(d, "aciklama"), ts_int(d, "n"),
                                          ts_sabit(vapply(d$birim, birim_et, character(1)))))))
  ts_tablo_tanimla("akis", TL("t01", "baslik"), bloklar, alt = c(TL("t01", "sutun", "adim"), TL("t01", "sutun", "n"), TL("t01", "sutun", "birim")),
                   agirlik = c(7, 1.4, 1.6), dipnotlar = c(TL("t01", "dipnotlar", "akis"), ts_not("kucuk")),
                   kaynak_csv = c("Results/denetim/akis_gyka2025.csv", "Results/denetim/akis_tsa2022.csv", "Results/denetim/akis_typa2023.csv",
                                  "Results/denetim/orneklem_akisi.csv", "Results/denetim/akis_tca2022.csv"),
                   sayilar_onekleri = c("A0.primary.n_couples", "A1.tsa.n_couples", "A1.typa.n_couples", "K0.gyka", "K0.tsa", "K1.tca"),
                   kod = c("Codes/R/01_oku_gyka.R", "Codes/R/02_oku_tsa.R", "Codes/R/03_oku_typa.R", "Codes/R/04_oku_tca.R", "Codes/R/05_kapi.R"))
}

ts_t02_uyum <- function() {
  d <- ts_den("uyumlastirma")
  anketler <- c("gyka", "tsa", "typa", "tca")
  satirlar <- names(TL("t02", "satirlar"))
  govde <- lapply(satirlar, function(s) {
    hucreler <- lapply(anketler, function(a) {
      i <- which(d$anket == TS_ANKET_IC[[a]])
      if (s == "cift") return(ts_int(d, "analiz_cift_sayisi", idx = i))
      if (s == "hane") return(ts_int(d, "analiz_hane_sayisi", idx = i))
      ts_tek(TL("t02", "hucre", s, a))
    })
    do.call(ts_satir, c(list(ts_tek(TL("t02", "satirlar", s))), hucreler))
  })
  ts_tablo_tanimla("uyum", TL("t02", "baslik"), govde,
                   alt = c(TL("t02", "sutun", "ozellik"), vapply(anketler, function(a) TL("t02", "sutun", a), character(1))),
                   agirlik = c(2.2, 3, 3, 3, 3), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t02", "dipnotlar", "kaynak"), ts_not("agirlik")),
                   kaynak_csv = "Results/denetim/uyumlastirma.csv", sayilar_onekleri = c("A0.primary.n_couples", "A1.tsa.n_couples", "A1.typa.n_couples"),
                   kod = c("Codes/R/01_oku_gyka.R", "Codes/R/02_oku_tsa.R", "Codes/R/03_oku_typa.R", "Codes/R/04_oku_tca.R"))
}

ts_t03_tanimlar <- function() {
  satirlar <- names(TL("t03", "satirlar"))
  govde <- lapply(satirlar, function(s) {
    do.call(ts_satir, lapply(c(TL("t03", "satirlar", s), vapply(c("tanim", "gyka", "tsa", "typa"), function(a) TL("t03", "hucre", s, a), character(1))),
                              ts_tek))
  })
  kod_satirlari <- names(TL("t03", "kodlama", "satirlar"))
  kodlama <- lapply(kod_satirlari, function(s) {
    do.call(ts_satir, lapply(c(TL("t03", "kodlama", "satirlar", s), vapply(c("tanim", "gyka", "tsa", "typa"), function(a) TL("t03", "kodlama", "hucre", s, a), character(1))),
                              ts_tek))
  })
  govde <- c(list(ts_bolum(TL("t03", "bolumler", "turetilmis"), 5L)), govde, list(ts_bolum(TL("t03", "bolumler", "kodlama"), 5L)), kodlama)
  ts_tablo_tanimla("tanimlar", TL("t03", "baslik"), govde,
                   alt = c(TL("t03", "sutun", "degisken"), TL("t03", "sutun", "tanim"), TL("t03", "sutun", "gyka"), TL("t03", "sutun", "tsa"),
                           TL("t03", "sutun", "typa")),
                   agirlik = c(1.6, 3, 2.6, 2.6, 2.6), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t03", "dipnotlar", "kod"), ts_not("boy_kilo")),
                   kaynak_csv = "Results/denetim/turetilmis_degiskenler.csv", sayilar_onekleri = c("A0.primary", "T1.gyka"),
                   kod = c("Codes/R/01_oku_gyka.R", "Codes/R/02_oku_tsa.R", "Codes/R/03_oku_typa.R"))
}

ts_t04_gelir <- function() {
  baslik <- c(TL("sutun", "grup"), TL("sutun", "cift_n"), TL("sutun", "hane_n"), TL("t04", "sutun", "gelir_ust"),
              TL("t04", "sutun", "kadin_bki"), TL("t04", "sutun", "koca_bki"), TL("t04", "sutun", "fark_bki"),
              TL("t04", "sutun", "kadin_obez"), TL("t04", "sutun", "koca_obez"))
  nsut <- length(baslik)
  bloklar <- list()
  for (tur in c("quintile", "decile")) {
    d <- ts_ek(c(quintile = "A3_income_quintiles", decile = "A3_income_deciles")[[tur]])
    etk <- ts_gelir_etiketi(tur, d$group)
    bloklar <- c(bloklar, list(ts_bolum(TL("t04", "bolumler", tur), nsut),
                               ts_blok(list(ts_sabit(unname(etk)), ts_int(d, "n_couples"), ts_int(d, "n_households"),
                                            ts_num(d, "eq_income_upper_annual_tl", 0),
                                            ts_ci(d, "wife_bmi", "wife_bmi_ci_lower", "wife_bmi_ci_upper", 2),
                                            ts_ci(d, "husband_bmi", "husband_bmi_ci_lower", "husband_bmi_ci_upper", 2),
                                            ts_ci(d, "difference_bmi", "difference_bmi_ci_lower", "difference_bmi_ci_upper", 2),
                                            ts_ci(d, "wife_obesity", "wife_obesity_ci_lower", "wife_obesity_ci_upper", 1, 100),
                                            ts_ci(d, "husband_obesity", "husband_obesity_ci_lower", "husband_obesity_ci_upper", 1, 100)))))
  }
  d <- ts_ek("A3_spline_curves")
  noktalar <- c(0.1, 0.25, 0.5, 0.75, 0.9)
  rr <- as.numeric(d$R)
  idx_al <- function(sonuc) vapply(noktalar, function(r) which(d$outcome == sonuc & abs(rr - r) < 1e-9), integer(1))
  iw <- idx_al("wife"); ih <- idx_al("husband"); id <- idx_al("difference")
  bloklar <- c(bloklar, list(ts_bolum(TL("t04", "bolumler", "egri"), nsut),
                             ts_kolon(c(TL("t04", "sutun", "egri_r"), TL("t04", "sutun", "egri_kadin"), "", TL("t04", "sutun", "egri_koca"),
                                        TL("t04", "sutun", "egri_fark"), rep("", 4))),
                             ts_blok(list(ts_num(d, "R", 2, 1, iw), ts_ci(d, "estimate_kg_m2", "ci_lower", "ci_upper", 2, 1, iw),
                                          ts_bos(5),
                                          ts_ci(d, "estimate_kg_m2", "ci_lower", "ci_upper", 2, 1, ih),
                                          ts_ci(d, "estimate_kg_m2", "ci_lower", "ci_upper", 2, 1, id),
                                          ts_bos(5), ts_bos(5), ts_bos(5), ts_bos(5)))))
  ts_tablo_tanimla("gelir_dilimleri", TL("t04", "baslik"), bloklar, alt = baslik,
                   agirlik = c(2.4, 0.9, 0.9, 1.3, 1.9, 1.9, 1.9, 1.7, 1.7), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t04", "dipnotlar", "dilim"), TL("t04", "dipnotlar", "egri"), ts_not("ci", "boy_kilo")),
                   kaynak_csv = c("Results/Supplementary/A3_income_quintiles.csv", "Results/Supplementary/A3_income_deciles.csv",
                                  "Results/Supplementary/A3_spline_curves.csv"),
                   sayilar_onekleri = c("A3."), kod = "Codes/R/10_A.R")
}

ts_t05_birincil_ek <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("A0_summary_contrasts")
  bloklar <- c(bloklar, list(ts_bolum(TL("t05", "bolumler", "kontrast"), nsut),
                             ts_blok(c(list(ts_etiket_sutunu(d, "label")),
                                       ts_kats(d, blo = "boot_lower", bhi = "boot_upper")))))
  a2 <- ts_ek("A0_table2_slopes")
  b2 <- ts_ek("B0_table2_deprivation_contrast")
  sonuclar <- c("wife", "husband", "difference")
  sonuc_et <- a2$outcome_label[match(sonuclar, a2$outcome)]
  satir_kod <- c(primary = "birincil", model2 = "model2", model3 = "model3", tsa = "tsa", typa = "typa", gyka50 = "gyka50")
  bloklar <- c(bloklar, list(ts_bolum(TL("t05", "bolumler", "tablo2"), nsut)))
  for (r in names(satir_kod)) {
    idx <- which(a2$row == r)[order(match(a2$outcome[a2$row == r], sonuclar))]
    if (length(idx) != 3L) stop("S5: Table 2 satırı eksik: ", r)
    grup <- paste0(etiket("tablolar.T2.satirlar.grup_gelir"), ": ", etiket(paste0("tablolar.T2.satirlar.", satir_kod[[r]])))
    bloklar <- c(bloklar, list(ts_grup(grup, nsut), ts_kats_satirlari(a2, sonuc_et, idx = idx, girinti = 1L, blo = "boot_lower", bhi = "boot_upper")))
  }
  ib <- which(b2$unit == "kg/m²")
  if (length(ib) != 3L) stop("S5: öğün yoksunluğu Table 2 satırları eksik")
  bloklar <- c(bloklar, list(ts_grup(paste0(etiket("tablolar.T2.satirlar.grup_ogun"), ": ", etiket("tablolar.T2.satirlar.ogun")), nsut),
                             ts_kats_satirlari(b2, sonuc_et, idx = ib, girinti = 1L, lo = "ci_low", hi = "ci_high", blo = "boot_low", bhi = "boot_high",
                                               deff = "overturn_multiplier")))
  d <- ts_ek("A0_diagnostics_models")
  etk <- vapply(d$model, function(m) TL("t05", "modeller", m), character(1))
  bloklar <- c(bloklar, list(ts_bolum(TL("t05", "bolumler", "tani"), nsut),
                             ts_blok(c(list(ts_sabit(unname(etk))), ts_kats(d, deff = NULL, exc = NULL)))))
  d <- ts_ek("A0_diagnostics_residuals")
  etk <- vapply(d$statistic, function(m) TL("t05", "istatistikler", m), character(1))
  bloklar <- c(bloklar, list(ts_bolum(TL("t05", "bolumler", "artik"), nsut),
                             ts_kolon(c(TL("t05", "sutun", "istatistik"), TL("t05", "sutun", "agirliksiz"), TL("t05", "sutun", "agirlikli"), "", "", "",
                                        TL("sutun", "cift_n"), "")),
                             ts_blok(list(ts_sabit(unname(etk)), ts_num(d, "unweighted", 2), ts_num(d, "weighted", 2),
                                          ts_bos(nrow(d)), ts_bos(nrow(d)), ts_bos(nrow(d)), ts_int(d, "n_couples"), ts_bos(nrow(d))))))
  ts_tablo_tanimla("birincil_ek", TL("t05", "baslik"), bloklar, alt = c(TL("t05", "sutun", "model"), ts_kats_basliklari()),
                   agirlik = c(3.2, 1.8, 1.8, 1.3, 1.5, 1.3, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t05", "dipnotlar", "kontrast"), TL("t05", "dipnotlar", "tablo2"), TL("t05", "dipnotlar", "artik"),
                                 ts_not("ci", "boot", "mdd", "deff"), ts_not("excl", "ogun")),
                   kaynak_csv = c("Results/Supplementary/A0_summary_contrasts.csv", "Results/Supplementary/A0_table2_slopes.csv",
                                  "Results/Supplementary/B0_table2_deprivation_contrast.csv", "Results/Supplementary/A0_diagnostics_models.csv",
                                  "Results/Supplementary/A0_diagnostics_residuals.csv"),
                   sayilar_onekleri = c("A0.fitted_r01", "A0.fitted_r09", "A0.top_minus_bottom_quintile", "A0.primary", "A0.model2", "A0.model3",
                                        "A1.tsa", "A1.typa", "A1.gyka50", "B0.delta", "A0.diagnostic"), kod = c("Codes/R/10_A.R", "Codes/R/30_B.R"))
}

ts_t06_es_egimleri <- function() {
  d <- ts_ek("A2_spouse_slopes")
  baslik <- c(TL("t06", "sutun", "olcut"), etiket("ortak.es.wives"), etiket("ortak.es.husbands"), etiket("ortak.es.fark_kisa"),
              etiket("alan_adlari.etiket.mdd"), etiket("alan_adlari.etiket.deff_overturn"), etiket("alan_adlari.etiket.excluded_magnitude"),
              TL("sutun", "cift_n"), TL("sutun", "hane_n"))
  nsut <- length(baslik)
  bloklar <- list()
  for (s in unique(d$sample)) {
    ornek_ad <- d$sample_label[which(d$sample == s)[1]]
    bloklar <- c(bloklar, list(ts_bolum(ornek_ad, nsut)))
    for (m in unique(d$measure[d$sample == s])) {
      iw <- which(d$sample == s & d$measure == m & d$outcome == "wife")
      ih <- which(d$sample == s & d$measure == m & d$outcome == "husband")
      id <- which(d$sample == s & d$measure == m & d$outcome == "difference")
      dd <- if (m %in% c("obesity", "overweight")) 1 else 2
      etk_olcut <- TL("t06", "olcutler", m)
      if (s == "gyka" && m == "bmi") etk_olcut <- paste0(etk_olcut, ", ", etiket("ortak.terimler.birincil_model"))
      bloklar <- c(bloklar, list(ts_blok(list(ts_tek(etk_olcut), ts_ci(d, dec = dd, idx = iw), ts_ci(d, dec = dd, idx = ih), ts_ci(d, dec = dd, idx = id),
                                              ts_num(d, "mdd", dd, 1, id), ts_num(d, "deff_overturn", 1, 1, id), ts_num(d, "excluded_magnitude", dd, 1, id),
                                              ts_int(d, "n_couples", id), ts_int(d, "n_households", id)))))
    }
  }
  ts_tablo_tanimla("es_egimleri", TL("t06", "baslik"), bloklar, alt = baslik,
                   agirlik = c(2.6, 1.9, 1.9, 1.9, 1.1, 1.3, 1.3, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t06", "dipnotlar", "birim"), ts_not("ci", "mdd", "deff"), ts_not("excl")),
                   kaynak_csv = "Results/Supplementary/A2_spouse_slopes.csv", sayilar_onekleri = c("A2.gyka", "A2.tsa", "A2.typa", "A2.gyka50"),
                   kod = "Codes/R/10_A.R")
}

ts_t07_yetiskinler <- function() {
  d <- ts_ek("A4_all_adults_slopes")
  baslik <- c(TL("t07", "sutun", "grup"), TL("t07", "sutun", "kadin"), TL("t07", "sutun", "erkek"), TL("t07", "sutun", "fark"),
              TL("t07", "sutun", "mdd_kadin"), TL("t07", "sutun", "mdd_erkek"), TL("t07", "sutun", "mdd_fark"),
              TL("t07", "sutun", "yetiskin_n"), TL("t07", "sutun", "kadin_n"), TL("t07", "sutun", "erkek_n"),
              TL("sutun", "hane_n"))
  ust <- list(list(metin = "", span = 4L), list(metin = etiket("alan_adlari.etiket.mdd"), span = 3L), list(metin = "", span = 4L))
  nsut <- length(baslik)
  bloklar <- list()
  for (s in unique(d$survey)) {
    for (e in unique(d$exposure[d$survey == s])) {
      bloklar <- c(bloklar, list(ts_bolum(paste0(d$survey_label[which(d$survey == s)[1]], ": ", TL("t07", "maruziyet", e)), nsut)))
      for (g in unique(d$group[d$survey == s & d$exposure == e])) {
        sel <- function(o) which(d$survey == s & d$exposure == e & d$group == g & d$outcome == o)
        iw <- sel("women"); im <- sel("men"); id <- sel("difference")
        fark_var <- length(id) == 1L
        ir <- if (fark_var) id else iw
        bloklar <- c(bloklar, list(ts_blok(list(ts_etiket_sutunu(d, "group_label", ir), ts_ci(d, idx = iw), ts_ci(d, idx = im),
                                                if (fark_var) ts_ci(d, idx = id) else ts_bos(1),
                                                ts_num(d, "mdd", 2, 1, iw), ts_num(d, "mdd", 2, 1, im),
                                                if (fark_var) ts_num(d, "mdd", 2, 1, id) else ts_bos(1), ts_int(d, "n_adults", ir),
                                                ts_int(d, "n_women", ir), ts_int(d, "n_men", ir), ts_int(d, "n_households", ir)), girinti = 1L)))
      }
    }
  }
  db <- ts_ek("A4_descriptive_18_34")
  bloklar <- c(bloklar, list(ts_bolum(TL("t07", "betimleme", "bolum"), nsut),
                             ts_kolon(c(TL("t07", "sutun", "grup"), TL("t07", "betimleme", "ebeveyn"), TL("t07", "betimleme", "yas"),
                                        TL("t07", "betimleme", "yuksek"), TL("t07", "betimleme", "calisiyor"), TL("t07", "betimleme", "kardes"),
                                        rep("", nsut - 6L)))))
  for (i in seq_len(nrow(db))) {
    etk <- paste0(db$survey_label[i], ": ", db$group_label[i], ", ", TL("t07", "betimleme", db$sex[i]))
    kardes <- if (db$group[i] == "never_married") ts_num(db, "in_sibling_pairs_share", 1, 100, i) else ts_sabit("")
    bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(etk), ts_num(db, "parent_in_household_share", 1, 100, i), ts_num(db, "mean_age", 1, 1, i),
                                              ts_num(db, "higher_education_share", 1, 100, i), ts_num(db, "working_share", 1, 100, i), kardes),
                                         lapply(seq_len(nsut - 6L), function(j) ts_sabit(""))), girinti = 1L)))
  }
  ts_tablo_tanimla("yetiskinler", TL("t07", "baslik"), bloklar, ust = ust, alt = baslik,
                   agirlik = c(2.6, 1.9, 1.9, 1.9, 0.9, 0.9, 0.9, 0.9, 0.9, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t07", "dipnotlar", "birim"), TL("t07", "dipnotlar", "genc"), TL("t07", "dipnotlar", "ek_satirlar"),
                                 TL("t07", "dipnotlar", "betimleme"),
                                 ts_not(c("ci", "mdd", if (any(unlist(db[, c("parent_in_household_share", "higher_education_share", "working_share", "in_sibling_pairs_share"), with = FALSE]) == MASKE_METNI, na.rm = TRUE)) "kucuk"))),
                   kaynak_csv = c("Results/Supplementary/A4_all_adults_slopes.csv", "Results/Supplementary/A4_descriptive_18_34.csv"),
                   sayilar_onekleri = c("A4.gyka", "A4.tsa", "A4.typa", "A4.descriptive_18_34"),
                   kod = "Codes/R/10_A.R")
}

ts_t08_cift_tipleri <- function() {
  deg <- ts_kayd_etiketleri()
  baslik <- c(TL("sutun", "grup"), TL("sutun", "cift_n"), deg)
  nsut <- length(baslik)
  ust <- list(list(metin = "", span = 2L), list(metin = etiket("ortak.terimler.kaydirma"), span = length(deg)))
  d <- ts_ek("J1_couple_types")
  sv <- as.numeric(d$shift_kg_m2)
  tipler <- c(share_neither = "yok", share_wife_only = "kadin", share_husband_only = "koca", share_both = "ikisi")
  bloklar <- list()
  for (tp in names(tipler)) {
    bloklar <- c(bloklar, list(ts_bolum(TL("t08", "sutun", tipler[[tp]]), nsut)))
    for (s in unique(d$survey)) {
      bloklar <- c(bloklar, list(ts_grup(s, nsut)))
      for (g in c("all", "quintile", "deprivation")) {
        gr <- unique(d$group[d$survey == s & d$grouping == g])
        for (grp in gr) {
          kosul <- d$survey == s & d$grouping == g & d$group == grp
          i0 <- which(kosul & sv == 0)
          etk <- switch(g, all = grp, quintile = ts_gelir_etiketi("quintile", grp), decile = ts_gelir_etiketi("decile", grp), deprivation = grp)
          hu <- ts_kayd_hucreler(d, kosul, "shift_kg_m2", function(i) ts_num(d, tp, 1, 100, i))
          bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(unname(etk)), ts_int(d, "n_couples", i0)), hu), girinti = 1L)))
        }
      }
    }
  }
  ts_tablo_tanimla("cift_tipleri", TL("t08", "baslik"), bloklar, ust = ust, alt = baslik,
                   agirlik = c(3.4, 1.3, rep(1.2, length(deg))), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t08", "dipnotlar", "tip"), TL("t08", "dipnotlar", "kaydirma"), ts_not("boy_kilo", "ogun")),
                   kaynak_csv = "Results/Supplementary/J1_couple_types.csv", sayilar_onekleri = c("J1.couple_type_share", "J0.n_couples"),
                   kod = "Codes/R/20_J.R")
}

ts_t08b_gelir_gruplari <- function() {
  baslik <- c(TL("sutun", "grup"), TL("sutun", "cift_n"), TL("t08b", "sutun", "agirlik_pay"), TL("t08b", "sutun", "r_alt"),
              TL("t08b", "sutun", "r_ust"), TL("t08b", "sutun", "gelir_alt"), TL("t08b", "sutun", "gelir_ust"))
  nsut <- length(baslik)
  dg <- ts_ek("J_income_rank_groups")
  bloklar <- list()
  for (s in unique(dg$survey)) {
    bloklar <- c(bloklar, list(ts_bolum(s, nsut)))
    for (g in c("quintile", "decile")) {
      idx <- which(dg$survey == s & dg$grouping == g)
      etk <- ts_gelir_etiketi(g, dg$group[idx])
      bloklar <- c(bloklar, list(ts_blok(list(ts_sabit(unname(etk)), ts_int(dg, "n_couples", idx), ts_num(dg, "weight_share", 1, 100, idx),
                                              ts_num(dg, "R_min", 3, 1, idx), ts_num(dg, "R_max", 3, 1, idx),
                                              ts_num(dg, "income_lower", 0, 1, idx), ts_num(dg, "income_upper", 0, 1, idx)), girinti = 1L)))
    }
  }
  ts_tablo_tanimla("gelir_gruplari", TL("t08b", "baslik"), bloklar, alt = baslik,
                   agirlik = c(3.4, 1.1, 1.3, 1.1, 1.1, 1.8, 1.8),
                   dipnotlar = c(TL("t08b", "dipnotlar", "gelir"), TL("t08b", "dipnotlar", "bant")),
                   kaynak_csv = "Results/Supplementary/J_income_rank_groups.csv", sayilar_onekleri = c("J0.n_couples", "A3.n_couples"),
                   kod = "Codes/R/20_J.R")
}
