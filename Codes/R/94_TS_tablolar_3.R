ts_yok <- function(i, f) if (is.na(i)) ts_tek(etiket("ortak.bicim.yok")) else f(i)

ts_t14_ogun_dort_grup <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("B2_four_groups_levels")
  bloklar <- c(bloklar, list(ts_bolum(TL("t14", "bolumler", "duzeyler"), nsut),
                             ts_kats_satirlari(d, paste0(d$group, ": ", d$measure), ts_olcek_birim(d), girinti = 1L, lo = "ci_low", hi = "ci_high",
                                               deff = "overturn_multiplier")))
  d <- ts_ek("B2_contrast_with_reference_group")
  bloklar <- c(bloklar, list(ts_bolum(TL("t14", "bolumler", "kontrast"), nsut), ts_kolon(c(TL("sutun", "olcut"), ts_kats_basliklari())),
                             ts_kats_satirlari(d, paste0(d$group, ": ", d$outcome), girinti = 1L, lo = "ci_low", hi = "ci_high",
                                               deff = "overturn_multiplier")))
  d <- ts_ek("B2_four_groups_share_wife_shift_scenarios")
  deg <- ts_kayd_etiketleri()
  bloklar <- c(bloklar, list(ts_bolum(TL("t14", "bolumler", "pay"), nsut),
                             ts_kolon(c(TL("sutun", "grup"), deg, TL("t12", "sutun", "uyumsuz_n")))))
  for (g in unique(d$group)) {
    kosul <- d$group == g
    i0 <- which(kosul & as.numeric(d$shift_kgm2) == 0)
    hu <- ts_kayd_hucreler(d, kosul, "shift_kgm2", function(i) ts_ci(d, "share_wife", "share_ci_low", "share_ci_high", 1, 100, i))
    bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(g)), hu, list(ts_int(d, "n_discordant", i0))), girinti = 1L)))
  }
  ts_tablo_tanimla("ogun_dort_grup", TL("t14", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(4.2, 1.9, 1.9, 1.2, 1.4, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t14", "dipnotlar", "grup"), TL("t14", "dipnotlar", "kayd"), ts_not("ogun", "ci", "mdd", "deff", "excl")),
                   kaynak_csv = c("Results/Supplementary/B2_four_groups_levels.csv", "Results/Supplementary/B2_contrast_with_reference_group.csv",
                                  "Results/Supplementary/B2_four_groups_share_wife_shift_scenarios.csv"),
                   sayilar_onekleri = c("B2.nopoor_nodep", "B2.nopoor_dep", "B2.poor_nodep", "B2.poor_dep"), kod = "Codes/R/30_B.R")
}

ts_capraz_bloklari <- function(on, baslik_anahtari, nsut) {
  d <- ts_ek(paste0(on, "_spouse_crosstab"))
  ro <- as.integer(d$row_order)
  co <- as.integer(d$column_order)
  bloklar <- list(ts_bolum(TL(baslik_anahtari, "bolumler", "capraz"), nsut))
  for (ind in unique(d$indicator)) {
    di <- d$indicator == ind
    sat <- sort(unique(ro[di]))
    sut <- sort(unique(co[di]))
    bos <- nsut - 1L - length(sut)
    if (bos < 0L) stop("Çapraz tablo sütun sayısı tablo genişliğini aşıyor: ", ind)
    hucre <- function(j) vapply(sat, function(i) {
      k <- which(di & ro == i & co == j)
      if (length(k) != 1L) stop("Çapraz tablo hücresi tek değil: ", ind, " ", i, " ", j)
      k
    }, integer(1))
    bas <- vapply(sut, function(j) d$husband_category[which(di & co == j)[1]], character(1))
    kolonlar <- c(list(ts_etiket_sutunu(d, "wife_category", hucre(sut[1]))),
                  lapply(sut, function(j) ts_sutun(d, "pn", c("weighted_percent", "n_couples"), 1, 1, hucre(j))),
                  rep(list(ts_bos(length(sat))), bos))
    bloklar <- c(bloklar, list(ts_grup(ind, nsut), ts_kolon(c(TL("t15", "sutun", "capraz_satir"), bas, rep("", bos))),
                               ts_blok(kolonlar, girinti = 1L)))
  }
  bloklar
}

ts_siklik_tablosu <- function(on, kod, baslik_anahtari, kaynaklar, onekler, kod_dosyasi, fark_dosyalari) {
  nsut <- 8L
  bloklar <- list()
  for (fd in fark_dosyalari) {
    d <- ts_ek(fd)
    if ("group" %in% names(d)) etk <- paste0(d$indicator, ": ", d$group) else etk <- d$indicator
    etk <- paste0(etk, ts_birim_kisa(d$unit))
    bl <- ts_kats_satirlari(d, etk, girinti = 1L, lo = "ci_low", hi = "ci_high", deff = "overturn_multiplier",
                            olcek = function(i) c(2, 1))
    bloklar <- c(bloklar, list(ts_bolum(TL(baslik_anahtari, "bolumler", fd), nsut), bl))
  }
  md <- ts_ek(paste0(on, "_models"))
  etk <- paste0(md$indicator, ": ", md$outcome, if ("group" %in% names(md)) paste0("; ", md$group) else "", ts_birim_kisa(md$unit))
  bloklar <- c(bloklar, list(ts_bolum(TL(baslik_anahtari, "bolumler", "modeller"), nsut), ts_kolon(c(TL("sutun", "olcut"), ts_kats_basliklari())),
                             ts_kats_satirlari(md, etk, girinti = 1L, lo = "ci_low", hi = "ci_high", deff = "overturn_multiplier")))
  mg <- ts_ek(paste0(on, "_marginal_distributions"))
  bloklar <- c(bloklar, list(ts_bolum(TL(baslik_anahtari, "bolumler", "marjinal"), nsut),
                             ts_kolon(c(TL("t15", "sutun", "kategori"), TL("t15", "sutun", "kadin_n"), TL("t15", "sutun", "kadin_pay"),
                                        TL("t15", "sutun", "koca_n"), TL("t15", "sutun", "koca_pay"), "", "", ""))))
  for (ind in unique(mg$indicator)) {
    idx <- which(mg$indicator == ind)
    bloklar <- c(bloklar, list(ts_grup(ind, nsut),
                               ts_blok(list(ts_etiket_sutunu(mg, "category", idx), ts_ints(mg, "n_wives", idx), ts_num(mg, "share_wives", 1, 100, idx),
                                            ts_ints(mg, "n_husbands", idx), ts_num(mg, "share_husbands", 1, 100, idx), ts_bos(length(idx)),
                                            ts_bos(length(idx)), ts_bos(length(idx))), girinti = 1L)))
  }
  bloklar <- c(bloklar, ts_capraz_bloklari(on, baslik_anahtari, nsut))
  ag <- ts_ek(paste0(on, "_agreement"))
  bloklar <- c(bloklar, list(ts_bolum(TL(baslik_anahtari, "bolumler", "uyum"), nsut),
                             ts_kolon(c(TL("t15", "sutun", "gosterge"), TL("t15", "sutun", "ayni_pay"), TL("t15", "sutun", "kappa"),
                                        TL("t15", "sutun", "gozlenen"), TL("t15", "sutun", "beklenen"), TL("t15", "sutun", "kadin_dusuk"),
                                        TL("t15", "sutun", "koca_dusuk"), TL("sutun", "cift_n"))),
                             ts_blok(list(ts_etiket_sutunu(ag, "indicator"),
                                          ts_ci(ag, "same_category_share", "same_category_ci_low", "same_category_ci_high", 1, 100),
                                          ts_ci(ag, "weighted_kappa", "kappa_boot_low", "kappa_boot_high", 3),
                                          ts_num(ag, "weighted_observed_agreement", 3), ts_num(ag, "weighted_expected_agreement", 3),
                                          ts_ci(ag, "wife_lower_share", "wife_lower_ci_low", "wife_lower_ci_high", 1, 100),
                                          ts_ci(ag, "husband_lower_share", "husband_lower_ci_low", "husband_lower_ci_high", 1, 100),
                                          ts_int(ag, "n_couples")), girinti = 1L)))
  if (on == "C0") {
    ld <- ts_ek("C0_levels_by_income_decile")
    bloklar <- c(bloklar, list(ts_bolum(TL(baslik_anahtari, "bolumler", "ondalik"), nsut),
                               ts_kolon(c(TL("t15", "sutun", "ondalik"), TL("t15", "sutun", "kadin_oran"), TL("t15", "sutun", "koca_oran"),
                                          TL("t15", "sutun", "fark_pp"), TL("sutun", "cift_n"), "", "", ""))))
    for (ind in unique(ld$indicator)) {
      idx <- which(ld$indicator == ind)
      bloklar <- c(bloklar, list(ts_grup(ind, nsut),
                                 ts_blok(list(ts_sabit(unname(ts_gelir_etiketi("decile", ld$income_decile[idx]))),
                                              ts_ci(ld, "wife_proportion", "wife_ci_low", "wife_ci_high", 1, 100, idx),
                                              ts_ci(ld, "husband_proportion", "husband_ci_low", "husband_ci_high", 1, 100, idx),
                                              ts_ci(ld, "difference_percentage_points", "difference_ci_low", "difference_ci_high", 2, 1, idx),
                                              ts_int(ld, "n_couples", idx), ts_bos(length(idx)), ts_bos(length(idx)), ts_bos(length(idx))),
                                         girinti = 1L)))
    }
  } else {
    pl <- ts_ek("C1_portion_levels")
    bloklar <- c(bloklar, list(ts_bolum(TL(baslik_anahtari, "bolumler", "porsiyon"), nsut),
                               ts_kolon(c(TL("t15", "sutun", "gosterge"), TL("t15", "sutun", "kadin_ort"), TL("t15", "sutun", "koca_ort"),
                                          TL("sutun", "cift_n"), TL("sutun", "hane_n"), "", "", "")),
                               ts_blok(list(ts_etiket_sutunu(pl, "indicator"), ts_ci(pl, "wife_mean", "wife_ci_low", "wife_ci_high", 2),
                                            ts_ci(pl, "husband_mean", "husband_ci_low", "husband_ci_high", 2), ts_int(pl, "n_couples"),
                                            ts_int(pl, "n_households"), ts_bos(nrow(pl)), ts_bos(nrow(pl)), ts_bos(nrow(pl))), girinti = 1L)))
  }
  ts_tablo_tanimla(kod, TL(baslik_anahtari, "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(4.2, 1.9, 1.9, 1.2, 1.4, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL(baslik_anahtari, "dipnotlar", "birim"), TL(baslik_anahtari, "dipnotlar", "capraz"), TL(baslik_anahtari, "dipnotlar", "uyum"),
                                 if (on == "C0") TL(baslik_anahtari, "dipnotlar", "ondalik_et_n") else NULL,
                                 if (on == "C0") TL(baslik_anahtari, "dipnotlar", "marjinal_et_n") else NULL,
                                 ts_not("ci", "boot", "mdd", "deff", "excl", "ogun")),
                   kaynak_csv = kaynaklar, sayilar_onekleri = onekler, kod = kod_dosyasi)
}

ts_t15_sik_gyka <- function() {
  ts_siklik_tablosu("C0", "sik_gyka", "t15",
                    paste0("Results/Supplementary/", c("C0_difference_by_deprivation", "C0_models", "C0_marginal_distributions", "C0_agreement",
                                                       "C0_levels_by_income_decile", "C0_spouse_crosstab"), ".csv"),
                    c("C0.meat", "C0.fruit", "C0.veg"), "Codes/R/40_C.R", c("C0_difference_by_deprivation"))
}

ts_t16_sik_tsa <- function() {
  ts_siklik_tablosu("C1", "sik_tsa", "t16",
                    paste0("Results/Supplementary/", c("C1_difference_all_couples", "C1_models", "C1_marginal_distributions", "C1_agreement",
                                                       "C1_portion_levels", "C1_spouse_crosstab"), ".csv"),
                    c("C1.fruit", "C1.veg", "C1.fruit_portion", "C1.veg_portion", "C1.juice", "C1.sweet", "C1.sweet_score"), "Codes/R/40_C.R",
                    c("C1_difference_all_couples"))
}

ts_t17_egitim <- function() {
  d <- ts_ek("E0a_education")
  baslik <- c(TL("t17", "sutun", "terim"), TL("t17", "sutun", "adim1"), etiket("alan_adlari.etiket.mdd"), TL("t17", "sutun", "adim2"),
              etiket("alan_adlari.etiket.mdd"), TL("sutun", "cift_n"), TL("sutun", "hane_n"))
  nsut <- length(baslik)
  bloklar <- list()
  for (s in unique(d$survey)) {
    bloklar <- c(bloklar, list(ts_bolum(s, nsut)))
    for (es in c("wives", "husbands")) {
      bloklar <- c(bloklar, list(ts_grup(etiket(paste0("ortak.es.", es)), nsut)))
      for (spec in c("categorical", "trend")) {
        sel <- which(d$survey == s & d$spouse == es & d$specification == spec)
        terimler <- unique(d$term_label[sel])
        for (tm in terimler) {
          k1 <- function(a) d$survey == s & d$spouse == es & d$specification == spec & d$step == a
          i1 <- which(k1("1") & d$term_label == tm); i2 <- which(k1("2") & d$term_label == tm)
          if (length(i1) == 0L) i1 <- NA_integer_
          if (length(i2) == 0L) i2 <- NA_integer_
          inc <- if (!is.na(i2)) i2 else i1
          bloklar <- c(bloklar, list(ts_blok(list(ts_etiket_sutunu(d, "term_label", inc), ts_yok(i1, function(i) ts_ci(d, idx = i)), ts_yok(i1, function(i) ts_num(d, "mdd", 2, 1, i)),
                                                  ts_yok(i2, function(i) ts_ci(d, idx = i)), ts_yok(i2, function(i) ts_num(d, "mdd", 2, 1, i)), ts_int(d, "n_couples", inc),
                                                  ts_int(d, "n_households", inc)), girinti = 1L)))
        }
      }
    }
  }
  dp <- ts_ek("E0a_education_pairs")
  bloklar <- c(bloklar, list(ts_bolum(TL("t17", "bolumler", "ciftler"), nsut),
                             ts_kolon(c(TL("t17", "sutun", "egitim_cifti"), TL("sutun", "cift_n"), TL("t17", "sutun", "agirlikli_pay"), "", "", "", ""))))
  eg <- function(k) etiket(paste0("ortak.egitim.e", k))
  for (s in unique(dp$survey)) {
    idx <- which(dp$survey == s)
    etk <- paste0(TL("t17", "es", "kadin"), ": ", vapply(dp$wife_schooling[idx], eg, character(1)), "; ", TL("t17", "es", "koca"), ": ",
                  vapply(dp$husband_schooling[idx], eg, character(1)))
    bloklar <- c(bloklar, list(ts_grup(s, nsut),
                               ts_blok(list(ts_sabit(etk), ts_int(dp, "n_couples", idx), ts_num(dp, "weighted_share", 1, 100, idx), ts_bos(length(idx)),
                                            ts_bos(length(idx)), ts_bos(length(idx)), ts_bos(length(idx))), girinti = 1L)))
  }
  ts_tablo_tanimla("egitim", TL("t17", "baslik"), bloklar, alt = baslik, agirlik = c(5.2, 1.9, 1.1, 1.9, 1.1, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t17", "dipnotlar", "adim"), TL("t17", "dipnotlar", "egilim"), ts_not("ci", "mdd", "boy_kilo", "kucuk")),
                   kaynak_csv = c("Results/Supplementary/E0a_education.csv", "Results/Supplementary/E0a_education_pairs.csv"),
                   sayilar_onekleri = c("E0a.gyka", "E0a.tsa", "E0a.typa"), kod = "Codes/R/50_E.R")
}

ts_t18_kazanc <- function() {
  d <- ts_ek("E0b_own_spouse_income")
  baslik <- c(TL("t18", "sutun", "terim"), TL("t17", "sutun", "adim1"), etiket("alan_adlari.etiket.mdd"), TL("t17", "sutun", "adim2"),
              etiket("alan_adlari.etiket.mdd"), TL("sutun", "cift_n"), TL("sutun", "hane_n"))
  nsut <- length(baslik)
  bloklar <- list()
  for (es in c("wives", "husbands")) {
    bloklar <- c(bloklar, list(ts_bolum(etiket(paste0("ortak.es.", es)), nsut)))
    for (spec in c("rank", "presence")) {
      bloklar <- c(bloklar, list(ts_grup(TL("t18", "ozellikler", spec), nsut)))
      sel <- which(d$spouse == es & d$specification == spec)
      for (tm in unique(d$term_label[sel])) {
        i1 <- which(d$spouse == es & d$specification == spec & d$step == "1" & d$term_label == tm)
        i2 <- which(d$spouse == es & d$specification == spec & d$step == "2" & d$term_label == tm)
        if (length(i1) == 0L) i1 <- NA_integer_
        if (length(i2) == 0L) i2 <- NA_integer_
        inc <- if (!is.na(i2)) i2 else i1
        bloklar <- c(bloklar, list(ts_blok(list(ts_etiket_sutunu(d, "term_label", inc), ts_yok(i1, function(i) ts_ci(d, idx = i)), ts_yok(i1, function(i) ts_num(d, "mdd", 2, 1, i)),
                                                ts_yok(i2, function(i) ts_ci(d, idx = i)), ts_yok(i2, function(i) ts_num(d, "mdd", 2, 1, i)), ts_int(d, "n_couples", inc),
                                                ts_int(d, "n_households", inc)), girinti = 1L)))
      }
    }
  }
  dr <- ts_ek("E0b_rank_construction")
  bloklar <- c(bloklar, list(ts_bolum(TL("t18", "bolumler", "sira"), nsut),
                             ts_kolon(c(TL("t18", "sutun", "degisken"), TL("t18", "sutun", "pay"), TL("t18", "sutun", "grup_n"),
                                        TL("t18", "sutun", "ort_sira"), TL("sutun", "cift_n"), "", ""))))
  bloklar <- c(bloklar, list(ts_blok(list(ts_etiket_sutunu(dr, "variable"), ts_ci(dr, "share", "ci_lower", "ci_upper", 1, 100),
                                          ts_int(dr, "n_in_group"), ts_num(dr, "mean_rank_in_group", 3), ts_int(dr, "couples"), ts_bos(nrow(dr)),
                                          ts_bos(nrow(dr))), girinti = 1L)))
  ts_tablo_tanimla("kazanc", TL("t18", "baslik"), bloklar, alt = baslik, agirlik = c(5.2, 1.9, 1.1, 1.9, 1.1, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t18", "dipnotlar", "kazanc"), TL("t18", "dipnotlar", "sira"), ts_not("ci", "mdd", "kucuk")),
                   kaynak_csv = c("Results/Supplementary/E0b_own_spouse_income.csv", "Results/Supplementary/E0b_rank_construction.csv"),
                   sayilar_onekleri = c("E0b.wives", "E0b.husbands", "E0b.share"), kod = "Codes/R/50_E.R")
}

ts_t19_ardisik <- function() {
  d <- ts_ek("E0c_sequential_adjustment")
  baslik <- c(TL("t19", "sutun", "adim"), TL("t19", "sutun", "beta_tum"), TL("t19", "sutun", "beta_ortak"), TL("t19", "sutun", "delta_tum"),
              TL("t19", "sutun", "delta_ortak"), TL("t19", "sutun", "n_tum"), TL("t19", "sutun", "n_ortak"))
  nsut <- length(baslik)
  adimlar <- sort(unique(as.integer(d$step)))
  satirlar <- lapply(adimlar, function(a) {
    h <- function(est, ornek) {
      i <- which(d$estimand == est & d$sample == ornek & d$step == as.character(a))
      if (length(i) == 0L) i <- NA_integer_
      i
    }
    ib <- h("beta", "all couples"); ibo <- h("beta", "common sample"); id <- h("delta", "all couples"); ido <- h("delta", "common sample")
    ref <- if (!is.na(ibo)) ibo else ib
    ts_blok(list(ts_etiket_sutunu(d, "step_label", ref), ts_ci(d, idx = ib), ts_ci(d, idx = ibo), ts_ci(d, idx = id), ts_ci(d, idx = ido),
                 ts_int(d, "n_couples", ib), ts_int(d, "n_couples", ibo)), girinti = 1L)
  })
  bloklar <- c(list(ts_bolum(TL("t19", "bolumler", "ardisik"), nsut)), satirlar)
  ts_tablo_tanimla("ardisik", TL("t19", "baslik"), bloklar, alt = baslik, agirlik = c(5, 2, 2, 2, 2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t19", "dipnotlar", "ardisik"), TL("t19", "dipnotlar", "orneklem"), ts_not("ci", "ogun", "yok_na")),
                   kaynak_csv = "Results/Supplementary/E0c_sequential_adjustment.csv", sayilar_onekleri = c("E0c.beta", "E0c.delta", "E0c.common_sample"),
                   kod = "Codes/R/50_E.R")
}

ts_t20_cocuk <- function() {
  d <- ts_ek("E0d_children")
  nsut <- 8L
  bloklar <- list()
  for (o in unique(d$sample)) for (e in c("beta", "delta")) {
    bloklar <- c(bloklar, list(ts_bolum(paste0(ts_ilk_buyuk(o), ": ", TL("t20", "tahminler", e)), nsut)))
    sel <- which(d$sample == o & d$estimand == e)
    etk <- vapply(sel, function(i) {
      g <- TL("t20", "gruplar", d$group[i])
      s <- TL("t20", "sonuclar", d$outcome[i])
      if (d$group[i] == "interaction") paste0(g, "; ", s, "; ", d$term_label[i]) else paste0(g, "; ", s)
    }, character(1))
    bloklar <- c(bloklar, list(ts_kats_satirlari(d, etk, idx = sel, girinti = 1L, deff = "deff_overturn", nh = "n_households")))
  }
  ts_tablo_tanimla("cocuk", TL("t20", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(4.8, 1.8, 0.8, 1.2, 1.3, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t20", "dipnotlar", "cocuk"), ts_not("ci", "mdd", "deff", "excl", "ogun")),
                   kaynak_csv = "Results/Supplementary/E0d_children.csv", sayilar_onekleri = c("E0d.all", "E0d.w25_49", "E0d.share_children_households"),
                   kod = "Codes/R/50_E.R")
}

ts_t21_egitim_gelir <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("E0e_cells")
  bloklar <- c(bloklar, list(ts_bolum(TL("t21", "bolumler", "hucre"), nsut)))
  for (k in as.character(1:4)) {
    idx <- which(d$wife_schooling == k)
    bloklar <- c(bloklar, list(ts_grup(paste0(TL("t21", "egitim"), ": ", etiket(paste0("ortak.egitim.e", k))), nsut),
                               ts_blok(list(ts_sabit(unname(ts_gelir_etiketi("quintile", d$income_quintile[idx]))),
                                            ts_ci(d, "mean_difference", "ci_lower", "ci_upper", 2, 1, idx), ts_num(d, "weighted_share", 1, 100, idx),
                                            ts_num(d, "mdd", 2, 1, idx), ts_num(d, "deff_overturn", 1, 1, idx), ts_num(d, "excluded_magnitude", 2, 1, idx),
                                            ts_int(d, "n_couples", idx), ts_int(d, "n_households", idx)), girinti = 1L)))
  }
  ds <- ts_ek("E0e_slopes_by_schooling")
  bloklar <- c(bloklar, list(ts_bolum(TL("t21", "bolumler", "egim"), nsut),
                             ts_kolon(c(TL("t21", "sutun", "egitim"), TL("t17", "sutun", "tahmin"), "", etiket("alan_adlari.etiket.mdd"),
                                        etiket("alan_adlari.etiket.deff_overturn"), etiket("alan_adlari.etiket.excluded_magnitude"),
                                        TL("sutun", "cift_n"), TL("sutun", "hane_n")))))
  for (k in as.character(1:4)) for (o in c("wives", "husbands", "difference")) {
    i <- which(ds$wife_schooling == k & ds$outcome == o)
    bloklar <- c(bloklar, list(ts_blok(list(ts_sabit(paste0(etiket(paste0("ortak.egitim.e", k)), ": ", TL("t20", "sonuclar", o))),
                                            ts_ci(ds, "estimate", "ci_lower", "ci_upper", 2, 1, i), ts_bos(1), ts_num(ds, "mdd", 2, 1, i),
                                            ts_num(ds, "deff_overturn", 1, 1, i), ts_num(ds, "excluded_magnitude", 2, 1, i),
                                            ts_int(ds, "n_couples", i), ts_int(ds, "n_households", i)), girinti = 1L)))
  }
  ts_tablo_tanimla("egitim_gelir", TL("t21", "baslik"), bloklar, alt = c(TL("t21", "sutun", "dilim"), TL("t21", "sutun", "fark"),
                                                                       TL("t21", "sutun", "pay"), etiket("alan_adlari.etiket.mdd"),
                                                                       etiket("alan_adlari.etiket.deff_overturn"), etiket("alan_adlari.etiket.excluded_magnitude"),
                                                                       TL("sutun", "cift_n"), TL("sutun", "hane_n")),
                   agirlik = c(3.6, 2.2, 1.4, 1.2, 1.4, 1.3, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t21", "dipnotlar", "hucre"), ts_not("ci", "mdd", "deff", "excl", "kucuk")),
                   kaynak_csv = c("Results/Supplementary/E0e_cells.csv", "Results/Supplementary/E0e_slopes_by_schooling.csv"),
                   sayilar_onekleri = c("E0e.cell", "E0e.slope", "E0e.n_cells_reported"), kod = "Codes/R/50_E.R")
}
