ts_kayd_degerleri <- function() unlist(etiket("ortak.kaydirma_deger"))
ts_kayd_etiketleri <- function() unlist(etiket("ortak.kaydirma"), use.names = FALSE)

ts_kayd_hucreler <- function(d, kosul, shiftcol, hucre_fn) {
  sv <- as.numeric(d[[shiftcol]])
  lapply(ts_kayd_degerleri(), function(v) {
    i <- which(kosul & abs(sv - v) < 1e-9)
    if (length(i) != 1L) stop("Kaydırma satırı tek değil (", attr(d, "ts_yol"), ", kaydırma ", v, "): ", length(i))
    hucre_fn(i)
  })
}

ts_kats_satirlari <- function(d, etiketler, olcek = function(i) c(2, 1), girinti = 0L, idx = seq_len(nrow(d)), ...) {
  bl <- lapply(seq_along(idx), function(k) {
    i <- idx[k]
    o <- olcek(i)
    ts_blok(c(list(ts_tek(unname(etiketler[k]))), ts_kats(d, i, dec = o[1], scale = o[2], ...)), girinti = girinti)
  })
  do.call(ts_birlestir, bl)
}

ts_t09_obez_es_kadin <- function() {
  d <- ts_ek("J1_share_wife_among_discordant")
  deg <- ts_kayd_etiketleri()
  baslik <- c(TL("sutun", "grup"), TL("t09", "sutun", "uyumsuz_n"), deg)
  nsut <- length(baslik)
  ust <- list(list(metin = "", span = 2L), list(metin = etiket("ortak.terimler.kaydirma"), span = 6L))
  bloklar <- list()
  for (tanim in c("obesity", "overweight")) {
    bloklar <- c(bloklar, list(ts_bolum(TL("t09", "bolumler", tanim), nsut)))
    for (s in unique(d$survey)) {
      bloklar <- c(bloklar, list(ts_grup(s, nsut)))
      for (g in c("all", "quintile", "deprivation")) {
        gr <- unique(d$group[d$survey == s & d$definition == tanim & d$grouping == g])
        for (grp in gr) {
          kosul <- d$survey == s & d$definition == tanim & d$grouping == g & d$group == grp
          i0 <- which(kosul & as.numeric(d$shift_kg_m2) == 0)
          etk <- if (g == "quintile") ts_gelir_etiketi("quintile", grp) else grp
          hu <- ts_kayd_hucreler(d, kosul, "shift_kg_m2", function(i) ts_ci(d, "share_wife", "ci_lower", "ci_upper", 1, 100, i))
          bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(unname(etk)), ts_int(d, "n_discordant", i0)), hu), girinti = 1L)))
        }
      }
    }
  }
  di <- ts_ek("J1_share_wife_independence")
  dq <- ts_ek("J1_share_wife_independence_q5_q1")
  bloklar <- c(bloklar, list(ts_bolum(TL("t09", "bolumler", "bagimsiz"), nsut)))
  for (s in unique(di$survey)) {
    bloklar <- c(bloklar, list(ts_grup(s, nsut)))
    for (grp in unique(di$group[di$survey == s])) {
      kosul <- di$survey == s & di$group == grp
      i0 <- which(kosul & as.numeric(di$shift_kg_m2) == 0)
      etk <- if (grp == "All couples") grp else ts_gelir_etiketi("quintile", grp)
      hu <- ts_kayd_hucreler(di, kosul, "shift_kg_m2", function(i) ts_num(di, "share_wife_expected_independent", 1, 100, i))
      bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(unname(etk)), ts_int(di, "n_discordant", i0)), hu), girinti = 1L)))
    }
    kq <- dq$survey == s
    for (tur in c("observed", "expected")) {
      hu <- ts_kayd_hucreler(dq, kq, "shift_kg_m2", function(i) ts_num(dq, paste0(tur, "_q5_minus_q1_pp"), 1, 1, i))
      bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(TL("t09", "fark", tur)), ts_sabit("")), hu), girinti = 1L)))
    }
  }
  dl <- ts_ek("J1_lpm_slope")
  for (tur in c("ci", "boot")) {
    bloklar <- c(bloklar, list(ts_bolum(TL("t09", "bolumler", paste0("egim_", tur)), nsut)))
    for (s in unique(dl$survey)) for (tanim in c("obesity", "overweight")) {
      kosul <- dl$survey == s & dl$definition == tanim
      i0 <- which(kosul & as.numeric(dl$shift_kg_m2) == 0)
      hu <- ts_kayd_hucreler(dl, kosul, "shift_kg_m2", function(i) {
        if (tur == "ci") ts_ci(dl, "estimate_pp", "ci_lower", "ci_upper", 2, 1, i) else ts_rng(dl, "boot_lower", "boot_upper", 2, 1, i)
      })
      bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(paste0(s, ": ", TL("t09", "tanimlar", tanim))), ts_int(dl, "n_couples", i0)), hu), girinti = 1L)))
    }
  }
  dc <- ts_ek("J1_conditional_logistic")
  bloklar <- c(bloklar, list(ts_bolum(TL("t09", "bolumler", "klogit"), nsut)))
  for (s in unique(dc$survey)) for (tanim in c("obesity", "overweight")) for (adj in unique(dc$adjustment)) {
    kosul <- dc$survey == s & dc$definition == tanim & dc$adjustment == adj
    i0 <- which(kosul & as.numeric(dc$shift_kg_m2) == 0)
    hu <- ts_kayd_hucreler(dc, kosul, "shift_kg_m2", function(i) ts_ci(dc, "or_wife_R", "or_ci_lower", "or_ci_upper", 2, 1, i))
    etk <- paste0(s, ": ", TL("t09", "tanimlar", tanim), "; ", TL("t09", "ayarlar", if (grepl("age splines", adj)) "yas" else "yalniz"))
    bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(etk), ts_int(dc, "n_discordant", i0)), hu), girinti = 1L)))
  }
  ts_tablo_tanimla("obez_es_kadin", TL("t09", "baslik"), bloklar, ust = ust, alt = baslik,
                   agirlik = c(4.6, 1.3, rep(1.9, 6)), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t09", "dipnotlar", "pay"), TL("t09", "dipnotlar", "kaydirma"), TL("t09", "dipnotlar", "bagimsiz"),
                                 TL("t09", "dipnotlar", "tsa_q5"), TL("t09", "dipnotlar", "egim"),
                                 ts_not("ci", "boot", "boy_kilo")),
                   kaynak_csv = c("Results/Supplementary/J1_share_wife_among_discordant.csv", "Results/Supplementary/J1_share_wife_independence.csv",
                                  "Results/Supplementary/J1_share_wife_independence_q5_q1.csv", "Results/Supplementary/J1_lpm_slope.csv",
                                  "Results/Supplementary/J1_conditional_logistic.csv"),
                   sayilar_onekleri = c("J1.share_wife", "J1.overweight_share_wife", "J1.share_wife_independent", "J1.lpm_slope", "J1.clogit_or", "J1.n_discordant"),
                   kod = "Codes/R/20_J.R")
}

ts_t10_donus_yeri <- function() {
  deg <- ts_kayd_etiketleri()
  baslik <- c(TL("t10", "sutun", "ornek"), deg)
  nsut <- length(baslik)
  ust <- list(list(metin = "", span = 1L), list(metin = etiket("ortak.terimler.kaydirma"), span = 6L))
  bloklar <- list()
  d <- ts_ek("J2_crossover")
  anketler <- unique(d$survey)
  anketler <- c(anketler[startsWith(anketler, TS_ANKET_IC[["gyka"]])], anketler[!startsWith(anketler, TS_ANKET_IC[["gyka"]])])
  satir_blogu <- function(d, fn, girinti = 1L) {
    do.call(ts_birlestir, lapply(anketler, function(s) {
      kosul <- d$survey == s
      ts_blok(c(list(ts_sabit(s)), ts_kayd_hucreler(d, kosul, "shift_kg_m2", fn)), girinti = girinti)
    }))
  }
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "donus"), nsut)))
  bloklar <- c(bloklar, list(satir_blogu(d, function(i) ts_sutun(d, "cross", c("crossover", "boot_lower", "boot_upper"), 3, 1, i))))
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "donussuz"), nsut)))
  bloklar <- c(bloklar, list(satir_blogu(d, function(i) ts_num(d, "share_replicates_without_crossover", 1, 100, i))))
  dk <- ts_ek("A3_curve_intersection_by_shift")
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "kesisim"), nsut)))
  bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(dk$survey[1])),
                                       ts_kayd_hucreler(dk, rep(TRUE, nrow(dk)), "shift_kg_m2",
                                                        function(i) ts_sutun(dk, "cross", c("intersection", "boot_lower", "boot_upper"), 3, 1, i))),
                                     girinti = 1L)))
  dl <- ts_ek("J2_lpm_slope")
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "egim_ci"), nsut)))
  bloklar <- c(bloklar, list(satir_blogu(dl, function(i) ts_ci(dl, "estimate_pp", "ci_lower", "ci_upper", 2, 1, i))))
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "egim_boot"), nsut)))
  bloklar <- c(bloklar, list(satir_blogu(dl, function(i) ts_rng(dl, "boot_lower", "boot_upper", 2, 1, i))))
  dp <- ts_ek("J2_share_wife_bmi_higher")
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "pay"), nsut)))
  for (s in anketler) {
    bloklar <- c(bloklar, list(ts_grup(s, nsut)))
    for (g in unique(dp$group[dp$survey == s])) {
      kosul <- dp$survey == s & dp$group == g
      hu <- ts_kayd_hucreler(dp, kosul, "shift_kg_m2", function(i) ts_ci(dp, "share_wife_higher", "ci_lower", "ci_upper", 1, 100, i))
      etk <- if (g == "All couples") g else ts_gelir_etiketi("quintile", g)
      bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(unname(etk))), hu), girinti = 1L)))
    }
  }
  db <- ts_ek("J2_tsa_crossover_income_band")
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "bant"), nsut),
                             ts_kolon(c(TL("t10", "sutun", "kaydirma"), TL("t10", "sutun", "nokta"), TL("t10", "sutun", "r"), TL("t10", "sutun", "gelir"),
                                        TL("t10", "sutun", "bant"), TL("t10", "sutun", "orta_nokta"), TL("t10", "sutun", "grup_n")))))
  kv <- ts_kayd_degerleri()
  kl <- ts_kayd_etiketleri()
  for (k in seq_along(kv)) for (nk in c("crossover", "boot_lower", "boot_upper")) {
    i <- which(abs(as.numeric(db$shift_kg_m2) - kv[k]) < 1e-9 & db$point == nk)
    bloklar <- c(bloklar, list(ts_blok(list(ts_sabit(kl[k]), ts_sabit(TL("t10", "noktalar", nk)), ts_num(db, "R_value", 3, 1, i),
                                            ts_num(db, "equivalized_income_tl_month", 0, 1, i), ts_num(db, "main_household_income_band", 0, 1, i),
                                            ts_num(db, "band_midpoint_tl_month", 1, 1, i), ts_int(db, "n_couples_in_group", i)), girinti = 1L)))
  }
  dbo <- ts_ek("J2_tsa_band_mean_difference")
  tek_bant <- all(dbo$band_lower == dbo$band_upper)
  bloklar <- c(bloklar, list(ts_bolum(TL("t10", "bolumler", "bant_ortalama"), nsut),
                             ts_kolon(c(TL("t10", "sutun", "bant"), TL("t10", "sutun", if (tek_bant) "orta_nokta" else "orta_nokta_aralik"),
                                        TL("t10", "sutun", "agirlik_pay"), TL("t10", "sutun", "grup_n"), TL("t10", "sutun", "ortalama_fark"), "", "")),
                             ts_blok(list(ts_etiket_sutunu(dbo, "band"),
                                          if (tek_bant) ts_num(dbo, "band_midpoint_lower_tl_month", 1, 1) else
                                            ts_rng(dbo, "band_midpoint_lower_tl_month", "band_midpoint_upper_tl_month", 1, 1),
                                          ts_num(dbo, "weight_share", 1, 100), ts_int(dbo, "n_couples"),
                                          ts_ci(dbo, "mean_difference", "ci_lower", "ci_upper", 2, 1), ts_sabit(""), ts_sabit("")), girinti = 1L)))
  dtp <- ts_ek("J2_tsa_top_band_share")
  bloklar <- c(bloklar, list(ts_kolon(c(TL("t10", "sutun", "nicelik"), TL("t10", "sutun", "agirlik_pay"), "", "", "", "", "")),
                             ts_blok(list(ts_sabit(c(TL("t10", "ust_bant", "all"), TL("t10", "ust_bant", "q5"))), ts_num(dtp, "share", 1, 100),
                                          ts_sabit(""), ts_sabit(""), ts_sabit(""), ts_sabit(""), ts_sabit("")), girinti = 1L)))
  ts_tablo_tanimla("donus_yeri", TL("t10", "baslik"), bloklar, ust = ust, alt = baslik,
                   agirlik = c(4.4, rep(2.2, 6)), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t10", "dipnotlar", "donus"), TL("t10", "dipnotlar", "kaydirma"), TL("t10", "dipnotlar", "bant"),
                                 TL("t10", "dipnotlar", "kesisim"), TL("t10", "dipnotlar", "bant_ortalama"), TL("t10", "dipnotlar", "tsa_q5"),
                                 ts_not("ci", "boot", "boy_kilo", "kucuk")),
                   kaynak_csv = c("Results/Supplementary/J2_crossover.csv", "Results/Supplementary/A3_curve_intersection_by_shift.csv",
                                  "Results/Supplementary/J2_lpm_slope.csv",
                                  "Results/Supplementary/J2_share_wife_bmi_higher.csv", "Results/Supplementary/J2_tsa_crossover_income_band.csv",
                                  "Results/Supplementary/J2_tsa_band_mean_difference.csv", "Results/Supplementary/J2_tsa_top_band_share.csv"),
                   sayilar_onekleri = c("J2.crossover", "J2.crossover_band", "J2.share_wife_higher", "J2.slope", "A3.curve_intersection",
                                        "J2.tsa_band_mean_difference", "J2.tsa_top_band_share"), kod = c("Codes/R/20_J.R", "Codes/R/10_A.R"))
}

ts_t11_benzerlik <- function() {
  baslik <- c(TL("sutun", "grup"), TL("sutun", "cift_n"), TL("t11", "sutun", "kor_ci"), TL("t11", "sutun", "kor_boot"),
              TL("t11", "sutun", "or_ci"), TL("t11", "sutun", "or_boot"))
  nsut <- length(baslik)
  d <- ts_ek("J3_spousal_similarity_quintiles")
  dm <- ts_ek("J3_similarity_interaction_models")
  for (s in unique(dm$survey)) {
    tum <- d$n_couples[d$survey == s & d$group == "All couples"]
    if (length(tum) != 1L || any(dm$n_couples[dm$survey == s] != tum)) stop("S12: etkileşim modeli çift sayısı tüm çiftler satırından farklı: ", s)
  }
  bloklar <- list(ts_bolum(TL("t11", "bolumler", "gruplar"), nsut))
  for (s in unique(d$survey)) {
    idx <- which(d$survey == s)
    etk <- vapply(d$group[idx], function(g) if (g == "All couples") g else ts_gelir_etiketi("quintile", g), character(1))
    bloklar <- c(bloklar, list(ts_grup(s, nsut),
                               ts_blok(list(ts_sabit(unname(etk)), ts_int(d, "n_couples", idx),
                                            ts_ci(d, "correlation", "correlation_ci_lower", "correlation_ci_upper", 3, 1, idx),
                                            ts_rng(d, "correlation_boot_lower", "correlation_boot_upper", 3, 1, idx),
                                            ts_ci(d, "odds_ratio", "odds_ratio_ci_lower", "odds_ratio_ci_upper", 2, 1, idx),
                                            ts_rng(d, "odds_ratio_boot_lower", "odds_ratio_boot_upper", 2, 1, idx)), girinti = 1L)))
  }
  bloklar <- c(bloklar, list(ts_bolum(TL("t11", "bolumler", "modeller"), nsut),
                             ts_kolon(c(TL("t11", "sutun", "nicelik"), TL("t11", "sutun", "tahmin"), TL("t11", "sutun", "or_ci"),
                                        etiket("alan_adlari.etiket.mdd"), etiket("alan_adlari.etiket.excluded_magnitude"),
                                        etiket("alan_adlari.etiket.deff_overturn")))))
  for (s in unique(dm$survey)) {
    idx <- which(dm$survey == s)
    etk <- paste0(dm$model[idx], ": ", dm$quantity[idx])
    bloklar <- c(bloklar, list(ts_grup(s, nsut),
                               ts_blok(list(ts_sabit(etk), ts_ci(dm, "estimate", "ci_lower", "ci_upper", 3, 1, idx),
                                            ts_ci(dm, "odds_ratio", "odds_ratio_ci_lower", "odds_ratio_ci_upper", 2, 1, idx),
                                            ts_num(dm, "mdd", 3, 1, idx), ts_num(dm, "excluded_magnitude", 3, 1, idx),
                                            ts_num(dm, "overturning_deff", 1, 1, idx)), girinti = 1L)))
  }
  ts_tablo_tanimla("benzerlik", TL("t11", "baslik"), bloklar, alt = baslik,
                   agirlik = c(4.4, 2.0, 2.1, 1.7, 2.1, 1.8), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t11", "dipnotlar", "kor"), TL("t11", "dipnotlar", "model"), TL("t11", "dipnotlar", "model_n"),
                                 ts_not("ci", "boot", "mdd", "deff", "excl", "boy_kilo")),
                   kaynak_csv = c("Results/Supplementary/J3_spousal_similarity_quintiles.csv", "Results/Supplementary/J3_similarity_interaction_models.csv"),
                   sayilar_onekleri = c("J3.correlation", "J3.odds_ratio", "J3.similarity_bmi", "J3.similarity_obesity_or"), kod = "Codes/R/20_J.R")
}

ts_olcek_birim <- function(d, birim = "unit") function(i) if (d[[birim]][i] == "proportion") c(1, 100) else c(2, 1)

ts_t12_ogun_betimsel <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("B0_descriptive_levels")
  bloklar <- c(bloklar, list(ts_bolum(TL("t12", "bolumler", "betimsel"), nsut),
                             ts_kats_satirlari(d, paste0(d$group, ": ", d$measure), ts_olcek_birim(d), girinti = 1L,
                                               lo = "ci_low", hi = "ci_high", deff = "overturn_multiplier")))
  d <- ts_ek("B0_couple_types_contrast")
  bloklar <- c(bloklar, list(ts_bolum(TL("t12", "bolumler", "tip_kontrast"), nsut),
                             ts_kats_satirlari(d, d$outcome, girinti = 1L, lo = "ci_low", hi = "ci_high", blo = "boot_low", bhi = "boot_high",
                                               deff = "overturn_multiplier")))
  d <- ts_ek("B0_share_wife_contrast_shift_scenarios")
  kv <- ts_kayd_degerleri()
  etk <- vapply(as.numeric(d$shift_kgm2), function(v) ts_kayd_etiketleri()[which(abs(kv - v) < 1e-9)], character(1))
  bloklar <- c(bloklar, list(ts_bolum(TL("t12", "bolumler", "pay_kontrast"), nsut),
                             ts_kats_satirlari(d, etk, girinti = 1L, lo = "ci_low", hi = "ci_high", blo = "boot_low", bhi = "boot_high",
                                               deff = "overturn_multiplier")))
  d <- ts_ek("B0_share_wife_shift_scenarios")
  deg <- ts_kayd_etiketleri()
  bloklar <- c(bloklar, list(ts_bolum(TL("t12", "bolumler", "pay_gruplar"), nsut),
                             ts_kolon(c(TL("sutun", "grup"), deg, TL("t12", "sutun", "uyumsuz_n")))))
  for (g in c("All couples", "Not deprived", "Deprived")) {
    kosul <- d$group == g
    i0 <- which(kosul & as.numeric(d$shift_kgm2) == 0)
    hu <- ts_kayd_hucreler(d, kosul, "shift_kgm2", function(i) ts_ci(d, "share_wife", "share_ci_low", "share_ci_high", 1, 100, i))
    bloklar <- c(bloklar, list(ts_blok(c(list(ts_sabit(g)), hu, list(ts_int(d, "n_discordant", i0))), girinti = 1L)))
  }
  d <- ts_ek("B0_deprived_by_income_decile")
  etk <- ts_gelir_etiketi("decile", d$income_decile)
  bloklar <- c(bloklar, list(ts_bolum(TL("t12", "bolumler", "ondalik"), nsut),
                             ts_kolon(c(TL("t12", "sutun", "ondalik"), TL("t12", "sutun", "yoksun_oran"), TL("t12", "sutun", "yoksun_pay"),
                                        TL("sutun", "cift_n"), TL("t12", "sutun", "yoksun_n"), "", "", "")),
                             ts_blok(list(ts_sabit(unname(etk)), ts_ci(d, "deprived_proportion", "deprived_proportion_ci_low", "deprived_proportion_ci_high", 1, 100),
                                          ts_ci(d, "share_of_deprived_couples", "share_of_deprived_ci_low", "share_of_deprived_ci_high", 1, 100),
                                          ts_int(d, "n_couples"), ts_int(d, "n_deprived"), ts_bos(nrow(d)), ts_bos(nrow(d)), ts_bos(nrow(d))), girinti = 1L)))
  ts_tablo_tanimla("ogun_betimsel", TL("t12", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(4.2, 1.9, 1.9, 1.2, 1.4, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t12", "dipnotlar", "birim"), TL("t12", "dipnotlar", "pay"), TL("t12", "dipnotlar", "tipler"),
                                 TL("t12", "dipnotlar", "ondalik"), ts_not("ogun", "ci", "boot", "mdd", "deff", "excl", "boy_kilo")),
                   kaynak_csv = c("Results/Supplementary/B0_descriptive_levels.csv", "Results/Supplementary/B0_couple_types_contrast.csv",
                                  "Results/Supplementary/B0_share_wife_contrast_shift_scenarios.csv", "Results/Supplementary/B0_share_wife_shift_scenarios.csv",
                                  "Results/Supplementary/B0_deprived_by_income_decile.csv"),
                   sayilar_onekleri = c("B0.bmi_diff", "B0.obesity_diff", "B0.type_", "B0.share_wife", "B0.deprived_proportion"), kod = "Codes/R/30_B.R")
}

ts_t13_ogun_gelir <- function() {
  nsut <- 8L
  bloklar <- list()
  ds <- ts_ek("B1_income_third_sizes")
  dc <- ts_ek("B1_contrast_within_income_thirds")
  bloklar <- c(bloklar, list(ts_bolum(TL("t13", "bolumler", "ucte_bir"), nsut),
                             ts_kolon(c(TL("t13", "sutun", "ucte_bir"), TL("t13", "sutun", "agirlik_pay"), TL("sutun", "cift_n"), TL("sutun", "hane_n"),
                                        TL("t13", "sutun", "yoksun_n"), TL("t13", "sutun", "yoksun_degil_n"), "", ""))))
  for (k in seq_len(nrow(ds))) {
    ic <- which(dc$income_third == ds$income_third[k] & dc$outcome == dc$outcome[1])[1]
    bloklar <- c(bloklar, list(ts_blok(list(ts_etiket_sutunu(ds, "income_third", k), ts_num(ds, "weighted_share_of_couples", 1, 100, k),
                                            ts_int(ds, "n_couples", k), ts_int(ds, "n_households", k), ts_int(dc, "n_deprived", ic),
                                            ts_int(dc, "n_not_deprived", ic), ts_bos(1), ts_bos(1)), girinti = 1L)))
  }
  bloklar <- c(bloklar, list(ts_bolum(TL("t13", "bolumler", "kontrast"), nsut)))
  bloklar <- c(bloklar, list(ts_kats_satirlari(dc, paste0(dc$income_third, ": ", dc$outcome), girinti = 1L, lo = "ci_low", hi = "ci_high",
                                               deff = "overturn_multiplier")))
  d <- ts_ek("B1_marker_and_income_rank_same_model")
  bloklar <- c(bloklar, list(ts_bolum(TL("t13", "bolumler", "ayni_model"), nsut)))
  for (m in unique(d$model_code)) {
    sel <- which(d$model_code == m)
    bloklar <- c(bloklar, list(ts_grup(d$model[sel[1]], nsut),
                               ts_kats_satirlari(d, paste0(d$term[sel], ": ", d$outcome[sel]), idx = sel, girinti = 1L, lo = "ci_low", hi = "ci_high",
                                                 deff = NULL)))
  }
  ts_tablo_tanimla("ogun_gelir", TL("t13", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(4.2, 1.9, 1.9, 1.2, 1.4, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t13", "dipnotlar", "ucte_bir"), TL("t13", "dipnotlar", "ayni_model"), ts_not("ogun", "ci", "mdd", "deff", "excl")),
                   kaynak_csv = c("Results/Supplementary/B1_income_third_sizes.csv", "Results/Supplementary/B1_contrast_within_income_thirds.csv",
                                  "Results/Supplementary/B1_marker_and_income_rank_same_model.csv"),
                   sayilar_onekleri = c("B1.third1", "B1.third2", "B1.third3", "B1.joint", "B1.joint_schooling"), kod = "Codes/R/30_B.R")
}
