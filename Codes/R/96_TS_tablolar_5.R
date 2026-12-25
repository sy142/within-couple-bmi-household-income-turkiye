ts_j1_pay_mi <- function(etiket_metni) grepl("share in which the spouse with obesity is the wife", etiket_metni, fixed = TRUE)

ts_s_bloklari <- function(d, nsut = 8L, atla = character(0)) {
  bloklar <- list()
  for (v in setdiff(unique(d$variant), atla)) {
    iv <- which(d$variant == v & !ts_j1_pay_mi(d$target_label))
    if (length(iv) == 0L) next
    birimler <- unique(d$unit[iv])
    tek_birim <- length(birimler) == 1L && !is.na(birimler)
    baslik <- d$variant_label[iv[1]]
    if (v == "primary") baslik <- etiket("ortak.terimler.birincil_model")
    if (tek_birim && !grepl(birimler, baslik, fixed = TRUE)) baslik <- paste0(baslik, ts_birim_kisa(birimler))
    bloklar <- c(bloklar, list(ts_grup(baslik, nsut)))
    for (k in iv) {
      etk <- paste0(d$survey[k], ": ", d$target_label[k], if (tek_birim) "" else ts_birim_kisa(d$unit[k]))
      boot <- !is.na(d$interval_type[k]) && grepl("bootstrap", d$interval_type[k])
      dd <- if (!is.na(d$unit[k]) && grepl("SD units", d$unit[k], fixed = TRUE)) 3 else 2
      hucre <- list(ts_tek(etk),
                    if (boot) ts_num(d, "estimate", dd, 1, k) else ts_ci(d, "estimate", "lower", "upper", dd, 1, k),
                    if (boot) ts_rng(d, "lower", "upper", dd, 1, k) else ts_bos(1),
                    ts_num(d, "minimum_detectable_difference", dd, 1, k), ts_num(d, "deff_overturn", 1, 1, k),
                    ts_num(d, "excluded_magnitude", dd, 1, k), ts_ints(d, "n_couples", k), ts_ints(d, "n_households", k))
      bloklar <- c(bloklar, list(ts_blok(hucre, girinti = 1L)))
    }
  }
  bloklar
}

ts_s_kaynak_bolum <- function(d, nsut = 8L) list(ts_bolum(d$question[1], nsut))

ts_s_tablo <- function(id, tkey, dosyalar, onekler, atla = list()) {
  nsut <- 8L
  bloklar <- list()
  onceki <- NA_character_
  for (f in dosyalar) {
    d <- ts_ek(f)
    if (!identical(d$question[1], onceki)) bloklar <- c(bloklar, ts_s_kaynak_bolum(d, nsut))
    onceki <- d$question[1]
    bloklar <- c(bloklar, ts_s_bloklari(d, nsut, atla[[f]]))
  }
  ts_tablo_tanimla(id, TL(tkey, "baslik"), bloklar, alt = c(TL("sutun", "olcut"), ts_kats_basliklari()),
                   agirlik = c(5, 1.9, 1.7, 1.2, 1.3, 1.2, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL(tkey, "dipnotlar", "tanim"), TL(tkey, "dipnotlar", "aralik"), TL("notlar", "j1_kaldirildi"), ts_not("ci", "boot", "mdd", "deff", "excl", "boy_kilo", "ogun")),
                   kaynak_csv = paste0("Results/Supplementary/", dosyalar, ".csv"), sayilar_onekleri = onekler, kod = "Codes/R/70_S.R")
}

ts_t28_duyarlilik_ozet <- function() {
  ts_s_tablo("duyarlilik_ozet", "t28", c("S0_reference", "S0_overview"), c("S0."), atla = list(S0_overview = "primary"))
}

ts_t29_duyarlilik_sonuc <- function() {
  ts_s_tablo("duyarlilik_sonuc", "t29", c("S1_binary_outcomes", "S2_standardized_bmi", "S3_median_regression", "S4_unweighted"), c("S1.", "S2.", "S3.", "S4."))
}

ts_t30_duyarlilik_tasarim <- function() {
  d <- ts_ek("S5_bootstrap_scenarios")
  baslik <- c(TL("sutun", "olcut"), TL("t30", "sutun", "ci"), TL("t30", "sutun", "boot"), TL("t30", "sutun", "se_orani"), TL("t30", "sutun", "ci_15"),
              TL("t30", "sutun", "ci_2"), TL("t30", "sutun", "mdd_ci"), TL("t30", "sutun", "mdd_boot"), TL("t30", "sutun", "deff_ci"),
              TL("t30", "sutun", "deff_boot"), TL("sutun", "cift_n"), TL("sutun", "hane_n"))
  nsut <- length(baslik)
  bloklar <- list(ts_bolum(TL("t30", "bolumler", "senaryo"), nsut))
  for (s in unique(d$survey)) {
    idx <- which(d$survey == s & !ts_j1_pay_mi(d$target_label))
    etk <- vapply(idx, function(i) paste0(d$target_label[i], ts_birim_kisa(d$unit[i])), character(1))
    bloklar <- c(bloklar, list(ts_grup(s, nsut),
                               ts_blok(list(ts_sabit(etk), ts_ci(d, "estimate", "lower", "upper", 2, 1, idx), ts_rng(d, "bootstrap_lower", "bootstrap_upper", 2, 1, idx),
                                            ts_num(d, "se_ratio_bootstrap_to_clustered", 2, 1, idx),
                                            ts_rng(d, "lower_se_x_sqrt_1_5", "upper_se_x_sqrt_1_5", 2, 1, idx),
                                            ts_rng(d, "lower_se_x_sqrt_2", "upper_se_x_sqrt_2", 2, 1, idx),
                                            ts_num(d, "minimum_detectable_difference", 2, 1, idx), ts_num(d, "minimum_detectable_difference_bootstrap", 2, 1, idx),
                                            ts_num(d, "deff_overturn", 1, 1, idx), ts_num(d, "deff_overturn_bootstrap", 1, 1, idx),
                                            ts_ints(d, "n_couples", idx), ts_ints(d, "n_households", idx)), girinti = 1L)))
  }
  ts_tablo_tanimla("duyarlilik_tasarim", TL("t30", "baslik"), bloklar, alt = baslik,
                   agirlik = c(4.6, 1.9, 1.6, 0.8, 1.6, 1.6, 0.9, 0.9, 0.9, 0.9, 0.8, 0.8), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t30", "dipnotlar", "tanim"), TL("notlar", "j1_kaldirildi"), ts_not("ci", "boot", "mdd", "deff", "boy_kilo", "ogun")),
                   kaynak_csv = "Results/Supplementary/S5_bootstrap_scenarios.csv", sayilar_onekleri = c("S5."), kod = "Codes/R/70_S.R")
}

ts_t31_duyarlilik_ornek <- function() {
  ts_s_tablo("duyarlilik_ornek", "t31", c("S6_region_nuclear", "S7_infant_households", "S10_bmi_15_50", "S11_meat_denominator"),
             c("S6.", "S7.", "S10.", "S11."))
}

ts_t32_duyarlilik_yas <- function() {
  ts_s_tablo("duyarlilik_yas", "t32", c("S8_age_groups", "S8_age_interaction"), c("S8."))
}

ts_t33_duyarlilik_gelir <- function() {
  ts_s_tablo("duyarlilik_gelir", "t33", c("S9_income_measure", "S9_top_decile"), c("S9."))
}

ts_t34_kardesler <- function() {
  nsut <- 8L
  bloklar <- list()
  d <- ts_ek("K0_comparison_with_couples")
  bloklar <- c(bloklar, list(ts_bolum(TL("t34", "bolumler", "karsilastirma"), nsut),
                             ts_blok(list(ts_sabit(paste0(d$survey, ": ", d$term_label, ts_birim_kisa(d$unit))),
                                          ts_ci(d, "sibling_estimate", "sibling_lower", "sibling_upper", 2),
                                          ts_ci(d, "couple_estimate", "couple_lower", "couple_upper", 2),
                                          ts_ci(d, "difference_sibling_minus_couple", "difference_lower_independent", "difference_upper_independent", 2),
                                          ts_rng(d, "difference_bootstrap_lower", "difference_bootstrap_upper", 2),
                                          ts_num(d, "difference_minimum_detectable_difference_independent", 2), ts_int(d, "n_pairs"),
                                          ts_int(d, "n_pair_households")), girinti = 1L)))
  kol_par <- ts_kolon(c(TL("sutun", "olcut"), TL("sutun", "est_ci"), "", etiket("alan_adlari.etiket.mdd"), etiket("alan_adlari.etiket.deff_overturn"),
                        etiket("alan_adlari.etiket.excluded_magnitude"), TL("t34", "sutun", "cift_n"), TL("t34", "sutun", "cift_hane_n")))
  kol_ayri <- ts_kolon(c(TL("sutun", "olcut"), TL("sutun", "est_ci"), "", etiket("alan_adlari.etiket.mdd"), etiket("alan_adlari.etiket.deff_overturn"),
                         etiket("alan_adlari.etiket.excluded_magnitude"), TL("t34", "sutun", "ayri_n"), TL("t34", "sutun", "cift_hane_n")))
  for (spec in list(list("K0_sister_brother_pairs", "kardes_cift"), list("K0_separate_slopes", "ayri"), list("K1_child_bmi_z", "cocuk"))) {
    dk <- ts_ek(spec[[1]])
    bloklar <- c(bloklar, list(ts_bolum(TL("t34", "bolumler", spec[[2]]), nsut), if (spec[[2]] == "ayri") kol_ayri else kol_par,
                               ts_kats_satirlari(dk, if (spec[[2]] %in% c("cocuk", "ayri")) paste0(dk$survey, ", ", vapply(dk$sample, function(x) TL("t34", "yas", x), character(1)), ": ", dk$term_label, ts_birim_kisa(dk$unit))
                                                 else paste0(dk$survey, ": ", dk$term_label, ts_birim_kisa(dk$unit)),
                                                 olcek = function(i) if (spec[[2]] == "cocuk") c(3, 1) else c(2, 1),
                                                 girinti = 1L, lo = "lower", hi = "upper", blo = NULL, mdd = "minimum_detectable_difference",
                                                 deff = "deff_overturn", nc = "n_pairs", nh = "n_households")))
  }
  ts_tablo_tanimla("kardesler", TL("t34", "baslik"), bloklar, alt = c(TL("sutun", "olcut"), TL("t34", "sutun", "tahmin_1"), TL("t34", "sutun", "tahmin_2"),
                                                                    TL("t34", "sutun", "tahmin_3"), TL("t34", "sutun", "tahmin_4"), etiket("alan_adlari.etiket.mdd"),
                                                                    TL("t34", "sutun", "cift_n"), TL("t34", "sutun", "cift_hane_n")),
                   agirlik = c(5, 1.9, 1.9, 1.9, 1.5, 1.1, 0.9, 0.9), yatay = TRUE, boyut = 14L,
                   dipnotlar = c(TL("t34", "dipnotlar", "kesif"), TL("t34", "dipnotlar", "karsilastirma"), TL("t34", "dipnotlar", "ayri"),
                                 ts_not("ci", "boot", "mdd", "deff", "excl", "ogun")),
                   kaynak_csv = c("Results/Supplementary/K0_comparison_with_couples.csv", "Results/Supplementary/K0_sister_brother_pairs.csv",
                                  "Results/Supplementary/K0_separate_slopes.csv", "Results/Supplementary/K1_child_bmi_z.csv"),
                   sayilar_onekleri = c("K0.", "K1."), kod = "Codes/R/80_K.R")
}

ts_t35_yazilim <- function() {
  satirlar_paket <- readLines(file.path(YOL$results, "paket_atiflari.txt"), warn = FALSE)
  oturum1 <- readLines(file.path(YOL$results, "sessionInfo.txt"), warn = FALSE)[1]
  surum_r <- sub("^R version ([0-9.]+) .*$", "\\1", oturum1)
  surum <- function(p) {
    kalip <- paste0("^", gsub(".", "\\.", p, fixed = TRUE), " [0-9][0-9.]*:")
    m <- grep(kalip, satirlar_paket, value = TRUE)
    if (length(m) == 0L) stop("Paket sürümü bulunamadı: ", p)
    sub("^[^ ]+ ([0-9][0-9.]*):.*$", "\\1", m[1])
  }
  roller <- TL("t35", "roller")
  satirlar <- list(ts_satir(ts_tek("R"), ts_tek(surum_r), ts_tek(TL("t35", "rol_r"))))
  for (p in names(roller)) {
    satirlar[[length(satirlar) + 1L]] <- ts_satir(ts_tek(p), ts_tek(surum(p)), ts_tek(roller[[p]]), girinti = 1L)
  }
  py <- TL("t35", "python")
  py_cikti <- suppressWarnings(system2(T_PYTHON, "--version", stdout = TRUE, stderr = TRUE))
  py_surum <- sub("^Python ([0-9][0-9.]*).*$", "\\1", py_cikti[grepl("^Python [0-9]", py_cikti)][1])
  if (is.na(py_surum) || !grepl("^[0-9]+\\.[0-9]+", py_surum)) stop("Python sürümü okunamadı: ", T_PYTHON)
  for (p in names(py)) {
    satirlar[[length(satirlar) + 1L]] <- ts_satir(ts_tek(p), ts_tek(py_surum), ts_tek(py[[p]]$rol), girinti = 1L)
  }
  py_paket <- TL("t35", "python_paketleri")
  py_paket_cikti <- t_python_calistir(c(file.path(T_ARACLAR, "py_surumleri.py"), names(py_paket)))
  for (p in names(py_paket)) {
    satir <- grep(paste0("^", p, " [0-9]"), py_paket_cikti, value = TRUE)
    if (length(satir) != 1L) stop("Python paket sürümü okunamadı: ", p)
    satirlar[[length(satirlar) + 1L]] <- ts_satir(ts_tek(p), ts_tek(sub("^[^ ]+ ", "", satir)), ts_tek(py_paket[[p]]), girinti = 1L)
  }
  ts_tablo_tanimla("yazilim", TL("t35", "baslik"), satirlar, alt = c(TL("t35", "sutun", "yazilim"), TL("t35", "sutun", "surum"), TL("t35", "sutun", "rol")),
                   agirlik = c(2.6, 1.4, 6), yatay = FALSE, boyut = 16L, dipnotlar = c(TL("t35", "dipnotlar", "kaynak")), ilk_sutun_aynen = TRUE,
                   kaynak_csv = c("Results/paket_atiflari.txt", "Results/sessionInfo.txt"), sayilar_onekleri = character(0), kod = "Codes/R/00_ortak.R")
}

ts_tum_tablolar <- function() {
  ts_t01_akis()
  ts_t02_uyum()
  ts_t03_tanimlar()
  ts_t04_gelir()
  ts_t05_birincil_ek()
  ts_t06_es_egimleri()
  ts_t07_yetiskinler()
  ts_t08_cift_tipleri()
  ts_t08b_gelir_gruplari()
  ts_t09_obez_es_kadin()
  ts_t10_donus_yeri()
  ts_t11_benzerlik()
  ts_t12_ogun_betimsel()
  ts_t13_ogun_gelir()
  ts_t14_ogun_dort_grup()
  ts_t15_sik_gyka()
  ts_t16_sik_tsa()
  ts_t17_egitim()
  ts_t18_kazanc()
  ts_t19_ardisik()
  ts_t20_cocuk()
  ts_t21_egitim_gelir()
  ts_t22_yanitlayan()
  ts_t23_kilo_boy()
  ts_t24_kaydirma()
  ts_t25_basamak()
  ts_t26_bolgesel()
  ts_t27_dislanan()
  ts_t28_duyarlilik_ozet()
  ts_t29_duyarlilik_sonuc()
  ts_t30_duyarlilik_tasarim()
  ts_t31_duyarlilik_ornek()
  ts_t32_duyarlilik_yas()
  ts_t33_duyarlilik_gelir()
  ts_t34_kardesler()
  ts_t35_yazilim()
}
