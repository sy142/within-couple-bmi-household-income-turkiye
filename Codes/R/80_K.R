K_ANKET <- c(gyka = "GYKA 2025", tsa = "TSA 2022", tca = "TÇA 2022")

K_ARALIK_BAGIMSIZ <- "95% CI, household-clustered, the two samples treated as independent"

K_TERIM_ETIKET <- c(
  slope_R = "Within-pair difference (sister minus brother), slope on household income rank",
  slope_R_sister = "Sisters, slope on household income rank",
  slope_R_brother = "Brothers, slope on household income rank",
  slope_R_wife = "Wives, slope on household income rank",
  slope_R_husband = "Husbands, slope on household income rank",
  slope_R_difference = "Within-couple difference (wife minus husband), slope on household income rank",
  contrast_deprivation = "Within-pair difference (sister minus brother), contrast for meal-affordability deprivation",
  mean_diff = "Within-pair difference (sister minus brother), mean",
  mean_diff_not_deprived = "Within-pair difference (sister minus brother), mean, households without meal-affordability deprivation",
  mean_diff_deprived = "Within-pair difference (sister minus brother), mean, households with meal-affordability deprivation"
)

k_yukle_kardes <- function(ad) {
  dosya <- switch(ad, gyka = "kardesler_gyka2025", tsa = "kardesler_tsa2022", tca = "kardesler_tca2022")
  d <- turetilmis_oku(dosya)
  d <- d[analiz == 1L]
  d[, hane := as.character(hane)]
  d
}

k_yukle_cift <- function(ad) {
  dosya <- switch(ad, gyka = "ciftler_gyka2025", tsa = "ciftler_tsa2022")
  d <- turetilmis_oku(dosya)
  d <- d[analiz == 1L]
  d[, hane := as.character(hane)]
  d
}

k_sira_denetle <- function(d, ad) {
  fark <- max(abs(d$R - gelir_sirasi(d$gelir_es, d$w)))
  log_yaz("K ", ad, ": largest difference between the stored income rank and the rank recomputed from income and weights ", format(fark, digits = 3))
  if (!is.finite(fark) || fark >= 1e-9) stop("K: saklanan gelir sirasi yeniden hesaplananla ayni degil (", ad, ")")
  invisible(fark)
}

k_formul <- function(sonuc, maruz, ek) {
  stats::as.formula(paste(sonuc, "~", paste(c(maruz, ek), collapse = " + ")), env = globalenv())
}

k_satir <- function(m, terim, kod, an, ornek, sonuc, birim, terim_adi) {
  k <- katsayi_al(m, terim)
  data.table::data.table(
    kod = kod, anket = K_ANKET[[an]], anket_kodu = an, ornek = ornek, sonuc = sonuc, terim = terim_adi,
    tahmin = k$tahmin, se = k$se, alt = k$alt, ust = k$ust, aralik_turu = k$aralik_turu, sek = k$sek,
    sifir_icinde = k$sifir_icinde, cevirme_etkisi = k$cevirme_etkisi, dislanan_buyukluk = k$dislanan_buyukluk,
    n_cift = k$n_cift, n_hane = k$n_hane, birim = birim)
}

k_ortalama_satiri <- function(y, d, kod, an, ornek, sonuc, birim, terim_adi) {
  z <- ortalama_kume(y, d)
  t <- belirsizlik_olcutleri(data.table::data.table(tahmin = z$tahmin, se = z$se, alt = z$alt, ust = z$ust))
  data.table::data.table(
    kod = kod, anket = K_ANKET[[an]], anket_kodu = an, ornek = ornek, sonuc = sonuc, terim = terim_adi,
    tahmin = z$tahmin, se = z$se, alt = z$alt, ust = z$ust, aralik_turu = z$aralik_turu, sek = t$sek,
    sifir_icinde = t$sifir_icinde, cevirme_etkisi = t$cevirme_etkisi, dislanan_buyukluk = t$dislanan_buyukluk,
    n_cift = z$n, n_hane = z$n_hane, birim = birim)
}

k_ortak_bootstrap <- function(cift, kardes, istatistik, B, tohum = TOHUM$bootstrap) {
  cift <- data.table::copy(data.table::as.data.table(cift))
  kardes <- data.table::copy(data.table::as.data.table(kardes))
  data.table::setorderv(cift, intersect(c("katman", "hane", "cift"), names(cift)))
  data.table::setorderv(kardes, intersect(c("katman", "hane", "kardes", "kiz_fert", "erkek_fert"), names(kardes)))
  haneler <- unique(data.table::rbindlist(list(
    data.table::data.table(h = as.character(cift$hane), k = as.character(cift$katman)),
    data.table::data.table(h = as.character(kardes$hane), k = as.character(kardes$katman)))))
  if (anyDuplicated(haneler$h)) stop("k_ortak_bootstrap: bir hane birden cok katmanda")
  data.table::setorderv(haneler, c("k", "h"))
  kat <- split(seq_len(nrow(haneler)), haneler$k)
  hc <- match(as.character(cift$hane), haneler$h)
  hk <- match(as.character(kardes$hane), haneler$h)
  tam <- istatistik(cift, kardes)
  adlar <- names(tam)
  tekrar <- matrix(NA_real_, B, length(tam), dimnames = list(NULL, adlar))
  eski <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(eski)) assign(".Random.seed", eski, envir = globalenv()), add = TRUE)
  set.seed(tohum)
  m <- integer(nrow(haneler))
  w0c <- cift$w
  w0k <- kardes$w
  for (b in seq_len(B)) {
    for (hs in kat) {
      n <- length(hs)
      m[hs] <- tabulate(sample.int(n, n, replace = TRUE), n)
    }
    mc <- m[hc]
    mk <- m[hk]
    sc <- mc > 0L
    sk <- mk > 0L
    cb <- cift[sc]
    kb <- kardes[sk]
    data.table::set(cb, j = "w", value = w0c[sc] * mc[sc])
    data.table::set(kb, j = "w", value = w0k[sk] * mk[sk])
    data.table::set(cb, j = "R", value = gelir_sirasi(cb$gelir_es, cb$w))
    data.table::set(kb, j = "R", value = gelir_sirasi(kb$gelir_es, kb$w))
    tekrar[b, ] <- as.numeric(istatistik(cb, kb))
  }
  yz <- function(x, p) stats::quantile(x, p, na.rm = TRUE, type = 7, names = FALSE)
  list(tahmin = tam, tekrarlar = tekrar,
       aralik = data.table::data.table(istatistik = adlar, tahmin = as.numeric(tam),
                                       boot_alt = apply(tekrar, 2, yz, p = 0.025), boot_ust = apply(tekrar, 2, yz, p = 0.975),
                                       bootstrap_se = apply(tekrar, 2, stats::sd, na.rm = TRUE), B = B, B_gecerli = colSums(!is.na(tekrar)),
                                       aralik_turu = aralik_etiketi("bootstrap")),
       ortak_hane = length(intersect(unique(as.character(cift$hane)), unique(as.character(kardes$hane)))),
       hane_sayisi = nrow(haneler), katman_sayisi = length(kat))
}

k_karsilastirma <- function(an, kardes, cift, dg_cift, B) {
  yk <- an == "gyka"
  sp <- spline_adlari(dg_cift)
  ds <- yas_spline_ekle(cift, dg_cift)

  ek_k <- c("yas_farki", "ort_yas")
  m_sk_R <- model_kume(k_formul("D", "R", ek_k), kardes, "w", "hane")
  m_cf_R <- esas_model(cift, dg_cift, "D", "R")
  kr_s <- katsayi_al(m_sk_R, "R")
  kr_c <- katsayi_al(m_cf_R, "R")
  satirlar <- list(list(terim = "slope_R", s = kr_s, c = kr_c))
  if (yk) {
    m_sk_Y <- model_kume(k_formul("D", "yoksun", ek_k), kardes, "w", "hane")
    m_cf_Y <- esas_model(cift, dg_cift, "D", "yoksun")
    satirlar[[2L]] <- list(terim = "contrast_deprivation", s = katsayi_al(m_sk_Y, "yoksun"), c = katsayi_al(m_cf_Y, "yoksun"))
  }

  istat <- function(cb, kb) {
    S <- as.matrix(cb[, sp, with = FALSE])
    bc <- unname(stats::lm.wfit(cbind(1, cb$R, S), cb$D, cb$w)$coefficients[2])
    bk <- unname(stats::lm.wfit(cbind(1, kb$R, kb$yas_farki, kb$ort_yas), kb$D, kb$w)$coefficients[2])
    out <- c(sibling_R = bk, couple_R = bc, difference_R = bk - bc)
    if (yk) {
      bcd <- unname(stats::lm.wfit(cbind(1, cb$yoksun, S), cb$D, cb$w)$coefficients[2])
      bkd <- unname(stats::lm.wfit(cbind(1, kb$yoksun, kb$yas_farki, kb$ort_yas), kb$D, kb$w)$coefficients[2])
      out <- c(out, sibling_dep = bkd, couple_dep = bcd, difference_dep = bkd - bcd)
    }
    out
  }
  cift_b <- ds[, c("hane", "katman", "cift", "w", "gelir_es", "R", "D", sp, if (yk) "yoksun"), with = FALSE]
  kardes_b <- kardes[, c("hane", "katman", "w", "gelir_es", "R", "D", "yas_farki", "ort_yas", intersect(c("kardes", "kiz_fert", "erkek_fert"), names(kardes)), if (yk) "yoksun"), with = FALSE]
  t0 <- Sys.time()
  bs <- k_ortak_bootstrap(cift_b, kardes_b, istat, B)
  log_yaz("K0 ", an, ": joint household bootstrap of couples and sister-brother pairs, ", B, " replicates, ",
          round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s; strata ", bs$katman_sayisi, ", households ", bicim_n(bs$hane_sayisi))
  ar <- bs$aralik

  data.table::rbindlist(lapply(satirlar, function(z) {
    pre <- if (z$terim == "slope_R") "R" else "dep"
    ad <- function(x) paste0(x, "_", pre)
    tahmin_fark <- z$s$tahmin - z$c$tahmin
    se_fark <- sqrt(z$s$se^2 + z$c$se^2)
    alt_f <- tahmin_fark - 1.96 * se_fark
    ust_f <- tahmin_fark + 1.96 * se_fark
    bf <- ar[istatistik == ad("difference")]
    es_dene <- abs(c(sibling = bs$tahmin[[ad("sibling")]] - z$s$tahmin, couple = bs$tahmin[[ad("couple")]] - z$c$tahmin))
    if (max(es_dene) > 1e-8) stop("K0: ortak bootstrap nokta tahmini model tahminiyle ayni degil (", an, ", ", z$terim, ")")
    data.table::data.table(
      kod = "K0", anket = K_ANKET[[an]], anket_kodu = an, terim = z$terim,
      kardes_tahmin = z$s$tahmin, kardes_se = z$s$se, kardes_alt = z$s$alt, kardes_ust = z$s$ust,
      cift_tahmin = z$c$tahmin, cift_se = z$c$se, cift_alt = z$c$alt, cift_ust = z$c$ust,
      aralik_turu = z$s$aralik_turu,
      fark = tahmin_fark, fark_se_bagimsiz = se_fark, fark_alt_bagimsiz = alt_f, fark_ust_bagimsiz = ust_f,
      fark_aralik_turu_bagimsiz = K_ARALIK_BAGIMSIZ,
      fark_boot_se = bf$bootstrap_se, fark_boot_alt = bf$boot_alt, fark_boot_ust = bf$boot_ust, fark_boot_aralik_turu = bf$aralik_turu,
      fark_sek_bagimsiz = sek(se_fark), fark_sek_boot = sek(bf$bootstrap_se),
      fark_sifir_icinde_bagimsiz = sifir_icinde(alt_f, ust_f), fark_sifir_icinde_boot = sifir_icinde(bf$boot_alt, bf$boot_ust),
      fark_dislanan_bagimsiz = dislanan_buyukluk(alt_f, ust_f), fark_dislanan_boot = dislanan_buyukluk(bf$boot_alt, bf$boot_ust),
      cift_tahmini_kardes_araliginda = z$c$tahmin >= z$s$alt & z$c$tahmin <= z$s$ust,
      kardes_tahmini_cift_araliginda = z$s$tahmin >= z$c$alt & z$s$tahmin <= z$c$ust,
      n_kardes = z$s$n_cift, n_kardes_hane = z$s$n_hane, n_cift = z$c$n_cift, n_cift_hane = z$c$n_hane,
      n_ortak_hane = bs$ortak_hane, B = bf$B, B_gecerli = bf$B_gecerli, birim = "kg/m\u00b2")
  }))
}

K_KOL_EN <- c(kod = "code", anket = "survey", ornek = "sample", sonuc = "outcome", terim = "term", terim_etiketi = "term_label",
              tahmin = "estimate", se = "se", alt = "lower", ust = "upper", aralik_turu = "interval_type",
              sek = "minimum_detectable_difference", sifir_icinde = "interval_includes_zero",
              cevirme_etkisi = "deff_overturn", dislanan_buyukluk = "excluded_magnitude",
              n_cift = "n_pairs", n_hane = "n_households", birim = "unit")

k_tablo_en <- function(t) {
  t <- data.table::copy(data.table::as.data.table(t))
  t[, terim_etiketi := unname(K_TERIM_ETIKET[terim])]
  sira <- intersect(names(K_KOL_EN), names(t))
  t <- t[, sira, with = FALSE]
  data.table::setnames(t, sira, unname(K_KOL_EN[sira]))
  t[]
}

k_karsilastirma_en <- function(t) {
  data.table::data.table(
    code = t$kod, survey = t$anket, term = t$terim, term_label = unname(K_TERIM_ETIKET[t$terim]), unit = t$birim,
    sibling_estimate = t$kardes_tahmin, sibling_se = t$kardes_se, sibling_lower = t$kardes_alt, sibling_upper = t$kardes_ust,
    sibling_interval_type = t$aralik_turu,
    couple_estimate = t$cift_tahmin, couple_se = t$cift_se, couple_lower = t$cift_alt, couple_upper = t$cift_ust,
    couple_interval_type = t$aralik_turu,
    difference_sibling_minus_couple = t$fark,
    difference_se_independent = t$fark_se_bagimsiz, difference_lower_independent = t$fark_alt_bagimsiz,
    difference_upper_independent = t$fark_ust_bagimsiz, difference_interval_type_independent = t$fark_aralik_turu_bagimsiz,
    difference_bootstrap_se = t$fark_boot_se, difference_bootstrap_lower = t$fark_boot_alt,
    difference_bootstrap_upper = t$fark_boot_ust, difference_bootstrap_interval_type = t$fark_boot_aralik_turu,
    difference_minimum_detectable_difference_independent = t$fark_sek_bagimsiz,
    difference_minimum_detectable_difference_bootstrap = t$fark_sek_boot,
    difference_interval_includes_zero_independent = t$fark_sifir_icinde_bagimsiz,
    difference_interval_includes_zero_bootstrap = t$fark_sifir_icinde_boot,
    difference_excluded_magnitude_independent = t$fark_dislanan_bagimsiz,
    difference_excluded_magnitude_bootstrap = t$fark_dislanan_boot,
    couple_estimate_inside_sibling_interval = t$cift_tahmini_kardes_araliginda,
    sibling_estimate_inside_couple_interval = t$kardes_tahmini_cift_araliginda,
    n_pairs = t$n_kardes, n_pair_households = t$n_kardes_hane, n_couples = t$n_cift, n_couple_households = t$n_cift_hane,
    n_shared_households = t$n_ortak_hane, B = t$B, B_valid = t$B_gecerli)
}

k_anahtarlar <- function(kayit, t, onek) {
  anahtarlar <- paste(onek, t$anket_kodu, t$ornek, t$terim, sep = ".")
  if (anyDuplicated(anahtarlar)) stop("K: yinelenen sayilar.json anahtari: ", paste(anahtarlar[duplicated(anahtarlar)], collapse = ", "))
  for (i in seq_len(nrow(t))) {
    z <- t[i]
    aralik_ekle(kayit, anahtarlar[i], z$tahmin, z$alt, z$ust, z$aralik_turu, basamak = if (z$birim == "BMI-for-age z-score units") 3 else 2,
                birim = z$birim, n = z$n_cift,
                ek = list(se = z$se, n_households = z$n_hane, minimum_detectable_difference = z$sek,
                          interval_includes_zero = z$sifir_icinde, deff_overturn = z$cevirme_etkisi,
                          excluded_magnitude = z$dislanan_buyukluk))
  }
  invisible(anahtarlar)
}

k_k0 <- function(an, B, kayit, tum) {
  kardes <- k_yukle_kardes(an)
  cift <- k_yukle_cift(an)
  k_sira_denetle(kardes, paste0("sister-brother pairs ", an))
  dg <- yas_dugumleri(cift)
  yk <- an == "gyka"
  ek_k <- c("yas_farki", "ort_yas")
  birim <- "kg/m\u00b2"
  satir <- list(
    k_satir(model_kume(k_formul("D", "R", ek_k), kardes, "w", "hane"), "R", "K0", an, "sister_brother_18_34", "D", birim, "slope_R"))
  if (yk) {
    satir[[2L]] <- k_satir(model_kume(k_formul("D", "yoksun", ek_k), kardes, "w", "hane"), "yoksun", "K0", an, "sister_brother_18_34", "D", birim, "contrast_deprivation")
    satir[[3L]] <- k_ortalama_satiri(kardes[yoksun == 0L, D], kardes[yoksun == 0L], "K0", an, "sister_brother_18_34", "D", birim, "mean_diff_not_deprived")
    satir[[4L]] <- k_ortalama_satiri(kardes[yoksun == 1L, D], kardes[yoksun == 1L], "K0", an, "sister_brother_18_34", "D", birim, "mean_diff_deprived")
  }
  satir[[length(satir) + 1L]] <- k_ortalama_satiri(kardes$D, kardes, "K0", an, "sister_brother_18_34", "D", birim, "mean_diff")
  sibling <- data.table::rbindlist(satir)
  k_anahtarlar(kayit, sibling, "K0")
  kars <- k_karsilastirma(an, kardes, cift, dg, B)
  list(kardes = sibling, karsilastirma = kars, n_kardes = nrow(kardes), n_hane = data.table::uniqueN(kardes$hane))
}

k_ayri_egimler <- function(an, kayit) {
  kardes <- k_yukle_kardes(an)
  cift <- k_yukle_cift(an)
  birim <- "kg/m\u00b2"
  ek_k <- c("yas_farki", "ort_yas")
  kardes_t <- data.table::rbindlist(list(
    k_satir(model_kume(k_formul("kiz_bki", "R", ek_k), kardes, "w", "hane"), "R", "K0", an, "sister_brother_18_34", "kiz_bki", birim, "slope_R_sister"),
    k_satir(model_kume(k_formul("erkek_bki", "R", ek_k), kardes, "w", "hane"), "R", "K0", an, "sister_brother_18_34", "erkek_bki", birim, "slope_R_brother")))
  c18 <- cift[k_yas >= 18 & k_yas <= 34 & e_yas >= 18 & e_yas <= 34]
  dg18 <- yas_dugumleri(c18)
  es <- es_egimleri(c18, "R", dg18)
  if (es$esitlik_sapmasi_max > 1e-8) stop("K0: 18-34 yas ciftlerinde es egimleri esitligi tutmadi (", an, ")")
  sonuc_ad <- c(wife = "k_bki", husband = "e_bki", difference = "D")
  cift_t <- data.table::rbindlist(lapply(c("wife", "husband", "difference"), function(s) {
    k <- es$tablo[terim == "R" & sonuc == s]
    data.table::data.table(
      kod = "K0", anket = K_ANKET[[an]], anket_kodu = an, ornek = "couples_18_34", sonuc = sonuc_ad[[s]], terim = paste0("slope_R_", s),
      tahmin = k$tahmin, se = k$se, alt = k$alt, ust = k$ust, aralik_turu = k$aralik_turu, sek = k$sek,
      sifir_icinde = k$sifir_icinde, cevirme_etkisi = k$cevirme_etkisi, dislanan_buyukluk = k$dislanan_buyukluk,
      n_cift = k$n_cift, n_hane = k$n_hane, birim = birim)
  }))
  t <- rbind(kardes_t, cift_t)
  k_anahtarlar(kayit, t, "K0")
  t
}

k_karsilastirma_anahtarlari <- function(kayit, kars) {
  for (i in seq_len(nrow(kars))) {
    z <- kars[i]
    on <- paste("K0", z$anket_kodu, "difference", z$terim, sep = ".")
    ek <- list(se = z$fark_se_bagimsiz, minimum_detectable_difference = z$fark_sek_bagimsiz,
               interval_includes_zero = z$fark_sifir_icinde_bagimsiz, excluded_magnitude = z$fark_dislanan_bagimsiz,
               couple_estimate_inside_sibling_interval = z$cift_tahmini_kardes_araliginda,
               sibling_estimate_inside_couple_interval = z$kardes_tahmini_cift_araliginda,
               n_shared_households = z$n_ortak_hane, couple_n = z$n_cift)
    aralik_ekle(kayit, paste0(on, "_independent"), z$fark, z$fark_alt_bagimsiz, z$fark_ust_bagimsiz, z$fark_aralik_turu_bagimsiz,
                birim = z$birim, n = z$n_kardes, ek = ek)
    aralik_ekle(kayit, paste0(on, "_bootstrap"), z$fark, z$fark_boot_alt, z$fark_boot_ust, z$fark_boot_aralik_turu,
                birim = z$birim, n = z$n_kardes,
                ek = list(bootstrap_se = z$fark_boot_se, minimum_detectable_difference = z$fark_sek_boot,
                          interval_includes_zero = z$fark_sifir_icinde_boot, excluded_magnitude = z$fark_dislanan_boot,
                          B = z$B, B_valid = z$B_gecerli))
    aralik_ekle(kayit, paste("K0", z$anket_kodu, "couples", z$terim, sep = "."), z$cift_tahmin, z$cift_alt, z$cift_ust, z$aralik_turu,
                birim = z$birim, n = z$n_cift, ek = list(se = z$cift_se, n_households = z$n_cift_hane))
    sayi_ekle(kayit, paste("K0", z$anket_kodu, "shared_households", z$terim, sep = "."), z$n_ortak_hane, basamak = 0, n = z$n_ortak_hane)
  }
}

k_k1 <- function(kayit) {
  d <- k_yukle_kardes("tca")
  k_sira_denetle(d, "TCA")
  birim <- "BMI-for-age z-score units"
  ek_k <- c("yas_farki", "ort_yas")
  tanimlar <- list(
    list(ad = "ages_2_17", e = "Sister-brother pairs aged 2\u201317 years", m = rep(TRUE, nrow(d))),
    list(ad = "ages_5_17", e = "Sister-brother pairs, both aged 5\u201317 years", m = d$kiz_yas >= 5 & d$erkek_yas >= 5))
  satirlar <- lapply(tanimlar, function(td) {
    dd <- d[td$m]
    rbind(
      k_satir(model_kume(k_formul("D", "R", ek_k), dd, "w", "hane"), "R", "K1", "tca", td$ad, "D", birim, "slope_R"),
      k_ortalama_satiri(dd$D, dd, "K1", "tca", td$ad, "D", birim, "mean_diff"))
  })
  t <- data.table::rbindlist(satirlar)
  k_anahtarlar(kayit, t, "K1")
  t
}

modul_K <- function() {
  t_bas <- Sys.time()
  B <- as.integer(Sys.getenv("MODUL_K_B", unset = as.character(B_BOOTSTRAP)))
  log_yaz("Module K: bootstrap replicates ", B)
  kayit <- yeni_kayit("K")
  kardes_tab <- list()
  kars_tab <- list()
  for (an in c("gyka", "tsa")) {
    r <- k_k0(an, B, kayit, NULL)
    kardes_tab[[an]] <- r$kardes
    kars_tab[[an]] <- r$karsilastirma
    sayi_ekle(kayit, paste("K0", an, "n_pairs", sep = "."), r$n_kardes, basamak = 0, n = r$n_kardes)
    sayi_ekle(kayit, paste("K0", an, "n_pair_households", sep = "."), r$n_hane, basamak = 0, n = r$n_hane)
  }
  kardes <- data.table::rbindlist(kardes_tab)
  kars <- data.table::rbindlist(kars_tab)
  k_karsilastirma_anahtarlari(kayit, kars)

  not_ci <- "Pairs are never-married sisters and brothers aged 18\u201334 years living in the same household and linked through the same mother (or the same father when the mother is not a household member). Intervals are 95% CI, household-clustered. Each model adjusts for the age difference (sister minus brother) and the mean age of the pair."
  tablo_ekle(kayit, "K0_sister_brother_pairs", k_tablo_en(kardes), "Supplementary", n_sutunlari = "n_pairs",
             baslik = "Exploratory comparison: within-pair BMI difference (sister minus brother) of never-married sister\u2013brother pairs aged 18\u201334 years",
             dipnot = not_ci)
  tablo_ekle(kayit, "K0_comparison_with_couples", k_karsilastirma_en(kars), "Supplementary", n_sutunlari = c("n_pairs", "n_couples"),
             baslik = "Exploratory comparison: slope and contrast in sister\u2013brother pairs and in couples",
             dipnot = "Sibling estimate minus couple estimate. The couple estimates come from the models of the primary analysis in the same survey. The independent interval treats the two samples as independent (standard error of the difference = square root of the sum of the two squared standard errors); the bootstrap interval resamples households from both samples together within region strata, which allows for households that contribute to both samples. The two groups differ in age range, in the covariates of the models, and in the population from which they are drawn.")

  ayri <- data.table::rbindlist(lapply(c("gyka", "tsa"), k_ayri_egimler, kayit = kayit))
  ayri_en <- k_tablo_en(ayri)
  fark_h <- ayri_en$n_pairs - ayri_en$n_households
  ayri_en[, n_households := data.table::fifelse(fark_h >= 1 & fark_h < MIN_N, etiket("tablolar.TS.ortak_etiket.gizli"), as.character(n_households))]
  tablo_ekle(kayit, "K0_separate_slopes", ayri_en, "Supplementary", n_sutunlari = "n_pairs",
             baslik = "Exploratory comparison: BMI slopes of sisters and brothers aged 18\u201334 years, and of wives and husbands in couples with both spouses aged 18\u201334 years",
             dipnot = "Sister and brother slopes come from separate models of each sibling's BMI with the age adjustment of the within-pair model (age difference, sister minus brother, and mean age of the pair). Couple slopes come from the Primary model specification in couples with both spouses aged 18\u201334 years, with natural splines of both spouses' ages whose knots are taken from this sample; household income rank keeps its value from all couples of the survey. For couples, n_pairs is the number of couples. Intervals are 95% CI, household-clustered.")

  t1 <- k_k1(kayit)
  tablo_ekle(kayit, "K1_child_bmi_z", k_tablo_en(t1), "Supplementary", n_sutunlari = "n_pairs",
             baslik = "Exploratory comparison: within-pair BMI-for-age z-score difference (sister minus brother) of sister\u2013brother pairs aged 2\u201317 years",
             dipnot = "Pairs are sisters and brothers with the same biological mother; BMI is computed from the height and weight reported by the caregiver and converted to a BMI-for-age z-score with the WHO growth references (2006 for ages 24 to 59 months, 2007 for ages 60 months and older); pairs with a z-score beyond \u22125 or 5 in either child are excluded. Household income rank is the rank among the pairs of the sample of ages 2\u201317 years and keeps its value in the sample of ages 5\u201317 years. Each model adjusts for the age difference (sister minus brother) and the mean age of the pair. Intervals are 95% CI, household-clustered.")

  dir.create(YOL$figur_verileri, recursive = TRUE, showWarnings = FALSE)
  fig <- kars[, list(code = kod, survey = anket, term = terim, sibling_estimate = kardes_tahmin, sibling_lower = kardes_alt, sibling_upper = kardes_ust,
                     couple_estimate = cift_tahmin, couple_lower = cift_alt, couple_upper = cift_ust, difference = fark,
                     difference_bootstrap_lower = fark_boot_alt, difference_bootstrap_upper = fark_boot_ust,
                     sibling_and_couple_interval_type = aralik_etiketi("ci"), difference_interval_type = aralik_etiketi("bootstrap"),
                     n_pairs = n_kardes, n_couples = n_cift, unit = birim)]
  fig <- fig[n_pairs >= MIN_N & n_couples >= MIN_N]
  figur_verisi_yaz(fig, "K0_slopes_pairs_and_couples.csv")

  sure <- as.numeric(difftime(Sys.time(), t_bas, units = "secs"))
  log_yaz("Module K finished: ", length(kayit$sayilar), " numbers, ", length(kayit$tablolar), " tables, ", round(sure, 1), " s")
  kayit
}
