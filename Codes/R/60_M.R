m_sabit <- function() {
  list(
    kaydirmalar = c(0, 0.40, 0.75, 1, 1.5, 2),
    k_kilo = c(1, 2, 3, 4, 6, 8),
    c_boy = c(0.5, 1, 2, 3),
    kilo_aralik = c(-200, 200),
    boy_aralik = c(-60, 60),
    yas_sinir_genc = 65,
    uc_deger_tolerans = 1e-9
  )
}

m_ornek_adlari <- function() {
  c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023 (both spouses aged 50+)",
    gyka50 = "GYKA 2025, both spouses aged 50+")
}

m_rol_adlari <- function() {
  c(wife = "wives", husband = "husbands", difference = "within-couple difference (wife minus husband)")
}

m_anahtar_kaydirma <- function(s) gsub(".", "_", sprintf("%.2f", s), fixed = TRUE)

m_uzun <- function(k, analiz, ornek, sonuc, maruziyet, rol, birim, olcek = 1) {
  data.table::data.table(
    analysis = analiz, sample = ornek, outcome = sonuc, exposure = maruziyet, estimand = rol,
    estimate = k$tahmin * olcek, se = k$se * olcek, ci_lower = k$alt * olcek, ci_upper = k$ust * olcek,
    interval_type = aralik_etiketi("ci"),
    min_detectable_diff = k$sek * olcek, overturn_factor = k$cevirme_etkisi,
    excluded_magnitude = k$dislanan_buyukluk * olcek,
    boot_lower = NA_real_, boot_upper = NA_real_, boot_interval_type = NA_character_,
    unit = birim, n_couples = k$n_cift, n_households = k$n_hane
  )
}

m_es_uzun <- function(es, analiz, ornek, sonuc, maruziyet, birim, olcek = 1) {
  t <- es$tablo[terim == maruziyet]
  roller <- m_rol_adlari()
  maruziyet_adi <- c(R = "household income rank", yoksun = "meal-affordability deprivation (marker)")[[maruziyet]]
  data.table::rbindlist(lapply(c("wife", "husband", "difference"), function(s) {
    m_uzun(t[sonuc == s], analiz, ornek, sonuc = sonuc, maruziyet = maruziyet_adi, rol = roller[[s]], birim = birim, olcek = olcek)
  }))
}

m_boot_yaz <- function(tablo, i, alt, ust) {
  tablo[i, `:=`(boot_lower = alt, boot_upper = ust, boot_interval_type = aralik_etiketi("bootstrap"))]
  invisible(tablo)
}

m_satir_ek <- function(satir, olcek = 1) {
  ek <- list(se = satir$se * olcek, min_detectable_diff = satir$min_detectable_diff,
             overturn_factor = satir$overturn_factor, excluded_magnitude = satir$excluded_magnitude,
             n_households = satir$n_households, bootstrap_lower = satir$boot_lower, bootstrap_upper = satir$boot_upper)
  if (isTRUE(!is.na(satir$boot_lower))) ek$bootstrap_interval_type <- aralik_etiketi("bootstrap")
  ek
}

m_aralik_yaz <- function(kayit, anahtar, satir, birim, yuzde = FALSE, basamak = 2, olcek = 1) {
  if (is.na(satir$estimate)) return(invisible(kayit))
  aralik_ekle(kayit, anahtar, satir$estimate / olcek, satir$ci_lower / olcek, satir$ci_upper / olcek,
              aralik_turu = aralik_etiketi("ci"), basamak = basamak, birim = birim, n = satir$n_couples,
              yuzde = yuzde, ek = m_satir_ek(satir, 1))
  if (!is.na(satir$boot_lower)) {
    aralik_ekle(kayit, paste0(anahtar, "_boot"), satir$estimate / olcek, satir$boot_lower / olcek, satir$boot_upper / olcek,
                aralik_turu = aralik_etiketi("bootstrap"), basamak = basamak, birim = birim, n = satir$n_couples,
                yuzde = yuzde)
  }
  invisible(kayit)
}

m_yuzde_satiri <- function(s, grup, ornek, miktar, birim = "percent", ek = NULL) {
  data.table::data.table(
    sample = ornek, group = grup, quantity = miktar,
    estimate = 100 * s$tahmin, se = 100 * s$se, ci_lower = 100 * s$alt, ci_upper = 100 * s$ust,
    interval_type = aralik_etiketi("ci"), unit = birim, n_couples = s$n, n_households = s$n_hane
  )
}

m_grup_adi <- function(g) ifelse(g == "tum", "all", paste0("q", g))

m_belirsizlik_ek <- function(dt) {
  dt <- data.table::copy(dt)
  dt[, `:=`(min_detectable_diff = sek(se),
            overturn_factor = cevirme_etkisi(estimate, se, ci_lower, ci_upper),
            excluded_magnitude = dislanan_buyukluk(ci_lower, ci_upper))]
  dt[]
}

m_dilimler <- function(d, islev) {
  data.table::rbindlist(lapply(c(as.character(1:5), "tum"), function(q) {
    if (q == "tum") islev(d, q) else islev(d[q5 == as.integer(q)], q)
  }))
}

m_sutunlar_boot <- function(d, dg, ekstra = NULL) {
  gerekli <- unique(c("hane", "katman", "cift", "w", "gelir_es", "R", "D", "k_bki", "e_bki", "k_yas", "e_yas", ekstra))
  s <- yas_spline_ekle(d[, gerekli, with = FALSE], dg)
  s
}

m_istatistik_a_j <- function(dg, dR) {
  sp <- spline_adlari(dg)
  function(v) {
    Xs <- as.matrix(v[, sp, with = FALSE])
    X <- cbind(1, v$R, Xs)
    e <- cift_esikleri(v)
    i <- !is.na(e$ust_es_kadin)
    b0 <- stats::lm.wfit(X, v$D, v$w)$coefficients[2]
    b1 <- stats::lm.wfit(X[i, , drop = FALSE], e$ust_es_kadin[i], v$w[i])$coefficients[2]
    b2 <- stats::lm.wfit(X, e$k_buyuk, v$w)$coefficients[2]
    c(beta = unname(b0), j1_slope = unname(b1), j2_slope = unname(b2))
  }
}

m_a0_satirlari <- function(d, dg, analiz, ornek) {
  es <- es_egimleri(d, "R", dg)
  list(es = es, uzun = m_es_uzun(es, analiz, ornek, "BMI", "R", "kg/m²"))
}

m_beta_satiri <- function(uzun) uzun[estimand == m_rol_adlari()[["difference"]]]

m_m1 <- function(kayit, v, B, durum) {
  o <- v$typa
  p <- o$veri
  dg <- o$dg
  dR <- o$dR
  tanimlar <- list(all = rep(TRUE, nrow(p)), respondent = p$ikisi_kendisi == 1L)
  etiketler <- c(all = "TYPA 2023, all couples (both spouses aged 50+)",
                 respondent = "TYPA 2023, couples in which both spouses answered for themselves")
  slim <- m_sutunlar_boot(p, dg, ekstra = NULL)
  istat <- m_istatistik_a_j(dg, dR)
  uzun_tum <- list()
  yuzde_tum <- list()
  for (ad in names(tanimlar)) {
    secim <- tanimlar[[ad]]
    d <- p[secim]
    a0 <- m_a0_satirlari(d, dg, "M1 (A0)", etiketler[[ad]])
    lpm1 <- obez_es_kadin_lpm(d, dg)$katsayi
    lpm2 <- kadin_buyuk_lpm(d, dg)$katsayi
    t0 <- Sys.time()
    bs <- hane_bootstrap(slim, istat, B = B, alt_kume = if (ad == "all") NULL else secim)
    db <- donus_bootstrap(slim, dR, kaydirmalar = 0, B = B, alt_kume = if (ad == "all") NULL else secim)
    durum$sure[[paste0("M1_", ad)]] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    uzun <- a0$uzun
    ib <- which(uzun$estimand == m_rol_adlari()[["difference"]])
    m_boot_yaz(uzun, ib, bs$aralik[istatistik == "beta", boot_alt], bs$aralik[istatistik == "beta", boot_ust])
    j1 <- m_uzun(lpm1, "M1 (J1)", etiketler[[ad]], "indicator: spouse with obesity is the wife (discordant couples)",
                 "household income rank", "slope", "percentage points", olcek = 100)
    m_boot_yaz(j1, 1L, 100 * bs$aralik[istatistik == "j1_slope", boot_alt], 100 * bs$aralik[istatistik == "j1_slope", boot_ust])
    j2 <- m_uzun(lpm2, "M1 (J2)", etiketler[[ad]], "indicator: wife's BMI exceeds husband's BMI",
                 "household income rank", "slope", "percentage points", olcek = 100)
    m_boot_yaz(j2, 1L, 100 * bs$aralik[istatistik == "j2_slope", boot_alt], 100 * bs$aralik[istatistik == "j2_slope", boot_ust])
    dn <- donus_noktasi(d, dR, kaydirma = 0)
    dt <- db$tablo
    j2x <- data.table::data.table(
      analysis = "M1 (J2)", sample = etiketler[[ad]], outcome = "income rank at which the within-couple difference changes sign",
      exposure = "household income rank", estimand = "crossover", estimate = dn$donus,
      se = NA_real_, ci_lower = NA_real_, ci_upper = NA_real_, interval_type = NA_character_,
      min_detectable_diff = NA_real_, overturn_factor = NA_real_, excluded_magnitude = NA_real_,
      boot_lower = dt$boot_alt, boot_upper = dt$boot_ust, boot_interval_type = aralik_etiketi("bootstrap"),
      unit = "income rank (0\u20131)", n_couples = nrow(d), n_households = data.table::uniqueN(d$hane)
    )
    j2x[, status := dn$durum]
    j2x[, boot_text := paste0(dt$boot_alt_metin, if (nzchar(dt$boot_alt_metin)) " to " else "", dt$boot_ust_metin)]
    j2x[, share_replicates_without_crossover := dt$pay_donussuz]
    uzun_tum[[ad]] <- data.table::rbindlist(list(uzun, j1, j2, j2x), fill = TRUE)
    ort_d <- m_dilimler(d, function(x, q) {
      s <- ortalama_kume(x$D, x)
      data.table::data.table(sample = etiketler[[ad]], group = m_grup_adi(q),
                             quantity = "mean within-couple BMI difference (wife minus husband)", estimate = s$tahmin, se = s$se,
                             ci_lower = s$alt, ci_upper = s$ust, interval_type = s$aralik_turu, unit = "kg/m²",
                             n_couples = s$n, n_households = s$n_hane)
    })
    ob <- obez_es_kadin_payi(d, grup = "q5")
    kb <- kadin_buyuk_payi(d, grup = "q5")
    ob_t <- data.table::rbindlist(lapply(seq_len(nrow(ob)), function(i) {
      m_yuzde_satiri(data.table::data.table(tahmin = ob$pay[i], se = ob$se[i], alt = ob$alt[i], ust = ob$ust[i],
                                            n = ob$n_uyumsuz[i], n_hane = ob$n_hane[i]), m_grup_adi(ob$grup[i]), etiketler[[ad]],
                     "share of discordant couples in which the spouse with obesity is the wife")
    }))
    kb_t <- data.table::rbindlist(lapply(seq_len(nrow(kb)), function(i) {
      m_yuzde_satiri(data.table::data.table(tahmin = kb$pay[i], se = kb$se[i], alt = kb$alt[i], ust = kb$ust[i],
                                            n = kb$n_cift[i], n_hane = kb$n_hane[i]), m_grup_adi(kb$grup[i]), etiketler[[ad]],
                     "share of couples in which the wife's BMI exceeds the husband's BMI")
    }))
    yuzde_tum[[ad]] <- m_belirsizlik_ek(data.table::rbindlist(list(ort_d, ob_t, kb_t), fill = TRUE))
    durum$a0[[paste0("typa_", ad)]] <- a0$uzun
    durum$m1_bs[[ad]] <- bs
    durum$m1_db[[ad]] <- db
    durum$m1_crossover[[ad]] <- dn
    durum$m1_n[[ad]] <- c(n_cift = nrow(d), n_hane = data.table::uniqueN(d$hane))
    durum$m1_j1_q[[ad]] <- ob_t
    durum$m1_j2_q[[ad]] <- kb_t
    durum$m1_dq[[ad]] <- ort_d
  }
  tablo_ekle(kayit, "M1_typa_respondent_estimates", data.table::rbindlist(uzun_tum, fill = TRUE), yer = "Supplementary",
             n_sutunlari = "n_couples")
  tablo_ekle(kayit, "M1_typa_respondent_by_quintile", data.table::rbindlist(yuzde_tum, fill = TRUE), yer = "Supplementary",
             n_sutunlari = "n_couples")
  for (ad in names(tanimlar)) {
    u <- uzun_tum[[ad]]
    r <- m_rol_adlari()
    b <- u[analysis == "M1 (A0)" & estimand == r[["difference"]]]
    w <- u[analysis == "M1 (A0)" & estimand == r[["wife"]]]
    h <- u[analysis == "M1 (A0)" & estimand == r[["husband"]]]
    m_aralik_yaz(kayit, paste0("M1.beta.typa_", ad), b, "kg/m²")
    m_aralik_yaz(kayit, paste0("M1.wife_slope.typa_", ad), w, "kg/m²")
    m_aralik_yaz(kayit, paste0("M1.husband_slope.typa_", ad), h, "kg/m²")
    m_aralik_yaz(kayit, paste0("M1.j1_slope_pp.typa_", ad), u[analysis == "M1 (J1)"], "percentage points", basamak = 1)
    m_aralik_yaz(kayit, paste0("M1.j2_slope_pp.typa_", ad), u[analysis == "M1 (J2)" & estimand == "slope"], "percentage points", basamak = 1)
    cx <- u[estimand == "crossover"]
    if (!is.na(cx$estimate)) {
      aralik_ekle(kayit, paste0("M1.crossover.typa_", ad), cx$estimate, cx$boot_lower, cx$boot_upper,
                  aralik_turu = aralik_etiketi("bootstrap"), basamak = 3, birim = "income rank (0\u20131)", n = cx$n_couples,
                  ek = list(boot_interval_text = cx$boot_text, share_replicates_without_crossover = cx$share_replicates_without_crossover))
    }
    q <- yuzde_tum[[ad]]
    for (g in c("q1", "q5", "all")) {
      s <- q[quantity == "share of discordant couples in which the spouse with obesity is the wife" & group == g]
      if (nrow(s) == 1L && !is.na(s$n_couples) && n_yeterli(s$n_couples)) {
        aralik_ekle(kayit, paste0("M1.share_wife.typa_", ad, ".", g), s$estimate / 100, s$ci_lower / 100, s$ci_upper / 100,
                    aralik_turu = aralik_etiketi("ci"), basamak = 1, yuzde = TRUE, n = s$n_couples)
      }
      s <- q[quantity == "mean within-couple BMI difference (wife minus husband)" & group == g]
      if (nrow(s) == 1L && g != "all") {
        aralik_ekle(kayit, paste0("M1.mean_difference.typa_", ad, ".", g), s$estimate, s$ci_lower, s$ci_upper,
                    aralik_turu = aralik_etiketi("ci"), basamak = 2, birim = "kg/m²", n = s$n_couples,
                    ek = list(se = s$se, min_detectable_diff = s$min_detectable_diff, overturn_factor = s$overturn_factor,
                              excluded_magnitude = s$excluded_magnitude, n_households = s$n_households))
      }
    }
  }
  invisible(durum)
}

m_ayrisim <- function(Wa, Ha, Wb, Hb) {
  f <- function(W, H) W / (H / 100)^2
  c(means_contrast = f(Wa, Ha) - f(Wb, Hb),
    weight = 0.5 * ((f(Wa, Hb) - f(Wb, Hb)) + (f(Wa, Ha) - f(Wb, Ha))),
    height = 0.5 * ((f(Wb, Ha) - f(Wb, Hb)) + (f(Wa, Ha) - f(Wa, Hb))))
}

m_agirlikli_ort <- function(x, w, i) sum(w[i] * x[i]) / sum(w[i])

m_istatistik_ayrisim <- function() {
  function(v) {
    w <- v$w
    q <- dilim_kes(v$R, 5L)
    kar <- list(deprivation = list(a = v$yoksun == 1L, b = v$yoksun == 0L), income = list(a = q == 5L, b = q == 1L))
    cikti <- numeric(0)
    for (cn in names(kar)) {
      a <- kar[[cn]]$a
      b <- kar[[cn]]$b
      sonuc <- list()
      for (s in c("wife", "husband")) {
        on <- if (s == "wife") "k_" else "e_"
        kilo <- v[[paste0(on, "kilo_kg")]]
        boy <- v[[paste0(on, "boy_cm")]]
        bki <- v[[paste0(on, "bki")]]
        Wa <- m_agirlikli_ort(kilo, w, a); Wb <- m_agirlikli_ort(kilo, w, b)
        Ha <- m_agirlikli_ort(boy, w, a); Hb <- m_agirlikli_ort(boy, w, b)
        ay <- m_ayrisim(Wa, Ha, Wb, Hb)
        gozlenen <- m_agirlikli_ort(bki, w, a) - m_agirlikli_ort(bki, w, b)
        sonuc[[s]] <- c(observed_bmi_contrast = gozlenen, means_contrast = unname(ay["means_contrast"]),
                        weight_component = unname(ay["weight"]), height_component = unname(ay["height"]),
                        remainder = gozlenen - unname(ay["means_contrast"]),
                        weight_difference_kg = Wa - Wb, height_difference_cm = Ha - Hb)
      }
      sonuc$difference <- sonuc$wife - sonuc$husband
      for (s in names(sonuc)) {
        x <- sonuc[[s]]
        names(x) <- paste(cn, s, names(x), sep = "__")
        cikti <- c(cikti, x)
      }
    }
    cikti
  }
}

m_m2 <- function(kayit, v, B, durum) {
  g <- v$gyka$veri
  dg <- v$gyka$dg
  g65 <- g[k_yas < m_sabit()$yas_sinir_genc & e_yas < m_sabit()$yas_sinir_genc]
  dg65 <- yas_dugumleri(g65)
  durum$m2_n65 <- nrow(g65)
  cikti <- list(
    list(ad = "BMI", k = "k_bki", e = "e_bki", birim = "kg/m²", olcek = 1),
    list(ad = "weight", k = "k_kilo_kg", e = "e_kilo_kg", birim = "kg", olcek = 1),
    list(ad = "height", k = "k_boy_cm", e = "e_boy_cm", birim = "cm", olcek = 1),
    list(ad = "log weight", k = "k_lkilo", e = "e_lkilo", birim = "log units", olcek = 1),
    list(ad = "log height", k = "k_lboy", e = "e_lboy", birim = "log units", olcek = 1)
  )
  ornekler <- list(list(d = g, dg = dg, ad = "all couples"),
                   list(d = g65, dg = dg65, ad = "both spouses younger than 65 years"))
  satirlar <- list()
  fig <- list()
  for (o in ornekler) {
    for (s in cikti) {
      for (m in c("R", "yoksun")) {
        es <- es_egimleri(o$d, m, o$dg, s$k, s$e)
        u <- m_es_uzun(es, "M2", paste0("GYKA 2025, ", o$ad), s$ad, m, s$birim, s$olcek)
        u[, equality_gap := es$esitlik_sapmasi_max]
        satirlar[[length(satirlar) + 1L]] <- u
        if (s$ad %in% c("weight", "height")) {
          f <- data.table::copy(u)
          fig[[length(fig) + 1L]] <- f
        }
      }
    }
  }
  slope <- data.table::rbindlist(satirlar, fill = TRUE)
  tablo_ekle(kayit, "M2_weight_height_slopes", slope, yer = "Supplementary", n_sutunlari = "n_couples")
  fd <- data.table::rbindlist(fig, fill = TRUE)[, list(sample, outcome, exposure, spouse_or_difference = estimand, unit,
                                                      estimate, ci_lower, ci_upper, interval_type, n_couples, n_households)]
  figur_verisi_yaz(fd, "M_fig3d_weight_height_slopes.csv")
  slim <- g[, list(hane, katman, cift, w, gelir_es, R, D, k_bki, e_bki, yoksun, k_kilo_kg, e_kilo_kg, k_boy_cm, e_boy_cm)]
  t0 <- Sys.time()
  bs <- hane_bootstrap(slim, m_istatistik_ayrisim(), B = B)
  durum$sure[["M2_ayrisim"]] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  a <- bs$aralik
  parcala <- strsplit(a$istatistik, "__", fixed = TRUE)
  tab <- data.table::data.table(
    contrast = unname(c(deprivation = "deprived minus not deprived (meal-affordability deprivation, marker)",
                        income = "highest minus lowest household income quintile")[vapply(parcala, `[`, "", 1L)]),
    group = unname(c(wife = "wives", husband = "husbands", difference = "within-couple difference (wife minus husband)")[vapply(parcala, `[`, "", 2L)]),
    quantity = vapply(parcala, `[`, "", 3L), estimate = a$tahmin,
    boot_lower = a$boot_alt, boot_upper = a$boot_ust, boot_interval_type = a$aralik_turu, B_valid = a$B_gecerli
  )
  etik <- c(observed_bmi_contrast = "contrast in mean BMI", means_contrast = "contrast in BMI computed from mean weight and mean height",
            weight_component = "weight component", height_component = "height component",
            remainder = "remainder (contrast in mean BMI minus contrast in BMI of the means)",
            weight_difference_kg = "difference in mean weight", height_difference_cm = "difference in mean height")
  birim <- c(observed_bmi_contrast = "kg/m²", means_contrast = "kg/m²", weight_component = "kg/m²", height_component = "kg/m²",
             remainder = "kg/m²", weight_difference_kg = "kg", height_difference_cm = "cm")
  tab[, unit := unname(birim[quantity])]
  tab[, quantity := unname(etik[quantity])]
  data.table::setcolorder(tab, c("contrast", "group", "quantity", "unit"))
  tablo_ekle(kayit, "M2_bmi_contrast_decomposition", tab, yer = "Supplementary")
  durum$m2_tab <- tab
  durum$m2_a <- a
  durum$m2_slope <- slope
  invisible(durum)
}

m_m2_sayilar <- function(kayit, durum) {
  slope <- durum$m2_slope
  r <- m_rol_adlari()
  kisa <- c(wife = "wife", husband = "husband", difference = "diff")
  ornek_k <- c("GYKA 2025, all couples" = "all", "GYKA 2025, both spouses younger than 65 years" = "under65")
  maru_k <- c("household income rank" = "income", "meal-affordability deprivation (marker)" = "deprivation")
  sonuc_k <- c("BMI" = "bmi", "weight" = "weight", "height" = "height", "log weight" = "log_weight", "log height" = "log_height")
  for (i in seq_len(nrow(slope))) {
    s <- slope[i]
    rol <- names(r)[match(s$estimand, r)]
    anahtar <- paste0("M2.", sonuc_k[[s$outcome]], "_", maru_k[[s$exposure]], ".", ornek_k[[s$sample]], ".", kisa[[rol]])
    m_aralik_yaz(kayit, anahtar, s, s$unit, basamak = if (grepl("log", s$outcome)) 4 else 2)
  }
  t <- durum$m2_tab
  eksen <- c("deprived minus not deprived (meal-affordability deprivation, marker)" = "deprivation",
             "highest minus lowest household income quintile" = "income")
  grp <- c("wives" = "wife", "husbands" = "husband", "within-couple difference (wife minus husband)" = "diff")
  nitelik <- c("contrast in mean BMI" = "bmi_contrast", "weight component" = "weight_component", "height component" = "height_component",
               "remainder (contrast in mean BMI minus contrast in BMI of the means)" = "remainder",
               "difference in mean weight" = "weight_difference", "difference in mean height" = "height_difference")
  for (i in seq_len(nrow(t))) {
    s <- t[i]
    if (!s$quantity %in% names(nitelik)) next
    anahtar <- paste0("M2.decomposition.", eksen[[s$contrast]], ".", grp[[s$group]], ".", nitelik[[s$quantity]])
    aralik_ekle(kayit, anahtar, s$estimate, s$boot_lower, s$boot_upper, aralik_turu = aralik_etiketi("bootstrap"),
                basamak = 2, birim = s$unit)
  }
  invisible(kayit)
}

m_sabit_kaydirma_satirlari <- function(o, ks, j1_var) {
  d <- o$veri
  dg <- o$dg
  dR <- o$dR
  dn <- donus_noktasi(d, dR, kaydirma = ks)
  satirlar <- list()
  beta0 <- NULL
  kesis0 <- NULL
  for (s in ks) {
    ds <- data.table::copy(d)
    ds[, D := D + s]
    m <- esas_model(ds, dg)
    k <- katsayi_al(m, "R")
    if (is.null(beta0)) { beta0 <- k$tahmin; kesis0 <- unname(m$b["(Intercept)"]) }
    bsat <- m_uzun(k, "M3 (A0)", o$ad, "BMI", "household income rank", "slope (within-couple difference, wife minus husband)", "kg/m²")
    bsat[, `:=`(shift = s, group = "all", status = NA_character_, n_sign_changes = NA_integer_, n_discordant = NA_integer_,
                beta_minus_unshifted = k$tahmin - beta0, intercept_minus_unshifted = unname(m$b["(Intercept)"]) - kesis0)]
    satirlar[[length(satirlar) + 1L]] <- bsat
    if (j1_var) {
      ob <- obez_es_kadin_payi(d, kaydirma = s, grup = "q5")
      for (i in seq_len(nrow(ob))) {
        x <- m_yuzde_satiri(data.table::data.table(tahmin = ob$pay[i], se = ob$se[i], alt = ob$alt[i], ust = ob$ust[i],
                                                    n = ob$n_uyumsuz[i], n_hane = ob$n_hane[i]), m_grup_adi(ob$grup[i]), o$ad,
                            "share of discordant couples in which the spouse with obesity is the wife")
        x[, `:=`(analysis = "M3 (J1)", shift = s, n_discordant = ob$n_uyumsuz[i], outcome = quantity, estimand = "share")]
        satirlar[[length(satirlar) + 1L]] <- x
      }
      l1 <- obez_es_kadin_lpm(d, dg, kaydirma = s)$katsayi
      x <- m_uzun(l1, "M3 (J1)", o$ad, "indicator: spouse with obesity is the wife (discordant couples)", "household income rank",
                  "slope", "percentage points", olcek = 100)
      x[, `:=`(shift = s, group = "all", n_discordant = l1$n_cift)]
      satirlar[[length(satirlar) + 1L]] <- x
    }
    kb <- kadin_buyuk_payi(d, kaydirma = s, grup = "q5")
    for (i in seq_len(nrow(kb))) {
      x <- m_yuzde_satiri(data.table::data.table(tahmin = kb$pay[i], se = kb$se[i], alt = kb$alt[i], ust = kb$ust[i],
                                                  n = kb$n_cift[i], n_hane = kb$n_hane[i]), m_grup_adi(kb$grup[i]), o$ad,
                          "share of couples in which the wife's BMI exceeds the husband's BMI")
      x[, `:=`(analysis = "M3 (J2)", shift = s, outcome = quantity, estimand = "share")]
      satirlar[[length(satirlar) + 1L]] <- x
    }
    l2 <- kadin_buyuk_lpm(d, dg, kaydirma = s)$katsayi
    x <- m_uzun(l2, "M3 (J2)", o$ad, "indicator: wife's BMI exceeds husband's BMI", "household income rank", "slope",
                "percentage points", olcek = 100)
    x[, `:=`(shift = s, group = "all")]
    satirlar[[length(satirlar) + 1L]] <- x
    r <- dn[kaydirma == s]
    x <- data.table::data.table(analysis = "M3 (J2)", sample = o$ad, outcome = "income rank at which the within-couple difference changes sign",
                                estimand = "crossover", estimate = r$donus, unit = "income rank (0\u20131)", shift = s, group = "all",
                                status = r$durum, n_sign_changes = r$n_degisim, n_couples = nrow(d),
                                n_households = data.table::uniqueN(d$hane))
    satirlar[[length(satirlar) + 1L]] <- x
  }
  data.table::rbindlist(satirlar, fill = TRUE)
}

m_m3_sabit <- function(kayit, v, durum) {
  ks <- m_sabit()$kaydirmalar
  ad <- m_ornek_adlari()
  ornekler <- list(
    gyka = list(ad = ad[["gyka"]], veri = v$gyka$veri, dg = v$gyka$dg, dR = v$gyka$dR, j1 = TRUE),
    tsa = list(ad = ad[["tsa"]], veri = v$tsa$veri, dg = v$tsa$dg, dR = v$tsa$dR, j1 = TRUE),
    typa = list(ad = ad[["typa"]], veri = v$typa$veri, dg = v$typa$dg, dR = v$typa$dR, j1 = TRUE),
    gyka50 = list(ad = ad[["gyka50"]], veri = v$gyka50, dg = v$gyka50_dg, dR = v$gyka$dR, j1 = FALSE)
  )
  tum <- list()
  for (k in names(ornekler)) {
    t <- m_sabit_kaydirma_satirlari(ornekler[[k]], ks, ornekler[[k]]$j1)
    t[, survey_key := k]
    tum[[k]] <- t
  }
  t <- data.table::rbindlist(tum, fill = TRUE)
  data.table::setcolorder(t, c("analysis", "sample", "shift", "outcome", "estimand", "group"))
  durum$m3_sabit <- t
  tablo_ekle(kayit, "M3_constant_shift", t[, !"survey_key"], yer = "Supplementary", n_sutunlari = "n_couples")
  maks_fark <- t[analysis == "M3 (A0)", list(max_abs = max(abs(beta_minus_unshifted)), max_abs_intercept_gap = max(abs(intercept_minus_unshifted - shift))), by = sample]
  durum$m3_beta_degismez <- maks_fark
  for (k in names(tum)) {
    x <- tum[[k]]
    for (s in ks) {
      sk <- m_anahtar_kaydirma(s)
      b <- x[analysis == "M3 (A0)" & shift == s]
      m_aralik_yaz(kayit, paste0("M3.beta.", k, ".shift_", sk), b, "kg/m²")
      cx <- x[estimand == "crossover" & shift == s]
      sayi_ekle(kayit, paste0("M3.crossover_found.", k, ".shift_", sk), as.numeric(cx$status == "donus"), basamak = 0,
                n = cx$n_couples)
      if (cx$status == "donus") {
        sayi_ekle(kayit, paste0("M3.crossover.", k, ".shift_", sk), cx$estimate, basamak = 3, birim = "income rank (0\u20131)", n = cx$n_couples)
      }
      if (k != "gyka50") {
        for (g in c("q1", "q5")) {
          o1 <- x[analysis == "M3 (J1)" & shift == s & group == g & estimand == "share"]
          if (nrow(o1) == 1L && !is.na(o1$estimate) && n_yeterli(o1$n_discordant)) {
            aralik_ekle(kayit, paste0("M3.share_wife.", k, ".shift_", sk, ".", g), o1$estimate / 100, o1$ci_lower / 100, o1$ci_upper / 100,
                        aralik_turu = aralik_etiketi("ci"), basamak = 1, yuzde = TRUE, n = o1$n_discordant)
          }
        }
      }
    }
  }
  invisible(durum)
}

m_gelire_bagli_kur <- function(g, dg) {
  S <- as.matrix(yas_spline_ekle(g, dg)[, spline_adlari(dg), with = FALSE])
  R <- g$R
  y0 <- as.numeric(g$yoksun)
  w <- g$w
  h <- g$hane
  ad_s <- colnames(S)
  Xb <- cbind(`(Intercept)` = 1, R = R, S)
  Xd <- cbind(`(Intercept)` = 1, yoksun = y0, S)
  X1 <- cbind(`(Intercept)` = 1, yoksun = y0, R = R, S)
  kat <- function(X, y, j) {
    b <- stats::lm.wfit(X, y, w)$coefficients
    artik <- as.numeric(y - X %*% b)
    V <- kume_vcov(X, artik, w, h)$V
    c(est = unname(b[j]), se = sqrt(V[j, j]))
  }
  kilo <- g$k_kilo_kg
  boy <- g$k_boy_cm
  e_bki <- g$e_bki
  yeni_d <- function(tur, p) {
    if (tur == "weight") (kilo + p * (1 - R)) / (boy / 100)^2 - e_bki
    else kilo / ((boy - p * (1 - R)) / 100)^2 - e_bki
  }
  hesapla <- function(tur, p) {
    y <- yeni_d(tur, p)
    if (any(!is.finite(y))) return(matrix(NA_real_, 3, 2, dimnames = list(c("beta", "delta", "b1"), c("est", "se"))))
    rbind(beta = kat(Xb, y, 2L), delta = kat(Xd, y, 2L), b1 = kat(X1, y, 2L))
  }
  list(hesapla = hesapla, yeni_d = yeni_d, n = length(R), n_hane = data.table::uniqueN(h))
}

m_kok <- function(f, aralik) {
  fl <- f(aralik[1]); fu <- f(aralik[2])
  if (!is.finite(fl) || !is.finite(fu) || fl * fu > 0) return(NA_real_)
  stats::uniroot(f, aralik, tol = 1e-10)$root
}

m_m3_gelire_bagli <- function(kayit, v, durum) {
  g <- v$gyka$veri
  dg <- v$gyka$dg
  kur <- m_gelire_bagli_kur(g, dg)
  sb <- m_sabit()
  fark0 <- max(abs(kur$yeni_d("weight", 0) - g$D))
  durum$m3_sifir_fark <- fark0
  adlar <- c(beta = "beta (Primary model, income rank slope of the within-couple difference)",
             delta = "delta (B0: meal-affordability deprivation contrast of the within-couple difference)",
             b1 = "B1 coefficient (meal-affordability deprivation, with household income rank in the same model)")
  senaryo <- c(weight = "kg added to the wife's reported weight, k x (1 - R)", height = "cm subtracted from the wife's reported height, c x (1 - R)")
  satirlar <- list()
  for (tur in c("weight", "height")) {
    ps <- if (tur == "weight") sb$k_kilo else sb$c_boy
    for (isaret in c(1, -1)) {
      for (p in ps) {
        deger <- isaret * p
        res <- kur$hesapla(tur, deger)
        for (i in 1:3) {
          est <- res[i, "est"]; se <- res[i, "se"]
          satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
            scenario = senaryo[[tur]], parameter = deger,
            direction = if (isaret > 0) "as specified" else "opposite sign",
            coefficient = adlar[[i]], estimate = est, se = se, ci_lower = est - 1.96 * se, ci_upper = est + 1.96 * se,
            interval_type = aralik_etiketi("ci"), min_detectable_diff = sek(se),
            overturn_factor = cevirme_etkisi(est, se, est - 1.96 * se, est + 1.96 * se),
            excluded_magnitude = dislanan_buyukluk(est - 1.96 * se, est + 1.96 * se),
            unit = "kg/m²", n_couples = kur$n, n_households = kur$n_hane)
        }
      }
    }
  }
  for (tur in c("weight", "height")) {
    res0 <- kur$hesapla(tur, 0)
    for (i in 1:3) {
      satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
        scenario = senaryo[[tur]], parameter = 0, direction = "no shift", coefficient = adlar[[i]],
        estimate = res0[i, "est"], se = res0[i, "se"], ci_lower = res0[i, "est"] - 1.96 * res0[i, "se"],
        ci_upper = res0[i, "est"] + 1.96 * res0[i, "se"], interval_type = aralik_etiketi("ci"),
        min_detectable_diff = sek(res0[i, "se"]),
        overturn_factor = cevirme_etkisi(res0[i, "est"], res0[i, "se"]),
        excluded_magnitude = dislanan_buyukluk(res0[i, "est"] - 1.96 * res0[i, "se"], res0[i, "est"] + 1.96 * res0[i, "se"]),
        unit = "kg/m²", n_couples = kur$n, n_households = kur$n_hane)
    }
  }
  grid <- data.table::rbindlist(satirlar, fill = TRUE)
  data.table::setorder(grid, scenario, coefficient, parameter)
  tablo_ekle(kayit, "M3_income_dependent_shift", grid, yer = "Supplementary", n_sutunlari = "n_couples")
  kokler <- list()
  for (tur in c("weight", "height")) {
    aralik <- if (tur == "weight") sb$kilo_aralik else sb$boy_aralik
    for (i in 1:3) {
      f_est <- function(p) kur$hesapla(tur, p)[i, "est"]
      est0 <- kur$hesapla(tur, 0)[i, "est"]
      isr0 <- sign(est0)
      f_sinir <- function(p) {
        r <- kur$hesapla(tur, p)
        r[i, "est"] - isr0 * 1.96 * r[i, "se"]
      }
      k_est <- m_kok(f_est, aralik)
      k_sin <- m_kok(f_sinir, aralik)
      lin <- if (tur == "weight") {
        e1 <- kur$hesapla(tur, 1)[i, "est"]
        -est0 / (e1 - est0)
      } else NA_real_
      kokler[[length(kokler) + 1L]] <- data.table::data.table(
        scenario = senaryo[[tur]], coefficient = adlar[[i]], estimate_without_shift = est0,
        root_estimate_zero = k_est, root_ci_limit_nearest_zero_reaches_zero = k_sin,
        search_range_lower = aralik[1], search_range_upper = aralik[2],
        estimate_at_search_lower = f_est(aralik[1]), estimate_at_search_upper = f_est(aralik[2]),
        root_estimate_found = !is.na(k_est), root_ci_limit_found = !is.na(k_sin),
        closed_form_check = lin, unit = if (tur == "weight") "kg (difference in reported weight between R = 0 and R = 1)" else "cm (difference in reported height between R = 0 and R = 1)")
    }
  }
  kk <- data.table::rbindlist(kokler)
  tablo_ekle(kayit, "M3_tipping_points", kk, yer = "Supplementary")
  durum$m3_kokler <- kk
  durum$m3_grid <- grid
  anahtar_ad <- c("beta", "delta_b0", "coefficient_b1")
  for (j in seq_len(nrow(kk))) {
    tur <- if (grepl("^kg added", kk$scenario[j])) "kg" else "cm"
    ad <- anahtar_ad[match(kk$coefficient[j], adlar)]
    if (!is.na(kk$root_estimate_zero[j])) {
      sayi_ekle(kayit, paste0("M3.root_", tur, ".", ad), kk$root_estimate_zero[j], basamak = 2, birim = tur)
    }
    sayi_ekle(kayit, paste0("M3.root_", tur, "_found.", ad), as.numeric(!is.na(kk$root_estimate_zero[j])), basamak = 0)
    if (tur == "kg" && is.na(kk$root_estimate_zero[j]) && !is.na(kk$closed_form_check[j])) {
      sayi_ekle(kayit, paste0("M3.root_kg_closed_form_outside_search_range.", ad), kk$closed_form_check[j], basamak = 2, birim = "kg")
    }
    if (!is.na(kk$root_ci_limit_nearest_zero_reaches_zero[j])) {
      sayi_ekle(kayit, paste0("M3.root_ci_limit_", tur, ".", ad), kk$root_ci_limit_nearest_zero_reaches_zero[j], basamak = 2, birim = tur)
    }
  }
  for (j in seq_len(nrow(grid))) {
    s <- grid[j]
    if (s$direction == "no shift") next
    tur <- if (grepl("^kg added", s$scenario)) "kg" else "cm"
    ad <- anahtar_ad[match(s$coefficient, adlar)]
    p <- sprintf("%.2f", abs(s$parameter))
    p <- gsub(".", "_", p, fixed = TRUE)
    isr <- if (s$parameter < 0) "neg" else "pos"
    aralik_ekle(kayit, paste0("M3.shift_", tur, "_", isr, "_", p, ".", ad), s$estimate, s$ci_lower, s$ci_upper,
                aralik_turu = aralik_etiketi("ci"), basamak = 2, birim = "kg/m²", n = s$n_couples,
                ek = list(se = s$se, min_detectable_diff = s$min_detectable_diff, overturn_factor = s$overturn_factor,
                          excluded_magnitude = s$excluded_magnitude))
  }
  invisible(durum)
}

m_m4 <- function(kayit, v, durum) {
  ornek <- c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023 (both spouses aged 50+)")
  degiskenler <- list(
    list(ad = "weight", k = "k_kilo_yuvarlak", e = "e_kilo_yuvarlak"),
    list(ad = "height", k = "k_boy_yuvarlak", e = "e_boy_yuvarlak")
  )
  satirlar <- list()
  for (a in names(ornek)) {
    d <- v[[a]]$veri
    for (dv in degiskenler) {
      for (cins in c("wives", "husbands")) {
        sut <- if (cins == "wives") dv$k else dv$e
        y <- as.numeric(d[[sut]])
        for (q in c(as.character(1:5), "tum")) {
          secim <- if (q == "tum") rep(TRUE, nrow(d)) else d$q5 == as.integer(q)
          s <- ortalama_kume(y[secim], d[secim])
          satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
            sample = ornek[[a]], sex = cins, measure = paste0("reported ", dv$ad, " ends in 0 or 5"), income_group = m_grup_adi(q),
            share = 100 * s$tahmin, se = 100 * s$se, ci_lower = 100 * s$alt, ci_upper = 100 * s$ust,
            interval_type = s$aralik_turu, unit = "percent", n = s$n, n_households = s$n_hane,
            anahtar_kodu = paste(a, dv$ad, cins, m_grup_adi(q), sep = "."))
        }
      }
    }
  }
  tab <- data.table::rbindlist(satirlar)
  tablo_ekle(kayit, "M4_digit_preference", tab[, !"anahtar_kodu"], yer = "Supplementary", n_sutunlari = "n")
  for (i in seq_len(nrow(tab))) {
    s <- tab[i]
    sp <- strsplit(s$anahtar_kodu, ".", fixed = TRUE)[[1]]
    if (!sp[4] %in% c("q1", "q5", "all")) next
    aralik_ekle(kayit, paste0("M4.share_end05.", sp[1], ".", sp[2], ".", sp[3], ".", sp[4]), s$share / 100, s$ci_lower / 100, s$ci_upper / 100,
                aralik_turu = aralik_etiketi("ci"), basamak = 1, yuzde = TRUE, n = s$n)
  }
  g <- v$gyka$veri
  dg <- v$gyka$dg
  secim <- g$k_kilo_yuvarlak == 0L & g$e_kilo_yuvarlak == 0L
  d <- g[secim]
  a0 <- m_a0_satirlari(d, dg, "M4 (A0)", "GYKA 2025, couples in which neither spouse's reported weight ends in 0 or 5")
  tablo_ekle(kayit, "M4_without_heaped_weights", a0$uzun, yer = "Supplementary", n_sutunlari = "n_couples")
  r <- m_rol_adlari()
  m_aralik_yaz(kayit, "M4.beta.neither_weight_end05", a0$uzun[estimand == r[["difference"]]], "kg/m²")
  m_aralik_yaz(kayit, "M4.wife_slope.neither_weight_end05", a0$uzun[estimand == r[["wife"]]], "kg/m²")
  m_aralik_yaz(kayit, "M4.husband_slope.neither_weight_end05", a0$uzun[estimand == r[["husband"]]], "kg/m²")
  sayi_ekle(kayit, "M4.n_couples.neither_weight_end05", nrow(d), basamak = 0, n = nrow(d))
  sayi_ekle(kayit, "M4.share_couples_retained.neither_weight_end05", nrow(d) / nrow(g), basamak = 1, yuzde = TRUE,
            n = pay_n_alani(nrow(d)))
  durum$a0$gyka_no_heaped <- a0$uzun
  invisible(durum)
}

m_m5 <- function(kayit, v, durum) {
  g <- v$gyka$veri
  dg <- v$gyka$dg
  r <- m_rol_adlari()
  tanim <- list(
    indirect_husband_not_working = list(secim = g$e_calisiyor == 0L, ad = "GYKA 2025, indirect check: couples in which the husband is not working"),
    indirect_nonidentical_food = list(secim = g$ayni_besin3 == 0L, ad = "GYKA 2025, indirect check: couples with identical answers on all three reported food consumption frequency items excluded")
  )
  tum <- list()
  for (k in names(tanim)) {
    d <- g[tanim[[k]]$secim]
    a0 <- m_a0_satirlari(d, dg, "M5 (A0)", tanim[[k]]$ad)
    tum[[k]] <- a0$uzun
    m_aralik_yaz(kayit, paste0("M5.beta.", k), a0$uzun[estimand == r[["difference"]]], "kg/m²")
    m_aralik_yaz(kayit, paste0("M5.wife_slope.", k), a0$uzun[estimand == r[["wife"]]], "kg/m²")
    m_aralik_yaz(kayit, paste0("M5.husband_slope.", k), a0$uzun[estimand == r[["husband"]]], "kg/m²")
    sayi_ekle(kayit, paste0("M5.n_couples.", k), nrow(d), basamak = 0, n = nrow(d))
    durum$a0[[paste0("gyka_", k)]] <- a0$uzun
  }
  tablo_ekle(kayit, "M5_indirect_checks", data.table::rbindlist(tum), yer = "Supplementary", n_sutunlari = "n_couples")
  hn <- g[tanim$indirect_husband_not_working$secim %in% TRUE]
  if (anyNA(hn$k_yas) || anyNA(hn$e_yas)) stop("M5: kocası çalışmayan çiftlerde yaş eksik.")
  sayi_ekle(kayit, "M5.husband_not_working.mean_age_wife", sum(hn$w * hn$k_yas) / sum(hn$w), basamak = 1, birim = "years", n = nrow(hn))
  sayi_ekle(kayit, "M5.husband_not_working.mean_age_husband", sum(hn$w * hn$e_yas) / sum(hn$w), basamak = 1, birim = "years", n = nrow(hn))
  iki50 <- as.integer(hn$k_yas >= 50 & hn$e_yas >= 50)
  if (min(sum(iki50), nrow(hn) - sum(iki50)) < MIN_N) {
    suppressWarnings(sayi_ekle(kayit, "M5.husband_not_working.share_both_50_plus", NA, n = 0))
  } else {
    sayi_ekle(kayit, "M5.husband_not_working.share_both_50_plus", sum(hn$w * iki50) / sum(hn$w), basamak = 1, yuzde = TRUE)
  }
  sayi_ekle(kayit, "M5.interview_mode_variable_available", 0, basamak = 0)
  invisible(durum)
}

m_m6 <- function(kayit, B, durum) {
  y <- turetilmis_oku("yetiskinler_gyka2025")[yas15 == 1L & akla_yatkin == 1L & !is.na(obez)]
  tb <- data.table::fread(file.path(YOL$dis_tablolar, "tbsa2017_bolge_cinsiyet.csv"), encoding = "UTF-8")
  bol <- tb[ibbs1 != "TR"]
  ulus <- tb[ibbs1 == "TR"]
  if (nrow(bol) != 12L || nrow(ulus) != 1L) stop("m_m6: dış tabloda 12 bölge ve bir ülke satırı olmalı.")
  if (!setequal(unique(y$ibbs1), bol$ibbs1)) stop("m_m6: GYKA ve dış tablodaki bölge kodları aynı değil.")
  bolge_adi <- c(TR1 = "Istanbul", TR2 = "Western Marmara", TR3 = "Aegean", TR4 = "Eastern Marmara", TR5 = "Western Anatolia",
                 TR6 = "Mediterranean", TR7 = "Central Anatolia", TR8 = "Western Black Sea", TR9 = "Eastern Black Sea",
                 TRA = "Northeastern Anatolia", TRB = "Central Eastern Anatolia", TRC = "Southeastern Anatolia")
  satirlar <- list()
  for (r in bol$ibbs1) {
    e <- ortalama_kume(y$obez[y$ibbs1 == r & y$kadin == 0L], y[y$ibbs1 == r & y$kadin == 0L])
    k <- ortalama_kume(y$obez[y$ibbs1 == r & y$kadin == 1L], y[y$ibbs1 == r & y$kadin == 1L])
    tr <- bol[ibbs1 == r]
    satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
      region_code = r, region = bolge_adi[[r]],
      self_reported_men = 100 * e$tahmin, self_reported_men_ci_lower = 100 * e$alt, self_reported_men_ci_upper = 100 * e$ust,
      self_reported_women = 100 * k$tahmin, self_reported_women_ci_lower = 100 * k$alt, self_reported_women_ci_upper = 100 * k$ust,
      self_reported_difference = 100 * (k$tahmin - e$tahmin),
      measured_men = tr$erkek_obez, measured_women = tr$kadin_obez, measured_difference = tr$kadin_obez - tr$erkek_obez,
      interval_type = aralik_etiketi("ci"), unit = "percent", n_men = e$n, n_women = k$n)
  }
  tab <- data.table::rbindlist(satirlar)
  en <- ortalama_kume(y$obez[y$kadin == 0L], y[y$kadin == 0L])
  ek <- ortalama_kume(y$obez[y$kadin == 1L], y[y$kadin == 1L])
  tab <- data.table::rbindlist(list(tab, data.table::data.table(
    region_code = "TR", region = "Türkiye",
    self_reported_men = 100 * en$tahmin, self_reported_men_ci_lower = 100 * en$alt, self_reported_men_ci_upper = 100 * en$ust,
    self_reported_women = 100 * ek$tahmin, self_reported_women_ci_lower = 100 * ek$alt, self_reported_women_ci_upper = 100 * ek$ust,
    self_reported_difference = 100 * (ek$tahmin - en$tahmin),
    measured_men = ulus$erkek_obez, measured_women = ulus$kadin_obez, measured_difference = ulus$kadin_obez - ulus$erkek_obez,
    interval_type = aralik_etiketi("ci"), unit = "percent", n_men = en$n, n_women = ek$n)))
  tab[region_code == "TR", region := "All regions (Türkiye)"]
  tablo_ekle(kayit, "M6_regional_comparison", tab, yer = "Supplementary", n_sutunlari = c("n_men", "n_women"))
  slim <- y[, list(hane, katman, w, kadin, obez, ibbs1)]
  hedef_e <- bol$erkek_obez
  hedef_k <- bol$kadin_obez
  kod <- match(slim$ibbs1, bol$ibbs1)
  istat <- function(v) {
    grp <- (match(v$ibbs1, bol$ibbs1) - 1L) * 2L + v$kadin + 1L
    ag <- rowsum(cbind(v$w * v$obez, v$w), grp)
    pay <- rep(NA_real_, 24L)
    pay[as.integer(rownames(ag))] <- ag[, 1] / ag[, 2]
    e <- pay[seq(1L, 24L, 2L)]
    k <- pay[seq(2L, 24L, 2L)]
    c(pearson_men = stats::cor(e, hedef_e), pearson_women = stats::cor(k, hedef_k), pearson_difference = stats::cor(k - e, hedef_k - hedef_e),
      spearman_men = stats::cor(e, hedef_e, method = "spearman"), spearman_women = stats::cor(k, hedef_k, method = "spearman"),
      spearman_difference = stats::cor(k - e, hedef_k - hedef_e, method = "spearman"))
  }
  t0 <- Sys.time()
  bs <- hane_bootstrap(slim, istat, B = B, sira_yeniden = FALSE)
  durum$sure[["M6"]] <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  a <- bs$aralik
  kor <- data.table::data.table(
    comparison = c("men", "women", "women minus men", "men", "women", "women minus men"),
    method = rep(c("Pearson", "Spearman"), each = 3L), correlation = a$tahmin,
    boot_lower = a$boot_alt, boot_upper = a$boot_ust,
    boot_interval_type = "95% bootstrap interval, region-stratified household bootstrap (GYKA 2025 regional shares resampled; measured 2017 values held fixed)",
    n_regions = 12L, n_adults = nrow(y))
  tablo_ekle(kayit, "M6_regional_correlations", kor, yer = "Supplementary", n_sutunlari = "n_adults")
  nm <- c("men", "women", "diff")
  for (i in 1:6) {
    aralik_ekle(kayit, paste0("M6.", if (i <= 3) "pearson" else "spearman", ".", nm[(i - 1L) %% 3L + 1L]), a$tahmin[i], a$boot_alt[i], a$boot_ust[i],
                aralik_turu = kor$boot_interval_type[i], basamak = 2, n = nrow(y))
  }
  tr <- tab[region_code == "TR"]
  aralik_ekle(kayit, "M6.self_reported_obesity.men", tr$self_reported_men / 100, tr$self_reported_men_ci_lower / 100, tr$self_reported_men_ci_upper / 100,
              aralik_turu = aralik_etiketi("ci"), basamak = 1, yuzde = TRUE, n = tr$n_men)
  aralik_ekle(kayit, "M6.self_reported_obesity.women", tr$self_reported_women / 100, tr$self_reported_women_ci_lower / 100, tr$self_reported_women_ci_upper / 100,
              aralik_turu = aralik_etiketi("ci"), basamak = 1, yuzde = TRUE, n = tr$n_women)
  sayi_ekle(kayit, "M6.measured_obesity.men", tr$measured_men / 100, basamak = 1, yuzde = TRUE)
  sayi_ekle(kayit, "M6.measured_obesity.women", tr$measured_women / 100, basamak = 1, yuzde = TRUE)
  sayi_ekle(kayit, "M6.n_adults", nrow(y), basamak = 0, n = nrow(y))
  sayi_ekle(kayit, "M6.smallest_region_sex_cell", min(c(tab[region_code != "TR", n_men], tab[region_code != "TR", n_women])), basamak = 0)
  durum$m6_kor <- kor
  durum$m6_tab <- tab
  invisible(durum)
}

m_m7 <- function(kayit, durum) {
  sozluk <- data.table::fread(file.path(YOL$denetim, "turetilmis_degiskenler.csv"), encoding = "UTF-8")
  ts <- sozluk[dosya == "ciftler_tsa2022" & degisken %in% c("kendisi", "gorusme_bicimi", "gebelik")]
  parquet_adlari <- names(arrow::read_parquet(turetilmis_yol("ciftler_tsa2022"), as_data_frame = FALSE))
  sz <- file.path(YOL$denetim, "sozluk_tsa2022.csv")
  sozluk_adlari <- if (file.exists(sz)) data.table::fread(sz, encoding = "UTF-8")[[1]] else character(0)
  ic_adlar <- c("kendisi", "gorusme_bicimi", "gebelik")
  desen <- "VEKIL|CEVAP|YANIT|GORUSME|TELEFON|YUZYUZE|CATI|CAPI|GEBE|HAMILE|KENDISI"
  adaylar <- parquet_adlari[grepl(desen, toupper(parquet_adlari))]
  tab <- data.table::data.table(
    variable = c("respondent (answered for self or proxy)", "interview mode (face to face or telephone)", "pregnancy"),
    in_derived_dictionary_as_absent = ts$sinif[match(ic_adlar, ts$degisken)] == "Y",
    column_in_derived_couple_file = ic_adlar %in% parquet_adlari,
    n_filled = 0L,
    conclusion = "not available in TSA 2022; the check of the respondent-only repetition of the primary model cannot be built"
  )
  for (i in which(tab$column_in_derived_couple_file)) {
    x <- turetilmis_oku("ciftler_tsa2022", sutunlar = ic_adlar[i])[[1]]
    data.table::set(tab, i = i, j = "n_filled", value = sum(!is.na(x)))
  }
  tablo_ekle(kayit, "M7_tsa_respondent_check", tab, yer = "denetim")
  sayi_ekle(kayit, "M7.tsa_respondent_variable_filled", as.numeric(tab$column_in_derived_couple_file[1]), basamak = 0)
  sayi_ekle(kayit, "M7.tsa_interview_mode_variable_filled", as.numeric(tab$column_in_derived_couple_file[2]), basamak = 0)
  sayi_ekle(kayit, "M7.tsa_pregnancy_variable_filled", as.numeric(tab$column_in_derived_couple_file[3]), basamak = 0)
  durum$m7 <- list(tab = tab, adaylar = adaylar, sozluk_adlari = length(sozluk_adlari))
  invisible(durum)
}

m_ikincil_maske <- function(dt, grup_sutunlari, n_sutunu, tum_adi = "all", grup_sutunu = "income_group") {
  dt <- data.table::copy(dt)
  dt[, .gizle := FALSE]
  anahtar <- unique(dt[, grup_sutunlari, with = FALSE])
  for (i in seq_len(nrow(anahtar))) {
    secim <- Reduce(`&`, lapply(grup_sutunlari, function(s) dt[[s]] == anahtar[[s]][i]))
    alt <- which(secim & dt[[grup_sutunu]] != tum_adi)
    ust <- which(secim & dt[[grup_sutunu]] == tum_adi)
    if (length(ust) != 1L) next
    kucuk <- alt[!n_yeterli(dt[[n_sutunu]][alt])]
    if (length(kucuk) == 0L) next
    kalan <- dt[[n_sutunu]][ust] - sum(dt[[n_sutunu]][setdiff(alt, kucuk)])
    if (kalan < MIN_N) data.table::set(dt, i = ust, j = ".gizle", value = TRUE)
  }
  dt
}

m_m8_goster <- function(tab, n_cik, n_analiz) {
  g <- tablo_maskele(tab, "n_cases", c("share", "se", "ci_lower", "ci_upper"))
  g[, `:=`(n_assessed = as.character(n_assessed), n_cases = as.character(n_cases))]
  for (a in names(n_analiz)) {
    toplam <- max(tab[sample == a & income_group == "all", n_assessed])
    fark <- toplam - n_analiz[[a]]
    if (fark >= 1 && fark < MIN_N) g[sample == a, n_assessed := ""]
    d <- tab[sample == a & income_group == "all" & type == "missing or implausible"]
    if (nrow(d) == 2L && all(n_yeterli(d$n_cases)) && n_yeterli(n_cik[[a]])) {
      ortak <- sum(d$n_cases) - n_cik[[a]]
      if (ortak >= 1 && ortak < MIN_N) {
        i <- g$sample == a & g$income_group == "all" & g$n_cases != MASKE_METNI
        g[i, n_cases := "not shown"]
      }
    }
  }
  g
}

m_m8 <- function(kayit, v, durum) {
  ornek <- c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023 (both spouses aged 50+)")
  satirlar <- list()
  karsi <- list()
  for (a in names(ornek)) {
    d <- v$tam[[a]][iki_gorusme == 1L & yas18 == 1L & gelir_dolu == 1L]
    if (any(is.na(d$w) | d$w <= 0)) stop("m_m8: uygun çiftlerde geçersiz ağırlık var: ", a)
    d[, R_uygun := gelir_sirasi(gelir_es, w)]
    d[, q5_uygun := dilim_kes(R_uygun, 5L)]
    for (cins in c("wives", "husbands")) {
      on <- if (cins == "wives") "k_" else "e_"
      boy <- d[[paste0(on, "boy_cm")]]
      kilo <- d[[paste0(on, "kilo_kg")]]
      bki <- d[[paste0(on, "bki")]]
      eksik <- is.na(boy) | is.na(kilo)
      akla_degil <- !eksik & is.na(bki)
      turler <- list("missing or implausible" = eksik | akla_degil, "missing" = eksik, "implausible" = akla_degil)
      for (tn in names(turler)) {
        y <- as.numeric(turler[[tn]])
        for (q in c(as.character(1:5), "tum")) {
          secim <- if (q == "tum") rep(TRUE, nrow(d)) else d$q5_uygun == as.integer(q)
          s <- ortalama_kume(y[secim], d[secim])
          satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
            sample = ornek[[a]], sex = cins, type = tn, income_group = m_grup_adi(q),
            n_assessed = s$n, n_cases = sum(y[secim] == 1),
            share = 100 * s$tahmin, se = 100 * s$se, ci_lower = 100 * s$alt, ci_upper = 100 * s$ust,
            interval_type = s$aralik_turu, unit = "percent")
        }
      }
    }
    el_uygun <- d[, list(hane, w, gelir_es, R_uygun, k_yas, e_yas, k_egitim4, e_egitim4, analiz)]
    el_uygun[, cikarilan := as.integer(analiz == 0L)]
    n_cik <- sum(el_uygun$cikarilan)
    karsi[[a]] <- list(el = el_uygun, n_cik = n_cik, ad = ornek[[a]])
  }
  tab <- data.table::rbindlist(satirlar)
  tab <- m_ikincil_maske(tab, c("sample", "sex", "type"), "n_cases")
  tab[.gizle == TRUE, n_cases := NA_integer_]
  tab[, .gizle := NULL]
  n_cik_ad <- vapply(karsi, function(x) x$n_cik, numeric(1))
  names(n_cik_ad) <- vapply(karsi, function(x) x$ad, character(1))
  n_analiz_ad <- vapply(names(karsi), function(a) nrow(v[[a]]$veri), numeric(1))
  names(n_analiz_ad) <- names(n_cik_ad)
  goster <- m_m8_goster(tab, n_cik_ad, n_analiz_ad)
  tablo_ekle(kayit, "M8_missing_implausible_height_weight", goster, yer = "Supplementary",
             dipnot = "A count is not shown when it would make a count below 20 derivable from other counts in the tables.")
  kars_satir <- list()
  for (a in names(karsi)) {
    x <- karsi[[a]]
    if (!n_yeterli(x$n_cik)) {
      kars_satir[[a]] <- data.table::data.table(sample = x$ad, characteristic = "excluded couples (missing or implausible height and weight in either spouse)",
                                                group = "excluded", n_couples = x$n_cik)
      next
    }
    el <- x$el
    ozellik <- list(
      "household income rank among eligible couples" = el$R_uygun,
      "wife's age (years)" = el$k_yas, "husband's age (years)" = el$e_yas,
      "wife has higher education (share)" = as.numeric(el$k_egitim4 == 4L), "husband has higher education (share)" = as.numeric(el$e_egitim4 == 4L),
      "wife has primary schooling or less (share)" = as.numeric(el$k_egitim4 == 1L), "husband has primary schooling or less (share)" = as.numeric(el$e_egitim4 == 1L)
    )
    for (nm in names(ozellik)) {
      y <- ozellik[[nm]]
      yuzdeli <- grepl("share", nm)
      olcek <- if (yuzdeli) 100 else 1
      birim <- if (yuzdeli) "percent" else if (grepl("age", nm)) "years" else "income rank (0\u20131)"
      for (grp in c("excluded", "retained")) {
        secim <- if (grp == "excluded") el$cikarilan == 1L else el$cikarilan == 0L
        s <- ortalama_kume(y[secim], el[secim])
        kars_satir[[length(kars_satir) + 1L]] <- data.table::data.table(
          sample = x$ad, characteristic = nm, group = grp, estimate = olcek * s$tahmin, se = olcek * s$se,
          ci_lower = olcek * s$alt, ci_upper = olcek * s$ust, interval_type = s$aralik_turu, unit = birim,
          n_couples = s$n, n_households = s$n_hane)
      }
      mm <- model_kume(stats::as.formula(".y ~ cikarilan"), data.table::data.table(.y = y, cikarilan = el$cikarilan, w = el$w, hane = el$hane),
                       agirlik = "w", kume = "hane", rank_denetimi = FALSE)
      kk <- mm$katsayi[terim == "cikarilan"]
      kars_satir[[length(kars_satir) + 1L]] <- data.table::data.table(
        sample = x$ad, characteristic = nm, group = "excluded minus retained", estimate = olcek * kk$tahmin, se = olcek * kk$se,
        ci_lower = olcek * kk$alt, ci_upper = olcek * kk$ust, interval_type = kk$aralik_turu, unit = birim,
        n_couples = mm$n_cift, n_households = mm$n_hane)
    }
  }
  kt <- data.table::rbindlist(kars_satir, fill = TRUE)
  tablo_ekle(kayit, "M8_excluded_versus_retained_couples", kt, yer = "Supplementary", n_sutunlari = "n_couples")
  g_tum <- tab[sample == "GYKA 2025" & income_group == "all" & type == "missing or implausible"]
  for (i in seq_len(nrow(g_tum))) {
    s <- g_tum[i]
    if (is.na(s$n_cases) || !n_yeterli(s$n_cases)) next
    aralik_ekle(kayit, paste0("M8.share_missing_or_implausible.gyka.", s$sex), s$share / 100, s$ci_lower / 100, s$ci_upper / 100,
                aralik_turu = aralik_etiketi("ci"), basamak = 2, yuzde = TRUE, n = s$n_assessed)
  }
  sayi_ekle(kayit, "M8.n_couples_excluded.gyka", karsi$gyka$n_cik, basamak = 0, n = karsi$gyka$n_cik)
  durum$m8_tab <- tab
  durum$m8_kars <- kt
  invisible(durum)
}

m_figur_3c <- function(kayit, durum) {
  r <- m_rol_adlari()
  al <- function(u) u[estimand == r[["difference"]] & !is.na(estimate)][1L]
  satirlar <- list(
    list("Primary model (GYKA 2025)", "GYKA 2025", durum$a0$gyka),
    list("TYPA 2023, all couples", "TYPA 2023", durum$a0$typa_all),
    list("TYPA 2023, both spouses answered for themselves", "TYPA 2023", durum$a0$typa_respondent),
    list("Couples with a weight ending in 0 or 5 excluded", "GYKA 2025", durum$a0$gyka_no_heaped),
    list("Husband not working (indirect check)", "GYKA 2025", durum$a0$gyka_indirect_husband_not_working),
    list("Identical answers on all three food items excluded (indirect check)", "GYKA 2025", durum$a0$gyka_indirect_nonidentical_food),
    list("Households with an infant excluded", "GYKA 2025", durum$a0$gyka_no_infant)
  )
  tab <- data.table::rbindlist(lapply(seq_along(satirlar), function(i) {
    s <- al(satirlar[[i]][[3]])
    data.table::data.table(order = i, check = satirlar[[i]][[1]], survey = satirlar[[i]][[2]], beta = s$estimate, se = s$se,
                           ci_lower = s$ci_lower, ci_upper = s$ci_upper, interval_type = s$interval_type, unit = "kg/m²",
                           n_couples = s$n_couples, n_households = s$n_households, min_detectable_diff = s$min_detectable_diff)
  }))
  figur_verisi_yaz(tab, "M_fig3c_primary_slope_checks.csv")
  tablo_ekle(kayit, "M_fig3c_primary_slope_checks", tab, yer = "denetim", n_sutunlari = "n_couples")
  anahtar <- c("gyka_primary", "typa_all", "typa_respondent", "no_heaped_weight", "indirect_husband_not_working", "indirect_nonidentical_food", "no_infant")
  for (i in seq_len(nrow(tab))) {
    s <- tab[i]
    aralik_ekle(kayit, paste0("M0.fig3c_beta.", anahtar[i]), s$beta, s$ci_lower, s$ci_upper, aralik_turu = aralik_etiketi("ci"),
                basamak = 2, birim = "kg/m²", n = s$n_couples,
                ek = list(se = s$se, min_detectable_diff = s$min_detectable_diff, n_households = s$n_households))
  }
  invisible(durum)
}

m_veri <- function() {
  tam <- list(gyka = turetilmis_oku("ciftler_gyka2025"), tsa = turetilmis_oku("ciftler_tsa2022"), typa = turetilmis_oku("ciftler_typa2023"))
  beklenen <- c(gyka = 19647L, tsa = 7037L, typa = 9663L)
  v <- list(tam = tam)
  for (a in names(tam)) {
    d <- tam[[a]][analiz == 1L]
    if (nrow(d) != beklenen[[a]]) stop("m_veri: analiz örneklemi beklenen çift sayısında değil: ", a, " (", nrow(d), ")")
    if (anyNA(d$R) || anyNA(d$w) || anyNA(d$hane) || anyNA(d$katman)) stop("m_veri: analiz örnekleminde boş R, ağırlık, hane ya da katman: ", a)
    sapma <- max(abs(d$R - gelir_sirasi(d$gelir_es, d$w)))
    if (sapma >= 1e-12) stop("m_veri: saklanan R yeniden kurulan sıradan farklı: ", a, " (", signif(sapma, 3), ")")
    v[[a]] <- list(veri = d, dg = yas_dugumleri(d), dR = r_dugumleri(d$R))
  }
  g <- v$gyka$veri
  g[, `:=`(k_lkilo = log(k_kilo_kg), e_lkilo = log(e_kilo_kg), k_lboy = log(k_boy_cm), e_lboy = log(e_boy_cm))]
  v$gyka50 <- g[k_yas >= 50 & e_yas >= 50]
  v$gyka50_dg <- yas_dugumleri(v$gyka50)
  v$gyka_bebeksiz <- g[bebek_var == 0L]
  v
}

m_denetimler <- function(v, durum) {
  g <- v$gyka$veri
  satir <- function(ad, kosul, deger = "") data.table::data.table(check = ad, value = as.character(deger), passed = isTRUE(kosul))
  a0 <- durum$a0$gyka
  b <- a0[estimand == m_rol_adlari()[["difference"]]]
  w <- a0[estimand == m_rol_adlari()[["wife"]]]
  h <- a0[estimand == m_rol_adlari()[["husband"]]]
  es_esit <- abs((w$estimate - h$estimate) - b$estimate)
  tum <- list(
    satir("analysis sample sizes (GYKA, TSA, TYPA)", nrow(v$gyka$veri) == 19647L && nrow(v$tsa$veri) == 7037L && nrow(v$typa$veri) == 9663L,
          paste(nrow(v$gyka$veri), nrow(v$tsa$veri), nrow(v$typa$veri), sep = " / ")),
    satir("GYKA households", data.table::uniqueN(g$hane) == 19204L, data.table::uniqueN(g$hane)),
    satir("TYPA couples with both spouses answering for themselves", sum(v$typa$veri$ikisi_kendisi == 1L) == 7947L, sum(v$typa$veri$ikisi_kendisi == 1L)),
    satir("GYKA couples with both spouses aged 50+", nrow(v$gyka50) == 7539L, nrow(v$gyka50)),
    satir("primary model beta equals the value of the shared estimation tools (-2.921)", abs(b$estimate - (-2.921)) < 0.0015, signif(b$estimate, 7)),
    satir("wife slope minus husband slope equals beta (max gap below 1e-10)", es_esit < 1e-10, signif(es_esit, 3)),
    satir("scenario with zero shift reproduces D", durum$m3_sifir_fark < 1e-9, signif(durum$m3_sifir_fark, 3)),
    satir("constant shift leaves beta unchanged (max absolute change below 1e-10)", max(durum$m3_beta_degismez$max_abs) < 1e-10, signif(max(durum$m3_beta_degismez$max_abs), 3)),
    satir("constant shift moves the intercept by the shift (max gap below 1e-9)", max(durum$m3_beta_degismez$max_abs_intercept_gap) < 1e-9, signif(max(durum$m3_beta_degismez$max_abs_intercept_gap), 3)),
    satir("closed-form root for weight shift agrees with root finding (max gap below 1e-6)",
          all(abs(durum$m3_kokler[grepl("^kg added", scenario) & root_estimate_found == TRUE, root_estimate_zero] -
                    durum$m3_kokler[grepl("^kg added", scenario) & root_estimate_found == TRUE, closed_form_check]) < 1e-6),
          signif(max(abs(durum$m3_kokler[grepl("^kg added", scenario) & root_estimate_found == TRUE, root_estimate_zero] -
                           durum$m3_kokler[grepl("^kg added", scenario) & root_estimate_found == TRUE, closed_form_check])), 3)),
    satir("M1 bootstrap: replicates without a valid statistic", all(vapply(durum$m1_bs, function(b) all(b$aralik$na_payi == 0), logical(1))),
          paste(vapply(durum$m1_bs, function(b) max(b$aralik$na_payi), numeric(1)), collapse = " / ")),
    satir("M1 bootstrap point estimate equals the household-clustered model estimate",
          all(vapply(names(durum$m1_bs), function(k) {
            abs(durum$m1_bs[[k]]$tahmin[["beta"]] - durum$a0[[paste0("typa_", k)]][estimand == m_rol_adlari()[["difference"]], estimate]) < 1e-10
          }, logical(1))), "")
  )
  data.table::rbindlist(tum)
}

modul_M <- function(B = B_BOOTSTRAP) {
  t_bas <- Sys.time()
  kayit <- yeni_kayit("M")
  durum <- new.env(parent = emptyenv())
  durum$sure <- list()
  durum$a0 <- list()
  durum$m1_bs <- list(); durum$m1_db <- list(); durum$m1_crossover <- list(); durum$m1_n <- list()
  durum$m1_j1_q <- list(); durum$m1_j2_q <- list(); durum$m1_dq <- list()
  v <- m_veri()
  log_yaz("M: veri yüklendi (GYKA ", nrow(v$gyka$veri), ", TSA ", nrow(v$tsa$veri), ", TYPA ", nrow(v$typa$veri), " çift)")
  g <- v$gyka$veri
  dg <- v$gyka$dg
  a0 <- m_a0_satirlari(g, dg, "A0", "GYKA 2025")
  durum$a0$gyka <- a0$uzun
  bebeksiz <- m_a0_satirlari(v$gyka_bebeksiz, dg, "S7 check", "GYKA 2025, households with an infant excluded")
  durum$a0$gyka_no_infant <- bebeksiz$uzun
  sayi_ekle(kayit, "M0.n_couples.no_infant", nrow(v$gyka_bebeksiz), basamak = 0, n = nrow(v$gyka_bebeksiz))
  r <- m_rol_adlari()
  m_aralik_yaz(kayit, "M0.beta.no_infant", bebeksiz$uzun[estimand == r[["difference"]]], "kg/m²")
  log_yaz("M: A0 beta ", round(a0$uzun[estimand == r[["difference"]], estimate], 4))
  m_m1(kayit, v, B, durum)
  log_yaz("M1 bitti")
  m_m2(kayit, v, B, durum)
  m_m2_sayilar(kayit, durum)
  log_yaz("M2 bitti")
  m_m3_sabit(kayit, v, durum)
  log_yaz("M3 (i) bitti")
  m_m3_gelire_bagli(kayit, v, durum)
  log_yaz("M3 (ii) bitti")
  m_m4(kayit, v, durum)
  log_yaz("M4 bitti")
  m_m5(kayit, v, durum)
  log_yaz("M5 bitti")
  m_m6(kayit, B, durum)
  log_yaz("M6 bitti")
  m_m7(kayit, durum)
  m_m8(kayit, v, durum)
  log_yaz("M7 ve M8 bitti")
  m_figur_3c(kayit, durum)
  tablo_ekle(kayit, "M_checks", m_denetimler(v, durum), yer = "denetim")
  durum$kayit <- kayit
  durum$v_ozet <- list(n_gyka = nrow(g))
  kayit$durum <- durum
  log_yaz("M: toplam süre ", round(as.numeric(difftime(Sys.time(), t_bas, units = "secs")), 1), " sn (B = ", B, ")")
  kayit
}
