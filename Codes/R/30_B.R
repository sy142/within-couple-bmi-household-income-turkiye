B_KAYMALAR <- c(0, 0.40, 0.75, 1.0, 1.5, 2.0)

b_kayma_etiketi <- function(s) paste0("shift_", sub(".", "_", sprintf("%.2f", s), fixed = TRUE))

b_kayma_metni <- function(s) sprintf("%.2f", s)

B_TERIM_YOKSUN <- "Meal-affordability deprivation (marker)"
B_TERIM_SIRA <- "Household income rank"
B_TERIM <- c(yoksun = B_TERIM_YOKSUN, R = B_TERIM_SIRA)

b_terim_etiketi <- function(x) ifelse(x %in% names(B_TERIM), B_TERIM[x], x)

b_satir <- function(analiz, sonuc, terim, birim, tahmin, se, alt, ust, n_cift, n_hane, olcek = 1,
                    boot_alt = NA_real_, boot_ust = NA_real_) {
  t <- tahmin * olcek
  s <- se * olcek
  a <- alt * olcek
  u <- ust * olcek
  ol <- belirsizlik_olcutleri(data.table::data.table(tahmin = t, se = s, alt = a, ust = u))
  bt <- rep_len(boot_alt, length(t))
  bu <- rep_len(boot_ust, length(t))
  data.table::data.table(
    analysis = analiz, outcome = sonuc, term = b_terim_etiketi(terim), unit = birim,
    estimate = t, se = s, ci_low = a, ci_high = u, ci_type = aralik_etiketi("ci"),
    boot_low = bt * olcek, boot_high = bu * olcek,
    boot_type = ifelse(is.na(bt), NA_character_, aralik_etiketi("bootstrap")),
    mdd = ol$sek, ci_includes_zero = ol$sifir_icinde, excluded_magnitude = ol$dislanan_buyukluk,
    overturn_multiplier = ol$cevirme_etkisi, n_couples = n_cift, n_households = n_hane
  )
}

b_sayi_satiri <- function(kayit, anahtar, satir, basamak = 2, yuzde = FALSE) {
  ek <- list(se = satir$se, minimum_detectable_difference = satir$mdd,
             excluded_magnitude = satir$excluded_magnitude, overturn_multiplier = satir$overturn_multiplier,
             n_households = satir$n_households)
  if (!is.na(satir$boot_low)) {
    ek$bootstrap_lower <- satir$boot_low
    ek$bootstrap_upper <- satir$boot_high
    ek$bootstrap_interval_type <- satir$boot_type
  }
  aralik_ekle(kayit, anahtar, satir$estimate, satir$ci_low, satir$ci_high, aralik_turu = satir$ci_type,
              basamak = basamak, birim = satir$unit, n = satir$n_couples, yuzde = yuzde, ek = ek)
}

b_ortalama_satiri <- function(analiz, grup, deger, birim, y, v, fark = FALSE) {
  s <- ortalama_kume(y, v)
  ol <- if (fark) belirsizlik_olcutleri(data.table::data.table(tahmin = s$tahmin, se = s$se, alt = s$alt, ust = s$ust)) else NULL
  data.table::data.table(analysis = analiz, group = grup, measure = deger, unit = birim,
                         estimate = s$tahmin, se = s$se, ci_low = s$alt, ci_high = s$ust,
                         ci_type = s$aralik_turu,
                         mdd = if (fark) ol$sek else NA_real_,
                         ci_includes_zero = if (fark) ol$sifir_icinde else NA,
                         excluded_magnitude = if (fark) ol$dislanan_buyukluk else NA_real_,
                         overturn_multiplier = if (fark) ol$cevirme_etkisi else NA_real_,
                         n_couples = s$n, n_households = s$n_hane)
}

b_fark_ek <- function(r, fark) {
  if (!fark) return(NULL)
  list(se = r$se, minimum_detectable_difference = r$mdd, excluded_magnitude = r$excluded_magnitude,
       overturn_multiplier = r$overturn_multiplier, n_households = r$n_households)
}

b_boot_kayit <- function(kayit, onek, bs) {
  sayi_ekle(kayit, paste0(onek, ".bootstrap_B"), bs$B, basamak = 0, birim = "replicates")
  sayi_ekle(kayit, paste0(onek, ".bootstrap_B_valid_min"), min(bs$aralik$B_gecerli), basamak = 0, birim = "replicates")
  sayi_ekle(kayit, paste0(onek, ".bootstrap_strata"), bs$katman_sayisi, basamak = 0, birim = "strata")
  sayi_ekle(kayit, paste0(onek, ".bootstrap_seconds"), bs$sure_sn, basamak = 0, birim = "seconds")
}

b_es_tablosu <- function(es, terimler, analiz, adlar, birim, olcek = 1, boot = NULL) {
  satirlar <- lapply(terimler, function(tm) {
    data.table::rbindlist(lapply(c("wife", "husband", "difference"), function(s) {
      k <- es$tablo[terim == tm & sonuc == s]
      ba <- bu <- NA_real_
      if (!is.null(boot)) {
        ad <- paste0(boot$onek[[s]], "")
        ba <- boot$tablo[istatistik == ad, boot_alt]
        bu <- boot$tablo[istatistik == ad, boot_ust]
        if (length(ba) != 1L) {
          ba <- NA_real_
          bu <- NA_real_
        }
      }
      b_satir(analiz, adlar[[s]], tm, birim, k$tahmin, k$se, k$alt, k$ust, k$n_cift, k$n_hane, olcek, ba, bu)
    }))
  })
  data.table::rbindlist(satirlar)
}

b_dilim_tablosu <- function(v, grup, analiz, ad_sutun) {
  d <- v[[grup]]
  u <- sort(unique(d[!is.na(d)]))
  toplam_w <- sum(v$w)
  data.table::rbindlist(lapply(u, function(k) {
    a <- v[!is.na(d) & d == k]
    data.table::data.table(analysis = analiz, group = as.character(k),
                           n_couples = nrow(a), n_households = data.table::uniqueN(a$hane),
                           weighted_share_of_couples = sum(a$w) / toplam_w)
  }))
}

b_boot_istatistigi <- function(sp_adlar, kaymalar) {
  function(v) {
    X <- cbind(1, v$yoksun, as.matrix(v[, sp_adlar, with = FALSE]))
    Y <- cbind(bmi_diff = v$D, wife_bmi = v$k_bki, husband_bmi = v$e_bki, obesity_diff = v$D_obez,
               wife_obese = v$k_obez, husband_obese = v$e_obez,
               type_none = v$t1, type_wife_only = v$t2, type_husband_only = v$t3, type_both = v$t4)
    b <- stats::lm.wfit(X, Y, v$w)$coefficients
    cikti <- stats::setNames(as.numeric(b[2, ]), colnames(Y))
    for (s in kaymalar) {
      e <- cift_esikleri(v, s)
      i <- e$uyumsuz == 1L
      bs <- stats::lm.wfit(X[i, , drop = FALSE], e$ust_es_kadin[i], v$w[i])$coefficients[2]
      cikti[paste0("share_wife_", b_kayma_etiketi(s))] <- as.numeric(bs)
      if (s == 0) {
        y1 <- v$yoksun[i] == 1
        w <- v$w[i]
        pay <- e$ust_es_kadin[i]
        cikti["share_wife_deprived"] <- sum(w[y1] * pay[y1]) / sum(w[y1])
        cikti["share_wife_nondeprived"] <- sum(w[!y1] * pay[!y1]) / sum(w[!y1])
      }
    }
    cikti
  }
}

modul_B <- function() {
  kayit <- yeni_kayit("B")
  g <- turetilmis_oku("ciftler_gyka2025")[analiz == 1L]
  if (nrow(g) == 0L) stop("modul_B: analiz örneklemi boş.")
  g[, D_obez := k_obez - e_obez]
  for (j in 1:4) data.table::set(g, j = paste0("t", j), value = as.numeric(g$tip == j))
  g[, b2grup := 1L + yoksun + 2L * yoksul60]
  g[, ucte := dilim_kes(R, 3L)]
  dg <- yas_dugumleri(g)
  gs <- yas_spline_ekle(g, dg)
  sp_adlar <- spline_adlari(dg)
  n_cift <- nrow(g)
  n_hane <- data.table::uniqueN(g$hane)
  log_yaz("B: örneklem ", bicim_n(n_cift), " çift, ", bicim_n(n_hane), " hane, yoksun ", bicim_n(sum(g$yoksun == 1)))
  denetim <- list()
  d_ekle <- function(ad, tamam, deger = "") {
    denetim[[length(denetim) + 1L]] <<- data.table::data.table(check = ad, passed = isTRUE(tamam), value = as.character(deger))
    log_yaz(if (isTRUE(tamam)) "[TAMAM] " else "[HATA] ", ad, " ", deger)
  }
  d_ekle("rows with missing within-couple difference", sum(is.na(g$D)) == 0L, sum(is.na(g$D)))
  d_ekle("rows with missing deprivation marker", sum(is.na(g$yoksun)) == 0L, sum(is.na(g$yoksun)))

  sayi_ekle(kayit, "B0.n_couples", n_cift, basamak = 0, n = n_cift)
  sayi_ekle(kayit, "B0.n_households", n_hane, basamak = 0, n = n_hane)
  sayi_ekle(kayit, "B0.n_deprived_couples", sum(g$yoksun == 1), basamak = 0, n = sum(g$yoksun == 1))
  sayi_ekle(kayit, "B0.n_nondeprived_couples", sum(g$yoksun == 0), basamak = 0, n = sum(g$yoksun == 0))
  oran <- ortalama_kume(g$yoksun, g)
  aralik_ekle(kayit, "B0.deprived_share", oran$tahmin, oran$alt, oran$ust, aralik_turu = oran$aralik_turu,
              yuzde = TRUE, n = n_cift)

  betimsel <- data.table::rbindlist(lapply(c(nondeprived = 0L, deprived = 1L), function(k) {
    a <- g[yoksun == k]
    ad <- c("0" = "Not deprived", "1" = "Deprived")[[as.character(k)]]
    data.table::rbindlist(list(
      b_ortalama_satiri("B0", ad, "Wives with obesity", "proportion", a$k_obez, a),
      b_ortalama_satiri("B0", ad, "Husbands with obesity", "proportion", a$e_obez, a),
      b_ortalama_satiri("B0", ad, "Wives BMI", "kg/m²", a$k_bki, a),
      b_ortalama_satiri("B0", ad, "Husbands BMI", "kg/m²", a$e_bki, a),
      b_ortalama_satiri("B0", ad, "Within-couple BMI difference (wife minus husband)", "kg/m²", a$D, a, fark = TRUE)
    ))
  }))
  tablo_ekle(kayit, "B0_descriptive_levels", betimsel, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Obesity and BMI of wives and husbands by meal-affordability deprivation (marker), couples in GYKA 2025",
             dipnot = "Weighted means and proportions with 95% CI, household-clustered. Obesity is BMI of 30 kg/m² or more, from self-reported height and weight. mdd (2.8 times the standard error), ci_includes_zero, excluded_magnitude and overturn_multiplier are given for the within-couple difference rows only; the other rows are levels.")
  for (gr in c("nondeprived", "deprived")) {
    ad <- c(nondeprived = "Not deprived", deprived = "Deprived")[[gr]]
    for (kk in list(list("obese_wife", "Wives with obesity"), list("obese_husband", "Husbands with obesity"))) {
      r <- betimsel[group == ad & measure == kk[[2]]]
      aralik_ekle(kayit, paste0("B0.", kk[[1]], ".", gr), r$estimate, r$ci_low, r$ci_high, aralik_turu = r$ci_type,
                  yuzde = TRUE, n = r$n_couples)
    }
    for (kk in list(list("bmi_wife", "Wives BMI"), list("bmi_husband", "Husbands BMI"),
                    list("bmi_diff", "Within-couple BMI difference (wife minus husband)"))) {
      r <- betimsel[group == ad & measure == kk[[2]]]
      aralik_ekle(kayit, paste0("B0.", kk[[1]], ".", gr), r$estimate, r$ci_low, r$ci_high, aralik_turu = r$ci_type,
                  birim = "kg/m²", n = r$n_couples, ek = b_fark_ek(r, kk[[1]] == "bmi_diff"))
    }
  }

  es_bmi <- es_egimleri(gs, "yoksun", dg, "k_bki", "e_bki")
  es_ob <- es_egimleri(gs, "yoksun", dg, "k_obez", "e_obez")
  d_ekle("BMI: wife contrast minus husband contrast equals difference contrast (max abs gap)", es_bmi$esitlik_sapmasi_max < 1e-10,
         formatC(es_bmi$esitlik_sapmasi_max, format = "e", digits = 2))
  d_ekle("obesity: wife contrast minus husband contrast equals difference contrast (max abs gap)", es_ob$esitlik_sapmasi_max < 1e-10,
         formatC(es_ob$esitlik_sapmasi_max, format = "e", digits = 2))
  m_d <- esas_model(gs, dg, "D", "yoksun")
  m_d_survey <- esas_model(gs, dg, "D", "yoksun", yontem = "survey")
  k_d <- katsayi_al(m_d, "yoksun")
  d_ekle("difference contrast: es_egimleri equals primary-form model", abs(es_bmi$tablo[terim == "yoksun" & sonuc == "difference", tahmin] - k_d$tahmin) < 1e-10,
         formatC(es_bmi$tablo[terim == "yoksun" & sonuc == "difference", tahmin] - k_d$tahmin, format = "e", digits = 2))
  d_ekle("difference contrast: hand-built and survey::svyglm standard errors agree", abs(katsayi_al(m_d_survey, "yoksun")$se - k_d$se) < 1e-9,
         formatC(katsayi_al(m_d_survey, "yoksun")$se - k_d$se, format = "e", digits = 2))
  d_ekle("design matrix full rank", m_d$rank == length(m_d$b), paste0(m_d$rank, "/", length(m_d$b)))
  yd <- yigilmis_dogrula(gs, "yoksun", dg, "k_bki", "e_bki", es = es_bmi)
  d_ekle("stacked data (one stratum per couple) reproduces the difference contrast", abs(yd$sapma_tahmin) < 1e-10 && abs(yd$sapma_se) < 1e-10,
         formatC(yd$sapma_tahmin, format = "e", digits = 2))
  sayi_ekle(kayit, "B0.equality_gap", es_bmi$esitlik_sapmasi_max, basamak = 2)

  tip_ad <- c(t1 = "Neither spouse with obesity", t2 = "Only the wife with obesity",
              t3 = "Only the husband with obesity", t4 = "Both spouses with obesity")
  tip_anahtar <- c(t1 = "type_none", t2 = "type_wife_only", t3 = "type_husband_only", t4 = "type_both")
  tip_modeller <- lapply(c("t1", "t2", "t3", "t4"), function(a) esas_model(gs, dg, a, "yoksun"))
  names(tip_modeller) <- c("t1", "t2", "t3", "t4")

  log_yaz("B0 bootstrap başlıyor (B = ", B_BOOTSTRAP, ")")
  gb <- gs[, c("hane", "cift", "katman", "w", "yoksun", "D", "k_bki", "e_bki", "k_obez", "e_obez", "D_obez",
               "t1", "t2", "t3", "t4", sp_adlar), with = FALSE]
  bs <- hane_bootstrap(gb, b_boot_istatistigi(sp_adlar, B_KAYMALAR), B = B_BOOTSTRAP, sira_yeniden = FALSE,
                       ilerleme = 500L)
  d_ekle("bootstrap point estimate equals primary-form model", abs(bs$tahmin[["bmi_diff"]] - k_d$tahmin) < 1e-10,
         formatC(bs$tahmin[["bmi_diff"]] - k_d$tahmin, format = "e", digits = 2))
  d_ekle("bootstrap strata", bs$katman_sayisi >= 2L, bs$katman_sayisi)
  d_ekle("bootstrap standard error over household-clustered standard error (BMI difference)",
         bs$aralik[istatistik == "bmi_diff", bootstrap_se] / k_d$se > 0.7 && bs$aralik[istatistik == "bmi_diff", bootstrap_se] / k_d$se < 1.4,
         sprintf("%.3f", bs$aralik[istatistik == "bmi_diff", bootstrap_se] / k_d$se))
  log_yaz("B0 bootstrap bitti, ", round(bs$sure_sn), " sn")
  ba <- function(ad) bs$aralik[istatistik == ad]

  boot_bmi <- list(onek = c(wife = "wife_bmi", husband = "husband_bmi", difference = "bmi_diff"), tablo = bs$aralik)
  boot_ob <- list(onek = c(wife = "wife_obese", husband = "husband_obese", difference = "obesity_diff"), tablo = bs$aralik)
  tab_bmi <- b_es_tablosu(es_bmi, "yoksun", "B0",
                          c(wife = "Wives BMI", husband = "Husbands BMI", difference = "Within-couple BMI difference (wife minus husband)"),
                          "kg/m²", 1, boot_bmi)
  tab_ob <- b_es_tablosu(es_ob, "yoksun", "B0",
                         c(wife = "Wives with obesity", husband = "Husbands with obesity",
                           difference = "Within-couple obesity difference (wife minus husband)"),
                         "percentage points", 100, boot_ob)
  tab_tip <- data.table::rbindlist(lapply(names(tip_modeller), function(a) {
    k <- katsayi_al(tip_modeller[[a]], "yoksun")
    x <- ba(tip_anahtar[[a]])
    b_satir("B0", tip_ad[[a]], "yoksun", "percentage points", k$tahmin, k$se, k$alt, k$ust, k$n_cift, k$n_hane, 100,
            x$boot_alt, x$boot_ust)
  }))

  paylar <- data.table::rbindlist(lapply(B_KAYMALAR, function(s) {
    p <- obez_es_kadin_payi(g, kaydirma = s, grup = "yoksun")
    p[, shift_kgm2 := s]
    p
  }))
  lpm <- lapply(B_KAYMALAR, function(s) obez_es_kadin_lpm(gs, dg, kaydirma = s, maruziyet = "yoksun"))
  tab_pay <- data.table::rbindlist(lapply(seq_along(B_KAYMALAR), function(j) {
    s <- B_KAYMALAR[j]
    k <- lpm[[j]]$katsayi
    x <- ba(paste0("share_wife_", b_kayma_etiketi(s)))
    r <- b_satir("B0", "Share of discordant couples in which the wife is the spouse with obesity", "yoksun",
                 "percentage points", k$tahmin, k$se, k$alt, k$ust, k$n_cift, k$n_hane, 100, x$boot_alt, x$boot_ust)
    r[, shift_kgm2 := s]
    r
  }))
  d_ekle("discordant couples: share model equals bootstrap point estimate (shift 0)",
         abs(lpm[[1]]$katsayi$tahmin - bs$tahmin[["share_wife_shift_0_00"]]) < 1e-10,
         formatC(lpm[[1]]$katsayi$tahmin - bs$tahmin[["share_wife_shift_0_00"]], format = "e", digits = 2))
  d_ekle("discordant couples at shift 0 equal the sample count in the data file", lpm[[1]]$model$n_cift == sum(g$uyumsuz == 1L),
         lpm[[1]]$model$n_cift)

  tablo_ekle(kayit, "B0_table2_deprivation_contrast",
             data.table::rbindlist(list(tab_bmi[, .SD], tab_ob[, .SD])), "Supplementary", n_sutunlari = "n_couples",
             baslik = "Meal-affordability deprivation (marker) contrast in BMI and obesity of wives and husbands, and the within-couple difference, GYKA 2025",
             dipnot = "Linear model of each outcome on the marker with natural cubic splines of both spouses' ages (4 df each), weighted by the household weight. The contrast for the within-couple difference equals the wife's contrast minus the husband's contrast. Obesity contrasts are linear probability model coefficients in percentage points. 95% CI, household-clustered, and 95% bootstrap interval, region-stratified household bootstrap (B = 2000), are shown in separate columns. mdd is 2.8 times the standard error.")
  tablo_ekle(kayit, "B0_couple_types_contrast", tab_tip, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Meal-affordability deprivation (marker) contrast in the proportion of couple types, GYKA 2025",
             dipnot = "Linear probability model coefficients, percentage points, age splines of both spouses.")

  sh <- merge(paylar[, list(shift_kgm2, group = grup, n_couples = n_cift, n_discordant = n_uyumsuz, n_households = n_hane,
                            share_wife = pay, share_se = se, share_ci_low = alt, share_ci_high = ust, share_ci_type = aralik_turu)],
              data.table::data.table(group = c("0", "1", "tum"), grup_ad = c("Not deprived", "Deprived", "All couples")),
              by = "group")
  sh[, group := grup_ad]
  sh[, grup_ad := NULL]
  data.table::setorder(sh, shift_kgm2)
  sh[, group := factor(group, levels = c("Not deprived", "Deprived", "All couples"))]
  data.table::setorder(sh, shift_kgm2, group)
  sh[, group := as.character(group)]
  tablo_ekle(kayit, "B0_share_wife_shift_scenarios", sh, "Supplementary", n_sutunlari = c("n_couples", "n_discordant"),
             baslik = "Share of discordant couples in which the wife is the spouse with obesity, by meal-affordability deprivation (marker) and by constant reporting shift added to wives' BMI",
             dipnot = "Discordant couples: only one spouse with obesity (BMI of 30 kg/m² or more after the shift). shift_kgm2 is the constant added to wives' BMI (kg/m²); 0 is the data as reported. 95% CI, household-clustered.")
  tab_pay_t <- data.table::copy(tab_pay)
  tablo_ekle(kayit, "B0_share_wife_contrast_shift_scenarios", tab_pay_t, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Contrast of the share of discordant couples in which the wife is the spouse with obesity, meal-affordability deprivation (marker), by constant reporting shift added to wives' BMI",
             dipnot = "Linear probability model among discordant couples on the marker and age splines of both spouses, percentage points; n_couples is the number of discordant couples at that shift. 95% CI, household-clustered; 95% bootstrap interval, region-stratified household bootstrap (B = 2000).")

  for (nm in names(tip_modeller)) {
    r <- tab_tip[outcome == tip_ad[[nm]]]
    b_sayi_satiri(kayit, paste0("B0.", tip_anahtar[[nm]], ".delta"), r)
  }
  b_sayi_satiri(kayit, "B0.delta", tab_bmi[outcome == "Within-couple BMI difference (wife minus husband)"])
  b_sayi_satiri(kayit, "B0.delta_wife", tab_bmi[outcome == "Wives BMI"])
  b_sayi_satiri(kayit, "B0.delta_husband", tab_bmi[outcome == "Husbands BMI"])
  b_sayi_satiri(kayit, "B0.obesity_diff.delta", tab_ob[outcome == "Within-couple obesity difference (wife minus husband)"])
  b_sayi_satiri(kayit, "B0.obesity_wife.delta", tab_ob[outcome == "Wives with obesity"])
  b_sayi_satiri(kayit, "B0.obesity_husband.delta", tab_ob[outcome == "Husbands with obesity"])
  for (j in seq_along(B_KAYMALAR)) {
    e <- b_kayma_etiketi(B_KAYMALAR[j])
    b_sayi_satiri(kayit, paste0("B0.share_wife.delta.", e), tab_pay[j])
    for (gr in c("0", "1")) {
      p <- paylar[shift_kgm2 == B_KAYMALAR[j] & grup == gr]
      aralik_ekle(kayit, paste0("B0.share_wife.", c("0" = "nondeprived", "1" = "deprived")[[gr]], ".", e),
                  p$pay, p$alt, p$ust, aralik_turu = p$aralik_turu, yuzde = TRUE, n = p$n_uyumsuz)
    }
  }
  for (st in c("share_wife_deprived", "share_wife_nondeprived")) {
    x <- ba(st)
    gr <- sub("share_wife_", "", st)
    p0 <- paylar[shift_kgm2 == 0 & grup == c(deprived = "1", nondeprived = "0")[[gr]]]
    aralik_ekle(kayit, paste0("B0.share_wife_bootstrap.", gr, ".shift_0_00"), x$tahmin, x$boot_alt, x$boot_ust,
                aralik_turu = x$aralik_turu, yuzde = TRUE, n = p0$n_uyumsuz,
                ek = list(bootstrap_se = x$bootstrap_se, bootstrap_B = x$B, bootstrap_B_valid = x$B_gecerli))
  }
  b_boot_kayit(kayit, "B0", bs)

  dec_gruplar <- c(as.list(1:8), list(9:10))
  dec_ad <- c(as.character(1:8), paste0(9, ENDASH, 10))
  dec_anahtar <- c(as.character(1:8), "9_10")
  dec <- data.table::rbindlist(lapply(seq_along(dec_gruplar), function(j) {
    a <- g[q10 %in% dec_gruplar[[j]]]
    p <- ortalama_kume(a$yoksun, a)
    dep <- g[yoksun == 1L]
    sh_k <- ortalama_kume(as.numeric(dep$q10 %in% dec_gruplar[[j]]), dep)
    data.table::data.table(income_decile = dec_ad[j], n_couples = nrow(a), n_deprived = sum(a$yoksun == 1L),
                           weighted_share_of_couples = sum(a$w) / sum(g$w),
                           deprived_proportion = p$tahmin, deprived_proportion_ci_low = p$alt, deprived_proportion_ci_high = p$ust,
                           share_of_deprived_couples = sh_k$tahmin, share_of_deprived_ci_low = sh_k$alt,
                           share_of_deprived_ci_high = sh_k$ust, ci_type = p$aralik_turu)
  }))
  d_ekle("deprived couples in the decile table add up to the total", sum(dec$n_deprived) == sum(g$yoksun == 1L), sum(dec$n_deprived))
  tablo_ekle(kayit, "B0_deprived_by_income_decile", dec, "Supplementary", n_sutunlari = c("n_couples", "n_deprived"),
             baslik = "Distribution of couples with meal-affordability deprivation (marker) over household income deciles, GYKA 2025",
             dipnot = "Income deciles are cut from the weighted household income rank (0 poorest, 1 richest) of couples; deciles are descriptive and not of equal weighted size because of tied incomes. The two richest deciles are combined because the marker is rare there. deprived_proportion is the proportion of couples in the group with the marker; share_of_deprived_couples is the proportion of all couples with the marker that falls in the group. 95% CI, household-clustered.")
  for (j in seq_along(dec_gruplar)) {
    r <- dec[j]
    aralik_ekle(kayit, paste0("B0.deprived_share_of_deprived.d", dec_anahtar[j]), r$share_of_deprived_couples, r$share_of_deprived_ci_low,
                r$share_of_deprived_ci_high, aralik_turu = r$ci_type, yuzde = TRUE, n = pay_n_alani(r$n_deprived))
    aralik_ekle(kayit, paste0("B0.deprived_proportion.d", dec_anahtar[j]), r$deprived_proportion, r$deprived_proportion_ci_low,
                r$deprived_proportion_ci_high, aralik_turu = r$ci_type, yuzde = TRUE, n = r$n_couples)
  }

  log_yaz("B1 başlıyor")
  ucte_ad <- c("1" = "Lowest income third", "2" = "Middle income third", "3" = "Highest income third")
  b1_ucte <- data.table::rbindlist(lapply(1:3, function(k) {
    a <- gs[ucte == k]
    es <- es_egimleri(a, "yoksun", dg, "k_bki", "e_bki")
    d_ekle(paste0("B1 third ", k, ": wife minus husband contrast equals difference contrast"), es$esitlik_sapmasi_max < 1e-10,
           formatC(es$esitlik_sapmasi_max, format = "e", digits = 2))
    t <- b_es_tablosu(es, "yoksun", "B1",
                      c(wife = "Wives BMI", husband = "Husbands BMI", difference = "Within-couple BMI difference (wife minus husband)"),
                      "kg/m²", 1)
    t[, income_third := ucte_ad[[as.character(k)]]]
    t[, n_deprived := sum(a$yoksun == 1L)]
    t[, n_not_deprived := sum(a$yoksun == 0L)]
    t
  }))
  data.table::setcolorder(b1_ucte, c("analysis", "income_third"))
  tablo_ekle(kayit, "B1_contrast_within_income_thirds", b1_ucte, "Supplementary",
             n_sutunlari = c("n_couples", "n_deprived", "n_not_deprived"),
             baslik = "Meal-affordability deprivation (marker) contrast in BMI within household income thirds, GYKA 2025",
             dipnot = "Three separate linear models, one per third of the household income rank (cut points 1/3 and 2/3 of the rank of couples), each with natural cubic splines of both spouses' ages (knots of the full analytic sample). 95% CI, household-clustered.")
  for (k in 1:3) {
    a <- b1_ucte[income_third == ucte_ad[[as.character(k)]]]
    b_sayi_satiri(kayit, paste0("B1.third", k, ".delta"), a[outcome == "Within-couple BMI difference (wife minus husband)"])
    b_sayi_satiri(kayit, paste0("B1.third", k, ".delta_wife"), a[outcome == "Wives BMI"])
    b_sayi_satiri(kayit, paste0("B1.third", k, ".delta_husband"), a[outcome == "Husbands BMI"])
    sayi_ekle(kayit, paste0("B1.third", k, ".n_deprived"), a$n_deprived[1], basamak = 0, n = a$n_deprived[1])
  }
  b1_dilim <- b_dilim_tablosu(g, "ucte", "B1", "income_third")
  b1_dilim[, income_third := ucte_ad[group]]
  b1_dilim[, group := NULL]
  data.table::setcolorder(b1_dilim, c("analysis", "income_third"))
  tablo_ekle(kayit, "B1_income_third_sizes", b1_dilim, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Couples and weighted share by household income third, GYKA 2025",
             dipnot = "Thirds of the weighted household income rank of couples; unequal weighted shares arise from tied incomes.")

  ortak_ek <- list(joint = NULL,
                   joint_region_schooling = c("factor(ibbs1)", "factor(k_egitim4)", "factor(e_egitim4)"))
  b1_ortak <- data.table::rbindlist(lapply(names(ortak_ek), function(ad) {
    es <- es_egimleri(gs, c("yoksun", "R"), dg, "k_bki", "e_bki", ek_terimler = ortak_ek[[ad]])
    d_ekle(paste0("B1 ", ad, ": wife minus husband equals difference (max abs gap)"), es$esitlik_sapmasi_max < 1e-10,
           formatC(es$esitlik_sapmasi_max, format = "e", digits = 2))
    model_adi <- c(joint = "Marker and income rank in the same model",
                   joint_region_schooling = "Marker and income rank in the same model, with region indicators and both spouses' schooling")[[ad]]
    t <- b_es_tablosu(es, c("yoksun", "R"), "B1",
                      c(wife = "Wives BMI", husband = "Husbands BMI", difference = "Within-couple BMI difference (wife minus husband)"),
                      "kg/m²", 1)
    t[, model := model_adi]
    t[, model_code := ad]
    t[, role := ifelse(term == B_TERIM_YOKSUN, "Added-information check of the marker", "Income rank coefficient")]
    t
  }))
  data.table::setcolorder(b1_ortak, c("analysis", "model", "model_code", "role"))
  tablo_ekle(kayit, "B1_marker_and_income_rank_same_model", b1_ortak, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Meal-affordability deprivation (marker) and household income rank in the same model, BMI of wives and husbands and the within-couple difference, GYKA 2025",
             dipnot = "The marker coefficient in this table answers only whether the marker is associated with BMI beyond the income rank. Linear models with natural cubic splines of both spouses' ages; the second model adds region indicators and both spouses' schooling in four levels. The income rank coefficient is per full range of the rank (richest versus poorest household). 95% CI, household-clustered.")
  for (ad in names(ortak_ek)) {
    pre <- if (ad == "joint") "B1.joint" else "B1.joint_schooling"
    a <- b1_ortak[model_code == ad]
    b_sayi_satiri(kayit, paste0(pre, ".delta"), a[term == B_TERIM_YOKSUN & outcome == "Within-couple BMI difference (wife minus husband)"])
    b_sayi_satiri(kayit, paste0(pre, ".delta_wife"), a[term == B_TERIM_YOKSUN & outcome == "Wives BMI"])
    b_sayi_satiri(kayit, paste0(pre, ".delta_husband"), a[term == B_TERIM_YOKSUN & outcome == "Husbands BMI"])
    b_sayi_satiri(kayit, paste0(pre, ".rank_difference"), a[term == B_TERIM_SIRA & outcome == "Within-couple BMI difference (wife minus husband)"])
    b_sayi_satiri(kayit, paste0(pre, ".rank_wife"), a[term == B_TERIM_SIRA & outcome == "Wives BMI"])
    b_sayi_satiri(kayit, paste0(pre, ".rank_husband"), a[term == B_TERIM_SIRA & outcome == "Husbands BMI"])
  }

  log_yaz("B2 başlıyor")
  grup_ad <- c("1" = "Not income-poor, not deprived", "2" = "Not income-poor, deprived",
               "3" = "Income-poor, not deprived", "4" = "Income-poor, deprived")
  grup_anahtar <- c("1" = "nopoor_nodep", "2" = "nopoor_dep", "3" = "poor_nodep", "4" = "poor_dep")
  paylar_b2 <- data.table::rbindlist(lapply(B_KAYMALAR, function(s) {
    p <- obez_es_kadin_payi(g, kaydirma = s, grup = "b2grup")
    p[, shift_kgm2 := s]
    p
  }))
  b2_duzey <- data.table::rbindlist(lapply(names(grup_ad), function(k) {
    a <- g[b2grup == as.integer(k)]
    data.table::rbindlist(list(
      b_ortalama_satiri("B2", grup_ad[[k]], "Wives BMI", "kg/m²", a$k_bki, a),
      b_ortalama_satiri("B2", grup_ad[[k]], "Husbands BMI", "kg/m²", a$e_bki, a),
      b_ortalama_satiri("B2", grup_ad[[k]], "Wives with obesity", "proportion", a$k_obez, a),
      b_ortalama_satiri("B2", grup_ad[[k]], "Husbands with obesity", "proportion", a$e_obez, a),
      b_ortalama_satiri("B2", grup_ad[[k]], "Within-couple BMI difference (wife minus husband)", "kg/m²", a$D, a, fark = TRUE)
    ))
  }))
  tablo_ekle(kayit, "B2_four_groups_levels", b2_duzey, "Supplementary", n_sutunlari = "n_couples",
             baslik = "BMI and obesity of wives and husbands by income poverty and meal-affordability deprivation (marker), GYKA 2025",
             dipnot = "Income-poor: equivalized household income below 60% of the weighted median. Weighted means and proportions, 95% CI, household-clustered; not adjusted for age. mdd (2.8 times the standard error), ci_includes_zero, excluded_magnitude and overturn_multiplier are given for the within-couple difference rows only; the other rows are levels.")
  sh2 <- paylar_b2[, list(shift_kgm2, group_code = grup, n_couples = n_cift, n_discordant = n_uyumsuz, n_households = n_hane,
                          share_wife = pay, share_se = se, share_ci_low = alt, share_ci_high = ust, share_ci_type = aralik_turu)]
  sh2[, group := ifelse(group_code == "tum", "All couples", grup_ad[group_code])]
  sh2[, group_code := NULL]
  sh2 <- sh2[, c("shift_kgm2", "group", setdiff(names(sh2), c("shift_kgm2", "group"))), with = FALSE]
  tablo_ekle(kayit, "B2_four_groups_share_wife_shift_scenarios", sh2, "Supplementary", n_sutunlari = c("n_couples", "n_discordant"),
             baslik = "Share of discordant couples in which the wife is the spouse with obesity by income poverty and meal-affordability deprivation (marker), by constant reporting shift added to wives' BMI",
             dipnot = "Discordant couples: only one spouse with obesity after the shift; shift_kgm2 is the constant added to wives' BMI (kg/m²) and 0 is the data as reported. 95% CI, household-clustered.")
  g2 <- data.table::copy(gs)
  for (j in 2:4) data.table::set(g2, j = paste0("grp", j), value = as.numeric(g2$b2grup == j))
  es_b2 <- es_egimleri(g2, c("grp2", "grp3", "grp4"), dg, "k_bki", "e_bki")
  d_ekle("B2: wife minus husband equals difference (max abs gap)", es_b2$esitlik_sapmasi_max < 1e-10,
         formatC(es_b2$esitlik_sapmasi_max, format = "e", digits = 2))
  b2_kars <- data.table::rbindlist(lapply(2:4, function(j) {
    t <- b_es_tablosu(es_b2, paste0("grp", j), "B2",
                      c(wife = "Wives BMI", husband = "Husbands BMI", difference = "Within-couple BMI difference (wife minus husband)"),
                      "kg/m²", 1)
    t[, group := grup_ad[[as.character(j)]]]
    t[, reference_group := grup_ad[["1"]]]
    t
  }))
  b2_kars[, term := NULL]
  data.table::setcolorder(b2_kars, c("analysis", "group", "reference_group"))
  tablo_ekle(kayit, "B2_contrast_with_reference_group", b2_kars, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Differences in BMI of wives and husbands and in the within-couple difference from couples who are neither income-poor nor deprived, GYKA 2025",
             dipnot = "One linear model per outcome with indicators of the three other groups and natural cubic splines of both spouses' ages, weighted by the household weight. 95% CI, household-clustered.")
  for (k in names(grup_ad)) {
    ak <- grup_anahtar[[k]]
    a <- g[b2grup == as.integer(k)]
    sayi_ekle(kayit, paste0("B2.", ak, ".n_couples"), nrow(a), basamak = 0, n = nrow(a))
    for (m in list(list("bmi_wife", "Wives BMI", "kg/m²", FALSE), list("bmi_husband", "Husbands BMI", "kg/m²", FALSE),
                   list("obese_wife", "Wives with obesity", "proportion", TRUE),
                   list("obese_husband", "Husbands with obesity", "proportion", TRUE),
                   list("bmi_diff", "Within-couple BMI difference (wife minus husband)", "kg/m²", FALSE))) {
      r <- b2_duzey[group == grup_ad[[k]] & measure == m[[2]]]
      aralik_ekle(kayit, paste0("B2.", ak, ".", m[[1]]), r$estimate, r$ci_low, r$ci_high, aralik_turu = r$ci_type,
                  birim = if (m[[4]]) NULL else m[[3]], yuzde = m[[4]], n = r$n_couples,
                  ek = b_fark_ek(r, m[[1]] == "bmi_diff"))
    }
    for (s in B_KAYMALAR) {
      p <- paylar_b2[shift_kgm2 == s & grup == k]
      aralik_ekle(kayit, paste0("B2.", ak, ".share_wife.", b_kayma_etiketi(s)), p$pay, p$alt, p$ust,
                  aralik_turu = p$aralik_turu, yuzde = TRUE, n = p$n_uyumsuz)
    }
    if (k != "1") {
      b_sayi_satiri(kayit, paste0("B2.", ak, ".diff_contrast"),
                    b2_kars[group == grup_ad[[k]] & outcome == "Within-couple BMI difference (wife minus husband)"])
    }
  }

  denetim_tablosu <- data.table::rbindlist(denetim)
  tablo_ekle(kayit, "B_internal_checks", denetim_tablosu, "denetim",
             baslik = "Internal checks of the deprivation marker analyses")
  if (any(!denetim_tablosu$passed)) stop("modul_B: iç denetim başarısız: ", paste(denetim_tablosu[passed == FALSE, check], collapse = "; "))
  kayit
}
