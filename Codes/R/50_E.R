e_anket_kodlari <- function() c(gyka = "gyka2025", tsa = "tsa2022", typa = "typa2023")

e_anket_adi <- function(kod) {
  c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023")[[kod]]
}

e_oku <- function(ad) {
  d <- turetilmis_oku(paste0("ciftler_", ad))
  d <- d[analiz == 1L]
  d[]
}

e_etiket_terim <- function(terim) {
  harita <- c(
    R = "Household income rank",
    yoksun = "Meal-affordability deprivation (marker)",
    own_lowsec = "Own schooling: lower secondary (reference: primary school or less)",
    own_upsec = "Own schooling: upper secondary (reference: primary school or less)",
    own_higher = "Own schooling: higher education (reference: primary school or less)",
    sp_lowsec = "Spouse's schooling: lower secondary (reference: primary school or less)",
    sp_upsec = "Spouse's schooling: upper secondary (reference: primary school or less)",
    sp_higher = "Spouse's schooling: higher education (reference: primary school or less)",
    own_edu_trend = paste0("Own schooling, per level (levels 1", ENDASH, "4)"),
    sp_edu_trend = paste0("Spouse's schooling, per level (levels 1", ENDASH, "4)"),
    own_labor_rank = "Own labor-income rank",
    sp_labor_rank = "Spouse's labor-income rank",
    remaining_rank = "Remaining household income rank",
    own_labor_any = "Own labor income present (reference: absent)",
    sp_labor_any = "Spouse's labor income present (reference: absent)",
    cocuk_var = "Household with members younger than 18 years",
    R_cocuk = paste0("Household income rank ", CARPI, " household with members younger than 18 years"),
    yoksun_cocuk = paste0("Meal-affordability deprivation ", CARPI, " household with members younger than 18 years")
  )
  ifelse(terim %in% names(harita), unname(harita[terim]), terim)
}

e_satirlar <- function(model, terimler) {
  k <- katsayi_al(model, terimler)
  data.table::data.table(
    term = k$terim, term_label = e_etiket_terim(k$terim),
    estimate = k$tahmin, se = k$se, ci_lower = k$alt, ci_upper = k$ust, ci_type = k$aralik_turu,
    mdd = k$sek, deff_overturn = k$cevirme_etkisi, excluded_magnitude = k$dislanan_buyukluk,
    n_couples = k$n_cift, n_households = k$n_hane
  )
}

e_sayilar_yaz <- function(kayit, t, anahtar, birim = "kg/m\u00b2") {
  if (length(anahtar) != nrow(t)) stop("e_sayilar_yaz: anahtar sayısı satır sayısına eşit olmalı.")
  hucre_var <- "n_min_cell" %in% names(t)
  for (i in seq_len(nrow(t))) {
    n_kullan <- if (hucre_var && t$n_min_cell[i] < MIN_N) t$n_min_cell[i] else t$n_couples[i]
    ek <- list(se = t$se[i], mdd = t$mdd[i], deff_overturn = t$deff_overturn[i],
               excluded_magnitude = t$excluded_magnitude[i], n_households = t$n_households[i])
    if (hucre_var) ek$n_min_cell <- t$n_min_cell[i]
    aralik_ekle(kayit, anahtar[i], t$estimate[i], t$ci_lower[i], t$ci_upper[i], aralik_turu = t$ci_type[i],
                basamak = 2, birim = birim, n = n_kullan, ek = ek)
  }
  invisible(kayit)
}

e_es_veri <- function(d, es, dugumler) {
  on <- if (es == "wives") "k" else "e"
  sp <- if (es == "wives") "e" else "k"
  v <- data.table::data.table(hane = d$hane, w = d$w, R = d$R, y = d[[paste0(on, "_bki")]],
                              own_yas = d[[paste0(on, "_yas")]])
  ed_o <- d[[paste0(on, "_egitim4")]]
  ed_s <- d[[paste0(sp, "_egitim4")]]
  data.table::set(v, j = "own_lowsec", value = as.integer(ed_o == 2L))
  data.table::set(v, j = "own_upsec", value = as.integer(ed_o == 3L))
  data.table::set(v, j = "own_higher", value = as.integer(ed_o == 4L))
  data.table::set(v, j = "sp_lowsec", value = as.integer(ed_s == 2L))
  data.table::set(v, j = "sp_upsec", value = as.integer(ed_s == 3L))
  data.table::set(v, j = "sp_higher", value = as.integer(ed_s == 4L))
  data.table::set(v, j = "own_edu_trend", value = as.numeric(ed_o))
  data.table::set(v, j = "sp_edu_trend", value = as.numeric(ed_s))
  if (all(c("k_emek_r", "e_emek_r", "kalan_r") %in% names(d))) {
    data.table::set(v, j = "own_labor_rank", value = d[[paste0(on, "_emek_r")]])
    data.table::set(v, j = "sp_labor_rank", value = d[[paste0(sp, "_emek_r")]])
    data.table::set(v, j = "remaining_rank", value = d$kalan_r)
    data.table::set(v, j = "own_labor_any", value = as.integer(d[[paste0(on, "_emek_var")]]))
    data.table::set(v, j = "sp_labor_any", value = as.integer(d[[paste0(sp, "_emek_var")]]))
  }
  dg_own <- list(own_yas = dugumler[[paste0(on, "_yas")]])
  v <- yas_spline_ekle(v, dg_own, kopya = FALSE)
  attr(v, "dg_own") <- dg_own
  v
}

e_uydur <- function(v, terimler) {
  dg_own <- attr(v, "dg_own")
  formul <- paste("y ~", paste(c(terimler, spline_adlari(dg_own)), collapse = " + "))
  model_kume(formul, v)
}

e_dipnot_belirsizlik <- function() {
  paste0("ci_lower and ci_upper: limits of the 95% CI, household-clustered (interval type in ci_type). mdd: minimum detectable difference (2.8 \u00d7 SE). ",
         "deff_overturn: factor by which the variance would have to be multiplied for the interval to reach zero (given only when the interval excludes zero). ",
         "excluded_magnitude: larger absolute interval limit (given only when the interval includes zero).")
}

e_deger_sutunlari <- function() c("estimate", "se", "ci_lower", "ci_upper", "mdd", "deff_overturn", "excluded_magnitude")

e_denetim_ekle <- function(kayit, ad, deger, esik = 1e-9) {
  kayit$e_denetim <- c(kayit$e_denetim, list(data.table::data.table(check = ad, passed = is.finite(deger) && deger < esik, value = deger)))
  invisible(kayit)
}

e_isaretli_sayi <- function(x, basamak) {
  s <- bicim_sayi(x, basamak)
  ifelse(!is.na(x) & x < 0 & !startsWith(s, EKSI), paste0(EKSI, s), s)
}

e_aralik_isareti_duzelt <- function(kayit) {
  duzeltilen <- 0L
  for (a in names(kayit$sayilar)) {
    s <- kayit$sayilar[[a]]
    if (is.null(s$lower) || is.null(s$upper) || !is.null(s$estimate_percent)) next
    if (!(s$lower < 0 || s$upper < 0)) next
    basamak <- nchar(sub("^[^.]*\\.?", "", s$rounded_estimate))
    a_s <- e_isaretli_sayi(s$lower, basamak)
    u_s <- e_isaretli_sayi(s$upper, basamak)
    ayrac <- if (startsWith(a_s, EKSI) || startsWith(u_s, EKSI)) " to " else ENDASH
    yeni <- paste0(a_s, ayrac, u_s)
    if (identical(yeni, s$rounded_interval)) next
    s$rounded_interval <- yeni
    s$rounded <- paste0(s$rounded_estimate, " (", yeni, ")")
    kayit$sayilar[[a]] <- s
    duzeltilen <- duzeltilen + 1L
  }
  duzeltilen
}

e_sonuc_adi <- function(x) {
  haritalama <- c(wife = "wives", husband = "husbands", difference = "difference")
  unname(haritalama[x])
}

e_e0a_anket <- function(kayit, kod, d, dugumler) {
  anket <- e_anket_adi(kod)
  kategorik <- c("own_lowsec", "own_upsec", "own_higher", "sp_lowsec", "sp_upsec", "sp_higher")
  egilim <- c("own_edu_trend", "sp_edu_trend")
  parcalar <- list()
  for (es in c("wives", "husbands")) {
    v <- e_es_veri(d, es, dugumler)
    for (tur in c("categorical", "trend")) {
      edu <- if (tur == "categorical") kategorik else egilim
      for (adim in 1:2) {
        terimler <- if (adim == 1L) edu else c(edu, "R")
        m <- e_uydur(v, terimler)
        s <- e_satirlar(m, terimler)
        s[, `:=`(survey = anket, spouse = es, specification = tur, step = adim)]
        parcalar[[length(parcalar) + 1L]] <- s
        anahtar <- paste("E0a", kod, es, if (tur == "categorical") "cat" else "trend", paste0("step", adim), s$term, sep = ".")
        e_sayilar_yaz(kayit, s, anahtar)
      }
    }
  }
  data.table::rbindlist(parcalar)
}

e_e0a_egitim_dagilimi <- function(kayit, kod, d) {
  anket <- e_anket_adi(kod)
  sw <- sum(d$w)
  satirlar <- list()
  for (a in 1:4) for (b in 1:4) {
    h <- d$k_egitim4 == a & d$e_egitim4 == b
    satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
      survey = anket, wife_schooling = a, husband_schooling = b, n_couples = sum(h), weighted_share = sum(d$w[h]) / sw)
  }
  r <- agirlikli_kor(as.numeric(d$k_egitim4), as.numeric(d$e_egitim4), d$w)
  sayi_ekle(kayit, paste("E0a", kod, "schooling_correlation", sep = "."), r, basamak = 2, n = nrow(d))
  data.table::rbindlist(satirlar)
}

e_e0a <- function(kayit, veriler, dugumler) {
  uzun <- list()
  dagilim <- list()
  for (kod in names(veriler)) {
    log_yaz("E0a: ", e_anket_adi(kod))
    uzun[[kod]] <- e_e0a_anket(kayit, kod, veriler[[kod]], dugumler[[kod]])
    dagilim[[kod]] <- e_e0a_egitim_dagilimi(kayit, kod, veriler[[kod]])
  }
  t <- data.table::rbindlist(uzun)
  t[, term := NULL]
  data.table::setcolorder(t, c("survey", "spouse", "specification", "step", "term_label"))
  note <- paste0(
    "Outcome: body mass index (kg/m\u00b2) from self-reported height and weight, wives and husbands in separate models. ",
    "Each model contains the spouse's own age (natural cubic spline, 4 degrees of freedom) and, in step 2, the household income rank. ",
    "Schooling levels: primary school or less, lower secondary, upper secondary, higher education; coefficients are differences from primary school or less. ",
    "The trend rows enter own and spouse's schooling as levels 1", ENDASH, "4 in one model. ",
    e_dipnot_belirsizlik(), " TYPA 2023: couples with both spouses aged 50 years or older.")
  tablo_ekle(kayit, "E0a_education", t, yer = "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             deger_sutunlari = e_deger_sutunlari(),
             baslik = "Each spouse's body mass index by own and spouse's schooling", dipnot = note)
  td <- data.table::rbindlist(dagilim)
  tablo_ekle(kayit, "E0a_education_pairs", td, yer = "Supplementary", n_sutunlari = "n_couples",
             deger_sutunlari = "weighted_share",
             baslik = "Couples by wife's and husband's schooling (levels 1\u20134)",
             dipnot = "Weighted shares of all couples in the survey; cells with fewer than 20 couples are masked.")
  invisible(t)
}

e_sira_ekle <- function(d) {
  d <- data.table::copy(d)
  d[, k_emek_r := gelir_sirasi(k_emek, w)]
  d[, e_emek_r := gelir_sirasi(e_emek, w)]
  d[, kalan_r := gelir_sirasi(kalan_gelir, w)]
  d[]
}

e_sifir_paylari <- function(kayit, d) {
  satir <- function(ad, kod, x, ne) {
    y <- as.numeric(ne)
    s <- ortalama_kume(y, d)
    sira_sifir <- if (any(ne)) mean(x[ne]) else NA_real_
    suppressWarnings(aralik_ekle(kayit, paste("E0b", "share", kod, sep = "."), s$tahmin, s$alt, s$ust, aralik_turu = s$aralik_turu,
                                 basamak = 1, yuzde = TRUE, n = pay_n_alani(sum(ne)), ek = list(n_households = s$n_hane)))
    if (kod %in% c("wives_labor_zero", "husbands_labor_zero")) {
      sayi_ekle(kayit, paste("E0b", "mean_rank", kod, sep = "."), sira_sifir, basamak = 3, n = sum(ne))
    }
    data.table::data.table(variable = ad, couples = s$n, share = s$tahmin, ci_lower = s$alt, ci_upper = s$ust,
                           ci_type = s$aralik_turu, n_in_group = sum(ne), mean_rank_in_group = sira_sifir)
  }
  data.table::rbindlist(list(
    satir("Wife's labor income equal to zero", "wives_labor_zero", d$k_emek_r, d$k_emek == 0),
    satir("Husband's labor income equal to zero", "husbands_labor_zero", d$e_emek_r, d$e_emek == 0),
    satir("Wife's labor income below zero", "wives_labor_negative", d$k_emek_r, d$k_emek < 0),
    satir("Husband's labor income below zero", "husbands_labor_negative", d$e_emek_r, d$e_emek < 0),
    satir("Remaining household income equal to zero", "remaining_zero", d$kalan_r, d$kalan_gelir == 0),
    satir("Remaining household income below zero", "remaining_negative", d$kalan_r, d$kalan_gelir < 0)
  ))
}

e_e0b <- function(kayit, d0, dugumler) {
  log_yaz("E0b: GYKA 2025")
  d <- e_sira_ekle(d0)
  sifir <- e_sifir_paylari(kayit, d)
  egitim <- c("own_lowsec", "own_upsec", "own_higher", "sp_lowsec", "sp_upsec", "sp_higher")
  parcalar <- list()
  for (es in c("wives", "husbands")) {
    v <- e_es_veri(d, es, dugumler)
    for (tur in c("rank", "presence")) {
      ana <- if (tur == "rank") c("own_labor_rank", "sp_labor_rank", "remaining_rank") else
        c("own_labor_any", "sp_labor_any", "remaining_rank")
      for (adim in 1:2) {
        terimler <- if (adim == 1L) ana else c(ana, egitim)
        m <- e_uydur(v, terimler)
        s <- e_satirlar(m, ana)
        s[, `:=`(survey = "GYKA 2025", spouse = es, specification = tur, step = adim)]
        parcalar[[length(parcalar) + 1L]] <- s
        anahtar <- paste("E0b", es, tur, paste0("step", adim), s$term, sep = ".")
        e_sayilar_yaz(kayit, s, anahtar)
      }
    }
  }
  t <- data.table::rbindlist(parcalar)
  t[, term := NULL]
  data.table::setcolorder(t, c("survey", "spouse", "specification", "step", "term_label"))
  note <- paste0(
    "Outcome: body mass index (kg/m\u00b2) from self-reported height and weight, wives and husbands in separate models. ",
    "Labor income: wages, salaries, daily pay and entrepreneurial income (cash and in kind) in the income reference year. ",
    "Rank rows: labor income of wives, labor income of husbands and the remaining household income (household disposable income minus both spouses' labor income) were each converted to a household-weighted fractional rank (0 to 1) among couples; zero values share the mean rank. ",
    "Coefficients are differences in BMI between the highest and the lowest rank. Presence rows: labor income present (above zero) versus absent (zero or below zero) for each spouse, with the remaining household income rank. ",
    "Each model contains the spouse's own age (natural cubic spline, 4 degrees of freedom); step 2 adds both spouses' schooling (four levels). ",
    e_dipnot_belirsizlik())
  tablo_ekle(kayit, "E0b_own_spouse_income", t, yer = "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             deger_sutunlari = e_deger_sutunlari(),
             baslik = "Each spouse's body mass index by own labor income, spouse's labor income and remaining household income",
             dipnot = note)
  tablo_ekle(kayit, "E0b_rank_construction", sifir, yer = "Supplementary", n_sutunlari = "n_in_group",
             deger_sutunlari = c("share", "ci_lower", "ci_upper", "mean_rank_in_group"),
             baslik = "Zero and negative values in the labor-income and remaining-income ranks",
             dipnot = "Weighted shares of couples with 95% CI, household-clustered (ci_lower, ci_upper; interval type in ci_type). A spouse's labor income counts as present when it is above zero, so negative values are listed separately from zero. mean_rank_in_group: unweighted mean of the fractional rank assigned to the group (tied values share the mean rank). Groups with fewer than 20 couples are masked.")
  invisible(t)
}

e_ardisik_adimlari <- function() {
  list(
    list(kod = 0L, ad = "Base (both spouses' age splines)", terimler = character(0)),
    list(kod = 1L, ad = "+ NUTS-1 region", terimler = "region"),
    list(kod = 2L, ad = "+ both spouses' schooling", terimler = "okul"),
    list(kod = 3L, ad = "+ members younger than 18 years and household size", terimler = "hane"),
    list(kod = 4L, ad = "+ both spouses' employment and physical effort at work", terimler = "efor"),
    list(kod = 5L, ad = "+ both spouses' daily tobacco use", terimler = "tutun"),
    list(kod = 6L, ad = "+ both spouses' leisure-time physical inactivity", terimler = "bos")
  )
}

e_ardisik_veri <- function(d) {
  v <- data.table::copy(d)
  duzeyler <- sort(unique(v$ibbs1))
  referans <- duzeyler[1L]
  bolgeler <- character(0)
  for (z in setdiff(duzeyler, referans)) {
    ad <- paste0("reg_", z)
    data.table::set(v, j = ad, value = as.integer(v$ibbs1 == z))
    bolgeler <- c(bolgeler, ad)
  }
  for (p in c("k", "e")) {
    data.table::set(v, j = paste0(p, "_lowsec"), value = as.integer(v[[paste0(p, "_egitim4")]] == 2L))
    data.table::set(v, j = paste0(p, "_upsec"), value = as.integer(v[[paste0(p, "_egitim4")]] == 3L))
    data.table::set(v, j = paste0(p, "_higher"), value = as.integer(v[[paste0(p, "_egitim4")]] == 4L))
    data.table::set(v, j = paste0(p, "_wk_sit"), value = as.integer(v[[paste0(p, "_efor3")]] == 2L))
    data.table::set(v, j = paste0(p, "_wk_phys"), value = as.integer(v[[paste0(p, "_efor3")]] == 3L))
  }
  grup <- list(
    region = bolgeler,
    okul = c("k_lowsec", "k_upsec", "k_higher", "e_lowsec", "e_upsec", "e_higher"),
    hane = c("hane_0_17", "hane_buyukluk"),
    efor = c("k_wk_sit", "k_wk_phys", "e_wk_sit", "e_wk_phys"),
    tutun = c("k_tutun_gunluk", "e_tutun_gunluk"),
    bos = c("k_boszaman_hic", "e_boszaman_hic")
  )
  list(veri = v, gruplar = grup, referans_bolge = referans)
}

e_e0c <- function(kayit, d, dugumler) {
  log_yaz("E0c: GYKA 2025")
  av <- e_ardisik_veri(d)
  v <- av$veri
  tum_ek <- unlist(av$gruplar, use.names = FALSE)
  ortak <- stats::complete.cases(as.data.frame(v)[, c("D", "R", "yoksun", "w", "hane", tum_ek, "k_yas", "e_yas"), drop = FALSE])
  v_ort <- v[ortak]
  adimlar <- e_ardisik_adimlari()
  gruplar <- av$gruplar
  parcalar <- list()
  for (maruz in c("R", "yoksun")) {
    kod <- if (maruz == "R") "beta" else "delta"
    kumulatif <- character(0)
    for (a in adimlar) {
      if (length(a$terimler) > 0L) kumulatif <- c(kumulatif, gruplar[[a$terimler]])
      if (a$kod <= 3L) {
        m_tum <- esas_model(v, dugumler, "D", maruz, ek_terimler = if (length(kumulatif) > 0L) kumulatif else NULL)
        s <- e_satirlar(m_tum, maruz)
        s[, `:=`(estimand = kod, step = a$kod, step_label = a$ad, sample = "all couples")]
        parcalar[[length(parcalar) + 1L]] <- s
        e_sayilar_yaz(kayit, s, paste("E0c", kod, "all_couples", paste0("step", a$kod), sep = "."))
      }
      m <- esas_model(v_ort, dugumler, "D", maruz, ek_terimler = if (length(kumulatif) > 0L) kumulatif else NULL)
      s <- e_satirlar(m, maruz)
      s[, `:=`(estimand = kod, step = a$kod, step_label = a$ad, sample = "common sample")]
      parcalar[[length(parcalar) + 1L]] <- s
      e_sayilar_yaz(kayit, s, paste("E0c", kod, paste0("step", a$kod), sep = "."))
    }
  }
  t <- data.table::rbindlist(parcalar)
  t[, term := NULL]
  data.table::setcolorder(t, c("estimand", "sample", "step", "step_label", "term_label"))
  sayi_ekle(kayit, "E0c.common_sample.n_couples", nrow(v_ort), basamak = 0, n = nrow(v_ort))
  sayi_ekle(kayit, "E0c.common_sample.n_dropped", nrow(v) - nrow(v_ort), basamak = 0)
  note <- paste0(
    "Sequential adjustment of the slope of the within-couple BMI difference (wife minus husband, kg/m\u00b2) on household income rank (beta) and of the contrast between households with and without meal-affordability deprivation (delta). ",
    "Each row adds the listed variables to the rows above. The change in a coefficient between rows is not read as a share of the association explained. ",
    "The common sample excludes couples in which a working spouse has no answer on physical effort at work; steps 0 to 3 are also given in all couples. ",
    "Employment and physical effort at work enter as one three-level variable (not working, mostly sitting or standing, physically active); in GYKA 2025 the question refers to the job and the variable is used within this survey only. ",
    "Reference region: ", av$referans_bolge, ". Both spouses' age splines are in every row. ",
    e_dipnot_belirsizlik())
  tablo_ekle(kayit, "E0c_sequential_adjustment", t, yer = "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             deger_sutunlari = e_deger_sutunlari(),
             baslik = "Sequential adjustment of the income-rank slope and of the meal-affordability deprivation contrast in the within-couple BMI difference",
             dipnot = note)
  fig <- t[sample == "common sample", list(estimand, step, step_label, estimate, ci_lower, ci_upper, ci_type, n_couples)]
  figur_verisi_yaz(fig, "E0c_sequential_adjustment_estimates.csv")
  invisible(t)
}

e_alt_satirlar <- function(sonuc, terimler) {
  t <- sonuc$tablo[terim %in% terimler]
  data.table::data.table(
    outcome = e_sonuc_adi(t$sonuc), term = t$terim, term_label = e_etiket_terim(t$terim),
    estimate = t$tahmin, se = t$se, ci_lower = t$alt, ci_upper = t$ust, ci_type = t$aralik_turu,
    mdd = t$sek, deff_overturn = t$cevirme_etkisi, excluded_magnitude = t$dislanan_buyukluk,
    n_couples = t$n_cift, n_households = t$n_hane
  )
}

e_min_hucre <- function(v, maruz, grup = NULL) {
  y <- if (maruz == "yoksun") v$yoksun else NULL
  if (is.null(grup)) {
    if (is.null(y)) return(nrow(v))
    return(min(sum(y == 1L), sum(y == 0L)))
  }
  if (is.null(y)) return(min(table(grup)))
  min(table(factor(y, levels = 0:1), factor(grup, levels = 0:1)))
}

e_e0d_ornek <- function(kayit, d, dugumler, ornek_kod, ornek_ad) {
  parcalar <- list()
  for (maruz in c("R", "yoksun")) {
    kod <- if (maruz == "R") "beta" else "delta"
    etk <- paste0(maruz, "_cocuk")
    v <- data.table::copy(d)
    data.table::set(v, j = etk, value = v[[maruz]] * v$cocuk_var)
    gruplar <- list(children = v[cocuk_var == 1L], no_children = v[cocuk_var == 0L])
    for (g in names(gruplar)) {
      alt <- gruplar[[g]]
      sonuc <- es_egimleri(alt, maruz, dugumler)
      e_denetim_ekle(kayit, paste("E0d slopes and contrasts: wife minus husband equals difference (max abs gap),", ornek_ad, kod, g),
                     sonuc$esitlik_sapmasi_max)
      s <- e_alt_satirlar(sonuc, maruz)
      s[, `:=`(sample = ornek_ad, estimand = kod, group = g, n_min_cell = e_min_hucre(alt, maruz))]
      parcalar[[length(parcalar) + 1L]] <- s
      e_sayilar_yaz(kayit, s, paste("E0d", ornek_kod, kod, g, s$outcome, sep = "."))
    }
    sonuc <- es_egimleri(v, c(maruz, "cocuk_var", etk), dugumler)
    e_denetim_ekle(kayit, paste("E0d slopes and contrasts: wife minus husband equals difference (max abs gap),", ornek_ad, kod, "interaction"),
                   sonuc$esitlik_sapmasi_max)
    s <- e_alt_satirlar(sonuc, c(maruz, "cocuk_var", etk))
    s[, `:=`(sample = ornek_ad, estimand = kod, group = "interaction",
             n_min_cell = e_min_hucre(v, maruz, v$cocuk_var))]
    parcalar[[length(parcalar) + 1L]] <- s
    sec <- s[term == etk]
    e_sayilar_yaz(kayit, sec, paste("E0d", ornek_kod, kod, "interaction", sec$outcome, sep = "."))
  }
  data.table::rbindlist(parcalar)
}

e_e0d <- function(kayit, d, dugumler) {
  log_yaz("E0d: GYKA 2025")
  tum <- e_e0d_ornek(kayit, d, dugumler, "all", "all couples")
  d25 <- d[k_yas >= 25 & k_yas <= 49]
  dg25 <- yas_dugumleri(d25)
  dar <- e_e0d_ornek(kayit, d25, dg25, "w25_49", paste0("wife aged 25", ENDASH, "49"))
  sayi_ekle(kayit, "E0d.share_children_households", agirlikli_pay(d$cocuk_var, d$w), basamak = 1, yuzde = TRUE, n = nrow(d))
  sayi_ekle(kayit, "E0d.n_children_households", sum(d$cocuk_var == 1L), basamak = 0, n = sum(d$cocuk_var == 1L))
  sayi_ekle(kayit, "E0d.w25_49.n_couples", nrow(d25), basamak = 0, n = nrow(d25))
  t <- data.table::rbindlist(list(tum, dar))
  t[, term := NULL]
  data.table::setcolorder(t, c("sample", "estimand", "group", "outcome", "term_label"))
  note <- paste0(
    "beta: slope of the outcome on household income rank; delta: contrast between households with and without meal-affordability deprivation (a household marker). ",
    "Outcomes: within-couple BMI difference (wife minus husband), wives' BMI and husbands' BMI (kg/m\u00b2), each estimated with both spouses' age splines. ",
    "Groups: households with and without members younger than 18 years (age at the end of the income reference year); interaction rows come from one model with the group indicator and its product with the exposure. ",
    "Household income rank is the rank in all couples and is not recomputed within groups. In the sample restricted to wives aged 25", ENDASH, "49 years the age splines have their own knots. ",
    "n_min_cell: smallest unweighted cell behind the estimate (couples for slopes; couples with or without deprivation for contrasts; the smallest of the cells defined by group and deprivation for interactions). ",
    e_dipnot_belirsizlik())
  tablo_ekle(kayit, "E0d_children", t, yer = "Supplementary", n_sutunlari = c("n_min_cell"),
             deger_sutunlari = c(e_deger_sutunlari(), "n_couples", "n_households"),
             baslik = "Slope on household income rank and meal-affordability deprivation contrast in households with and without members younger than 18 years",
             dipnot = note)
  invisible(t)
}

e_e0e <- function(kayit, d, dugumler) {
  log_yaz("E0e: GYKA 2025")
  sw <- sum(d$w)
  sinir_gelir <- agirlikli_nicel(d$gelir_es, d$w, seq(0.2, 1, by = 0.2))
  hucreler <- list()
  for (a in 1:4) for (q in 1:5) {
    h <- d$k_egitim4 == a & d$q5 == q
    alt <- d[h]
    s <- if (nrow(alt) > 0L) ortalama_kume(alt$D, alt) else
      data.table::data.table(n = 0L, n_hane = 0L, tahmin = NA_real_, se = NA_real_, alt = NA_real_, ust = NA_real_,
                             aralik_turu = aralik_etiketi("ci"))
    hucreler[[length(hucreler) + 1L]] <- data.table::data.table(
      wife_schooling = a, income_quintile = q,
      quintile_rank_lower = (q - 1) / 5, quintile_rank_upper = q / 5,
      quintile_income_upper_tl = if (q < 5L) sinir_gelir[q] else NA_real_,
      n_couples = sum(h), n_households = if (nrow(alt) > 0L) s$n_hane else 0L,
      weighted_share = sum(d$w[h]) / sw,
      mean_difference = s$tahmin, se = s$se, ci_lower = s$alt, ci_upper = s$ust, ci_type = s$aralik_turu)
  }
  hucre <- data.table::rbindlist(hucreler)
  ol <- belirsizlik_olcutleri(hucre[, list(tahmin = mean_difference, se = se, alt = ci_lower, ust = ci_upper)])
  hucre[, `:=`(mdd = ol$sek, deff_overturn = ol$cevirme_etkisi, excluded_magnitude = ol$dislanan_buyukluk)]
  hucre_n <- hucre[n_couples >= MIN_N & n_households >= MIN_N]
  for (i in seq_len(nrow(hucre_n))) {
    r <- hucre_n[i]
    aralik_ekle(kayit, paste("E0e", "cell", paste0("w", r$wife_schooling), paste0("q", r$income_quintile), sep = "."),
                r$mean_difference, r$ci_lower, r$ci_upper, aralik_turu = r$ci_type, basamak = 2, birim = "kg/m\u00b2",
                n = r$n_couples, ek = list(se = r$se, mdd = r$mdd, deff_overturn = r$deff_overturn,
                                           excluded_magnitude = r$excluded_magnitude, n_households = r$n_households,
                                           weighted_share = r$weighted_share))
  }
  sayi_ekle(kayit, "E0e.n_cells_reported", nrow(hucre_n), basamak = 0)
  sayi_ekle(kayit, "E0e.n_cells_masked", nrow(hucre) - nrow(hucre_n), basamak = 0)
  e_denetim_ekle(kayit, "E0e: couples in the 20 cells equal all couples (absolute gap)", abs(sum(hucre$n_couples) - nrow(d)))
  e_denetim_ekle(kayit, "E0e: weighted shares of the 20 cells sum to one (absolute gap)", abs(sum(hucre$weighted_share) - 1))
  tablo_ekle(kayit, "E0e_cells", hucre, yer = "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             deger_sutunlari = c("weighted_share", "mean_difference", "se", "ci_lower", "ci_upper", "mdd", "deff_overturn", "excluded_magnitude"),
             baslik = "Within-couple BMI difference by wife's schooling and household income quintile",
             dipnot = paste0("Weighted mean of the within-couple BMI difference (wife minus husband, kg/m\u00b2) in GYKA 2025 couples with 95% CI, household-clustered. ",
                             "Income quintiles are cut from the household income rank; quintile_income_upper_tl is the weighted upper quantile of annual equivalized household income in Turkish lira (2024 income year). ",
                             "Cells with fewer than 20 couples are masked. ", e_dipnot_belirsizlik()))
  fig <- hucre_n[, list(wife_schooling, income_quintile, n_couples, mean_difference, ci_lower, ci_upper, ci_type)]
  figur_verisi_yaz(fig, "E0e_cells_mean_difference.csv")
  egim_parca <- list()
  for (a in 1:4) {
    alt <- d[k_egitim4 == a]
    sonuc <- es_egimleri(alt, "R", dugumler)
    e_denetim_ekle(kayit, paste("E0e slopes: wife minus husband equals difference (max abs gap), wife's schooling level", a),
                   sonuc$esitlik_sapmasi_max)
    s <- e_alt_satirlar(sonuc, "R")
    s[, wife_schooling := a]
    egim_parca[[a]] <- s
    e_sayilar_yaz(kayit, s, paste("E0e", "slope", paste0("w", a), s$outcome, sep = "."))
  }
  egim <- data.table::rbindlist(egim_parca)
  egim[, term := NULL]
  data.table::setcolorder(egim, c("wife_schooling", "outcome", "term_label"))
  tablo_ekle(kayit, "E0e_slopes_by_schooling", egim, yer = "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             deger_sutunlari = e_deger_sutunlari(),
             baslik = "Slope on household income rank within levels of the wife's schooling",
             dipnot = paste0("Outcomes: within-couple BMI difference (wife minus husband), wives' BMI and husbands' BMI (kg/m\u00b2), each with both spouses' age splines (knots from all couples). ",
                             "Household income rank is the rank in all couples. ", e_dipnot_belirsizlik()))
  invisible(list(hucre = hucre, egim = egim))
}

modul_E <- function() {
  t0 <- Sys.time()
  kayit <- yeni_kayit("E")
  kodlar <- e_anket_kodlari()
  veriler <- lapply(kodlar, e_oku)
  names(veriler) <- names(kodlar)
  dugumler <- lapply(veriler, yas_dugumleri)
  for (kod in names(veriler)) {
    sayi_ekle(kayit, paste("E0a", kod, "n_couples", sep = "."), nrow(veriler[[kod]]), basamak = 0, n = nrow(veriler[[kod]]))
    sayi_ekle(kayit, paste("E0a", kod, "n_households", sep = "."), length(unique(veriler[[kod]]$hane)), basamak = 0,
              n = length(unique(veriler[[kod]]$hane)))
  }
  e_e0a(kayit, veriler, dugumler)
  g <- veriler$gyka
  e_e0b(kayit, g, dugumler$gyka)
  e_e0c(kayit, g, dugumler$gyka)
  e_e0d(kayit, g, dugumler$gyka)
  e_e0e(kayit, g, dugumler$gyka)
  den <- data.table::rbindlist(kayit$e_denetim)
  for (oz in list(list("E0d", "^E0d "), list("E0e", "^E0e slopes"))) {
    sayi_ekle(kayit, paste0(oz[[1]], ".check.slope_equality_max_abs_gap"), max(den[grepl(oz[[2]], check), value]), basamak = 2, birim = "kg/m\u00b2")
  }
  tablo_ekle(kayit, "E_internal_checks", den, yer = "denetim",
             baslik = "Internal checks of module E",
             dipnot = "passed: the absolute gap is below 1e-9. Slope checks: coefficient for wives minus coefficient for husbands equals the coefficient for the within-couple difference.")
  duzeltilen <- e_aralik_isareti_duzelt(kayit)
  log_yaz("E: aralık gösterimi düzeltilen sayı: ", duzeltilen)
  log_yaz("Modül E bitti: ", length(kayit$sayilar), " sayı, ", length(kayit$tablolar), " tablo, ",
          round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " sn")
  kayit
}
