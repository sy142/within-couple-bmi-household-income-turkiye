C_ETIKET_SONUC <- c(wife = "Wives", husband = "Husbands", difference = "Within-couple difference (wife minus husband)")
C_GRUP_ADLARI <- c("0" = "Not deprived", "1" = "Deprived", "tum" = "All couples")

C_GYKA <- list(
  meat = list(k = "k_et_seyrek", e = "e_et_seyrek", ok = "k_et_sik", oe = "e_et_sik", kat = 0:3,
              ad = "Meat, chicken, or fish less than once a week",
              kategori = c("Never (vegetarian or vegan)", "Less than once a week", "Weekly but not every day", "Every day")),
  fruit = list(k = "k_meyve_hergun", e = "e_meyve_hergun", ok = "k_meyve_sik", oe = "e_meyve_sik", kat = 0:5,
               ad = "Fruit every day",
               kategori = c("Never", "Less than once a week", "1\u20133 days a week", "4\u20136 days a week", "Once a day", "Twice a day or more")),
  veg = list(k = "k_sebze_hergun", e = "e_sebze_hergun", ok = "k_sebze_sik", oe = "e_sebze_sik", kat = 0:5,
             ad = "Vegetables or salad every day",
             kategori = c("Never", "Less than once a week", "1\u20133 days a week", "4\u20136 days a week", "Once a day", "Twice a day or more"))
)

C_TSA <- list(
  fruit = list(k = "k_meyve_hergun", e = "e_meyve_hergun", ok = "k_meyve_sik", oe = "e_meyve_sik", kat = 0:4,
               ad = "Fruit every day",
               kategori = c("Never", "Less than once a week", "1\u20133 days a week", "4\u20136 days a week", "Once a day or more")),
  veg = list(k = "k_sebze_hergun", e = "e_sebze_hergun", ok = "k_sebze_sik", oe = "e_sebze_sik", kat = 0:4,
             ad = "Vegetables or salad every day",
             kategori = c("Never", "Less than once a week", "1\u20133 days a week", "4\u20136 days a week", "Once a day or more")),
  sweet = list(k = "k_sekerli_hergun", e = "e_sekerli_hergun", ok = "k_sekerli_sik", oe = "e_sekerli_sik", kat = 0:4,
               ad = "Sugar-sweetened soft drinks once a day or more",
               kategori = c("Never", "Less than once a week", "1\u20133 days a week", "4\u20136 days a week", "Once a day or more")),
  juice = list(k = "k_meyvesuyu_hergun", e = "e_meyvesuyu_hergun", ok = "k_meyvesuyu_sik", oe = "e_meyvesuyu_sik", kat = 0:4,
               ad = "100% fruit or vegetable juice once a day or more",
               kategori = c("Never", "Less than once a week", "1\u20133 days a week", "4\u20136 days a week", "Once a day or more"))
)

C_TERIM <- c(yoksun = "Meal-affordability deprivation (marker)", R = "Household income rank")

C_BIRLESIK_AD <- c(
  "Never (vegetarian or vegan)|Less than once a week" = "Less than once a week or never",
  "Never|Less than once a week" = "Never or less than once a week",
  "Once a day|Twice a day or more" = "Once a day or more",
  "4\u20136 days a week|Once a day or more" = "4 days a week or more"
)

c_birlesik_ad <- function(adlar) {
  if (length(adlar) == 1L) return(adlar)
  a <- paste(adlar, collapse = "|")
  if (!is.na(C_BIRLESIK_AD[a])) return(unname(C_BIRLESIK_AD[a]))
  paste(c(adlar[1], paste0(tolower(substr(adlar[-1], 1, 1)), substring(adlar[-1], 2))), collapse = " or ")
}

c_capraz_gruplari <- function(kod_k, kod_e, kat, esik = MIN_N) {
  gruplar <- as.list(kat)
  sayim <- function(gr) {
    m <- matrix(0, length(gr), length(gr))
    for (i in seq_along(gr)) for (j in seq_along(gr)) m[i, j] <- sum(kod_k %in% gr[[i]] & kod_e %in% gr[[j]])
    m
  }
  repeat {
    m <- sayim(gruplar)
    kucuk <- which(m < esik, arr.ind = TRUE)
    if (nrow(kucuk) == 0L) break
    if (length(gruplar) < 2L) stop("c_capraz_gruplari: kategoriler birleştirilse de hücreler 20'nin altında kalıyor.")
    sira <- order(m[kucuk], kucuk[, 1], kucuk[, 2])
    ij <- kucuk[sira[1], ]
    marj <- rowSums(m) + colSums(m)
    aday <- unique(c(ij[1], ij[2]))
    g <- aday[order(marj[aday], aday)][1]
    komsu <- c(g - 1L, g + 1L)
    komsu <- komsu[komsu >= 1L & komsu <= length(gruplar)]
    h <- komsu[order(marj[komsu], komsu)][1]
    alt <- min(g, h)
    gruplar[[alt]] <- sort(c(gruplar[[g]], gruplar[[h]]))
    gruplar[[max(g, h)]] <- NULL
  }
  gruplar
}

c_capraz_tablo <- function(v, analiz, x, d_ekle) {
  cf <- c_cift_filtre(v, x$ok, x$oe)
  kk <- cf[[x$ok]]
  ke <- cf[[x$oe]]
  gruplar <- c_capraz_gruplari(kk, ke, x$kat)
  adlar <- vapply(gruplar, function(gr) c_birlesik_ad(x$kategori[match(gr, x$kat)]), character(1))
  kodlar <- vapply(gruplar, function(gr) paste(gr, collapse = "+"), character(1))
  marj_k <- vapply(x$kat, function(k) sum(kk == k), numeric(1))
  marj_e <- vapply(x$kat, function(k) sum(ke == k), numeric(1))
  bilesik <- unlist(gruplar[lengths(gruplar) > 1L])
  d_ekle(paste0(analiz, " ", x$ad, ": cross-tabulation, every component category of a combined category has at least 20 wives and 20 husbands"),
         all(n_yeterli(marj_k[match(bilesik, x$kat)])) && all(n_yeterli(marj_e[match(bilesik, x$kat)])), length(bilesik))
  toplam_w <- sum(cf$w)
  ng <- length(gruplar)
  satirlar <- list()
  for (i in seq_len(ng + 1L)) for (j in seq_len(ng + 1L)) {
    sk <- if (i <= ng) kk %in% gruplar[[i]] else rep(TRUE, length(kk))
    se <- if (j <= ng) ke %in% gruplar[[j]] else rep(TRUE, length(ke))
    s <- sk & se
    satirlar[[length(satirlar) + 1L]] <- data.table::data.table(
      analysis = analiz, indicator = x$ad,
      wife_category = if (i <= ng) adlar[i] else "Total", husband_category = if (j <= ng) adlar[j] else "Total",
      wife_codes = if (i <= ng) kodlar[i] else "all", husband_codes = if (j <= ng) kodlar[j] else "all",
      row_order = i, column_order = j,
      weighted_percent = 100 * sum(cf$w[s]) / toplam_w, n_couples = sum(s))
  }
  tab <- data.table::rbindlist(satirlar)
  ic <- tab[row_order <= ng & column_order <= ng]
  d_ekle(paste0(analiz, " ", x$ad, ": cross-tabulation, all cells have at least 20 couples"), all(n_yeterli(ic$n_couples)), min(ic$n_couples))
  d_ekle(paste0(analiz, " ", x$ad, ": cross-tabulation, cells add to the couples in which both spouses answered"),
         sum(ic$n_couples) == nrow(cf) && abs(sum(ic$weighted_percent) - 100) < 1e-9, nrow(cf))
  tab
}

c_satir <- function(analiz, gosterge, grup, sonuc, terim, birim, tahmin, se, alt, ust, n_cift, n_hane, olcek = 1) {
  t <- tahmin * olcek
  s <- se * olcek
  a <- alt * olcek
  u <- ust * olcek
  ol <- belirsizlik_olcutleri(data.table::data.table(tahmin = t, se = s, alt = a, ust = u))
  data.table::data.table(
    analysis = analiz, indicator = gosterge, group = grup, outcome = sonuc, term = ifelse(terim %in% names(C_TERIM), C_TERIM[terim], terim), unit = birim,
    estimate = t, se = s, ci_low = a, ci_high = u, ci_type = aralik_etiketi("ci"),
    mdd = ol$sek, ci_includes_zero = ol$sifir_icinde, excluded_magnitude = ol$dislanan_buyukluk,
    overturn_multiplier = ol$cevirme_etkisi, n_couples = n_cift, n_households = n_hane
  )
}

c_sayi_satiri <- function(kayit, anahtar, satir, basamak = 2) {
  ek <- list(se = satir$se, minimum_detectable_difference = satir$mdd,
             excluded_magnitude = satir$excluded_magnitude, overturn_multiplier = satir$overturn_multiplier,
             n_households = satir$n_households)
  aralik_ekle(kayit, anahtar, satir$estimate, satir$ci_low, satir$ci_high, aralik_turu = satir$ci_type,
              basamak = basamak, birim = satir$unit, n = satir$n_couples, ek = ek)
}

c_boot_kayit <- function(kayit, onek, bs) {
  sayi_ekle(kayit, paste0(onek, ".bootstrap_B"), bs$B, basamak = 0, birim = "replicates")
  sayi_ekle(kayit, paste0(onek, ".bootstrap_B_valid_min"), min(bs$aralik$B_gecerli), basamak = 0, birim = "replicates")
  sayi_ekle(kayit, paste0(onek, ".bootstrap_strata"), bs$katman_sayisi, basamak = 0, birim = "strata")
  sayi_ekle(kayit, paste0(onek, ".bootstrap_seconds"), bs$sure_sn, basamak = 0, birim = "seconds")
}

c_cift_filtre <- function(v, k, e) {
  tam <- !is.na(v[[k]]) & !is.na(v[[e]])
  v[tam]
}

c_model_satirlari <- function(es, terim_adi, analiz, gosterge, grup, birim, olcek = 1) {
  data.table::rbindlist(lapply(c("wife", "husband", "difference"), function(s) {
    k <- es$tablo[es$tablo$terim == terim_adi & es$tablo$sonuc == s]
    c_satir(analiz, gosterge, grup, C_ETIKET_SONUC[[s]], terim_adi, birim, k$tahmin, k$se, k$alt, k$ust, k$n_cift, k$n_hane, olcek)
  }))
}

c_duzey_satiri <- function(analiz, gosterge, grup, kisi, y, v) {
  s <- ortalama_kume(y, v)
  data.table::data.table(analysis = analiz, indicator = gosterge, group = grup, spouse = kisi,
                         proportion = s$tahmin, se = s$se, ci_low = s$alt, ci_high = s$ust, ci_type = s$aralik_turu,
                         n_couples = s$n, n_households = s$n_hane)
}

c_kappa_istatistigi <- function(gos) {
  function(v) {
    stats::setNames(vapply(gos, function(x) agirlikli_kappa(v, x$ok, x$oe, x$kat, agirlik = "w", tur = "dogrusal")$kappa, numeric(1)), names(gos))
  }
}

c_et_marjinal_gizle <- function(dt) {
  dt <- data.table::copy(dt)
  sec <- grepl("^Meat", dt$indicator) & dt$category_code %in% c(0L, 1L)
  for (s in c("n_wives", "n_husbands")) {
    v <- as.character(dt[[s]])
    v[sec] <- "not shown"
    data.table::set(dt, j = s, value = v)
  }
  dt
}

c_uyum_blogu <- function(kayit, analiz, v, gos, anahtar_on, bs, d_ekle) {
  uyum <- list()
  marj <- list()
  for (nm in names(gos)) {
    x <- gos[[nm]]
    ayni <- ayni_kategori_payi(v, x$ok, x$oe)
    kp <- agirlikli_kappa(v, x$ok, x$oe, x$kat, tur = "dogrusal")
    kb <- bs$aralik[istatistik == nm]
    d_ekle(paste0(analiz, " ", nm, ": bootstrap point estimate of weighted kappa equals direct computation"),
           abs(kb$tahmin - kp$kappa) < 1e-10, formatC(kb$tahmin - kp$kappa, format = "e", digits = 2))
    sp <- seyrek_paylari(v, x$ok, x$oe, x$kat)
    uyum[[nm]] <- data.table::data.table(
      analysis = analiz, indicator = x$ad, n_couples = ayni$n_cift, n_households = ayni$n_hane,
      same_category_share = ayni$pay, same_category_ci_low = ayni$alt, same_category_ci_high = ayni$ust,
      weighted_observed_agreement = kp$gozlenen, weighted_expected_agreement = kp$beklenen,
      weighted_kappa = kp$kappa, kappa_boot_low = kb$boot_alt, kappa_boot_high = kb$boot_ust,
      kappa_boot_type = kb$aralik_turu, kappa_bootstrap_se = kb$bootstrap_se,
      wife_lower_share = sp$pay_kadin_seyrek[sp$grup == "tum"], wife_lower_ci_low = sp$alt_kadin_seyrek[sp$grup == "tum"],
      wife_lower_ci_high = sp$ust_kadin_seyrek[sp$grup == "tum"],
      husband_lower_share = sp$pay_koca_seyrek[sp$grup == "tum"], husband_lower_ci_low = sp$alt_koca_seyrek[sp$grup == "tum"],
      husband_lower_ci_high = sp$ust_koca_seyrek[sp$grup == "tum"], share_ci_type = ayni$aralik_turu
    )
    m <- kp$marjinal
    marj[[nm]] <- data.table::data.table(
      analysis = analiz, indicator = x$ad, category_code = m$kategori, category = x$kategori[match(m$kategori, x$kat)],
      n_wives = m$n_kadin, share_wives = m$pay_kadin, n_husbands = m$n_koca, share_husbands = m$pay_koca,
      n_couples = kp$n
    )
    on <- paste0(anahtar_on, ".", nm)
    aralik_ekle(kayit, paste0(on, ".same_category"), ayni$pay, ayni$alt, ayni$ust, aralik_turu = ayni$aralik_turu,
                yuzde = TRUE, n = ayni$n_cift)
    aralik_ekle(kayit, paste0(on, ".kappa"), kp$kappa, kb$boot_alt, kb$boot_ust, aralik_turu = kb$aralik_turu, basamak = 3,
                n = kp$n, ek = list(weighted_observed_agreement = kp$gozlenen, weighted_expected_agreement = kp$beklenen,
                                    bootstrap_se = kb$bootstrap_se, bootstrap_B = kb$B, bootstrap_B_valid = kb$B_gecerli, weights = "linear disagreement weights on the ordered categories"))
    aralik_ekle(kayit, paste0(on, ".wife_lower"), sp$pay_kadin_seyrek[sp$grup == "tum"], sp$alt_kadin_seyrek[sp$grup == "tum"],
                sp$ust_kadin_seyrek[sp$grup == "tum"], aralik_turu = sp$aralik_turu[sp$grup == "tum"], yuzde = TRUE,
                n = pay_n_alani(sp$n_kadin_seyrek[sp$grup == "tum"]))
    aralik_ekle(kayit, paste0(on, ".husband_lower"), sp$pay_koca_seyrek[sp$grup == "tum"], sp$alt_koca_seyrek[sp$grup == "tum"],
                sp$ust_koca_seyrek[sp$grup == "tum"], aralik_turu = sp$aralik_turu[sp$grup == "tum"], yuzde = TRUE,
                n = pay_n_alani(sp$n_koca_seyrek[sp$grup == "tum"]))
  }
  list(uyum = data.table::rbindlist(uyum), marjinal = data.table::rbindlist(marj))
}

c_gosterge_blogu <- function(kayit, analiz, v, dg, gos, anahtar_on, yoksun_var, d_ekle) {
  fark_tum <- list()
  fark_grup <- list()
  duzey_tum <- list()
  modeller <- list()
  for (nm in names(gos)) {
    x <- gos[[nm]]
    cf <- c_cift_filtre(v, x$k, x$e)
    f <- besin_gosterge_fark(v, x$k, x$e)
    ft <- f[grup == "tum"]
    satir <- c_satir(analiz, x$ad, "All couples", C_ETIKET_SONUC[["difference"]], "difference", "percentage points",
                     ft$fark, ft$se, ft$alt, ft$ust, ft$n_cift, ft$n_hane, 100)
    fark_tum[[nm]] <- satir
    d_ekle(paste0(analiz, " ", nm, ": difference equals mean of the within-couple difference"),
           abs(ft$fark - agirlikli_ortalama(cf[[x$k]] - cf[[x$e]], cf$w)) < 1e-12,
           formatC(ft$fark - agirlikli_ortalama(cf[[x$k]] - cf[[x$e]], cf$w), format = "e", digits = 2))
    c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".diff"), satir)
    wl <- c_duzey_satiri(analiz, x$ad, "All couples", "Wives", cf[[x$k]], cf)
    hl <- c_duzey_satiri(analiz, x$ad, "All couples", "Husbands", cf[[x$e]], cf)
    duzey_tum[[nm]] <- rbind(wl, hl)
    aralik_ekle(kayit, paste0(anahtar_on, ".", nm, ".wife_level"), wl$proportion, wl$ci_low, wl$ci_high, aralik_turu = wl$ci_type,
                yuzde = TRUE, n = wl$n_couples)
    aralik_ekle(kayit, paste0(anahtar_on, ".", nm, ".husband_level"), hl$proportion, hl$ci_low, hl$ci_high, aralik_turu = hl$ci_type,
                yuzde = TRUE, n = hl$n_couples)
    sayi_ekle(kayit, paste0(anahtar_on, ".", nm, ".n_pairs"), nrow(cf), basamak = 0, n = nrow(cf))
    if (yoksun_var) {
      fg <- besin_gosterge_fark(v, x$k, x$e, grup = "yoksun")
      for (gr in c("0", "1")) {
        r <- fg[grup == gr]
        s2 <- c_satir(analiz, x$ad, C_GRUP_ADLARI[[gr]], C_ETIKET_SONUC[["difference"]], "difference", "percentage points",
                      r$fark, r$se, r$alt, r$ust, r$n_cift, r$n_hane, 100)
        fark_grup[[paste(nm, gr)]] <- s2
        c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".diff_", c("0" = "nondeprived", "1" = "deprived")[[gr]]), s2)
      }
      fark_grup[[paste(nm, "tum")]] <- satir
    }
    es_r <- es_egimleri(v, "R", dg, x$k, x$e)
    d_ekle(paste0(analiz, " ", nm, ": income rank models, wife minus husband equals difference"), es_r$esitlik_sapmasi_max < 1e-10,
           formatC(es_r$esitlik_sapmasi_max, format = "e", digits = 2))
    mr <- c_model_satirlari(es_r, "R", analiz, x$ad, "Income rank model", "percentage points per full range of the household income rank", 100)
    modeller[[paste(nm, "R")]] <- mr
    c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".slope_r"), mr[outcome == C_ETIKET_SONUC[["difference"]]])
    c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".slope_r_wife"), mr[outcome == "Wives"])
    c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".slope_r_husband"), mr[outcome == "Husbands"])
    if (yoksun_var) {
      es_y <- es_egimleri(v, "yoksun", dg, x$k, x$e)
      d_ekle(paste0(analiz, " ", nm, ": deprivation marker models, wife minus husband equals difference"), es_y$esitlik_sapmasi_max < 1e-10,
             formatC(es_y$esitlik_sapmasi_max, format = "e", digits = 2))
      my <- c_model_satirlari(es_y, "yoksun", analiz, x$ad, "Deprivation marker model", "percentage points", 100)
      modeller[[paste(nm, "Y")]] <- my
      c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".contrast_deprivation"), my[outcome == C_ETIKET_SONUC[["difference"]]])
      c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".contrast_deprivation_wife"), my[outcome == "Wives"])
      c_sayi_satiri(kayit, paste0(anahtar_on, ".", nm, ".contrast_deprivation_husband"), my[outcome == "Husbands"])
    }
  }
  list(fark_tum = data.table::rbindlist(fark_tum), fark_grup = if (length(fark_grup)) data.table::rbindlist(fark_grup) else NULL,
       duzey_tum = data.table::rbindlist(duzey_tum), modeller = data.table::rbindlist(modeller))
}

modul_C <- function() {
  kayit <- yeni_kayit("C")
  denetim <- list()
  d_ekle <- function(ad, tamam, deger = "") {
    denetim[[length(denetim) + 1L]] <<- data.table::data.table(check = ad, passed = isTRUE(tamam), value = as.character(deger))
    log_yaz(if (isTRUE(tamam)) "[TAMAM] " else "[HATA] ", ad, " ", deger)
  }

  g <- turetilmis_oku("ciftler_gyka2025")[analiz == 1L]
  if (nrow(g) == 0L) stop("modul_C: GYKA analiz örneklemi boş.")
  dg <- yas_dugumleri(g)
  gs <- yas_spline_ekle(g, dg)
  n_cift <- nrow(g)
  n_hane <- data.table::uniqueN(g$hane)
  log_yaz("C0: ", bicim_n(n_cift), " çift, ", bicim_n(n_hane), " hane")
  sayi_ekle(kayit, "C0.n_couples", n_cift, basamak = 0, n = n_cift)
  sayi_ekle(kayit, "C0.n_households", n_hane, basamak = 0, n = n_hane)
  n_disari <- sum(is.na(g$k_et_seyrek) | is.na(g$e_et_seyrek))
  d_ekle("C0 meat: pairs removed from the denominator equal pairs with a vegetarian or vegan answer in either spouse",
         n_disari == sum(g$k_et_hic == 1L | g$e_et_hic == 1L), n_disari)
  sayi_ekle(kayit, "C0.meat.excluded_pairs", n_disari, basamak = 0, n = n_disari)
  d_ekle("C0 meat: vegetarian or vegan answers of wives and of husbands are each at least 20 and are not published separately",
         sum(g$k_et_hic == 1L) >= MIN_N && sum(g$e_et_hic == 1L) >= MIN_N, "not shown")

  blok <- c_gosterge_blogu(kayit, "C0", gs, dg, C_GYKA, "C0", TRUE, d_ekle)

  log_yaz("C0 kappa bootstrap başlıyor (B = ", B_BOOTSTRAP, ")")
  sutun_kappa <- unlist(lapply(C_GYKA, function(x) c(x$ok, x$oe)), use.names = FALSE)
  gb <- g[, c("hane", "cift", "katman", "w", sutun_kappa), with = FALSE]
  bs <- hane_bootstrap(gb, c_kappa_istatistigi(C_GYKA), B = B_BOOTSTRAP, sira_yeniden = FALSE, ilerleme = 500L)
  d_ekle("C0 bootstrap strata", bs$katman_sayisi >= 2L, bs$katman_sayisi)
  log_yaz("C0 kappa bootstrap bitti, ", round(bs$sure_sn), " sn")
  uyum <- c_uyum_blogu(kayit, "C0", g, C_GYKA, "C0", bs, d_ekle)
  c_boot_kayit(kayit, "C0", bs)
  capraz <- data.table::rbindlist(lapply(names(C_GYKA), function(nm) {
    tb <- c_capraz_tablo(g, "C0", C_GYKA[[nm]], d_ekle)
    sayi_ekle(kayit, paste0("C0.", nm, ".crosstab_categories"), max(tb$row_order) - 1L, basamak = 0, birim = "categories",
              n = tb[wife_codes == "all" & husband_codes == "all", n_couples])
    tb
  }))
  tablo_ekle(kayit, "C0_spouse_crosstab", capraz, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Cross-tabulation of wives' and husbands' reported food consumption frequency, GYKA 2025",
             dipnot = "Couples in which both spouses answered the item, including couples with a vegetarian or vegan answer. weighted_percent is the survey-weighted percentage of all couples in the table; n_couples is unweighted. Adjacent response categories are combined, with the same categories for wives and husbands, until every cell has at least 20 couples.")

  dec <- data.table::rbindlist(lapply(names(C_GYKA), function(nm) {
    x <- C_GYKA[[nm]]
    cf <- c_cift_filtre(g, x$k, x$e)
    data.table::rbindlist(lapply(1:10, function(k) {
      a <- cf[q10 == k]
      w <- c_duzey_satiri("C0", x$ad, as.character(k), "Wives", a[[x$k]], a)
      h <- c_duzey_satiri("C0", x$ad, as.character(k), "Husbands", a[[x$e]], a)
      f <- ortalama_kume(a[[x$k]] - a[[x$e]], a)
      data.table::data.table(
        analysis = "C0", indicator = x$ad, income_decile = k,
        income_rank_min = min(a$R), income_rank_max = max(a$R),
        wife_proportion = w$proportion, wife_ci_low = w$ci_low, wife_ci_high = w$ci_high,
        husband_proportion = h$proportion, husband_ci_low = h$ci_low, husband_ci_high = h$ci_high,
        difference_percentage_points = f$tahmin * 100, difference_ci_low = f$alt * 100, difference_ci_high = f$ust * 100,
        ci_type = w$ci_type, n_couples = w$n_couples, n_households = w$n_households
      )
    }))
  }))
  n_denetle(dec$n_couples, "C0 figure 3(a) data")
  n_denetle(dec$n_households, "C0 figure 3(a) data, households")
  et_ad <- C_GYKA[["meat"]]$ad
  d_ekle("C0 deciles: couples outside the meat denominator, summed over deciles, equal the excluded pairs",
         sum(dec[indicator == C_GYKA[["fruit"]]$ad]$n_couples) - sum(dec[indicator == et_ad]$n_couples) == n_disari, n_disari)
  dec[indicator == et_ad, `:=`(n_couples = NA, n_households = NA)]
  figur_verisi_yaz(dec, "C0_figure3a_income_decile_levels.csv")
  for (nm in names(C_GYKA)) {
    for (k in c(1L, 10L)) {
      r <- dec[indicator == C_GYKA[[nm]]$ad & income_decile == k]
      n_r <- if (nm == "meat") NULL else r$n_couples
      aralik_ekle(kayit, paste0("C0.", nm, ".wife_level.d", k), r$wife_proportion, r$wife_ci_low, r$wife_ci_high,
                  aralik_turu = r$ci_type, yuzde = TRUE, n = n_r)
      aralik_ekle(kayit, paste0("C0.", nm, ".husband_level.d", k), r$husband_proportion, r$husband_ci_low, r$husband_ci_high,
                  aralik_turu = r$ci_type, yuzde = TRUE, n = n_r)
    }
  }
  tablo_ekle(kayit, "C0_levels_by_income_decile", dec, "Supplementary", n_sutunlari = NULL,
             baslik = "Proportion of wives and husbands reporting each food consumption frequency indicator by household income decile, GYKA 2025",
             dipnot = paste0("Couples in which both spouses answered the item; couples with a vegetarian or vegan answer in either spouse are outside the denominator of the meat, chicken, or fish indicator (", bicim_n(n_disari), " couples across all deciles; per-decile counts of couples and households are not shown for this indicator). Deciles of the weighted household income rank of couples (descriptive; unequal weighted sizes because of tied incomes). Indicators: meat, chicken, or fish less than once a week; fruit every day; vegetables or salad every day. 95% CI, household-clustered. The difference columns are in percentage points."))

  fark_grup <- data.table::copy(blok$fark_grup)
  fark_grup[, group := factor(group, levels = c("All couples", "Not deprived", "Deprived"))]
  data.table::setorderv(fark_grup, c("indicator", "group"))
  fark_grup[, group := as.character(group)]
  fig3b <- fark_grup[, list(indicator, group, difference_percentage_points = estimate, ci_low, ci_high, ci_type, n_couples)]
  n_denetle(fig3b$n_couples, "C0 figure 3(b) data")
  figur_verisi_yaz(fig3b, "C0_figure3b_difference_by_deprivation.csv")
  tablo_ekle(kayit, "C0_difference_all_couples", blok$fark_tum, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Within-couple difference (wife minus husband) in reported food consumption frequency indicators, all couples, GYKA 2025",
             dipnot = "Difference in the proportion reporting the indicator, percentage points, among couples in which both spouses answered. Meat, chicken, or fish: less than once a week, couples with a vegetarian or vegan answer in either spouse are outside the denominator. Fruit and vegetables or salad: every day. 95% CI, household-clustered. mdd is 2.8 times the standard error.")
  tablo_ekle(kayit, "C0_difference_by_deprivation", fark_grup, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Within-couple difference (wife minus husband) in reported food consumption frequency indicators by meal-affordability deprivation (marker), GYKA 2025",
             dipnot = "Percentage points. 95% CI, household-clustered. The deprived and not deprived rows are not adjusted; the adjusted contrast is in the models table.")
  tablo_ekle(kayit, "C0_models", blok$modeller, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Reported food consumption frequency indicators of wives and husbands and the within-couple difference on household income rank and on meal-affordability deprivation (marker), GYKA 2025",
             dipnot = "Weighted linear probability models with natural cubic splines of both spouses' ages (4 df each); coefficients in percentage points. The income rank coefficient is per full range of the rank (richest versus poorest household). The difference coefficient equals the wife's coefficient minus the husband's. 95% CI, household-clustered. mdd is 2.8 times the standard error.")
  tablo_ekle(kayit, "C0_agreement", uyum$uyum, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Agreement between spouses in reported food consumption frequency, GYKA 2025",
             dipnot = "Ordered frequency categories (meat, chicken, or fish: 0 to 3; fruit and vegetables or salad: 0 to 5). For meat, chicken, or fish the agreement statistics include couples in which either spouse answered never (vegetarian or vegan; category 0), whereas the difference and level tables of the same indicator leave these couples out of the denominator; the n_couples column gives the number of couples behind each row. Weighted kappa with linear disagreement weights and survey-weighted cross-table; interval is a 95% bootstrap interval, region-stratified household bootstrap (B = 2000). wife_lower_share is the proportion of couples in which the wife reports the less frequent category; husband_lower_share likewise. Same-category and lower-frequency shares: 95% CI, household-clustered. The survey does not record who answered, so agreement may partly reflect one person answering for both.")
  tablo_ekle(kayit, "C0_marginal_distributions", uyum$marjinal, "Supplementary", n_sutunlari = c("n_wives", "n_husbands"),
             baslik = "Marginal distributions of wives' and husbands' reported food consumption frequency, GYKA 2025",
             dipnot = "Survey-weighted shares over the ordered categories; n columns are unweighted counts of couples (wives and husbands in the same couples). For meat, chicken, or fish, the counts in the categories never (vegetarian or vegan) and less than once a week are not shown, because with the number of couples left out of the meat indicator they would reveal counts below 20.")
  kayit$tablolar$C0_marginal_distributions$veri <- c_et_marjinal_gizle(kayit$tablolar$C0_marginal_distributions$veri)

  ta <- turetilmis_oku("ciftler_tsa2022")[analiz == 1L]
  if (nrow(ta) == 0L) stop("modul_C: TSA analiz örneklemi boş.")
  yoksun_tsa <- "yoksun" %in% names(ta) && any(!is.na(ta$yoksun))
  d_ekle("TSA: deprivation marker is not available in the file, models use the income rank only", !yoksun_tsa, yoksun_tsa)
  ta[, k_sekerli_hergun := as.integer(k_sekerli_sik == 4L)]
  ta[, e_sekerli_hergun := as.integer(e_sekerli_sik == 4L)]
  ta[, k_meyvesuyu_hergun := as.integer(k_meyvesuyu_sik == 4L)]
  ta[, e_meyvesuyu_hergun := as.integer(e_meyvesuyu_sik == 4L)]
  dgt <- yas_dugumleri(ta)
  tas <- yas_spline_ekle(ta, dgt)
  n_t <- nrow(ta)
  log_yaz("C1: ", bicim_n(n_t), " çift, ", bicim_n(data.table::uniqueN(ta$hane)), " hane")
  sayi_ekle(kayit, "C1.n_couples", n_t, basamak = 0, n = n_t)
  sayi_ekle(kayit, "C1.n_households", data.table::uniqueN(ta$hane), basamak = 0, n = data.table::uniqueN(ta$hane))
  blok_t <- c_gosterge_blogu(kayit, "C1", tas, dgt, C_TSA, "C1", yoksun_tsa, d_ekle)

  log_yaz("C1 kappa bootstrap başlıyor (B = ", B_BOOTSTRAP, ")")
  sutun_t <- unlist(lapply(C_TSA, function(x) c(x$ok, x$oe)), use.names = FALSE)
  gt <- ta[, c("hane", "cift", "katman", "w", sutun_t), with = FALSE]
  bs_t <- hane_bootstrap(gt, c_kappa_istatistigi(C_TSA), B = B_BOOTSTRAP, sira_yeniden = FALSE, ilerleme = 500L)
  d_ekle("C1 bootstrap strata", bs_t$katman_sayisi >= 2L, bs_t$katman_sayisi)
  log_yaz("C1 kappa bootstrap bitti, ", round(bs_t$sure_sn), " sn")
  uyum_t <- c_uyum_blogu(kayit, "C1", ta, C_TSA, "C1", bs_t, d_ekle)
  c_boot_kayit(kayit, "C1", bs_t)
  capraz_t <- data.table::rbindlist(lapply(names(C_TSA), function(nm) {
    tb <- c_capraz_tablo(ta, "C1", C_TSA[[nm]], d_ekle)
    sayi_ekle(kayit, paste0("C1.", nm, ".crosstab_categories"), max(tb$row_order) - 1L, basamak = 0, birim = "categories",
              n = tb[wife_codes == "all" & husband_codes == "all", n_couples])
    tb
  }))
  tablo_ekle(kayit, "C1_spouse_crosstab", capraz_t, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Cross-tabulation of wives' and husbands' reported food consumption frequency, TSA 2022",
             dipnot = "Couples in which both spouses answered the item. weighted_percent is the survey-weighted percentage of all couples in the table; n_couples is unweighted. Adjacent response categories are combined, with the same categories for wives and husbands, until every cell has at least 20 couples. Portions are not cross-tabulated: they are recorded only for spouses who eat the item every day.")

  skor_cift <- c_cift_filtre(tas, "k_sekerli_sik", "e_sekerli_sik")
  fs <- ortalama_kume(skor_cift$k_sekerli_sik - skor_cift$e_sekerli_sik, skor_cift)
  skor_satir <- c_satir("C1", "Sugar-sweetened soft drink frequency category score (0\u20134)", "All couples",
                        C_ETIKET_SONUC[["difference"]], "difference", "category score points",
                        fs$tahmin, fs$se, fs$alt, fs$ust, fs$n, fs$n_hane)
  c_sayi_satiri(kayit, "C1.sweet_score.diff", skor_satir)
  es_skor <- es_egimleri(tas, "R", dgt, "k_sekerli_sik", "e_sekerli_sik")
  d_ekle("C1 sweet score: income rank models, wife minus husband equals difference", es_skor$esitlik_sapmasi_max < 1e-10,
         formatC(es_skor$esitlik_sapmasi_max, format = "e", digits = 2))
  skor_model <- c_model_satirlari(es_skor, "R", "C1", "Sugar-sweetened soft drink frequency category score (0\u20134)",
                                  "Income rank model", "category score points per full range of the household income rank", 1)
  c_sayi_satiri(kayit, "C1.sweet_score.slope_r", skor_model[outcome == C_ETIKET_SONUC[["difference"]]])
  c_sayi_satiri(kayit, "C1.sweet_score.slope_r_wife", skor_model[outcome == "Wives"])
  c_sayi_satiri(kayit, "C1.sweet_score.slope_r_husband", skor_model[outcome == "Husbands"])

  porsiyon <- list(fruit_portion = list(k = "k_meyve_porsiyon", e = "e_meyve_porsiyon", ad = "Fruit portions among spouses who both eat fruit every day"),
                   veg_portion = list(k = "k_sebze_porsiyon", e = "e_sebze_porsiyon", ad = "Vegetable or salad portions among spouses who both eat them every day"))
  por_fark <- list()
  por_model <- list()
  por_duzey <- list()
  for (nm in names(porsiyon)) {
    x <- porsiyon[[nm]]
    cf <- c_cift_filtre(tas, x$k, x$e)
    fark <- ortalama_kume(cf[[x$k]] - cf[[x$e]], cf)
    satir <- c_satir("C1", x$ad, "Couples in which both spouses eat it every day", C_ETIKET_SONUC[["difference"]], "difference",
                     "portions per day", fark$tahmin, fark$se, fark$alt, fark$ust, fark$n, fark$n_hane)
    por_fark[[nm]] <- satir
    c_sayi_satiri(kayit, paste0("C1.", nm, ".diff"), satir)
    wl <- ortalama_kume(cf[[x$k]], cf)
    hl <- ortalama_kume(cf[[x$e]], cf)
    por_duzey[[nm]] <- data.table::data.table(analysis = "C1", indicator = x$ad, wife_mean = wl$tahmin, wife_ci_low = wl$alt,
                                              wife_ci_high = wl$ust, husband_mean = hl$tahmin, husband_ci_low = hl$alt,
                                              husband_ci_high = hl$ust, ci_type = wl$aralik_turu, unit = "portions per day",
                                              n_couples = wl$n, n_households = wl$n_hane)
    aralik_ekle(kayit, paste0("C1.", nm, ".wife_mean"), wl$tahmin, wl$alt, wl$ust, aralik_turu = wl$aralik_turu, birim = "portions per day", n = wl$n)
    aralik_ekle(kayit, paste0("C1.", nm, ".husband_mean"), hl$tahmin, hl$alt, hl$ust, aralik_turu = hl$aralik_turu, birim = "portions per day", n = hl$n)
    es <- es_egimleri(tas, "R", dgt, x$k, x$e)
    d_ekle(paste0("C1 ", nm, ": income rank models, wife minus husband equals difference"), es$esitlik_sapmasi_max < 1e-10,
           formatC(es$esitlik_sapmasi_max, format = "e", digits = 2))
    d_ekle(paste0("C1 ", nm, ": model sample equals the couples in which both spouses report portions"), es$n_cift == nrow(cf), es$n_cift)
    m <- c_model_satirlari(es, "R", "C1", x$ad, "Income rank model", "portions per day per full range of the household income rank", 1)
    por_model[[nm]] <- m
    c_sayi_satiri(kayit, paste0("C1.", nm, ".slope_r"), m[outcome == C_ETIKET_SONUC[["difference"]]])
    c_sayi_satiri(kayit, paste0("C1.", nm, ".slope_r_wife"), m[outcome == "Wives"])
    c_sayi_satiri(kayit, paste0("C1.", nm, ".slope_r_husband"), m[outcome == "Husbands"])
  }

  tablo_ekle(kayit, "C1_difference_all_couples", data.table::rbindlist(list(blok_t$fark_tum, skor_satir, data.table::rbindlist(por_fark))),
             "Supplementary", n_sutunlari = "n_couples",
             baslik = "Within-couple difference (wife minus husband) in reported food consumption frequency indicators, portions, sugar-sweetened soft drink frequency and 100% fruit or vegetable juice frequency, TSA 2022",
             dipnot = "Proportion indicators in percentage points (fruit every day, vegetables or salad every day, sugar-sweetened soft drinks once a day or more, 100% fruit or vegetable juice once a day or more). Portions are reported only by respondents who eat the item every day and are analysed in couples in which both spouses did; the unit is portions per day as recorded. The sugar-sweetened soft drink category score treats the five ordered categories as scores 0 to 4. 95% CI, household-clustered. mdd is 2.8 times the standard error.")
  tablo_ekle(kayit, "C1_portion_levels", data.table::rbindlist(por_duzey), "Supplementary", n_sutunlari = "n_couples",
             baslik = "Mean reported portions of fruit and of vegetables or salad among couples in which both spouses eat the item every day, TSA 2022",
             dipnot = "Portions per day as recorded, unweighted by trimming. 95% CI, household-clustered.")
  tablo_ekle(kayit, "C1_models", data.table::rbindlist(list(blok_t$modeller, skor_model, data.table::rbindlist(por_model))),
             "Supplementary", n_sutunlari = "n_couples",
             baslik = "Reported food consumption frequency of wives and husbands and the within-couple difference on household income rank, TSA 2022",
             dipnot = "Weighted linear models with natural cubic splines of both spouses' ages (4 df each). Proportion indicators in percentage points per full range of the household income rank; the income rank is the weighted rank of equivalized household income built from the income band midpoint. The difference coefficient equals the wife's coefficient minus the husband's. 95% CI, household-clustered. mdd is 2.8 times the standard error. The survey has no meal-affordability item, so no deprivation model is fitted.")
  tablo_ekle(kayit, "C1_agreement", uyum_t$uyum, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Agreement between spouses in reported food consumption frequency, TSA 2022",
             dipnot = "Five ordered frequency categories scored 0 to 4. Weighted kappa with linear disagreement weights and survey-weighted cross-table; interval is a 95% bootstrap interval, region-stratified household bootstrap (B = 2000). Same-category and lower-frequency shares: 95% CI, household-clustered.")
  tablo_ekle(kayit, "C1_marginal_distributions", uyum_t$marjinal, "Supplementary", n_sutunlari = c("n_wives", "n_husbands"),
             baslik = "Marginal distributions of wives' and husbands' reported food consumption frequency, TSA 2022",
             dipnot = "Survey-weighted shares over the ordered categories; n columns are unweighted counts of couples.")

  denetim_tablosu <- data.table::rbindlist(denetim)
  tablo_ekle(kayit, "C_internal_checks", denetim_tablosu, "denetim", baslik = "Internal checks of the food consumption frequency analyses")
  if (any(!denetim_tablosu$passed)) stop("modul_C: iç denetim başarısız: ", paste(denetim_tablosu[passed == FALSE, check], collapse = "; "))
  kayit
}
