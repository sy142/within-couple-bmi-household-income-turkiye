S_ANKET <- c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023, both spouses aged 50+")

S_SORULAR <- c(
  S0 = "Reference estimate under the primary definition",
  S1 = "Is the result the same with a binary definition of the outcome?",
  S2 = "Does the different distribution of BMI in the two sexes carry the result?",
  S3 = "Do extreme couples carry the slope?",
  S4 = "Do the weights carry the result?",
  S5 = "How much would missing design information affect the interval?",
  S6 = "Is the slope present within region and in nuclear households?",
  S7 = "Do pregnancy and the postpartum period carry the slope?",
  S8 = "At which ages is the slope present?",
  S9 = "Do the income measure and the top group change the slope?",
  S10 = "Do extreme values carry the slope?",
  S11 = "Does the choice of denominator change the meat indicator?"
)

S_HEDEF_ETIKET <- c(
  A0.beta = "Within-couple difference (wife minus husband), slope on household income rank",
  A0.wife = "Wives, slope on household income rank",
  A0.husband = "Husbands, slope on household income rank",
  B0.delta = "Within-couple difference (wife minus husband), contrast for meal-affordability deprivation",
  B0.wife = "Wives, contrast for meal-affordability deprivation",
  B0.husband = "Husbands, contrast for meal-affordability deprivation",
  J1.slope = "Discordant couples (only one spouse with obesity): share in which the spouse with obesity is the wife, slope on household income rank",
  C0.mean_diff = "Within-couple difference (wife minus husband) in the indicator, all couples",
  C0.mean_diff_not_deprived = "Within-couple difference in the indicator, households without meal-affordability deprivation",
  C0.mean_diff_deprived = "Within-couple difference in the indicator, households with meal-affordability deprivation",
  C0.share_wives = "Share of wives reporting the indicator",
  C0.share_husbands = "Share of husbands reporting the indicator",
  C0.slope_R = "Within-couple difference in the indicator, slope on household income rank",
  C0.contrast_deprivation = "Within-couple difference in the indicator, contrast for meal-affordability deprivation"
)

S_SUTUNLAR <- c("kod", "varyant", "varyant_etiketi", "soru", "anket", "anket_kodu", "hedef", "tahmin", "se", "alt", "ust",
                "aralik_turu", "n_cift", "n_hane", "birim", "sek", "sifir_icinde", "cevirme_etkisi", "dislanan_buyukluk")

S_ADLAR_EN <- c(kod = "code", varyant = "variant", varyant_etiketi = "variant_label", soru = "question", anket = "survey",
                hedef = "target", hedef_etiketi = "target_label", tahmin = "estimate", se = "se", alt = "lower", ust = "upper",
                aralik_turu = "interval_type", n_cift = "n_couples", n_hane = "n_households", birim = "unit",
                sek = "minimum_detectable_difference", sifir_icinde = "interval_includes_zero",
                cevirme_etkisi = "deff_overturn", dislanan_buyukluk = "excluded_magnitude",
                referans = "reference_estimate", B = "B", B_gecerli = "B_valid")

S_ADIMLAR <- c("S1", "S2", "S3", "S4", "S5", "S6", "S7", "S8", "S9", "S10", "S11")

s_yukle <- function(ad) {
  dosya <- switch(ad, gyka = "ciftler_gyka2025", tsa = "ciftler_tsa2022", typa = "ciftler_typa2023")
  d <- turetilmis_oku(dosya)
  d <- d[analiz == 1L]
  d[, hane := as.character(hane)]
  d[, w1 := 1]
  list(ad = ad, d = d, dg = yas_dugumleri(d))
}

s_alt_orneklem <- function(an, maske, yeni_dugum = FALSE) {
  d <- data.table::copy(an$d[maske])
  list(ad = an$ad, d = d, dg = if (yeni_dugum) yas_dugumleri(d) else an$dg)
}

s_olcut_ekle <- function(t) {
  t <- data.table::copy(data.table::as.data.table(t))
  eski <- intersect(c("sek", "sifir_icinde", "varyans_carpani", "cevirme_etkisi", "dislanan_buyukluk"), names(t))
  if (length(eski) > 0L) t[, (eski) := NULL]
  belirsizlik_olcutleri(t)
}

s_es_satirlari <- function(es, maruz, onek, carpan, birim) {
  t <- es$tablo[terim == maruz]
  eslem <- c(difference = if (onek == "A0") "beta" else "delta", wife = "wife", husband = "husband")
  t[, hedef := paste0(onek, ".", eslem[sonuc])]
  t[, `:=`(tahmin = tahmin * carpan, se = se * carpan, alt = alt * carpan, ust = ust * carpan, birim = birim)]
  t[, list(hedef, tahmin, se, alt, ust, aralik_turu, n_cift, n_hane, birim)]
}

s_j1_satiri <- function(d, dg, ek_terimler, agirlik) {
  m <- obez_es_kadin_lpm(d, dg, 0, 30, "R", ek_terimler, agirlik)
  k <- m$katsayi
  data.table::data.table(hedef = "J1.slope", tahmin = 100 * k$tahmin, se = 100 * k$se, alt = 100 * k$alt, ust = 100 * k$ust,
                         aralik_turu = k$aralik_turu, n_cift = k$n_cift, n_hane = k$n_hane, birim = "percentage points")
}

s_meta <- function(t, kod, varyant, etiket, an_kod) {
  t <- s_olcut_ekle(t)
  t[, `:=`(kod = kod, varyant = varyant, varyant_etiketi = etiket, soru = S_SORULAR[[kod]],
           anket = S_ANKET[[an_kod]], anket_kodu = an_kod)]
  data.table::setcolorder(t, S_SUTUNLAR)
  t[]
}

s_satirlar <- function(d, dg, kod, varyant, etiket, an_kod, hedefler = c("A0", "B0", "J1"), ek_terimler = NULL,
                       agirlik = "w", k_sonuc = "k_bki", e_sonuc = "e_bki", carpan = 1, birim = "kg/m\u00b2") {
  parcalar <- list()
  if ("A0" %in% hedefler) {
    es <- es_egimleri(d, "R", dg, k_sonuc, e_sonuc, ek_terimler, agirlik)
    parcalar[["A0"]] <- s_es_satirlari(es, "R", "A0", carpan, birim)
  }
  if ("B0" %in% hedefler && "yoksun" %in% names(d)) {
    es <- es_egimleri(d, "yoksun", dg, k_sonuc, e_sonuc, ek_terimler, agirlik)
    parcalar[["B0"]] <- s_es_satirlari(es, "yoksun", "B0", carpan, birim)
  }
  if ("J1" %in% hedefler) parcalar[["J1"]] <- s_j1_satiri(d, dg, ek_terimler, agirlik)
  s_meta(data.table::rbindlist(parcalar, use.names = TRUE), kod, varyant, etiket, an_kod)
}

s_hedefler <- function(a, j1 = TRUE) c("A0", if (a == "gyka") "B0", if (j1) "J1")

s_referans <- function(veri) {
  data.table::rbindlist(lapply(names(veri), function(a) {
    an <- veri[[a]]
    s_satirlar(an$d, an$dg, "S0", "primary", "Primary definition", a, s_hedefler(a))
  }))
}

s_s1 <- function(veri) {
  data.table::rbindlist(lapply(names(veri), function(a) {
    an <- veri[[a]]
    h <- s_hedefler(a, j1 = FALSE)
    rbind(
      s_satirlar(an$d, an$dg, "S1", "obesity_difference", "Obesity difference (percentage points)", a, h,
                 k_sonuc = "k_obez", e_sonuc = "e_obez", carpan = 100, birim = "percentage points"),
      s_satirlar(an$d, an$dg, "S1", "overweight_difference", "Overweight difference (percentage points)", a, h,
                 k_sonuc = "k_fazla", e_sonuc = "e_fazla", carpan = 100, birim = "percentage points"))
  }))
}

s_s2 <- function(veri) {
  data.table::rbindlist(lapply(names(veri), function(a) {
    an <- veri[[a]]
    d <- data.table::copy(an$d)
    mk <- agirlikli_ortalama(d$k_bki, d$w)
    me <- agirlikli_ortalama(d$e_bki, d$w)
    sk <- agirlikli_sd(d$k_bki, d$w)
    se <- agirlikli_sd(d$e_bki, d$w)
    d[, `:=`(k_z = (k_bki - mk) / sk, e_z = (e_bki - me) / se)]
    s_satirlar(d, an$dg, "S2", "bmi_z_within_sex", "BMI standardized within sex (SD units)", a, s_hedefler(a, j1 = FALSE),
               k_sonuc = "k_z", e_sonuc = "e_z", birim = "SD units")
  }))
}

s_medyan <- function(X, y, w) {
  suppressWarnings(quantreg::rq.wfit(X, y, tau = 0.5, weights = w, method = "br")$coefficients[2])
}

s_s3 <- function(veri, B) {
  data.table::rbindlist(lapply(names(veri), function(a) {
    an <- veri[[a]]
    ds <- yas_spline_ekle(an$d, an$dg)
    sp <- spline_adlari(an$dg)
    yk <- a == "gyka"
    istat <- function(v) {
      S <- as.matrix(v[, sp, with = FALSE])
      out <- c(A0.beta = unname(s_medyan(cbind(1, v$R, S), v$D, v$w)))
      if (yk) out <- c(out, B0.delta = unname(s_medyan(cbind(1, v$yoksun, S), v$D, v$w)))
      out
    }
    db <- ds[, c("hane", "katman", "w", "gelir_es", "R", "cift", "D", sp, if (yk) "yoksun"), with = FALSE]
    t0 <- Sys.time()
    bs <- hane_bootstrap(db, istat, B = B)
    log_yaz("S3 ", a, ": median regression bootstrap ", B, " replicates, ", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s")
    ar <- bs$aralik
    t <- data.table::data.table(hedef = ar$istatistik, tahmin = ar$tahmin, se = ar$bootstrap_se, alt = ar$boot_alt, ust = ar$boot_ust,
                                aralik_turu = ar$aralik_turu, n_cift = nrow(an$d), n_hane = data.table::uniqueN(an$d$hane), birim = "kg/m\u00b2",
                                B = ar$B, B_gecerli = ar$B_gecerli)
    s_meta(t, "S3", "median_regression", "Median regression (weighted)", a)
  }))
}

s_s4 <- function(veri) {
  data.table::rbindlist(lapply(names(veri), function(a) {
    an <- veri[[a]]
    d2 <- data.table::copy(an$d)
    d2[, R := gelir_sirasi(gelir_es, w1)]
    rbind(
      s_satirlar(an$d, an$dg, "S4", "unweighted", "Unweighted estimation, income rank as defined", a, s_hedefler(a), agirlik = "w1"),
      s_satirlar(d2, an$dg, "S4", "unweighted_rank", "Unweighted estimation, income rank unweighted", a, c("A0", "J1"), agirlik = "w1"))
  }))
}

s_boot_istat <- function(sp, yoksun_var) {
  force(sp)
  force(yoksun_var)
  function(v) {
    S <- as.matrix(v[, sp, with = FALSE])
    X <- cbind(1, v$R, S)
    b <- stats::lm.wfit(X, cbind(v$k_bki, v$e_bki), v$w)$coefficients
    out <- c(A0.beta = b[2, 1] - b[2, 2], A0.wife = b[2, 1], A0.husband = b[2, 2])
    if (yoksun_var) {
      bd <- stats::lm.wfit(cbind(1, v$yoksun, S), cbind(v$k_bki, v$e_bki), v$w)$coefficients
      out <- c(out, B0.delta = bd[2, 1] - bd[2, 2], B0.wife = bd[2, 1], B0.husband = bd[2, 2])
    }
    u <- which(v$uyumsuz == 1L)
    bj <- stats::lm.wfit(X[u, , drop = FALSE], v$obez_es_kadin[u], v$w[u])$coefficients
    c(out, J1.slope = 100 * bj[2])
  }
}

s_s5 <- function(veri, ref, B) {
  tablolar <- list()
  for (a in names(veri)) {
    an <- veri[[a]]
    ds <- yas_spline_ekle(an$d, an$dg)
    sp <- spline_adlari(an$dg)
    yk <- a == "gyka"
    istat <- s_boot_istat(sp, yk)
    db <- ds[, c("hane", "katman", "w", "gelir_es", "R", "cift", "k_bki", "e_bki", "uyumsuz", "obez_es_kadin", sp, if (yk) "yoksun"), with = FALSE]
    t0 <- Sys.time()
    bs <- hane_bootstrap(db, istat, B = B)
    log_yaz("S5 ", a, ": region-stratified household bootstrap ", B, " replicates, ", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s; strata ",
            bs$katman_sayisi, ", households ", bicim_n(bs$hane_sayisi))
    r <- ref[anket_kodu == a & hedef %in% names(bs$tahmin)]
    r <- r[match(names(bs$tahmin), hedef)]
    sapma <- max(abs(r$tahmin - as.numeric(bs$tahmin)))
    log_yaz("S5 ", a, ": largest difference between bootstrap point estimates and the reference estimates ", format(sapma, digits = 3))
    if (sapma > 1e-8) stop("S5: bootstrap tam orneklem tahmini referans tahminle ayni degil (", a, ")")
    ar <- bs$aralik
    sek_c <- sek(r$se)
    sek_b <- sek(ar$bootstrap_se)
    cev_b <- cevirme_etkisi(r$tahmin, ar$bootstrap_se, ar$boot_alt, ar$boot_ust)
    tablolar[[a]] <- data.table::data.table(
      kod = "S5", anket = S_ANKET[[a]], anket_kodu = a, hedef = ar$istatistik, birim = r$birim,
      tahmin = r$tahmin, se = r$se, alt = r$alt, ust = r$ust, aralik_turu = r$aralik_turu,
      boot_se = ar$bootstrap_se, boot_alt = ar$boot_alt, boot_ust = ar$boot_ust, boot_aralik_turu = ar$aralik_turu,
      se_orani = ar$bootstrap_se / r$se,
      alt_15 = r$tahmin - 1.96 * sqrt(1.5) * r$se, ust_15 = r$tahmin + 1.96 * sqrt(1.5) * r$se,
      alt_2 = r$tahmin - 1.96 * sqrt(2) * r$se, ust_2 = r$tahmin + 1.96 * sqrt(2) * r$se,
      sek = sek_c, sek_boot = sek_b,
      cevirme_etkisi = r$cevirme_etkisi,
      cevirme_etkisi_boot = cev_b,
      varyans_carpani = r$varyans_carpani,
      n_cift = r$n_cift, n_hane = r$n_hane, B = ar$B, B_gecerli = ar$B_gecerli
    )
    z <- tablolar[[a]]
    si <- sifir_icinde(z$alt, z$ust)
    si_b <- sifir_icinde(z$boot_alt, z$boot_ust)
    si_15 <- sifir_icinde(z$alt_15, z$ust_15)
    si_2 <- sifir_icinde(z$alt_2, z$ust_2)
    tablolar[[a]][, `:=`(sifir_icinde = si, sifir_icinde_boot = si_b, sifir_icinde_15 = si_15, sifir_icinde_2 = si_2)]
  }
  data.table::rbindlist(tablolar)
}

s_s6 <- function(veri) {
  parcalar <- list()
  for (a in c("gyka", "tsa")) {
    an <- veri[[a]]
    if (anyNA(an$d$ibbs2)) next
    parcalar[[length(parcalar) + 1L]] <- s_satirlar(an$d, an$dg, "S6", "nuts2_region_indicators",
                                                    paste0("NUTS-2 region indicators", if (a == "tsa") " (pseudo-coded regions)" else ""),
                                                    a, s_hedefler(a), ek_terimler = "factor(ibbs2)")
  }
  an <- veri$gyka
  cek <- s_alt_orneklem(an, an$d$cekirdek == 1L)
  parcalar[[length(parcalar) + 1L]] <- s_satirlar(cek$d, cek$dg, "S6", "nuclear_households", "Nuclear households only", "gyka", s_hedefler("gyka"))
  data.table::rbindlist(parcalar)
}

s_s7 <- function(veri) {
  an <- veri$gyka
  alt <- s_alt_orneklem(an, an$d$bebek_var == 0L)
  s_satirlar(alt$d, alt$dg, "S7", "no_infant_households", "Households with a member aged about 0\u201317 months excluded", "gyka", s_hedefler("gyka"))
}

S_YAS_ETIKET <- c(g1 = "Wife aged 18\u201334", g2 = "Wife aged 35\u201349", g3 = "Wife aged 50\u201364", g4 = "Wife aged 65 or older")

s_yas_grubu <- function(yas) cut(yas, c(-Inf, 34, 49, 64, Inf), labels = c("g1", "g2", "g3", "g4"))

s_s8 <- function(veri) {
  parcalar <- list()
  etkilesim <- list()
  for (a in names(veri)) {
    an <- veri[[a]]
    d <- an$d
    tanimlar <- list()
    if (a != "typa") {
      tanimlar[["both_under_50"]] <- list(e = "Both spouses younger than 50", m = d$k_yas < 50 & d$e_yas < 50)
      tanimlar[["both_50_plus"]] <- list(e = "Both spouses aged 50 or older", m = d$k_yas >= 50 & d$e_yas >= 50)
    }
    if (a == "gyka") {
      tanimlar[["both_50_plus_rank_within"]] <- list(e = "Both spouses aged 50 or older, household income rank recomputed among these couples",
                                                     m = d$k_yas >= 50 & d$e_yas >= 50, sira = TRUE)
    }
    g <- s_yas_grubu(d$k_yas)
    for (gg in levels(g)) {
      if (sum(g == gg, na.rm = TRUE) >= 20L) tanimlar[[paste0("wife_age_", gg)]] <- list(e = S_YAS_ETIKET[[gg]], m = !is.na(g) & g == gg)
    }
    for (v in names(tanimlar)) {
      alt <- s_alt_orneklem(an, tanimlar[[v]]$m, yeni_dugum = TRUE)
      yeniden <- isTRUE(tanimlar[[v]]$sira)
      if (yeniden) alt$d[, R := gelir_sirasi(gelir_es, w)]
      parcalar[[length(parcalar) + 1L]] <- s_satirlar(alt$d, alt$dg, "S8", v, tanimlar[[v]]$e, a, if (yeniden) "A0" else s_hedefler(a))
    }
    dd <- data.table::copy(d)
    dd[, ygrp := droplevels(s_yas_grubu(k_yas))]
    dsp <- yas_spline_ekle(dd, an$dg)
    formul <- stats::as.formula(paste("D ~ ygrp + R:ygrp +", paste(spline_adlari(an$dg), collapse = " + ")), env = globalenv())
    m <- model_kume(formul, dsp, "w", "hane")
    adlar <- grep("^ygrp.*:R$", names(m$b), value = TRUE)
    if (length(adlar) == 0L) stop("S8: etkilesim terimleri bulunamadi (", a, ")")
    gruplar <- sub("^ygrp(.*):R$", "\\1", adlar)
    nn <- as.integer(table(dd$ygrp)[gruplar])
    nh <- dd[, list(h = data.table::uniqueN(hane)), by = ygrp]
    nh <- as.integer(nh$h[match(gruplar, as.character(nh$ygrp))])
    L <- matrix(0, length(adlar), length(m$b), dimnames = list(NULL, names(m$b)))
    for (j in seq_along(adlar)) L[j, adlar[j]] <- 1
    sl <- dogrusal_kombinasyon(m, L, ad = paste0("A0.slope_", gruplar))
    sl[, `:=`(n_cift = nn, n_hane = nh)]
    if (length(adlar) > 1L) {
      Lk <- matrix(0, length(adlar) - 1L, length(m$b), dimnames = list(NULL, names(m$b)))
      for (j in 2:length(adlar)) {
        Lk[j - 1L, adlar[j]] <- 1
        Lk[j - 1L, adlar[1L]] <- -1
      }
      kr <- dogrusal_kombinasyon(m, Lk, ad = paste0("A0.contrast_", gruplar[-1L], "_vs_", gruplar[1L]))
      kr[, n_cift := m$n_cift]
      sl <- rbind(sl, kr)
    }
    data.table::setnames(sl, "ad", "hedef")
    sl[, birim := "kg/m\u00b2"]
    et <- s_meta(sl[, list(hedef, tahmin, se, alt, ust, aralik_turu, n_cift, n_hane, birim)], "S8", "age_interaction",
                 "Wife's age group by income rank interaction", a)
    etkilesim[[a]] <- et
  }
  list(satirlar = data.table::rbindlist(parcalar), etkilesim = data.table::rbindlist(etkilesim))
}

s_s9 <- function(veri) {
  parcalar <- list()
  an <- veri$gyka
  d2 <- data.table::copy(an$d)
  d2[, hg110 := kalan_gelir + k_emek + e_emek]
  d2[, oran_ol := hg110 / gelir_es]
  hane_oran <- d2[, list(n = data.table::uniqueN(round(oran_ol, 6))), by = hane]
  log_yaz("S9: reconstructed household income / equivalized income: minimum ", format(min(d2$oran_ol), digits = 6),
          ", maximum ", format(max(d2$oran_ol), digits = 6), ", distinct values ", data.table::uniqueN(round(d2$oran_ol, 6)),
          "; households with more than one ratio: ", sum(hane_oran$n > 1L), "; non-positive income: ", sum(d2$hg110 <= 0))
  if (any(hane_oran$n > 1L) || min(d2$oran_ol) < 1.5 - 1e-9 || any(d2$hg110 <= 0)) stop("S9: yeniden kurulan hane geliri tutarli degil")
  d2[, oran_ol := NULL]
  d2[, R := gelir_sirasi(hg110, w)]
  parcalar[[1L]] <- s_satirlar(d2, an$dg, "S9", "not_equivalized", "Rank of non-equivalized household income", "gyka", c("A0", "J1"))
  an <- veri$tsa
  d2 <- data.table::copy(an$d)
  d2[, R := gelir_sirasi(gelir_bant, w)]
  parcalar[[2L]] <- s_satirlar(d2, an$dg, "S9", "raw_band_rank", "Rank of the raw income band", "tsa", c("A0", "J1"))
  an <- veri$typa
  d2 <- data.table::copy(an$d)
  d2[, R := gelir_sirasi(hane_gelir / sqrt(hane_buyukluk), w)]
  parcalar[[3L]] <- s_satirlar(d2, an$dg, "S9", "sqrt_scale", "Household income divided by the square root of household size", "typa", c("A0", "J1"))

  an <- veri$gyka
  alt <- s_alt_orneklem(an, an$d$R < 0.9)
  parcalar[[4L]] <- s_satirlar(alt$d, alt$dg, "S9", "below_top_decile", "Couples below the top income decile", "gyka", c("A0", "J1"))
  at <- veri$tsa
  if (!"fert_bosluk" %in% names(at$d) || anyNA(at$d$fert_bosluk)) stop("S9: TSA fert_bosluk bayragi yok ya da eksik")
  alt <- s_alt_orneklem(at, at$d$fert_bosluk == 0L)
  log_yaz("S9: TSA couples in households with a gap in the person row number excluded: ", maske_n(sum(at$d$fert_bosluk == 1L), sum(at$d$fert_bosluk == 1L)))
  parcalar[[length(parcalar) + 1L]] <- s_satirlar(alt$d, alt$dg, "S9", "no_person_number_gap",
                                                  "Couples in households with a gap in the person row number excluded", "tsa", "A0")
  n_satir <- length(parcalar)

  d3 <- data.table::copy(an$d)
  d3[, `:=`(Ra = pmin(R, 0.9), Rb = pmin(pmax(R - 0.9, 0), 0.05), Rc = pmax(R - 0.95, 0))]
  m <- esas_model(d3, an$dg, "D", "Ra", c("Rb", "Rc"))
  k <- katsayi_al(m, c("Ra", "Rb", "Rc"))
  genislik <- c(Ra = 0.9, Rb = 0.05, Rc = 0.05)
  ad_seg <- c(Ra = "r00_r90", Rb = "r90_r95", Rc = "r95_r100")
  seg <- data.table::rbindlist(lapply(seq_len(nrow(k)), function(i) {
    z <- k[i]
    g <- genislik[[z$terim]]
    data.table::data.table(
      hedef = c(paste0("A0.slope_", ad_seg[[z$terim]]), paste0("A0.change_", ad_seg[[z$terim]])),
      tahmin = c(z$tahmin, z$tahmin * g), se = c(z$se, z$se * g), alt = c(z$alt, z$alt * g), ust = c(z$ust, z$ust * g),
      aralik_turu = z$aralik_turu, n_cift = z$n_cift, n_hane = z$n_hane,
      birim = c("kg/m\u00b2 per unit of income rank", "kg/m\u00b2 across the segment"))
  }))
  parcalar[[length(parcalar) + 1L]] <- s_meta(seg, "S9", "piecewise_top", "Piecewise slopes (income rank below 0.90, 0.90\u20130.95, 0.95\u20131)", "gyka")

  ustd <- an$d[R >= 0.9]
  ustd[, yari := as.integer(R >= 0.95)]
  yarilar <- lapply(c(0L, 1L), function(h) ortalama_kume(ustd[yari == h, D], ustd[yari == h]))
  mf <- model_kume(D ~ yari, ustd, "w", "hane")
  kf <- katsayi_al(mf, "yari")
  alt_t <- data.table::rbindlist(list(
    data.table::data.table(hedef = "A0.mean_difference_r90_r95", tahmin = yarilar[[1]]$tahmin, se = yarilar[[1]]$se, alt = yarilar[[1]]$alt,
                           ust = yarilar[[1]]$ust, aralik_turu = yarilar[[1]]$aralik_turu, n_cift = yarilar[[1]]$n, n_hane = yarilar[[1]]$n_hane, birim = "kg/m\u00b2"),
    data.table::data.table(hedef = "A0.mean_difference_r95_r100", tahmin = yarilar[[2]]$tahmin, se = yarilar[[2]]$se, alt = yarilar[[2]]$alt,
                           ust = yarilar[[2]]$ust, aralik_turu = yarilar[[2]]$aralik_turu, n_cift = yarilar[[2]]$n, n_hane = yarilar[[2]]$n_hane, birim = "kg/m\u00b2"),
    data.table::data.table(hedef = "A0.upper_half_minus_lower_half", tahmin = kf$tahmin, se = kf$se, alt = kf$alt, ust = kf$ust,
                           aralik_turu = kf$aralik_turu, n_cift = kf$n_cift, n_hane = kf$n_hane, birim = "kg/m\u00b2")))
  parcalar[[length(parcalar) + 1L]] <- s_meta(alt_t, "S9", "top_decile_halves", "Two halves of the top income decile", "gyka")
  list(satirlar = data.table::rbindlist(parcalar[seq_len(n_satir)]), parcali = data.table::rbindlist(parcalar[-seq_len(n_satir)]))
}

s_s10 <- function(veri) {
  data.table::rbindlist(lapply(names(veri), function(a) {
    an <- veri[[a]]
    alt <- s_alt_orneklem(an, an$d$k_bki >= 15 & an$d$k_bki <= 50 & an$d$e_bki >= 15 & an$d$e_bki <= 50)
    s_satirlar(alt$d, alt$dg, "S10", "bmi_15_50", "Plausibility limit BMI 15\u201350 kg/m\u00b2", a, s_hedefler(a))
  }))
}

s_s11 <- function(an) {
  d <- data.table::copy(an$d)
  d[, `:=`(k_s11 = ifelse(k_et_hic == 1L, 1L, k_et_seyrek), e_s11 = ifelse(e_et_hic == 1L, 1L, e_et_seyrek))]
  tanimlar <- list(
    list(v = "vegetarian_removed", etiket = "Vegetarian or vegan answers removed from the denominator", ka = "k_et_seyrek", eb = "e_et_seyrek"),
    list(v = "vegetarian_counted", etiket = "Vegetarian or vegan answers counted as less than once a week", ka = "k_s11", eb = "e_s11"))
  data.table::rbindlist(lapply(tanimlar, function(td) {
    ok <- !is.na(d[[td$ka]]) & !is.na(d[[td$eb]])
    ds <- d[ok]
    fark <- besin_gosterge_fark(ds, td$ka, td$eb, grup = "yoksun")
    f <- function(g, ad) {
      z <- fark[grup == g]
      data.table::data.table(hedef = ad, tahmin = 100 * z$fark, se = 100 * z$se, alt = 100 * z$alt, ust = 100 * z$ust,
                             aralik_turu = z$aralik_turu, n_cift = z$n_cift, n_hane = z$n_hane, birim = "percentage points")
    }
    pay <- function(y, ad) {
      z <- ortalama_kume(y, ds)
      data.table::data.table(hedef = ad, tahmin = 100 * z$tahmin, se = 100 * z$se, alt = 100 * z$alt, ust = 100 * z$ust,
                             aralik_turu = z$aralik_turu, n_cift = z$n, n_hane = z$n_hane, birim = "percent")
    }
    esR <- es_egimleri(d, "R", an$dg, td$ka, td$eb)
    esY <- es_egimleri(d, "yoksun", an$dg, td$ka, td$eb)
    sR <- s_es_satirlari(esR, "R", "A0", 100, "percentage points")[hedef == "A0.beta"][, hedef := "C0.slope_R"]
    sY <- s_es_satirlari(esY, "yoksun", "B0", 100, "percentage points")[hedef == "B0.delta"][, hedef := "C0.contrast_deprivation"]
    t <- data.table::rbindlist(list(pay(ds[[td$ka]], "C0.share_wives"), pay(ds[[td$eb]], "C0.share_husbands"),
                                    f("tum", "C0.mean_diff"), f("0", "C0.mean_diff_not_deprived"), f("1", "C0.mean_diff_deprived"), sR, sY))
    s_meta(t, "S11", td$v, td$etiket, "gyka")
  }))
}

s_referans_ekle <- function(t, ref) {
  r <- ref[, list(anket_kodu, hedef, birim, referans = tahmin)]
  t <- merge(t, r, by = c("anket_kodu", "hedef", "birim"), all.x = TRUE, sort = FALSE)
  t[]
}

s_hedef_etiketleri <- function() {
  e <- S_HEDEF_ETIKET
  for (g in names(S_YAS_ETIKET)) {
    e[[paste0("A0.slope_", g)]] <- paste0("Within-couple difference, slope on household income rank, ", tolower(S_YAS_ETIKET[[g]]))
  }
  gg <- names(S_YAS_ETIKET)
  for (i in 1:3) for (j in (i + 1):4) {
    e[[paste0("A0.contrast_", gg[j], "_vs_", gg[i])]] <- paste0("Difference between slopes on household income rank: ", tolower(S_YAS_ETIKET[[gg[j]]]),
                                                                " minus ", tolower(S_YAS_ETIKET[[gg[i]]]))
  }
  e[["A0.slope_r00_r90"]] <- "Within-couple difference, slope per unit of income rank between rank 0 and 0.90"
  e[["A0.slope_r90_r95"]] <- "Within-couple difference, slope per unit of income rank between rank 0.90 and 0.95"
  e[["A0.slope_r95_r100"]] <- "Within-couple difference, slope per unit of income rank between rank 0.95 and 1"
  e[["A0.change_r00_r90"]] <- "Within-couple difference, change across income rank 0\u20130.90"
  e[["A0.change_r90_r95"]] <- "Within-couple difference, change across income rank 0.90\u20130.95"
  e[["A0.change_r95_r100"]] <- "Within-couple difference, change across income rank 0.95\u20131"
  e[["A0.mean_difference_r90_r95"]] <- "Mean within-couple difference, income rank 0.90 to below 0.95"
  e[["A0.mean_difference_r95_r100"]] <- "Mean within-couple difference, income rank 0.95\u20131"
  e[["A0.upper_half_minus_lower_half"]] <- "Mean within-couple difference in the upper half of the top decile minus the lower half"
  e
}

s_tablo_en <- function(t) {
  t <- data.table::copy(data.table::as.data.table(t))
  et <- s_hedef_etiketleri()
  t[, hedef_etiketi := unname(et[hedef])]
  sira <- intersect(names(S_ADLAR_EN), names(t))
  t <- t[, sira, with = FALSE]
  data.table::setnames(t, sira, unname(S_ADLAR_EN[sira]))
  t[]
}

s_anahtarlar <- function(kayit, t, gizle = NULL) {
  anahtarlar <- paste(t$kod, t$anket_kodu, t$varyant, t$hedef, sep = ".")
  if (anyDuplicated(anahtarlar)) stop("S: yinelenen sayilar.json anahtari: ", paste(anahtarlar[duplicated(anahtarlar)], collapse = ", "))
  for (i in seq_len(nrow(t))) {
    z <- t[i]
    aralik_ekle(kayit, anahtarlar[i], z$tahmin, z$alt, z$ust, z$aralik_turu, basamak = if (z$birim == "SD units") 3 else 2,
                birim = z$birim, n = z$n_cift,
                ek = list(se = z$se, n_households = z$n_hane, minimum_detectable_difference = z$sek,
                          interval_includes_zero = z$sifir_icinde, deff_overturn = z$cevirme_etkisi,
                          excluded_magnitude = z$dislanan_buyukluk))
    if ("B" %in% names(z) && !is.na(z$B)) {
      kayit$sayilar[[anahtarlar[i]]]$B <- as.numeric(z$B)
      kayit$sayilar[[anahtarlar[i]]]$B_valid <- as.numeric(z$B_gecerli)
    }
    if (!is.null(gizle)) {
      j <- match(anahtarlar[i], gizle$anahtar)
      alanlar <- c(if (isTRUE(gizle$gc[j])) "n", if (isTRUE(gizle$gh[j])) "n_households")
      if (length(alanlar) > 0L) kayit$sayilar[[anahtarlar[i]]] <- sayim_alani_gizle(kayit$sayilar[[anahtarlar[i]]], alanlar)
    }
  }
  invisible(anahtarlar)
}

s_s5_satirlari <- function(t) {
  data.table::rbindlist(lapply(unique(t$anket_kodu), function(a) {
    z <- t[anket_kodu == a]
    ortak <- z[, list(hedef, tahmin, n_cift, n_hane, birim)]
    bt <- data.table::copy(ortak)[, `:=`(se = z$boot_se, alt = z$boot_alt, ust = z$boot_ust, aralik_turu = z$boot_aralik_turu)]
    b15 <- data.table::copy(ortak)[, `:=`(se = z$se * sqrt(1.5), alt = z$alt_15, ust = z$ust_15,
                                          aralik_turu = "95% CI, household-clustered, standard error multiplied by sqrt(1.5)")]
    b2 <- data.table::copy(ortak)[, `:=`(se = z$se * sqrt(2), alt = z$alt_2, ust = z$ust_2,
                                         aralik_turu = "95% CI, household-clustered, standard error multiplied by sqrt(2)")]
    kolon <- c("hedef", "tahmin", "se", "alt", "ust", "aralik_turu", "n_cift", "n_hane", "birim")
    bt[, `:=`(B = z$B, B_gecerli = z$B_gecerli)]
    rbind(s_meta(bt[, c(kolon, "B", "B_gecerli"), with = FALSE], "S5", "region_stratified_bootstrap", "Region-stratified household bootstrap", a),
          s_meta(b15[, kolon, with = FALSE], "S5", "se_x_sqrt_1_5", "Standard error multiplied by sqrt(1.5)", a),
          s_meta(b2[, kolon, with = FALSE], "S5", "se_x_sqrt_2", "Standard error multiplied by sqrt(2)", a), fill = TRUE)
  }))
}

s_s5_tablo_en <- function(t) {
  et <- s_hedef_etiketleri()
  data.table::data.table(
    code = t$kod, survey = t$anket, target = t$hedef, target_label = unname(et[t$hedef]), unit = t$birim,
    estimate = t$tahmin, se_household_clustered = t$se, lower = t$alt, upper = t$ust, interval_type = t$aralik_turu,
    bootstrap_se = t$boot_se, bootstrap_lower = t$boot_alt, bootstrap_upper = t$boot_ust, bootstrap_interval_type = t$boot_aralik_turu,
    se_ratio_bootstrap_to_clustered = t$se_orani,
    lower_se_x_sqrt_1_5 = t$alt_15, upper_se_x_sqrt_1_5 = t$ust_15, lower_se_x_sqrt_2 = t$alt_2, upper_se_x_sqrt_2 = t$ust_2,
    interval_includes_zero = t$sifir_icinde, interval_includes_zero_bootstrap = t$sifir_icinde_boot,
    interval_includes_zero_se_x_sqrt_1_5 = t$sifir_icinde_15, interval_includes_zero_se_x_sqrt_2 = t$sifir_icinde_2,
    minimum_detectable_difference = t$sek, minimum_detectable_difference_bootstrap = t$sek_boot,
    deff_overturn = t$cevirme_etkisi, deff_overturn_bootstrap = t$cevirme_etkisi_boot,
    n_couples = t$n_cift, n_households = t$n_hane, B = t$B, B_valid = t$B_gecerli)
}

s_satir_anahtari <- function(t) paste(t$kod, t$anket_kodu, t$varyant, t$hedef, sep = ".")

s_gizle_hesapla <- function(tum) {
  h <- data.table::rbindlist(tum, use.names = TRUE, fill = TRUE)[, list(kod, varyant, anket_kodu, hedef, n_cift, n_hane)]
  h[, anahtar := s_satir_anahtari(h)]
  h <- unique(h, by = "anahtar")
  r <- h[kod == "S0"]
  k <- match(paste(h$anket_kodu, h$hedef), paste(r$anket_kodu, r$hedef))
  k0 <- match(paste(h$anket_kodu, "A0.beta"), paste(r$anket_kodu, r$hedef))
  k <- ifelse(is.na(k), k0, k)
  fark_c <- abs(h$n_cift - r$n_cift[k])
  fark_h <- abs(h$n_hane - r$n_hane[k])
  h[, `:=`(gc = h$kod != "S0" & fark_c >= 1 & fark_c < MIN_N, gh = h$kod != "S0" & fark_h >= 1 & fark_h < MIN_N)]
  h[, list(anahtar, gc, gh)]
}

s_gizli_metni <- function() etiket("tablolar.TS.ortak_etiket.gizli")

s_gizle_tablo <- function(en, t, gizle) {
  en <- data.table::copy(data.table::as.data.table(en))
  j <- match(s_satir_anahtari(t), gizle$anahtar)
  for (par in list(c("n_couples", "gc"), c("n_households", "gh"))) {
    if (!par[1L] %in% names(en)) next
    bayrak <- !is.na(j) & gizle[[par[2L]]][j]
    if (!any(bayrak)) next
    v <- as.character(en[[par[1L]]])
    v[bayrak] <- s_gizli_metni()
    data.table::set(en, j = par[1L], value = v)
  }
  en[]
}

s_tablo_yaz <- function(kayit, ad, t, baslik, dipnot, gizle) {
  tablo_ekle(kayit, ad, s_tablo_en(t), "Supplementary", n_sutunlari = "n_couples", baslik = baslik, dipnot = dipnot)
  kayit$tablolar[[ad]]$veri <- s_gizle_tablo(kayit$tablolar[[ad]]$veri, t, gizle)
  invisible(kayit)
}

modul_S <- function() {
  t_bas <- Sys.time()
  B <- as.integer(Sys.getenv("MODUL_S_B", unset = as.character(B_BOOTSTRAP)))
  sec <- Sys.getenv("MODUL_S_ADIM", unset = "")
  adimlar <- if (nzchar(sec)) strsplit(sec, ",")[[1]] else S_ADIMLAR
  log_yaz("Module S: bootstrap replicates ", B, "; steps ", paste(adimlar, collapse = ", "))
  kayit <- yeni_kayit("S")
  veri <- list(gyka = s_yukle("gyka"), tsa = s_yukle("tsa"), typa = s_yukle("typa"))
  ref <- s_referans(veri)
  tum <- list(s_referans_ekle(ref, ref))
  bekleyen <- list()
  ADIM_SURE <- function(ad, t0) log_yaz("Step ", ad, " finished in ", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " s")

  ekle <- function(t, ad, baslik, dipnot = NULL) {
    t <- s_referans_ekle(t, ref)
    bekleyen[[length(bekleyen) + 1L]] <<- list(ad = ad, t = t, baslik = baslik, dipnot = dipnot)
    tum[[length(tum) + 1L]] <<- t
    invisible(t)
  }
  not_ci <- "Intervals are 95% CI, household-clustered unless the interval_type column states a bootstrap interval. The reference estimate is the estimate under the primary definition in the same survey, shown only when the unit is the same."

  bekleyen[[1L]] <- list(ad = "S0_reference", t = ref, baslik = "Reference estimates under the primary definition", dipnot = not_ci)
  t5 <- NULL

  if ("S1" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s1(veri), "S1_binary_outcomes", "Obesity and overweight differences (wife minus husband) in percentage points", not_ci)
    ADIM_SURE("S1", t0)
  }
  if ("S2" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s2(veri), "S2_standardized_bmi", "BMI standardized within sex", not_ci)
    ADIM_SURE("S2", t0)
  }
  if ("S3" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s3(veri, B), "S3_median_regression", "Weighted median regression of the within-couple BMI difference",
         "Intervals are 95% bootstrap intervals (region-stratified household bootstrap); the standard error is the bootstrap standard error. B is the number of bootstrap replicates and B_valid the number of replicates with a valid estimate.")
    ADIM_SURE("S3", t0)
  }
  if ("S4" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s4(veri), "S4_unweighted", "Unweighted estimation", not_ci)
    ADIM_SURE("S4", t0)
  }
  if ("S5" %in% adimlar) {
    t0 <- Sys.time()
    t5 <- s_s5(veri, ref, B)
    r5 <- s_s5_satirlari(t5)
    tum[[length(tum) + 1L]] <- s_referans_ekle(r5, ref)
    bekleyen[[length(bekleyen) + 1L]] <- list(ad = "S5_bootstrap_scenarios", t = NULL, baslik = "Region-stratified household bootstrap and standard-error scenarios",
                                              dipnot = "The design effect that would overturn the result (deff_overturn) is (|estimate| / (1.96 x standard error))^2 and is shown when the interval excludes zero.",
                                              ozel = s_s5_tablo_en(t5), anahtar = r5)
    ADIM_SURE("S5", t0)
  }
  if ("S6" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s6(veri), "S6_region_nuclear", "NUTS-2 region indicators and nuclear households", not_ci)
    ADIM_SURE("S6", t0)
  }
  if ("S7" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s7(veri), "S7_infant_households", "Households with a member aged about 0\u201317 months excluded", not_ci)
    ADIM_SURE("S7", t0)
  }
  if ("S8" %in% adimlar) {
    t0 <- Sys.time()
    r8 <- s_s8(veri)
    ekle(r8$satirlar, "S8_age_groups", "Couples by age: both spouses younger than 50, both aged 50 or older, and wife's age group", not_ci)
    ekle(r8$etkilesim, "S8_age_interaction", "Wife's age group by income rank interaction",
         "Slopes of the within-couple difference on household income rank by wife's age group, and differences between group slopes, from one model with age splines of both spouses. 95% CI, household-clustered.")
    ADIM_SURE("S8", t0)
  }
  if ("S9" %in% adimlar) {
    t0 <- Sys.time()
    r9 <- s_s9(veri)
    ekle(r9$satirlar, "S9_income_measure", "Alternative income rankings", not_ci)
    ekle(r9$parcali, "S9_top_decile", "Slopes within the top income decile", not_ci)
    ADIM_SURE("S9", t0)
  }
  if ("S10" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s10(veri), "S10_bmi_15_50", "Plausibility limit BMI 15\u201350 kg/m\u00b2", not_ci)
    ADIM_SURE("S10", t0)
  }
  if ("S11" %in% adimlar) {
    t0 <- Sys.time()
    ekle(s_s11(veri$gyka), "S11_meat_denominator", "Meat, chicken, or fish less than once a week: denominator for vegetarian or vegan answers", not_ci)
    ADIM_SURE("S11", t0)
  }

  gizle <- s_gizle_hesapla(tum)
  log_yaz("Counts hidden because they lie within 1 to 19 of another displayed count: couples ", sum(gizle$gc), ", households ", sum(gizle$gh))

  s_anahtarlar(kayit, ref, gizle)
  for (b in bekleyen) {
    if (is.null(b$t)) {
      tablo_ekle(kayit, b$ad, b$ozel, "Supplementary", n_sutunlari = "n_couples", baslik = b$baslik, dipnot = b$dipnot)
      s_anahtarlar(kayit, b$anahtar, gizle)
    } else {
      s_tablo_yaz(kayit, b$ad, b$t, b$baslik, b$dipnot, gizle)
      if (b$ad != "S0_reference") s_anahtarlar(kayit, b$t, gizle)
    }
  }

  hepsi <- data.table::rbindlist(tum, use.names = TRUE, fill = TRUE)
  genel <- hepsi[hedef %in% c("A0.beta", "B0.delta", "J1.slope", "C0.mean_diff", "C0.slope_R", "C0.contrast_deprivation")]
  genel[, sira_kod := match(kod, c("S0", S_ADIMLAR))]
  data.table::setorderv(genel, c("sira_kod", "anket_kodu", "hedef"))
  genel[, sira_kod := NULL]
  s_tablo_yaz(kayit, "S0_overview", genel,
              "Sensitivity analyses: primary coefficient, meal-affordability deprivation contrast and share of discordant couples in which the wife has obesity",
              not_ci, gizle)

  hb <- hepsi[hedef == "A0.beta"]
  jb <- match(s_satir_anahtari(hb), gizle$anahtar)
  orman <- hb[, list(code = kod, variant = varyant, variant_label = varyant_etiketi, survey = anket, estimate = tahmin,
                     lower = alt, upper = ust, interval_type = aralik_turu, n_couples = n_cift, unit = birim)]
  orman <- orman[n_couples >= MIN_N]
  orman[, n_couples := ifelse(gizle$gc[jb][hb$n_cift >= MIN_N], s_gizli_metni(), as.character(n_couples))]
  dir.create(YOL$figur_verileri, recursive = TRUE, showWarnings = FALSE)
  figur_verisi_yaz(orman, "S0_forest_beta.csv")

  sure <- as.numeric(difftime(Sys.time(), t_bas, units = "secs"))
  log_yaz("Module S finished: ", length(kayit$sayilar), " numbers, ", length(kayit$tablolar), " tables, ", round(sure, 1), " s")
  kayit
}
