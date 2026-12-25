A_IZGARA <- round(seq(0.01, 0.99, by = 0.01), 2)
A_DUMAN <- list(beta = -2.921, se = 0.1687, r01 = 1.2446, r09 = -1.09)
A_ANKET_ETIKETI <- c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023 (both spouses aged 50+)",
                     gyka50 = "GYKA 2025, both spouses aged 50+")
A_SONUC_ETIKETI <- c(wife = "Wives", husband = "Husbands", difference = "Within-couple difference (wife minus husband)")
A_GRUP_KODU <- c("1" = "spouse_in_household", "2" = "never_married", "3" = "widowed_divorced",
                 "4" = "married_spouse_absent")
A_GRUP_ETIKETI <- c(all = "All adults", spouse_in_household = "Spouse in household", never_married = "Never married",
                    widowed_divorced = "Widowed or divorced", married_spouse_absent = "Married, spouse not in household",
                    never_married_minus_spouse_in_household = "Never married minus spouse in household, difference between slopes")
A_GENC_YAS <- c(18, 34)
A_GENC25_YAS <- c(25, 34)
A_COCUKSUZ_ETIKETI <- "Spouse in household, no household member younger than 18 years"
A_KAYDIRMALAR <- c(0, 0.40, 0.75, 1.00, 1.50, 2.00)
A_INCE <- seq(0, 1, length.out = 1001L)
A_KESISIM_BEKLENEN <- 0.6246

a_kayma_kodu <- function(k) sprintf("shift_%03d", as.integer(round(100 * k)))

a_kesisim <- function(x, f) {
  n <- length(f)
  kes <- which(f[-n] > 0 & f[-1L] <= 0)
  if (length(kes) > 0L) return(x[kes[1L]] + (x[kes[1L] + 1L] - x[kes[1L]]) * f[kes[1L]] / (f[kes[1L]] - f[kes[1L] + 1L]))
  if (all(f > 0)) return(Inf)
  if (all(f <= 0)) return(-Inf)
  NA_real_
}

a_B <- function() {
  b <- Sys.getenv("A_B_GELISTIRME", unset = "")
  if (nzchar(b)) as.integer(b) else B_BOOTSTRAP
}

a_ciftler <- function(ad) turetilmis_oku(ad)[analiz == 1L]

a_kukla_ekle <- function(v, degisken, onek) {
  dz <- sort(unique(v[[degisken]]))
  if (anyNA(v[[degisken]])) stop("a_kukla_ekle: boş değer var: ", degisken)
  adlar <- character(0)
  for (d in dz[-1L]) {
    ad <- paste0(onek, d)
    data.table::set(v, j = ad, value = as.numeric(v[[degisken]] == d))
    adlar <- c(adlar, ad)
  }
  adlar
}

a_spline_ekle <- function(v, dugumler, onek) {
  adlar <- character(0)
  for (d in names(dugumler)) {
    tb <- spline_taban(v[[d]], dugumler[[d]])
    for (j in seq_len(ncol(tb))) {
      ad <- paste0(onek, d, "_", j)
      data.table::set(v, j = ad, value = tb[, j])
      adlar <- c(adlar, ad)
    }
  }
  adlar
}

a_ingilizce <- function(k, olcek = 1) {
  data.table::data.table(
    outcome = k$sonuc, estimate = k$tahmin * olcek, se = k$se * olcek,
    ci_lower = k$alt * olcek, ci_upper = k$ust * olcek, ci_type = k$aralik_turu,
    mdd = k$sek * olcek, deff_overturn = k$cevirme_etkisi, excluded_magnitude = k$dislanan_buyukluk * olcek,
    n_couples = k$n_cift, n_households = k$n_hane
  )
}

a_es_tablosu <- function(es, olcek = 1) {
  a_ingilizce(es$tablo[terim == "R"], olcek)
}

a_boot_bagla <- function(tablo, bs, adlar, olcek = 1) {
  a <- bs$aralik[match(adlar, istatistik)]
  tablo[, `:=`(boot_lower = a$boot_alt * olcek, boot_upper = a$boot_ust * olcek, boot_se = a$bootstrap_se * olcek,
               boot_type = a$aralik_turu, boot_B_valid = a$B_gecerli)]
  tablo[]
}

a_egim_kaydet <- function(kayit, onek, satir, birim = "kg/m²", ayri = FALSE, basamak = 2) {
  ek <- list(se = satir$se, mdd = satir$mdd, deff_overturn = satir$deff_overturn,
             excluded_magnitude = satir$excluded_magnitude, n_households = satir$n_households)
  aralik_ekle(kayit, onek, satir$estimate, satir$ci_lower, satir$ci_upper,
              aralik_turu = satir$ci_type, basamak = basamak, birim = birim, n = satir$n_couples,
              arti = TRUE, ek = ek)
  if ("boot_lower" %in% names(satir) && !is.na(satir$boot_lower)) {
    aralik_ekle(kayit, paste0(onek, "_boot"), satir$estimate, satir$boot_lower, satir$boot_upper,
                aralik_turu = satir$boot_type, basamak = basamak, birim = birim, n = satir$n_couples,
                arti = TRUE, ek = list(bootstrap_se = satir$boot_se, B_valid = satir$boot_B_valid))
  }
  if (ayri) {
    sayi_ekle(kayit, paste0(onek, "_se"), satir$se, basamak = 3, birim = birim, n = satir$n_couples)
    sayi_ekle(kayit, paste0(onek, "_mdd"), satir$mdd, basamak = basamak, birim = birim, n = satir$n_couples)
    if (!is.na(satir$deff_overturn)) {
      sayi_ekle(kayit, paste0(onek, "_deff"), satir$deff_overturn, basamak = 1, birim = "ratio", n = satir$n_couples)
    }
    if (!is.na(satir$excluded_magnitude)) {
      sayi_ekle(kayit, paste0(onek, "_excl"), satir$excluded_magnitude, basamak = basamak, birim = birim,
                n = satir$n_couples)
    }
  }
  invisible(kayit)
}

a_egim_istatistigi <- function(yas, ek = NULL, sec = NULL) {
  function(v) {
    if (!is.null(sec)) v <- v[v[[sec]] == TRUE]
    X <- cbind(1, v$R, as.matrix(v[, c(ek, yas), with = FALSE]))
    b <- stats::lm.wfit(X, cbind(v$k_bki, v$e_bki), v$w)$coefficients
    c(wife = b[2, 1], husband = b[2, 2], difference = b[2, 1] - b[2, 2])
  }
}

a_gyka_istatistigi <- function(yas, bolge, egitim, yas50, dgR, izgara = A_IZGARA) {
  S <- cbind(1, spline_taban(izgara, dgR))
  ks <- ncol(S)
  Si <- cbind(1, spline_taban(A_INCE, dgR))
  egim <- a_egim_istatistigi(yas50, sec = "ikisi50")
  function(v) {
    w <- v$w
    Y <- cbind(v$k_bki, v$e_bki)
    A <- as.matrix(v[, yas, with = FALSE])
    X1 <- cbind(1, v$R, A)
    b1 <- stats::lm.wfit(X1, Y, w)$coefficients
    X2 <- cbind(X1, as.matrix(v[, bolge, with = FALSE]))
    b2 <- stats::lm.wfit(X2, Y, w)$coefficients
    X3 <- cbind(X2, as.matrix(v[, egitim, with = FALSE]))
    b3 <- stats::lm.wfit(X3, Y, w)$coefficients
    abar <- colSums(A * w) / sum(w)
    d1 <- b1[, 1] - b1[, 2]
    sabit_d <- sum(abar * d1[-(1:2)])
    q <- dilim_kes(v$R, 5L)
    D <- v$k_bki - v$e_bki
    qf <- sum(w[q == 5L] * D[q == 5L]) / sum(w[q == 5L]) - sum(w[q == 1L] * D[q == 1L]) / sum(w[q == 1L])
    Xs <- cbind(1, spline_taban(v$R, dgR), A)
    bs <- stats::lm.wfit(Xs, Y, w)$coefficients
    sabit <- as.numeric(abar %*% bs[-seq_len(ks), , drop = FALSE])
    egri <- S %*% bs[seq_len(ks), , drop = FALSE] + rep(sabit, each = nrow(S))
    fd <- as.numeric(Si %*% (bs[seq_len(ks), 1] - bs[seq_len(ks), 2])) + (sabit[1] - sabit[2])
    kesisim <- vapply(A_KAYDIRMALAR, function(s) a_kesisim(A_INCE, fd + s), numeric(1))
    g50 <- egim(v)
    c(primary_wife = b1[2, 1], primary_husband = b1[2, 2], primary_difference = d1[2],
      model2_wife = b2[2, 1], model2_husband = b2[2, 2], model2_difference = b2[2, 1] - b2[2, 2],
      model3_wife = b3[2, 1], model3_husband = b3[2, 2], model3_difference = b3[2, 1] - b3[2, 2],
      fitted_r01 = d1[1] + d1[2] * 0.1 + sabit_d, fitted_r09 = d1[1] + d1[2] * 0.9 + sabit_d,
      top_minus_bottom_quintile = qf,
      stats::setNames(egri[, 1], paste0("curve_wife_", seq_len(nrow(S)))),
      stats::setNames(egri[, 2], paste0("curve_husband_", seq_len(nrow(S)))),
      stats::setNames(egri[, 1] - egri[, 2], paste0("curve_difference_", seq_len(nrow(S)))),
      gyka50_wife = g50[["wife"]], gyka50_husband = g50[["husband"]], gyka50_difference = g50[["difference"]],
      stats::setNames(kesisim, paste0("intersection_", a_kayma_kodu(A_KAYDIRMALAR))))
  }
}

a_dilim_duzeyleri <- function(v, k) {
  v <- data.table::copy(v)
  v[, .dilim := dilim_kes(R, k)]
  if (k == 5L && !identical(as.integer(v$.dilim), as.integer(v$q5))) stop("a_dilim_duzeyleri: q5 türetilmiş değişkenle aynı değil.")
  if (k == 10L && !identical(as.integer(v$.dilim), as.integer(v$q10))) stop("a_dilim_duzeyleri: q10 türetilmiş değişkenle aynı değil.")
  sw <- sum(v$w)
  ust_gelir <- agirlikli_nicel(v$gelir_es, v$w, seq_len(k - 1L) / k)
  data.table::rbindlist(lapply(seq_len(k), function(d) {
    s <- v[.dilim == d]
    o <- function(x) ortalama_kume(x, s)
    kb <- o(s$k_bki); eb <- o(s$e_bki); dd <- o(s$D); ko <- o(s$k_obez); eo <- o(s$e_obez)
    data.table::data.table(
      group = d, n_couples = nrow(s), n_households = data.table::uniqueN(s$hane), weight_share = sum(s$w) / sw,
      r_lower_nominal = (d - 1) / k, r_upper_nominal = d / k,
      eq_income_upper_annual_tl = if (d < k) ust_gelir[d] else NA_real_,
      wife_bmi = kb$tahmin, wife_bmi_ci_lower = kb$alt, wife_bmi_ci_upper = kb$ust,
      husband_bmi = eb$tahmin, husband_bmi_ci_lower = eb$alt, husband_bmi_ci_upper = eb$ust,
      difference_bmi = dd$tahmin, difference_bmi_ci_lower = dd$alt, difference_bmi_ci_upper = dd$ust,
      wife_obesity = ko$tahmin, wife_obesity_ci_lower = ko$alt, wife_obesity_ci_upper = ko$ust,
      husband_obesity = eo$tahmin, husband_obesity_ci_lower = eo$alt, husband_obesity_ci_upper = eo$ust,
      ci_type = kb$aralik_turu
    )
  }))
}

a_yetiskin_modeli <- function(v, maruziyet, dg, ek = NULL) {
  d <- yas_spline_ekle(v, list(yas = dg))
  sp <- c(paste0("yas_ns", seq_len(dg$df)), ek)
  f <- paste("bki ~ kadin +", maruziyet, "+", paste0("kadin:", maruziyet), "+", paste(sp, collapse = " + "), "+",
             paste0("kadin:", sp, collapse = " + "))
  m <- model_kume(f, d)
  b <- names(m$b)
  L <- matrix(0, 3L, length(b))
  L[1L, b %in% c(maruziyet, paste0("kadin:", maruziyet))] <- 1
  L[2L, b == maruziyet] <- 1
  L[3L, b == paste0("kadin:", maruziyet)] <- 1
  if (any(rowSums(L) == 0)) stop("a_yetiskin_modeli: katsayı adları bulunamadı.")
  k <- belirsizlik_olcutleri(dogrusal_kombinasyon(m, L, ad = c("women", "men", "difference")))
  kullanilan <- d[m$kullanilan]
  k[, `:=`(n_women = sum(kullanilan$kadin == 1L), n_men = sum(kullanilan$kadin == 0L))]
  k[]
}

a_grup_farki <- function(v, dg, ek = NULL) {
  d <- yas_spline_ekle(v, list(yas = dg))
  sp <- c(paste0("yas_ns", seq_len(dg$df)), ek)
  hucreler <- list(mk = c(1L, 1L), me = c(1L, 0L), nk = c(2L, 1L), ne = c(2L, 0L))
  terimler <- character(0)
  for (h in names(hucreler)) {
    I <- as.numeric(d$grup == hucreler[[h]][1] & d$kadin == hucreler[[h]][2])
    data.table::set(d, j = paste0("a4g_", h), value = I)
    data.table::set(d, j = paste0("a4g_", h, "_R"), value = I * d$R)
    for (s in sp) data.table::set(d, j = paste0("a4g_", h, "_", s), value = I * d[[s]])
    terimler <- c(terimler, paste0("a4g_", h), paste0("a4g_", h, "_R"), paste0("a4g_", h, "_", sp))
  }
  m <- model_kume(paste("bki ~ 0 +", paste(terimler, collapse = " + ")), d)
  b <- names(m$b)
  L <- matrix(0, 2L, length(b))
  L[1L, b == "a4g_nk_R"] <- 1
  L[1L, b == "a4g_mk_R"] <- -1
  L[2L, b == "a4g_ne_R"] <- 1
  L[2L, b == "a4g_me_R"] <- -1
  if (any(rowSums(abs(L)) != 2)) stop("a_grup_farki: katsayı adları bulunamadı.")
  k <- belirsizlik_olcutleri(dogrusal_kombinasyon(m, L, ad = c("women", "men")))
  kullanilan <- d[m$kullanilan]
  k[, `:=`(n_women = sum(kullanilan$kadin == 1L), n_men = sum(kullanilan$kadin == 0L))]
  list(k = k[], b = m$b)
}

a_agirlikli_moment <- function(x, w) {
  w <- w / sum(w)
  m <- sum(w * x)
  m2 <- sum(w * (x - m)^2)
  c(carpiklik = sum(w * (x - m)^3) / m2^1.5, basiklik = sum(w * (x - m)^4) / m2^2 - 3)
}

a_tani <- function(g, dg) {
  a0 <- esas_model(g, dg)
  r <- a0$artik
  w <- a0$w
  p <- c(0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99)
  mu <- a_agirlikli_moment(r, rep(1, length(r)))
  mw <- a_agirlikli_moment(r, w)
  nicel <- data.table::data.table(
    statistic = c(paste0("residual_p", sprintf("%02d", round(100 * p))), "residual_skewness", "residual_excess_kurtosis",
                  "residual_sd"),
    unweighted = c(stats::quantile(r, p, type = 7, names = FALSE), mu[["carpiklik"]], mu[["basiklik"]], stats::sd(r)),
    weighted = c(agirlikli_nicel(r, w, p), mw[["carpiklik"]], mw[["basiklik"]], agirlikli_sd(r, w)),
    n_couples = length(r)
  )
  uc <- abs(g$D) > 15
  m_uc <- esas_model(g[!uc], dg)
  g1 <- data.table::copy(g)
  g1[, w_bir := 1]
  m_bir <- esas_model(g1, dg, agirlik = "w_bir")
  satir <- function(m, ad) {
    k <- katsayi_al(m, "R")
    data.table::data.table(model = ad, estimate = k$tahmin, se = k$se, ci_lower = k$alt, ci_upper = k$ust,
                           ci_type = k$aralik_turu, mdd = k$sek, n_couples = k$n_cift, n_households = k$n_hane)
  }
  modeller <- rbind(satir(a0, "primary"), satir(m_uc, "excluding_abs_difference_above_15"), satir(m_bir, "unweighted"))
  modeller[, n_excluded := c(0L, sum(uc), 0L)]
  list(artik = nicel, modeller = modeller, n_uc = sum(uc))
}

a_anket_egimleri <- function(v, dg, ek = NULL) {
  es <- es_egimleri(v, "R", dg, ek_terimler = ek)
  yd <- yigilmis_dogrula(v, "R", dg, ek_terimler = ek, es = es)
  list(es = es, yd = yd, tablo = a_es_tablosu(es))
}

modul_A <- function() {
  t_bas <- Sys.time()
  kayit <- yeni_kayit("A")
  B <- a_B()
  if (B != B_BOOTSTRAP) log_yaz("UYARI: geliştirme koşusu, B = ", B, " (son koşu B = ", B_BOOTSTRAP, ")")
  sayi_ekle(kayit, "A0.bootstrap_B", B, basamak = 0, birim = "replicates")

  g <- a_ciftler("ciftler_gyka2025")
  g[, ikisi50 := k_yas >= 50 & e_yas >= 50]
  dg <- yas_dugumleri(g)
  dg50 <- yas_dugumleri(g[ikisi50 == TRUE])
  dgR <- r_dugumleri(g$R)
  bolge <- a_kukla_ekle(g, "ibbs1", "a_ib_")
  egitim <- c(a_kukla_ekle(g, "k_egitim4", "a_ke_"), a_kukla_ekle(g, "e_egitim4", "a_ee_"))
  log_yaz("GYKA: ", nrow(g), " çift; bölge kuklası ", length(bolge), "; eğitim kuklası ", length(egitim))

  a0 <- esas_model(g, dg)
  b0 <- katsayi_al(a0, "R")
  m2 <- esas_model(g, dg, ek_terimler = bolge)
  m3 <- esas_model(g, dg, ek_terimler = c(bolge, egitim))
  e1 <- a_anket_egimleri(g, dg)
  e2 <- a_anket_egimleri(g, dg, bolge)
  e3 <- a_anket_egimleri(g, dg, c(bolge, egitim))
  if (abs(e1$es$tablo[terim == "R" & sonuc == "difference", tahmin] - b0$tahmin) > 1e-10) stop("es_egimleri farkı esas β ile aynı değil.")
  if (abs(e2$es$tablo[terim == "R" & sonuc == "difference", tahmin] - katsayi_al(m2, "R")$tahmin) > 1e-10) stop("Model 2 eşitliği tutmadı.")
  if (abs(e3$es$tablo[terim == "R" & sonuc == "difference", tahmin] - katsayi_al(m3, "R")$tahmin) > 1e-10) stop("Model 3 eşitliği tutmadı.")

  o01 <- ortalama_tahmin(a0, g, list(R = 0.1), ad = "fitted_r01")
  o09 <- ortalama_tahmin(a0, g, list(R = 0.9), ad = "fitted_r09")
  d15 <- g[q5 %in% c(1L, 5L)]
  d15[, ust_besli := as.numeric(q5 == 5L)]
  mq <- model_kume("D ~ ust_besli", d15)
  oq <- katsayi_al(mq, "ust_besli")

  duman <- data.table::data.table(
    check = c("beta", "se", "fitted_r01", "fitted_r09"),
    expected = c(A_DUMAN$beta, A_DUMAN$se, A_DUMAN$r01, A_DUMAN$r09),
    obtained = c(b0$tahmin, b0$se, o01$tahmin, o09$tahmin),
    decimals = c(3L, 4L, 4L, 2L)
  )
  duman[, matches := yuvarla(obtained, decimals) == yuvarla(expected, decimals)]
  if (!all(duman$matches)) stop("Duman sınaması değerleri yeniden üretilmedi: ", paste(duman[matches == FALSE, check], collapse = ", "))
  log_yaz("Duman sınaması değerleri aynen çıktı: β ", round(b0$tahmin, 4), ", se ", round(b0$se, 4),
          ", R = 0,1 ", round(o01$tahmin, 4), ", R = 0,9 ", round(o09$tahmin, 4))

  yas0 <- a_spline_ekle(g, dg, "a_y0_")
  yas50 <- a_spline_ekle(g, dg50, "a_y50_")
  bs_sutun <- c("hane", "cift", "katman", "w", "gelir_es", "R", "k_bki", "e_bki", "ikisi50", yas0, yas50, bolge, egitim)
  ist_g <- a_gyka_istatistigi(yas0, bolge, egitim, yas50, dgR)
  log_yaz("GYKA bootstrap başladı (B = ", B, ")")
  bs_g <- hane_bootstrap(g[, bs_sutun, with = FALSE], ist_g, B = B, ilerleme = 500L)
  log_yaz("GYKA bootstrap bitti: ", round(bs_g$sure_sn, 1), " sn")

  tsa <- a_ciftler("ciftler_tsa2022")
  typa <- a_ciftler("ciftler_typa2023")
  dg_tsa <- yas_dugumleri(tsa)
  dg_typa <- yas_dugumleri(typa)
  e_tsa <- a_anket_egimleri(tsa, dg_tsa)
  e_typa <- a_anket_egimleri(typa, dg_typa)
  e_50 <- a_anket_egimleri(g[ikisi50 == TRUE], dg50)
  yas_tsa <- a_spline_ekle(tsa, dg_tsa, "a_y0_")
  yas_typa <- a_spline_ekle(typa, dg_typa, "a_y0_")
  bs_tsa <- hane_bootstrap(tsa[, c("hane", "cift", "katman", "w", "gelir_es", "R", "k_bki", "e_bki", yas_tsa), with = FALSE],
                           a_egim_istatistigi(yas_tsa), B = B)
  bs_typa <- hane_bootstrap(typa[, c("hane", "cift", "katman", "w", "gelir_es", "R", "k_bki", "e_bki", yas_typa), with = FALSE],
                            a_egim_istatistigi(yas_typa), B = B)
  log_yaz("TSA ve TYPA bootstrap bitti: ", round(bs_tsa$sure_sn + bs_typa$sure_sn, 1), " sn")

  sonuclar <- c("wife", "husband", "difference")
  satirlar <- list(
    primary = list(t = e1$tablo, bs = bs_g, adlar = paste0("primary_", sonuclar), yd = e1$yd, es = e1$es, anket = "GYKA 2025",
                   etiket = "Primary model"),
    model2 = list(t = e2$tablo, bs = bs_g, adlar = paste0("model2_", sonuclar), yd = e2$yd, es = e2$es, anket = "GYKA 2025",
                  etiket = "Model 2 (within region)"),
    model3 = list(t = e3$tablo, bs = bs_g, adlar = paste0("model3_", sonuclar), yd = e3$yd, es = e3$es, anket = "GYKA 2025",
                  etiket = "Model 3 (with both spouses' schooling)"),
    tsa = list(t = e_tsa$tablo, bs = bs_tsa, adlar = sonuclar, yd = e_tsa$yd, es = e_tsa$es, anket = "TSA 2022",
               etiket = "TSA 2022"),
    typa = list(t = e_typa$tablo, bs = bs_typa, adlar = sonuclar, yd = e_typa$yd, es = e_typa$es, anket = "TYPA 2023",
                etiket = "TYPA 2023 (both spouses aged 50+)"),
    gyka50 = list(t = e_50$tablo, bs = bs_g, adlar = paste0("gyka50_", sonuclar), yd = e_50$yd, es = e_50$es, anket = "GYKA 2025",
                  etiket = "GYKA 2025, both spouses aged 50+")
  )
  tablo2 <- data.table::rbindlist(lapply(names(satirlar), function(s) {
    x <- satirlar[[s]]
    t <- a_boot_bagla(data.table::copy(x$t), x$bs, x$adlar)
    t[, `:=`(row = s, row_label = x$etiket, survey = x$anket, outcome_label = A_SONUC_ETIKETI[outcome])]
    t
  }))
  tahmin_farki <- max(abs(tablo2$estimate - vapply(seq_len(nrow(tablo2)), function(i) {
    x <- satirlar[[tablo2$row[i]]]
    x$bs$tahmin[[x$adlar[match(tablo2$outcome[i], sonuclar)]]]
  }, numeric(1))))
  if (tahmin_farki > 1e-9) stop("Bootstrap tam örneklem tahmini model tahminiyle aynı değil (", signif(tahmin_farki, 3), ").")
  tablo2[, replicated_same_direction := ifelse(row %in% c("tsa", "typa") & outcome == "difference",
                                               as.integer(sign(estimate) == sign(e1$tablo[outcome == "difference", estimate]) &
                                                            !sifir_icinde(ci_lower, ci_upper)), NA_integer_)]
  data.table::setcolorder(tablo2, c("row", "row_label", "survey", "outcome", "outcome_label"))
  tablo_ekle(kayit, "A0_table2_slopes", tablo2, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Income-rank slopes of wives' BMI, husbands' BMI and the within-couple difference (wife minus husband)",
             dipnot = "Slopes are the change between the poorest (R = 0) and the richest (R = 1) household; age splines of both spouses in every model.")

  for (s in names(satirlar)) {
    onek <- if (s %in% c("primary", "model2", "model3")) paste0("A0.", s) else paste0("A1.", s)
    for (o in sonuclar) {
      a_egim_kaydet(kayit, paste0(onek, ".", o), tablo2[row == s & outcome == o], ayri = TRUE)
    }
    sayi_ekle(kayit, paste0(onek, ".n_couples"), satirlar[[s]]$es$n_cift, basamak = 0, birim = "couples", n = satirlar[[s]]$es$n_cift)
    sayi_ekle(kayit, paste0(onek, ".n_households"), satirlar[[s]]$es$n_hane, basamak = 0, birim = "households",
              n = satirlar[[s]]$es$n_cift)
    sayi_ekle(kayit, paste0(onek, ".equality_max_deviation"), satirlar[[s]]$es$esitlik_sapmasi_max, basamak = 3, birim = "kg/m²")
    sayi_ekle(kayit, paste0(onek, ".stacked_deviation_estimate"), satirlar[[s]]$yd$sapma_tahmin, basamak = 3, birim = "kg/m²")
    sayi_ekle(kayit, paste0(onek, ".stacked_deviation_se"), satirlar[[s]]$yd$sapma_se, basamak = 3, birim = "kg/m²")
  }
  for (s in c("tsa", "typa")) {
    sayi_ekle(kayit, paste0("A1.", s, ".replicated_same_direction"),
              tablo2[row == s & outcome == "difference", replicated_same_direction], basamak = 0, birim = "indicator")
  }
  pr <- tablo2[row == "primary" & outcome == "difference"]
  a_egim_kaydet(kayit, "A0.beta", pr, ayri = TRUE)
  sayi_ekle(kayit, "A0.se", pr$se, basamak = 4, birim = "kg/m²", n = pr$n_couples)
  sayi_ekle(kayit, "A0.mdd", pr$mdd, basamak = 2, birim = "kg/m²", n = pr$n_couples)
  sayi_ekle(kayit, "A0.deff_overturn", pr$deff_overturn, basamak = 1, birim = "ratio", n = pr$n_couples)
  sayi_ekle(kayit, "A0.n_couples", pr$n_couples, basamak = 0, birim = "couples", n = pr$n_couples)
  sayi_ekle(kayit, "A0.n_households", pr$n_households, basamak = 0, birim = "households", n = pr$n_couples)
  a_egim_kaydet(kayit, "A0.slope_wife", tablo2[row == "primary" & outcome == "wife"])
  a_egim_kaydet(kayit, "A0.slope_husband", tablo2[row == "primary" & outcome == "husband"])

  ozet <- data.table::data.table(
    quantity = c("fitted_r01", "fitted_r09", "top_minus_bottom_quintile"),
    label = c("Mean predicted within-couple difference at R = 0.1", "Mean predicted within-couple difference at R = 0.9",
              "Mean within-couple difference, top minus bottom income quintile"),
    estimate = c(o01$tahmin, o09$tahmin, oq$tahmin), se = c(o01$se, o09$se, oq$se),
    ci_lower = c(o01$alt, o09$alt, oq$alt), ci_upper = c(o01$ust, o09$ust, oq$ust), ci_type = aralik_etiketi("ci"),
    n_couples = c(o01$n_cift, o09$n_cift, oq$n_cift), n_households = c(o01$n_hane, o09$n_hane, oq$n_hane)
  )
  ozet <- a_boot_bagla(ozet, bs_g, ozet$quantity)
  ozet <- belirsizlik_olcutleri(data.table::copy(ozet)[, `:=`(tahmin = estimate, alt = ci_lower, ust = ci_upper)])
  ozet[, `:=`(mdd = sek, deff_overturn = cevirme_etkisi, excluded_magnitude = dislanan_buyukluk)]
  ozet[, c("tahmin", "alt", "ust", "sek", "sifir_icinde", "varyans_carpani", "cevirme_etkisi", "dislanan_buyukluk") := NULL]
  tablo_ekle(kayit, "A0_summary_contrasts", ozet, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Primary model: summary contrasts of the within-couple BMI difference")
  for (i in seq_len(nrow(ozet))) {
    x <- ozet[i]
    a_egim_kaydet(kayit, paste0("A0.", x$quantity), x[, `:=`(outcome = quantity)], ayri = TRUE)
  }

  dugum_tablo <- data.table::rbindlist(c(
    lapply(names(dg), function(d) data.table::data.table(sample = "gyka_all", variable = d, knot = c("interior_25", "interior_50", "interior_75"), value = dg[[d]]$ic)),
    lapply(names(dg50), function(d) data.table::data.table(sample = "gyka_50plus", variable = d, knot = c("interior_25", "interior_50", "interior_75"), value = dg50[[d]]$ic)),
    lapply(names(dg_tsa), function(d) data.table::data.table(sample = "tsa", variable = d, knot = c("interior_25", "interior_50", "interior_75"), value = dg_tsa[[d]]$ic)),
    lapply(names(dg_typa), function(d) data.table::data.table(sample = "typa", variable = d, knot = c("interior_25", "interior_50", "interior_75"), value = dg_typa[[d]]$ic)),
    list(data.table::data.table(sample = "gyka_all", variable = "R", knot = c("interior_25", "interior_50", "interior_75"), value = dgR$ic))
  ))
  tablo_ekle(kayit, "A0_spline_knots", dugum_tablo, "denetim")

  esitlik <- data.table::rbindlist(lapply(names(satirlar), function(s) {
    x <- satirlar[[s]]
    data.table::data.table(row = s, n_couples = x$es$n_cift, equality_max_deviation = x$es$esitlik_sapmasi_max,
                           stacked_estimate = x$yd$yigilmis$tahmin, stacked_se = x$yd$yigilmis$se,
                           stacked_rows = x$yd$yigilmis$n_satir, stacked_deviation_estimate = x$yd$sapma_tahmin,
                           stacked_deviation_se = x$yd$sapma_se, same_sample = x$yd$ayni_ornek)
  }))
  if (any(abs(esitlik$equality_max_deviation) > 1e-10) || any(abs(esitlik$stacked_deviation_estimate) > 1e-10) ||
      any(abs(esitlik$stacked_deviation_se) > 1e-10)) stop("Eşitlik ya da yığılmış model denetimi tutmadı.")
  tablo_ekle(kayit, "A0_equality_checks", esitlik, "denetim", n_sutunlari = "n_couples")
  tablo_ekle(kayit, "A0_smoke_test_reproduction", duman, "denetim")

  bs_ozet <- data.table::rbindlist(list(
    data.table::data.table(sample = "gyka", bs_g$aralik[!grepl("^(curve_|intersection_)", istatistik)], households = bs_g$hane_sayisi, strata = bs_g$katman_sayisi, seconds = bs_g$sure_sn),
    data.table::data.table(sample = "tsa", bs_tsa$aralik, households = bs_tsa$hane_sayisi, strata = bs_tsa$katman_sayisi, seconds = bs_tsa$sure_sn),
    data.table::data.table(sample = "typa", bs_typa$aralik, households = bs_typa$hane_sayisi, strata = bs_typa$katman_sayisi, seconds = bs_typa$sure_sn)
  ), use.names = TRUE)
  data.table::setnames(bs_ozet, c("istatistik", "tahmin", "boot_alt", "boot_ust", "bootstrap_se", "B_gecerli", "na_payi", "aralik_turu"),
                       c("statistic", "estimate", "boot_lower", "boot_upper", "boot_se", "B_valid", "share_missing", "interval_type"))
  tablo_ekle(kayit, "A0_bootstrap_summary", bs_ozet, "denetim")

  es_ikili <- function(v, d, ad, k_s, e_s) {
    es <- es_egimleri(v, "R", d, k_sonuc = k_s, e_sonuc = e_s)
    t <- a_es_tablosu(es, olcek = if (grepl("bki", k_s)) 1 else 100)
    t[, `:=`(sample = ad, measure = sub("^k_", "", k_s), unit = if (grepl("bki", k_s)) "kg/m²" else "percentage points",
             equality_max_deviation = es$esitlik_sapmasi_max)]
    t
  }
  a2 <- data.table::rbindlist(unlist(lapply(list(list(g, dg, "gyka"), list(tsa, dg_tsa, "tsa"), list(typa, dg_typa, "typa"),
                                                 list(g[ikisi50 == TRUE], dg50, "gyka50")), function(x) {
    lapply(list(c("k_bki", "e_bki"), c("k_obez", "e_obez"), c("k_fazla", "e_fazla")),
           function(s) es_ikili(x[[1]], x[[2]], x[[3]], s[1], s[2]))
  }), recursive = FALSE))
  a2[, measure := c(bki = "bmi", obez = "obesity", fazla = "overweight")[measure]]
  a2[, `:=`(sample_label = A_ANKET_ETIKETI[sample], outcome_label = A_SONUC_ETIKETI[outcome])]
  data.table::setcolorder(a2, c("sample", "sample_label", "measure", "unit", "outcome", "outcome_label"))
  tablo_ekle(kayit, "A2_spouse_slopes", a2, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Income-rank slopes of each spouse's BMI, obesity and overweight (linear probability models in percentage points)")
  for (i in seq_len(nrow(a2))) {
    x <- a2[i]
    if (x$measure == "bmi" && x$sample != "gyka") next
    a_egim_kaydet(kayit, paste0("A2.", x$sample, ".", x$measure, ".", x$outcome), x,
                  birim = x$unit, basamak = if (x$unit == "kg/m²") 2 else 1)
  }

  a3q <- a_dilim_duzeyleri(g, 5L)
  a3d <- a_dilim_duzeyleri(g, 10L)
  tablo_ekle(kayit, "A3_income_quintiles", a3q, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Weighted levels by household income quintile, GYKA 2025 couples")
  tablo_ekle(kayit, "A3_income_deciles", a3d, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Weighted levels by household income decile, GYKA 2025 couples")
  for (tt in list(list(a3q, "q"), list(a3d, "d"))) {
    for (i in seq_len(nrow(tt[[1]]))) {
      x <- tt[[1]][i]
      dz <- paste0(tt[[2]], x$group)
      sayi_ekle(kayit, paste0("A3.n_couples.", dz), x$n_couples, basamak = 0, birim = "couples", n = x$n_couples)
      sayi_ekle(kayit, paste0("A3.weight_share.", dz), x$weight_share, yuzde = TRUE, n = pay_n_alani(x$n_couples))
      for (m in c("wife_bmi", "husband_bmi", "difference_bmi", "wife_obesity", "husband_obesity")) {
        oran <- grepl("obesity", m)
        aralik_ekle(kayit, paste0("A3.", m, ".", dz), x[[m]], x[[paste0(m, "_ci_lower")]], x[[paste0(m, "_ci_upper")]],
                    aralik_turu = x$ci_type, basamak = 2, birim = if (oran) NULL else "kg/m²", n = x$n_couples, yuzde = oran,
                    arti = m == "difference_bmi")
      }
    }
  }
  tepe <- which.max(a3d$wife_obesity)
  sayi_ekle(kayit, "A3.wife_obesity.peak_decile", tepe, basamak = 0, birim = "decile")
  sayi_ekle(kayit, "A3.wife_obesity.peak_minus_d1", 100 * (a3d$wife_obesity[tepe] - a3d$wife_obesity[1]), basamak = 2,
            birim = "percentage points", arti = TRUE)
  sayi_ekle(kayit, "A3.wife_obesity.peak_minus_d10", 100 * (a3d$wife_obesity[tepe] - a3d$wife_obesity[10]), basamak = 2,
            birim = "percentage points", arti = TRUE)
  sayi_ekle(kayit, "A3.difference_bmi.q2_minus_q1", a3q$difference_bmi[2] - a3q$difference_bmi[1], basamak = 2, birim = "kg/m²", arti = TRUE)

  gs <- data.table::copy(g)
  rs <- a_spline_ekle(gs, list(R = dgR), "a_rs_")
  gs <- yas_spline_ekle(gs, dg, kopya = FALSE)
  abar <- colSums(as.matrix(gs[, spline_adlari(dg), with = FALSE]) * gs$w) / sum(gs$w)
  L <- cbind(1, spline_taban(A_IZGARA, dgR), matrix(abar, length(A_IZGARA), length(abar), byrow = TRUE))
  egriler <- data.table::rbindlist(lapply(c(wife = "k_bki", husband = "e_bki", difference = "D"), function(y) {
    m <- model_kume(paste(y, "~", paste(c(rs, spline_adlari(dg)), collapse = " + ")), gs)
    dk <- dogrusal_kombinasyon(m, L, ad = as.character(A_IZGARA))
    dk[, `:=`(R = A_IZGARA, n_couples = m$n_cift, n_households = m$n_hane)]
    dk
  }), idcol = "outcome")
  egriler[, j := seq_len(.N), by = outcome]
  bsadi <- paste0("curve_", egriler$outcome, "_", egriler$j)
  ba <- bs_g$aralik[match(bsadi, istatistik)]
  if (max(abs(ba$tahmin - egriler$tahmin)) > 1e-8) stop("Spline eğrisi bootstrap tam örneklem tahmini ile aynı değil.")
  egriler <- data.table::data.table(outcome = egriler$outcome, outcome_label = A_SONUC_ETIKETI[egriler$outcome], R = egriler$R,
                                    estimate_kg_m2 = egriler$tahmin, ci_lower = egriler$alt, ci_upper = egriler$ust,
                                    ci_type = egriler$aralik_turu, boot_lower = ba$boot_alt, boot_upper = ba$boot_ust,
                                    boot_type = ba$aralik_turu, boot_B_valid = ba$B_gecerli,
                                    n_couples = egriler$n_couples, n_households = egriler$n_households)
  tablo_ekle(kayit, "A3_spline_curves", egriler, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Age-standardized mean BMI of wives and husbands and within-couple difference across the household income rank (natural spline of R, 4 df)")
  figur_verisi_yaz(egriler, "A3_fig2a_spline_curves.csv")
  figur_verisi_yaz(a3d[, list(decile = group, r_midpoint_nominal = (r_lower_nominal + r_upper_nominal) / 2, n_couples, n_households,
                                wife_bmi, wife_bmi_ci_lower, wife_bmi_ci_upper, husband_bmi, husband_bmi_ci_lower, husband_bmi_ci_upper,
                                difference_bmi, difference_bmi_ci_lower, difference_bmi_ci_upper, ci_type)],
                   "A3_fig2a_decile_levels.csv")
  ince <- seq(0, 1, length.out = 1001L)
  md <- model_kume(paste("D ~", paste(c(rs, spline_adlari(dg)), collapse = " + ")), gs)
  fi <- as.numeric(cbind(1, spline_taban(ince, dgR), matrix(abar, length(ince), length(abar), byrow = TRUE)) %*% md$b)
  kes <- which(fi[-length(fi)] > 0 & fi[-1L] <= 0)
  yas_ayarli_kesisim <- if (length(kes) > 0L) ince[kes[1L]] + (ince[kes[1L] + 1L] - ince[kes[1L]]) * fi[kes[1L]] / (fi[kes[1L]] - fi[kes[1L] + 1L]) else NA_real_
  tablo_ekle(kayit, "A3_curve_intersection", data.table::data.table(
    quantity = "intersection_of_age_standardized_wife_and_husband_curves", R = yas_ayarli_kesisim, sign_changes = sum(diff(sign(fi)) != 0),
    note = "Age-standardized curves of Figure 2(a); the crossover with interval is estimated in module J (unadjusted spline, plan 9.4)."
  ), "denetim")
  if (!isTRUE(all.equal(unname(bs_g$tahmin[["intersection_shift_000"]]), yas_ayarli_kesisim, tolerance = 1e-10))) {
    stop("A3: bootstrap istatistiğindeki kesişim nokta tahminiyle aynı değil.")
  }
  if (yuvarla(yas_ayarli_kesisim, 4) != A_KESISIM_BEKLENEN) stop("A3: yaşa göre ayarlı kesişim beklenen değerden farklı.")
  if (!isTRUE(all.equal(unname(A_KAYDIRMALAR), unname(unlist(etiket("ortak.kaydirma_deger")))))) stop("A3: kaydırma değerleri etiketlerle aynı değil.")
  kes_tab <- data.table::rbindlist(lapply(A_KAYDIRMALAR, function(s) {
    ad <- paste0("intersection_", a_kayma_kodu(s))
    tam <- unname(bs_g$tahmin[[ad]])
    r <- bs_g$tekrarlar[, ad]
    x <- r[!is.na(r)]
    x[x == Inf] <- 99
    x[x == -Inf] <- -99
    q <- stats::quantile(x, c(0.025, 0.975), type = 7, names = FALSE)
    sinir_metni <- function(v) if (v > 1) ">1" else if (v < 0) "<0" else NA_character_
    durum <- if (is.na(tam)) "no downward sign change" else if (tam == Inf) "positive on [0, 1]" else if (tam == -Inf) "not positive on [0, 1]" else "crossover"
    data.table::data.table(survey = "GYKA 2025", shift_kg_m2 = s, intersection = if (is.finite(tam)) tam else NA_real_, status = durum,
                           boot_lower = if (q[1] >= 0 && q[1] <= 1) q[1] else NA_real_, boot_upper = if (q[2] >= 0 && q[2] <= 1) q[2] else NA_real_,
                           boot_lower_text = sinir_metni(q[1]), boot_upper_text = sinir_metni(q[2]),
                           share_replicates_positive_throughout = mean(r == Inf, na.rm = TRUE) * mean(!is.na(r)),
                           share_replicates_not_positive = mean(r == -Inf, na.rm = TRUE) * mean(!is.na(r)),
                           share_replicates_upward_only = mean(is.na(r)), B = length(r), B_in_percentiles = length(x),
                           interval_type = aralik_etiketi("bootstrap"), n_couples = nrow(g))
  }))
  kes_ts <- data.table::copy(kes_tab)
  kes_ts[, `:=`(boot_lower = ifelse(is.na(boot_lower_text), as.character(boot_lower), boot_lower_text),
                boot_upper = ifelse(is.na(boot_upper_text), as.character(boot_upper), boot_upper_text))]
  kes_ts[, c("boot_lower_text", "boot_upper_text") := NULL]
  tablo_ekle(kayit, "A3_curve_intersection_by_shift", kes_ts, "Supplementary", n_sutunlari = "n_couples",
             deger_sutunlari = c("intersection"),
             baslik = "Household income rank at which the age-standardized curves of wives' and husbands' BMI intersect, with constants added to wives' BMI, GYKA 2025",
             dipnot = "Curves: natural cubic spline of R (4 df) with both spouses' age splines at their weighted means (A3_spline_curves). A shift s adds s kg/m\u00b2 to the wife's curve. The intersection is the first rank at which the difference (wife minus husband) changes from positive to non-positive, evaluated on 1001 equally spaced ranks with linear interpolation. Percentile interval from the region-stratified household bootstrap; replicates whose difference is positive on [0, 1] enter the percentiles as >1, replicates whose difference is nowhere positive as <0.")
  for (i in seq_len(nrow(kes_tab))) {
    x <- kes_tab[i]
    aralik_ekle(kayit, paste0("A3.curve_intersection.gyka.", a_kayma_kodu(x$shift_kg_m2)), x$intersection, x$boot_lower, x$boot_upper,
                aralik_etiketi("bootstrap"), basamak = 3, birim = "household income rank", n = x$n_couples,
                ek = list(status = x$status, boot_lower_text = if (is.na(x$boot_lower_text)) NULL else x$boot_lower_text,
                          boot_upper_text = if (is.na(x$boot_upper_text)) NULL else x$boot_upper_text,
                          share_replicates_positive_throughout = x$share_replicates_positive_throughout,
                          share_replicates_not_positive = x$share_replicates_not_positive,
                          share_replicates_upward_only = x$share_replicates_upward_only, B = x$B, B_in_percentiles = x$B_in_percentiles))
  }

  a2fig <- tablo2[row %in% c("primary", "tsa", "typa", "gyka50"),
                  list(sample = c(primary = "gyka", tsa = "tsa", typa = "typa", gyka50 = "gyka50")[row],
                       sample_label = A_ANKET_ETIKETI[c(primary = "gyka", tsa = "tsa", typa = "typa", gyka50 = "gyka50")[row]],
                       outcome, outcome_label, slope_kg_m2 = estimate, se, ci_lower, ci_upper, ci_type,
                       boot_lower, boot_upper, boot_type, n_couples, n_households)]
  figur_verisi_yaz(a2fig, "A1_fig2d_slopes.csv")

  ya <- list(
    gyka = turetilmis_oku("yetiskinler_gyka2025"),
    tsa = turetilmis_oku("yetiskinler_tsa2022"),
    typa = turetilmis_oku("yetiskinler_typa2023")
  )
  a4 <- data.table::rbindlist(unlist(lapply(names(ya), function(an) {
    v <- ya[[an]][yas18 == 1L & akla_yatkin == 1L & !is.na(R) & !is.na(bki) & !is.na(w) & w > 0]
    sapma <- max(abs(v$R - gelir_sirasi(v$gelir_es, v$w)))
    if (sapma > 1e-12) stop("A4: yetişkin R'si analiz örnekleminde yeniden üretilmedi (", an, ").")
    v <- v[!is.na(grup)]
    dy <- spline_dugumleri(v$yas, 4L)
    maruz <- if (an == "gyka") c(income = "R", meal_deprivation = "yoksun") else c(income = "R")
    lapply(names(maruz), function(mz) {
      gruplar <- c(list(all = v), lapply(stats::setNames(names(A_GRUP_KODU), A_GRUP_KODU), function(k) v[!is.na(grup) & grup == as.integer(k)]))
      data.table::rbindlist(lapply(names(gruplar), function(gr) {
        k <- a_yetiskin_modeli(gruplar[[gr]], maruz[[mz]], dy)
        data.table::data.table(survey = an, survey_label = c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023 (aged 50+)")[an],
                               exposure = mz, group = gr, group_label = A_GRUP_ETIKETI[gr], outcome = k$ad,
                               estimate = k$tahmin, se = k$se, ci_lower = k$alt, ci_upper = k$ust, ci_type = k$aralik_turu,
                               mdd = k$sek, deff_overturn = k$cevirme_etkisi, excluded_magnitude = k$dislanan_buyukluk,
                               n_adults = k$n_cift, n_women = k$n_women, n_men = k$n_men, n_households = k$n_hane)
      }))
    })
  }), recursive = FALSE))
  a4_genc <- function(an, mz, yas_ar, ek = NULL, cocuksuz = FALSE, dy_ar = yas_ar) {
    v0 <- ya[[an]][yas18 == 1L & akla_yatkin == 1L & !is.na(R) & !is.na(bki) & !is.na(w) & w > 0 & !is.na(grup) & grup %in% c(1L, 2L)]
    dy <- spline_dugumleri(v0[yas >= dy_ar[1] & yas <= dy_ar[2]]$yas, 4L)
    v <- v0[yas >= yas_ar[1] & yas <= yas_ar[2]]
    if (cocuksuz) v <- v[grup == 2L | hane_0_17 == 0L]
    if (!is.null(ek)) {
      if (anyNA(v$egitim4) || ("calis" %in% ek && anyNA(v$calisiyor))) stop("A4: eğitim ya da çalışma durumu eksik (", an, ", ", mz, ").")
      for (e in 2:4) data.table::set(v, j = paste0("egitim4_", e), value = as.numeric(v$egitim4 == e))
      data.table::set(v, j = "calis", value = as.numeric(v$calisiyor))
    }
    satir <- function(gr, k) data.table::data.table(
      survey = an, survey_label = c(gyka = "GYKA 2025", tsa = "TSA 2022")[an], exposure = mz, group = gr,
      group_label = if (cocuksuz && gr == "spouse_in_household") A_COCUKSUZ_ETIKETI else A_GRUP_ETIKETI[gr], outcome = k$ad,
      estimate = k$tahmin, se = k$se, ci_lower = k$alt, ci_upper = k$ust,
      ci_type = k$aralik_turu, mdd = k$sek, deff_overturn = k$cevirme_etkisi, excluded_magnitude = k$dislanan_buyukluk,
      n_adults = k$n_cift, n_women = k$n_women, n_men = k$n_men, n_households = k$n_hane)
    ayri <- lapply(c("1", "2"), function(kd) {
      k <- a_yetiskin_modeli(v[grup == as.integer(kd)], "R", dy, ek = ek)
      satir(A_GRUP_KODU[[kd]], k)
    })
    gf <- a_grup_farki(v, dy, ek = ek)
    ayri_b <- c(ayri[[2]][outcome == "women", estimate] - ayri[[1]][outcome == "women", estimate],
                ayri[[2]][outcome == "men", estimate] - ayri[[1]][outcome == "men", estimate])
    if (max(abs(ayri_b - gf$k$tahmin)) > 1e-8) stop("A4: grup farkı ayrı modellerle aynı değil (", an, ", ", mz, ").")
    rbind(ayri[[1]], ayri[[2]], satir("never_married_minus_spouse_in_household", gf$k))
  }
  okul <- paste0("egitim4_", 2:4)
  a4g <- data.table::rbindlist(lapply(c("gyka", "tsa"), function(an) {
    rbind(a4_genc(an, "income_age_18_34", A_GENC_YAS),
          a4_genc(an, "income_age_18_34_schooling", A_GENC_YAS, ek = okul),
          a4_genc(an, "income_age_18_34_schooling_work", A_GENC_YAS, ek = c(okul, "calis")),
          a4_genc(an, "income_age_25_34", A_GENC25_YAS),
          a4_genc(an, "income_age_25_34_schooling", A_GENC25_YAS, ek = okul),
          a4_genc(an, "income_age_25_34_schooling_work", A_GENC25_YAS, ek = c(okul, "calis")),
          a4_genc(an, "income_age_18_34_no_minors", A_GENC_YAS, cocuksuz = TRUE))
  }))
  a4 <- rbind(a4, a4g)
  ic_ice_alt <- list(list(ust = "income_age_18_34", alt = "income_age_25_34"),
                     list(ust = "income_age_18_34", alt = "income_age_18_34_no_minors"))
  for (an in c("gyka", "tsa")) for (p in ic_ice_alt) for (gr in c("spouse_in_household", "never_married")) {
    u <- a4[survey == an & exposure == p$ust & group == gr & outcome == "women"]
    a <- a4[survey == an & exposure == p$alt & group == gr & outcome == "women"]
    for (s in c("n_adults", "n_women", "n_men", "n_households")) {
      f <- u[[s]] - a[[s]]
      if (f < 0 || (f >= 1 && f < MIN_N)) stop("A4: iç içe satırların ", s, " farkı 1–19 ya da negatif (", an, ", ", p$alt, ", ", gr, ").")
    }
  }
  for (an in c("gyka", "tsa")) for (mz in c("schooling", "schooling_work")) for (yr in c("18_34", "25_34")) {
    taban <- a4[survey == an & exposure == paste0("income_age_", yr), c("n_adults", "n_women", "n_men", "n_households")]
    ekli <- a4[survey == an & exposure == paste0("income_age_", yr, "_", mz), c("n_adults", "n_women", "n_men", "n_households")]
    if (!isTRUE(all.equal(taban, ekli, check.attributes = FALSE))) stop("A4: eğitimli satırların sayıları eğitimsiz satırlardan farklı (", an, ", ", yr, ", ", mz, ").")
  }
  cift_ref <- list(gyka = g, tsa = tsa, typa = typa)
  a4_ic_ice_cift <- function(an, mz) {
    cc <- cift_ref[[an]]
    if (!startsWith(mz, "income_age_")) return(c(n_women = nrow(cc), n_men = nrow(cc)))
    ar <- if (startsWith(mz, "income_age_25_34")) A_GENC25_YAS else A_GENC_YAS
    if (endsWith(mz, "_no_minors")) cc <- cc[hane_0_17 == 0L]
    c(n_women = sum(cc$k_yas >= ar[1] & cc$k_yas <= ar[2]),
      n_men = sum(cc$e_yas >= ar[1] & cc$e_yas <= ar[2]))
  }
  a4[, c("ref_women", "ref_men") := list(NA_real_, NA_real_)]
  for (an in unique(a4$survey)) for (mz in unique(a4$exposure[a4$survey == an])) {
    sel <- a4$survey == an & a4$exposure == mz
    es <- which(sel & a4$group == "spouse_in_household")[1]
    if (is.na(es)) next
    ref <- a4_ic_ice_cift(an, mz)
    fazla_k <- a4$n_women[es] - ref[["n_women"]]
    fazla_e <- a4$n_men[es] - ref[["n_men"]]
    if (fazla_k < 0 || fazla_e < 0) stop("A4: çift sayısı eşi hanede olan yetişkin sayısını aşıyor (", an, ", ", mz, ").")
    kapsar <- which(sel & a4$group %in% c("all", "spouse_in_household", "never_married_minus_spouse_in_household"))
    a4[kapsar, `:=`(ref_women = n_women - fazla_k, ref_men = n_men - fazla_e)]
  }
  a4[, kisi_n_gizli := kisi_cift_ic_ice_mi(n_women, ref_women) | kisi_cift_ic_ice_mi(n_men, ref_men)]
  log_yaz("A4: kişi ve çift sayısı iç içe farkı 1–19 olan satır: ", sum(a4$kisi_n_gizli), " (n_women ve n_men gösterilmez)")
  tablo_ekle(kayit, "A4_all_adults_slopes", a4[, !c("ref_women", "ref_men", "kisi_n_gizli")], "Supplementary", n_sutunlari = c("n_adults", "n_women", "n_men", "n_households"),
             baslik = "BMI slopes of women and men among all adults, by living arrangement",
             dipnot = "Model: BMI on woman indicator × exposure and woman indicator × natural spline of age (4 df); person weights; 95% CI, household-clustered. Rows with exposure income_age_18_34 are exploratory: adults aged 18–34 years whose spouse is in the household or who never married; the knots of the age spline are taken from this age range and kept fixed in both groups, and the difference between the slopes of the two groups comes from one model with all terms interacted with group and sex. Rows with exposures income_age_18_34_schooling and income_age_25_34_schooling add own schooling (four levels), rows ending in _schooling_work add own schooling and working status, each interacted with group and sex; rows with exposures income_age_25_34* are adults aged 25–34 years with the knots of this age range; rows with exposure income_age_18_34_no_minors restrict the spouse-in-household group to households without members younger than 18 years and keep the knots of the 18–34 rows; all are exploratory.")
  a4_tab <- kayit$tablolar[["A4_all_adults_slopes"]]$veri
  for (s in c("n_women", "n_men")) {
    v <- a4_tab[[s]]
    if (!is.character(v)) v <- ifelse(is.na(v), NA_character_, as.character(v))
    v[a4$kisi_n_gizli] <- etiket("tablolar.TS.ortak_etiket.gizli")
    data.table::set(a4_tab, j = s, value = v)
  }
  kayit$tablolar[["A4_all_adults_slopes"]]$veri <- a4_tab
  for (i in seq_len(nrow(a4))) {
    x <- a4[i]
    if (!n_yeterli(x$n_women) || !n_yeterli(x$n_men)) {
      sayi_ekle(kayit, paste0("A4.", x$survey, ".", x$exposure, ".", x$group, ".", x$outcome), NA, n = 0)
      next
    }
    aralik_ekle(kayit, paste0("A4.", x$survey, ".", x$exposure, ".", x$group, ".", x$outcome), x$estimate, x$ci_lower, x$ci_upper,
                aralik_turu = x$ci_type, basamak = 2, birim = "kg/m²", n = x$n_adults, arti = TRUE,
                ek = c(list(se = x$se, mdd = x$mdd, deff_overturn = x$deff_overturn, excluded_magnitude = x$excluded_magnitude,
                            n_households = x$n_households, n_women = x$n_women, n_men = x$n_men),
                       if (!is.na(x$ref_women)) stats::setNames(list(list(n_women = x$ref_women, n_men = x$ref_men)), KISI_CIFT_REFERANS) else NULL))
  }

  kardes_dosya <- c(gyka = "kardesler_gyka2025", tsa = "kardesler_tsa2022")
  a4b <- data.table::rbindlist(lapply(c("gyka", "tsa"), function(an) {
    v <- ya[[an]][yas18 == 1L & akla_yatkin == 1L & !is.na(R) & !is.na(bki) & !is.na(w) & w > 0 & !is.na(grup) & grup %in% c(1L, 2L) &
                    yas >= A_GENC_YAS[1] & yas <= A_GENC_YAS[2]]
    if (anyNA(v$ebeveyn_hanede) || anyNA(v$egitim4) || anyNA(v$calisiyor)) stop("A4 betimleme: ebeveyn, eğitim ya da çalışma bilgisi eksik (", an, ").")
    kd <- turetilmis_oku(kardes_dosya[[an]])[analiz == 1L]
    kardes_id <- unique(c(paste(kd$hane, kimlik_metin(kd$kiz_fert)), paste(kd$hane, kimlik_metin(kd$erkek_fert))))
    v[, kardeste := as.integer(paste(hane, kimlik_metin(fert)) %in% kardes_id)]
    if (sum(v$kardeste) == 0L) stop("A4 betimleme: kardeş çiftleriyle eşleşen yetişkin yok (", an, ").")
    log_yaz("A4 betimleme (", an, "): eşi hanede olup kardeş çiftinde de yer alan yetişkin var mı: ", sum(v[grup == 1L]$kardeste) > 0L)
    pay <- function(x, w) {
      evet <- sum(x == 1L)
      if (evet < MIN_N || length(x) - evet < MIN_N) return(list(deger = NA_real_, gizli = TRUE))
      list(deger = sum(w * x) / sum(w), gizli = FALSE)
    }
    data.table::rbindlist(lapply(c("1", "2"), function(kd_) {
      data.table::rbindlist(lapply(c(women = 1L, men = 0L), function(cs) {
        s <- v[grup == as.integer(kd_) & kadin == cs]
        if (nrow(s) < MIN_N) stop("A4 betimleme: grup çok küçük (", an, ").")
        p <- pay(s$ebeveyn_hanede, s$w)
        h <- pay(as.integer(s$egitim4 == 4L), s$w)
        c_ <- pay(as.integer(s$calisiyor == 1L), s$w)
        k <- if (kd_ == "2") pay(s$kardeste, s$w) else list(deger = NA_real_, gizli = FALSE)
        data.table::data.table(survey = an, survey_label = c(gyka = "GYKA 2025", tsa = "TSA 2022")[an], group = A_GRUP_KODU[[kd_]],
                               group_label = A_GRUP_ETIKETI[[A_GRUP_KODU[[kd_]]]], sex = if (cs == 1L) "women" else "men",
                               parent_in_household_share = p$deger, parent_in_household_hidden = p$gizli,
                               mean_age = sum(s$w * s$yas) / sum(s$w),
                               higher_education_share = h$deger, higher_education_hidden = h$gizli,
                               working_share = c_$deger, working_hidden = c_$gizli,
                               in_sibling_pairs_share = k$deger, in_sibling_pairs_hidden = k$gizli)
      }))
    }))
  }))
  for (i in seq_len(nrow(a4b))) {
    x <- a4b[i]
    on <- paste("A4.descriptive_18_34", x$survey, x$group, x$sex, sep = ".")
    alanlar <- list(parent_in_household = c("parent_in_household_share", "parent_in_household_hidden"),
                    higher_education = c("higher_education_share", "higher_education_hidden"),
                    working = c("working_share", "working_hidden"))
    if (x$group == "never_married") alanlar$in_sibling_pairs <- c("in_sibling_pairs_share", "in_sibling_pairs_hidden")
    for (a in names(alanlar)) {
      if (isTRUE(x[[alanlar[[a]][2]]])) {
        suppressWarnings(sayi_ekle(kayit, paste(on, a, sep = "."), NA, n = 0))
      } else {
        sayi_ekle(kayit, paste(on, a, sep = "."), x[[alanlar[[a]][1]]], basamak = 1, yuzde = TRUE)
      }
    }
    sayi_ekle(kayit, paste(on, "mean_age", sep = "."), x$mean_age, basamak = 1, birim = "years")
  }
  a4b_tab <- data.table::copy(a4b)
  for (a in c("parent_in_household", "higher_education", "working", "in_sibling_pairs")) {
    v <- ifelse(is.na(a4b_tab[[paste0(a, "_share")]]), NA_character_, as.character(a4b_tab[[paste0(a, "_share")]]))
    v[a4b_tab[[paste0(a, "_hidden")]]] <- MASKE_METNI
    data.table::set(a4b_tab, j = paste0(a, "_share"), value = v)
    data.table::set(a4b_tab, j = paste0(a, "_hidden"), value = NULL)
  }
  tablo_ekle(kayit, "A4_descriptive_18_34", a4b_tab, "Supplementary",
             baslik = "Adults aged 18–34 years in the exploratory A4 rows: weighted share with a parent in the household, mean age, share with higher education, share working, and share of never-married adults who are also in the sister–brother pairs",
             dipnot = "Sample of the income_age_18_34 rows of A4_all_adults_slopes (spouse in household or never married). Person weights. Parent in household: GYKA 2025, mother (FK230) or father (FK220) listed in the household; TSA 2022, mother's or father's line number in the household. Higher education: schooling level 4. in_sibling_pairs_share: share of never-married adults who are a sister or a brother in the analysis sample of the sister–brother pairs (K0). Shares based on fewer than 20 adults with or without the characteristic are shown as <20.")

  tani <- a_tani(g, dg)
  tablo_ekle(kayit, "A0_diagnostics_residuals", tani$artik, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Primary model: distribution of residuals (kg/m2)")
  tablo_ekle(kayit, "A0_diagnostics_models", tani$modeller, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             baslik = "Primary model: estimate without couples with an absolute within-couple difference above 15 kg/m2 and unweighted estimate")
  for (i in seq_len(nrow(tani$modeller))[-1L]) {
    x <- tani$modeller[i]
    aralik_ekle(kayit, paste0("A0.diagnostic.", x$model), x$estimate, x$ci_lower, x$ci_upper, aralik_turu = x$ci_type,
                basamak = 2, birim = "kg/m²", n = x$n_couples, arti = TRUE, ek = list(se = x$se, n_households = x$n_households))
  }
  sayi_ekle(kayit, "A0.diagnostic.n_abs_difference_above_15", tani$n_uc, basamak = 0, birim = "couples", n = tani$n_uc)
  for (s in c("residual_skewness", "residual_excess_kurtosis")) {
    sayi_ekle(kayit, paste0("A0.diagnostic.", s), tani$artik[statistic == s, weighted], basamak = 2, birim = "ratio")
  }

  sure <- as.numeric(difftime(Sys.time(), t_bas, units = "secs"))
  sayi_ekle(kayit, "A0.bootstrap_seconds", bs_g$sure_sn + bs_tsa$sure_sn + bs_typa$sure_sn, basamak = 0, birim = "seconds")
  log_yaz("Modül A tamam: ", length(kayit$sayilar), " sayı, ", length(kayit$tablolar), " tablo, ", round(sure, 1), " sn")
  kayit
}
