J_KAYDIRMALAR <- c(0, 0.40, 0.75, 1.00, 1.50, 2.00)
J_IZGARA <- round(seq(0.01, 0.99, by = 0.01), 2)
J_ESIKLER <- c(obesity = 30, overweight = 25)
J_TIPLER <- c("neither", "wife_only", "husband_only", "both")
J_ANKETLER <- data.table::data.table(
  kod = c("gyka", "tsa", "typa"),
  dosya = c("ciftler_gyka2025", "ciftler_tsa2022", "ciftler_typa2023"),
  etiket = c("GYKA 2025", "TSA 2022", "TYPA 2023 (both spouses aged 50+)")
)
J_ETIKET_GYKA50 <- "GYKA 2025 (both spouses aged 50+)"
J_DUMAN <- list(donus = 0.658, boot_alt = 0.6115, boot_ust = 0.7042, B = 200L, uyumsuz = 6350L)
J_DURUM_ETIKETI <- c(donus = "crossover", hep_pozitif = "positive on [0, 1]", hep_negatif = "not positive on [0, 1]",
                     yalniz_yukari = "negative-to-positive change only")

j_B <- function() {
  b <- Sys.getenv("J_B_GELISTIRME", unset = "")
  if (nzchar(b)) as.integer(b) else B_BOOTSTRAP
}

j_kayma_kodu <- function(k) sprintf("shift_%03d", as.integer(round(100 * k)))

j_grup_adi <- function(gruplama, g) {
  g <- as.character(g)
  switch(gruplama,
         all = rep("all", length(g)),
         quintile = paste0("q", g),
         decile = paste0("d", g),
         deprivation = ifelse(g == "1", "deprived", "not_deprived"))
}

j_grup_etiketi <- function(g) {
  g <- as.character(g)
  e <- g
  e[g == "all"] <- "All couples"
  e[g == "deprived"] <- "Deprived"
  e[g == "not_deprived"] <- "Not deprived"
  sira <- grepl("^[qd][0-9]+$", g)
  e[sira] <- sub("^[qd]", "", g[sira])
  e
}

j_veri <- function(dosya) {
  d <- turetilmis_oku(dosya)
  d <- d[analiz == 1L]
  gerekli <- c("hane", "cift", "w", "katman", "k_yas", "e_yas", "k_bki", "e_bki", "D", "R", "q5", "q10", "gelir_es",
               "tip", "uyumsuz", "k_buyuk")
  eksik <- setdiff(gerekli, names(d))
  if (length(eksik) > 0L) stop("J: türetilmiş dosyada sütun yok (", dosya, "): ", paste(eksik, collapse = ", "))
  if (anyNA(d[, gerekli, with = FALSE])) stop("J: analiz örnekleminde boş değer var (", dosya, ").")
  d[, cid := paste(hane, cift, sep = "_")]
  if (anyDuplicated(d$cid)) stop("J: çift kimliği tekil değil (", dosya, ").")
  data.table::setorderv(d, c("katman", "hane", "cift"))
  d[]
}

j_grupla <- function(gruplamalar, f) {
  data.table::rbindlist(lapply(names(gruplamalar), function(gn) {
    s <- f(gruplamalar[[gn]])
    if (!is.null(gruplamalar[[gn]])) s <- s[grup != "tum"]
    s[, grouping := gn]
    s[, group := j_grup_adi(gn, grup)]
    s[, grup := NULL]
    s
  }), use.names = TRUE)
}

j_yuzde_puan <- function(k) {
  k <- data.table::copy(k)
  for (s in c("tahmin", "se", "alt", "ust")) data.table::set(k, j = s, value = 100 * k[[s]])
  belirsizlik_olcutleri(k)
}

j1_tipler <- function(d, gruplamalar) {
  data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
    t <- j_grupla(gruplamalar, function(g) cift_tipi_paylari(d, kaydirma = s, esik = J_ESIKLER[["obesity"]], grup = g))
    data.table::setnames(t, c("n_cift", paste0("n_tip", 1:4), paste0("pay_tip", 1:4)),
                         c("n_couples", paste0("n_", J_TIPLER), paste0("share_", J_TIPLER)))
    t[, shift_kg_m2 := s]
    t
  }), use.names = TRUE)
}

j1_paylar <- function(d, gruplamalar, esik) {
  data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
    e <- cift_esikleri(d, s, esik)
    d2 <- data.table::copy(d)
    d2[, ust_kadin := e$ust_es_kadin]
    t <- j_grupla(gruplamalar, function(g) {
      p <- obez_es_kadin_payi(d2, kaydirma = s, esik = esik, grup = g)
      sayim <- grup_uygula(d2, g, function(v) data.table::data.table(n_wife = sum(v$ust_kadin == 1L, na.rm = TRUE),
                                                                    n_husband = sum(v$ust_kadin == 0L, na.rm = TRUE)))
      merge(p, sayim, by = "grup", sort = FALSE)
    })
    t[, shift_kg_m2 := s]
    t
  }), use.names = TRUE)
}

j1_bagimsiz <- function(d, paylar) {
  esik <- J_ESIKLER[["obesity"]]
  t <- data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
    e <- cift_esikleri(d, s, esik)
    v <- data.table::data.table(q5 = d$q5, w = d$w, ku = e$k_ust, eu = e$e_ust)
    ozet <- function(x) x[, list(n_couples = .N, p_wife = sum(w * ku) / sum(w), p_husband = sum(w * eu) / sum(w))]
    gr <- data.table::rbindlist(c(list(data.table::data.table(group = "all", ozet(v))),
                                  lapply(sort(unique(v$q5)), function(q) data.table::data.table(group = paste0("q", q), ozet(v[q5 == q])))))
    gr[, share_wife_expected := p_wife * (1 - p_husband) / (p_wife * (1 - p_husband) + p_husband * (1 - p_wife))]
    gr[, shift_kg_m2 := s]
    gr
  }))
  gozlenen <- paylar[definition == "obesity" & group %in% t$group, list(group, shift_kg_m2, n_discordant = n_uyumsuz, share_wife_observed = pay)]
  t <- merge(t, gozlenen, by = c("group", "shift_kg_m2"), sort = FALSE)
  if (nrow(t) != length(J_KAYDIRMALAR) * 6L) stop("J1 bağımsızlık beklentisi: grup sayısı beklenenden farklı")
  data.table::setorderv(t, c("shift_kg_m2", "group"))
  t[]
}

j1_lpm <- function(d, dg, esik) {
  data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
    k <- j_yuzde_puan(obez_es_kadin_lpm(d, dg, kaydirma = s, esik = esik)$katsayi)
    k[, shift_kg_m2 := s]
    k
  }), use.names = TRUE)
}

j1_clogit <- function(d, dg, kaydirma, esik, yas) {
  e <- cift_esikleri(d, kaydirma, esik)
  u <- which(e$uyumsuz == 1L)
  n <- length(u)
  st <- data.table::data.table(cid = rep(d$cid[u], 2L), hane = rep(d$hane[u], 2L), w = rep(d$w[u], 2L),
                               kadin = rep(c(1, 0), each = n), y = c(e$k_ust[u], e$e_ust[u]))
  st[, kadin_R := kadin * rep(d$R[u], 2L)]
  terimler <- c("kadin", "kadin_R")
  sp <- spline_adlari(dg)
  if (yas) {
    for (s in sp) {
      ad <- paste0("kadin_", s)
      data.table::set(st, j = ad, value = c(d[[s]][u], rep(0, n)))
      terimler <- c(terimler, ad)
    }
  }
  f <- stats::as.formula(paste("y ~", paste(terimler, collapse = " + "), "+ strata(cid)"), env = globalenv())
  fit <- survival::clogit(f, data = st, weights = w, method = "approximate", cluster = hane)
  b <- stats::coef(fit)
  V <- fit$var
  i <- match("kadin_R", names(b))
  se <- sqrt(V[i, i])
  lojistik <- data.table::data.table(y = e$ust_es_kadin[u], R = d$R[u], w = d$w[u] / mean(d$w[u]))
  lf <- if (yas) {
    for (s in sp) data.table::set(lojistik, j = s, value = d[[s]][u])
    stats::as.formula(paste("y ~ R +", paste(sp, collapse = " + ")), env = globalenv())
  } else {
    y ~ R
  }
  g <- stats::glm(lf, family = stats::quasibinomial(), weights = w, data = lojistik)
  bo <- belirsizlik_olcutleri(data.table::data.table(tahmin = b[[i]], se = se, alt = b[[i]] - 1.96 * se, ust = b[[i]] + 1.96 * se))
  data.table::data.table(
    shift_kg_m2 = kaydirma, adjustment = if (yas) "wife indicator × R and × both spouses' age splines" else "wife indicator × R",
    log_or_wife_R = b[[i]], se = se, ci_lower = b[[i]] - 1.96 * se, ci_upper = b[[i]] + 1.96 * se,
    or_wife_R = exp(b[[i]]), or_ci_lower = exp(b[[i]] - 1.96 * se), or_ci_upper = exp(b[[i]] + 1.96 * se),
    mdd_log_or = bo$sek, excluded_magnitude_log_or = bo$dislanan_buyukluk, overturning_deff = bo$cevirme_etkisi,
    log_odds_wife_at_R0 = b[["kadin"]], interval_type = aralik_etiketi("ci"),
    n_discordant = n, n_households = data.table::uniqueN(d$hane[u]),
    logistic_check_diff = max(abs(c(b[["kadin"]], b[[i]]) - stats::coef(g)[c("(Intercept)", "R")]))
  )
}

j2_paylar <- function(d, gruplamalar) {
  data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
    d2 <- data.table::copy(d)
    d2[, kb_s := as.integer(k_bki + s > e_bki)]
    t <- j_grupla(gruplamalar, function(g) {
      p <- kadin_buyuk_payi(d2, kaydirma = s, grup = g)
      sayim <- grup_uygula(d2, g, function(v) data.table::data.table(n_wife_higher = sum(v$kb_s == 1L),
                                                                    n_wife_not_higher = sum(v$kb_s == 0L)))
      merge(p, sayim, by = "grup", sort = FALSE)
    })
    t[, shift_kg_m2 := s]
    t
  }), use.names = TRUE)
}

j2_lpm <- function(d, dg) {
  data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
    k <- j_yuzde_puan(kadin_buyuk_lpm(d, dg, kaydirma = s)$katsayi)
    k[, shift_kg_m2 := s]
    k
  }), use.names = TRUE)
}

j2_donus_tablosu <- function(db, n_cift) {
  t <- data.table::copy(db$tablo)
  t[, status := unname(J_DURUM_ETIKETI[durum])]
  t[, n_couples := n_cift]
  data.table::setnames(t, c("kaydirma", "donus", "boot_alt", "boot_ust", "boot_alt_metin", "boot_ust_metin",
                            "pay_donuslu", "pay_donussuz", "pay_hep_pozitif", "pay_hep_negatif", "pay_yalniz_yukari",
                            "pay_cok_kesisim", "B_aralik", "aralik_turu"),
                       c("shift_kg_m2", "crossover", "boot_lower", "boot_upper", "boot_lower_text", "boot_upper_text",
                         "share_replicates_with_crossover", "share_replicates_without_crossover",
                         "share_replicates_positive_throughout", "share_replicates_not_positive",
                         "share_replicates_upward_only", "share_replicates_multiple_sign_changes",
                         "B_in_percentiles", "interval_type"))
  t[, durum := NULL]
  t[]
}

j_or_hesap <- function(ku, eu, w) {
  p11 <- sum(w[ku & eu]); p10 <- sum(w[ku & !eu]); p01 <- sum(w[!ku & eu]); p00 <- sum(w[!ku & !eu])
  if (p10 > 0 && p01 > 0 && p11 > 0 && p00 > 0) (p11 * p00) / (p10 * p01) else NA_real_
}

j_kor_kume <- function(x, y, w, h, z = 1.96) {
  ok <- !is.na(x) & !is.na(y) & !is.na(w) & w > 0 & !is.na(h)
  x <- x[ok]; y <- y[ok]; w <- w[ok]; h <- as.character(h[ok])
  sw <- sum(w)
  mx <- sum(w * x) / sw; my <- sum(w * y) / sw
  sx <- sqrt(sum(w * (x - mx)^2) / sw); sy <- sqrt(sum(w * (y - my)^2) / sw)
  zx <- (x - mx) / sx; zy <- (y - my) / sy
  r <- sum(w * zx * zy) / sw
  a <- zx * zy - r * (zx^2 + zy^2) / 2
  u <- rowsum(w * a, h, reorder = FALSE)
  G <- nrow(u)
  se <- sqrt(sum(u^2) * G / (G - 1)) / sw
  fz <- atanh(r)
  sez <- se / (1 - r^2)
  list(r = r, se = se, alt = tanh(fz - z * sez), ust = tanh(fz + z * sez), n = length(x), G = G)
}

j_or_kume <- function(ku, eu, w, h, z = 1.96) {
  ok <- !is.na(ku) & !is.na(eu) & !is.na(w) & w > 0 & !is.na(h)
  ku <- as.logical(ku[ok]); eu <- as.logical(eu[ok]); w <- w[ok]; h <- as.character(h[ok])
  hucre <- ifelse(ku & eu, "11", ifelse(ku & !eu, "10", ifelse(!ku & eu, "01", "00")))
  T <- tapply(w, factor(hucre, levels = c("11", "10", "01", "00")), sum)
  T[is.na(T)] <- 0
  if (any(T == 0)) return(list(log_or = NA_real_, se = NA_real_, or = NA_real_, alt = NA_real_, ust = NA_real_, n = length(w), G = NA_integer_))
  isaret <- c("11" = 1, "10" = -1, "01" = -1, "00" = 1)
  log_or <- sum(isaret[names(T)] * log(T))
  a <- isaret[hucre] / T[hucre]
  u <- rowsum(w * a, h, reorder = FALSE)
  G <- nrow(u)
  se <- sqrt(sum(u^2) * G / (G - 1))
  list(log_or = log_or, se = se, or = exp(log_or), alt = exp(log_or - z * se), ust = exp(log_or + z * se), n = length(w), G = G)
}

j3_benzerlik <- function(d) {
  esik <- J_ESIKLER[["obesity"]]
  gruplar <- c(list(all = rep(TRUE, nrow(d))), stats::setNames(lapply(1:5, function(g) d$q5 == g), paste0("q", 1:5)))
  data.table::rbindlist(lapply(names(gruplar), function(gn) {
    v <- d[gruplar[[gn]]]
    ku <- v$k_bki >= esik
    eu <- v$e_bki >= esik
    kr <- j_kor_kume(v$k_bki, v$e_bki, v$w, v$hane)
    or <- j_or_kume(ku, eu, v$w, v$hane)
    data.table::data.table(
      group = gn, n_couples = nrow(v), n_households = data.table::uniqueN(v$hane),
      n_both = sum(ku & eu), n_wife_only = sum(ku & !eu), n_husband_only = sum(!ku & eu), n_neither = sum(!ku & !eu),
      correlation = kr$r, correlation_se = kr$se, correlation_ci_lower = kr$alt, correlation_ci_upper = kr$ust,
      odds_ratio = or$or, log_or_se = or$se, odds_ratio_ci_lower = or$alt, odds_ratio_ci_upper = or$ust,
      interval_type = aralik_etiketi("ci")
    )
  }))
}

j3_etkilesim <- function(d, dg) {
  d2 <- data.table::copy(d)
  mk <- agirlikli_ortalama(d2$k_bki, d2$w); sk <- agirlikli_sd(d2$k_bki, d2$w)
  me <- agirlikli_ortalama(d2$e_bki, d2$w); se_ <- agirlikli_sd(d2$e_bki, d2$w)
  d2[, z_k := (k_bki - mk) / sk]
  d2[, z_e := (e_bki - me) / se_]
  d2[, k_ob := as.integer(k_bki >= J_ESIKLER[["obesity"]])]
  d2[, e_ob := as.integer(e_bki >= J_ESIKLER[["obesity"]])]
  sp <- spline_adlari(dg)
  f1 <- stats::as.formula(paste("z_e ~ z_k * R +", paste(sp, collapse = " + ")), env = globalenv())
  m1 <- model_kume(f1, d2)
  k1 <- katsayi_al(m1, c("z_k", "z_k:R"))
  L1 <- matrix(0, 1, length(m1$b)); colnames(L1) <- names(m1$b)
  L1[1, c("z_k", "z_k:R")] <- 1
  r1 <- belirsizlik_olcutleri(dogrusal_kombinasyon(m1, L1, ad = "z_k_at_R1")[, list(terim = ad, tahmin, se, alt, ust, aralik_turu, n_cift, n_hane)])
  bmi <- data.table::rbindlist(list(k1, r1), use.names = TRUE, fill = TRUE)
  bmi[, model := "standardized BMI (linear)"]
  bmi[, quantity := c("slope of husband's standardized BMI on wife's at R = 0",
                      "change in that slope from R = 0 to R = 1 (interaction)",
                      "slope of husband's standardized BMI on wife's at R = 1")]
  tasarim <- survey::svydesign(ids = ~hane, weights = ~w, data = d2)
  f2 <- stats::as.formula(paste("e_ob ~ k_ob * R +", paste(sp, collapse = " + ")), env = globalenv())
  m2 <- survey::svyglm(f2, design = tasarim, family = stats::quasibinomial())
  b2 <- stats::coef(m2)
  V2 <- stats::vcov(m2)
  L2 <- rbind(as.numeric(names(b2) == "k_ob"), as.numeric(names(b2) == "k_ob:R"),
              as.numeric(names(b2) %in% c("k_ob", "k_ob:R")))
  t2 <- as.numeric(L2 %*% b2)
  s2 <- sqrt(pmax(rowSums((L2 %*% V2) * L2), 0))
  ob <- belirsizlik_olcutleri(data.table::data.table(terim = c("k_ob", "k_ob:R", "k_ob_at_R1"), tahmin = t2, se = s2,
                                                     alt = t2 - 1.96 * s2, ust = t2 + 1.96 * s2,
                                                     aralik_turu = aralik_etiketi("ci"), n_cift = nrow(d2),
                                                     n_hane = data.table::uniqueN(d2$hane)))
  ob[, model := "obesity (logistic, log odds ratio scale)"]
  ob[, quantity := c("log odds ratio of husband's obesity by wife's obesity at R = 0",
                     "change in that log odds ratio from R = 0 to R = 1 (interaction)",
                     "log odds ratio of husband's obesity by wife's obesity at R = 1")]
  ob[, `:=`(odds_ratio = exp(tahmin), odds_ratio_ci_lower = exp(alt), odds_ratio_ci_upper = exp(ust))]
  sonuc <- data.table::rbindlist(list(bmi, ob), use.names = TRUE, fill = TRUE)
  list(tablo = sonuc[], standart = c(wife_mean = mk, wife_sd = sk, husband_mean = me, husband_sd = se_))
}

j_istatistik_kur <- function(sp, dgR, kaydirmalar, j1 = TRUE, j3 = TRUE, egri = TRUE, yoksun = FALSE) {
  Xg <- cbind(1, spline_taban(J_IZGARA, dgR))
  kk <- j_kayma_kodu(kaydirmalar)
  egri_adlari <- paste0("egri_", sprintf("%03d", as.integer(round(100 * J_IZGARA))))
  function(v) {
    w <- v$w
    R <- v$R
    q <- dilim_kes(R, 5L)
    X <- cbind(1, R, as.matrix(v[, sp, with = FALSE]))
    kb <- v$k_bki
    eb <- v$e_bki
    tum <- rep(TRUE, length(w))
    ort <- function(y, s) {
      s <- s & !is.na(y)
      if (!any(s)) NA_real_ else sum(w[s] * y[s]) / sum(w[s])
    }
    egim <- function(y, s) {
      if (sum(s) <= ncol(X)) return(NA_real_)
      stats::lm.wfit(X[s, , drop = FALSE], y[s], w[s])$coefficients[[2L]]
    }
    out <- numeric(0)
    for (j in seq_along(kaydirmalar)) {
      kod <- kk[j]
      kbs <- kb + kaydirmalar[j]
      if (j1) {
        for (en in names(J_ESIKLER)) {
          ku <- kbs >= J_ESIKLER[[en]]
          eu <- eb >= J_ESIKLER[[en]]
          uy <- xor(ku, eu)
          y <- as.numeric(ku)
          out[paste0("j1_", en, "_pay_all_", kod)] <- ort(y, uy)
          out[paste0("j1_", en, "_egim_", kod)] <- egim(y, uy)
          for (g in 1:5) out[paste0("j1_", en, "_pay_q", g, "_", kod)] <- ort(y, uy & q == g)
          if (yoksun) {
            out[paste0("j1_", en, "_pay_deprived_", kod)] <- ort(y, uy & v$yoksun == 1L)
            out[paste0("j1_", en, "_pay_not_deprived_", kod)] <- ort(y, uy & v$yoksun == 0L)
          }
        }
      }
      yb <- as.numeric(kbs > eb)
      out[paste0("j2_pay_all_", kod)] <- ort(yb, tum)
      for (g in 1:5) out[paste0("j2_pay_q", g, "_", kod)] <- ort(yb, q == g)
      out[paste0("j2_egim_", kod)] <- egim(yb, tum)
    }
    if (egri) {
      b <- stats::lm.wfit(cbind(1, spline_taban(R, dgR)), kb - eb, w)$coefficients
      out[egri_adlari] <- as.numeric(Xg %*% b)
    }
    if (j3) {
      ku <- kb >= J_ESIKLER[["obesity"]]
      eu <- eb >= J_ESIKLER[["obesity"]]
      for (g in 0:5) {
        s <- if (g == 0L) tum else q == g
        nm <- if (g == 0L) "all" else paste0("q", g)
        out[paste0("j3_kor_", nm)] <- agirlikli_kor(kb[s], eb[s], w[s])
        out[paste0("j3_or_", nm)] <- j_or_hesap(ku[s], eu[s], w[s])
      }
    }
    out
  }
}

j_boot <- function(bs, ad) {
  a <- bs$aralik[istatistik == ad]
  if (nrow(a) != 1L) stop("J: bootstrap istatistiği yok: ", ad)
  a
}

j_boot_ekle <- function(t, bs, adlar) {
  t <- data.table::copy(t)
  t[, `:=`(boot_lower = NA_real_, boot_upper = NA_real_, boot_se = NA_real_)]
  for (i in seq_len(nrow(t))) {
    if (is.na(adlar[i])) next
    a <- j_boot(bs, adlar[i])
    data.table::set(t, i, "boot_lower", a$boot_alt)
    data.table::set(t, i, "boot_upper", a$boot_ust)
    data.table::set(t, i, "boot_se", a$bootstrap_se)
  }
  t[, boot_interval_type := aralik_etiketi("bootstrap")]
  t[]
}

j2_tsa_bant <- function(d, donus_tablo) {
  gr <- d[, list(w = sum(w), n = .N, n_bant = data.table::uniqueN(gelir_bant)), keyby = list(ge = round(gelir_es, GELIR_SIRA_ONDALIK))]
  gr[, ust := cumsum(w) / sum(w)]
  gr[, alt := ust - w / sum(w)]
  noktalar <- data.table::rbindlist(lapply(seq_len(nrow(donus_tablo)), function(i) {
    x <- donus_tablo[i]
    data.table::data.table(shift_kg_m2 = x$shift_kg_m2, point = c("crossover", "boot_lower", "boot_upper"),
                           R_value = c(x$crossover, x$boot_lower, x$boot_upper))
  }))
  noktalar <- noktalar[!is.na(R_value)]
  data.table::rbindlist(lapply(seq_len(nrow(noktalar)), function(i) {
    r <- noktalar$R_value[i]
    j <- which(gr$alt <= r & r <= gr$ust)[1L]
    v <- d[round(gelir_es, GELIR_SIRA_ONDALIK) == gr$ge[j]]
    bantlar <- v[, list(w = sum(w), n = .N, orta = gelir_orta[1L]), by = gelir_bant][order(-w)]
    data.table::data.table(
      noktalar[i], income_rank_group_lower = gr$alt[j], income_rank_group_upper = gr$ust[j],
      equivalized_income_tl_month = gr$ge[j], n_couples_in_group = gr$n[j],
      main_household_income_band = bantlar$gelir_bant[1L], band_midpoint_tl_month = bantlar$orta[1L],
      share_of_group_in_main_band = bantlar$w[1L] / sum(bantlar$w), n_couples_in_main_band = bantlar$n[1L],
      n_bands_in_group = nrow(bantlar)
    )
  }))
}

j2_tsa_bant_ozet <- function(d) {
  b <- d[, list(n = .N), keyby = gelir_bant]
  grup <- integer(nrow(b))
  g <- 1L
  birikim <- 0L
  for (i in seq_len(nrow(b))) {
    grup[i] <- g
    birikim <- birikim + b$n[i]
    if (birikim >= MIN_N) {
      g <- g + 1L
      birikim <- 0L
    }
  }
  if (birikim > 0L) grup[grup == g] <- g - 1L
  b[, bg := grup]
  d <- data.table::copy(d)
  d[, bg := b$bg[match(gelir_bant, b$gelir_bant)]]
  sw <- sum(d$w)
  ozet <- data.table::rbindlist(lapply(sort(unique(d$bg)), function(k) {
    v <- d[bg == k]
    s <- ortalama_kume(v$D, v)
    data.table::data.table(band_lower = min(v$gelir_bant), band_upper = max(v$gelir_bant),
                           band_midpoint_lower_tl_month = min(v$gelir_orta), band_midpoint_upper_tl_month = max(v$gelir_orta),
                           weight_share = sum(v$w) / sw, n_couples = s$n, n_households = s$n_hane,
                           mean_difference = s$tahmin, se = s$se, ci_lower = s$alt, ci_upper = s$ust, ci_type = s$aralik_turu)
  }))
  ozet[, band := ifelse(band_lower == band_upper, sprintf("%d", band_lower), sprintf("%d\u2013%d", band_lower, band_upper))]
  data.table::setcolorder(ozet, "band")
  ust <- d$gelir_bant == max(d$gelir_bant)
  q5 <- d$q5 == 5L
  pay <- data.table::data.table(
    group = c("all_couples", "quintile_5"),
    share = c(sum(d$w[ust]) / sw, sum(d$w[ust & q5]) / sum(d$w[q5])),
    n_couples = c(nrow(d), sum(q5)),
    top_band = max(d$gelir_bant)
  )
  uye <- cbind(vapply(sort(unique(d$bg)), function(k) d$bg == k, logical(nrow(d))),
               vapply(sort(unique(d$q5)), function(k) d$q5 == k, logical(nrow(d))),
               vapply(sort(unique(d$q10)), function(k) d$q10 == k, logical(nrow(d))),
               rep(TRUE, nrow(d)))
  yay <- colSums(uye)
  etk <- c(paste0("band_", ozet$band), paste0("q", sort(unique(d$q5))), paste0("d", sort(unique(d$q10))), "all")
  if (!isTRUE(all.equal(unname(yay[seq_len(nrow(ozet))]), as.numeric(ozet$n_couples)))) stop("J2 bant özeti: bant n'leri üyelikle uyuşmuyor")
  f <- outer(yay, yay, function(a, b) abs(a - b))
  k <- which(f >= 1 & f < MIN_N, arr.ind = TRUE)
  k <- k[k[, 1] < k[, 2] & grepl("^band_", etk[k[, 1]]), , drop = FALSE]
  ic <- vapply(seq_len(nrow(k)), function(i) {
    a <- uye[, k[i, 1]]
    b <- uye[, k[i, 2]]
    all(!a | b) || all(!b | a)
  }, logical(1))
  fark <- data.table::data.table(count_a = etk[k[, 1]], count_b = etk[k[, 2]], nested = ic)
  if (any(ic)) stop("J2 bant özeti: iç içe iki sayımın farkı 1–19 (", paste(fark[nested == TRUE, paste(count_a, count_b, sep = "~")], collapse = ", "), ")")
  ic_ice <- data.table::data.table(
    check = c("top band couples all in quintile 5", "quintile 5 couples all in the top band", "bands with fewer than 20 couples after merging"),
    result = c(all(q5[ust]), all(ust[q5]), sum(ozet$n_couples < MIN_N))
  )
  list(ozet = ozet[], pay = pay, fark = fark, ic_ice = ic_ice)
}

j_gelir_gruplari <- function(d, etiket) {
  data.table::rbindlist(lapply(c(quintile = 5L, decile = 10L), function(k) {
    g <- dilim_kes(d$R, k)
    t <- data.table::data.table(g = g, R = d$R, w = d$w, ge = d$gelir_es)[, list(
      n_couples = .N, weight_share = sum(w), R_min = min(R), R_max = max(R),
      income_lower = min(ge), income_upper = max(ge)), keyby = g]
    t[, weight_share := weight_share / sum(weight_share)]
    t[g == 1L, income_lower := NA_real_]
    t[g == k, income_upper := NA_real_]
    t[, `:=`(survey = etiket, grouping = if (k == 5L) "quintile" else "decile",
             group = as.character(g))]
    t[, g := NULL]
    t
  }))
}

j_anket <- function(kod, dosya, etiket, B) {
  t0 <- Sys.time()
  log_yaz("J: ", etiket, " başladı (B = ", B, ")")
  d <- j_veri(dosya)
  gyka <- kod == "gyka"
  dg <- yas_dugumleri(d)
  d <- yas_spline_ekle(d, dg)
  sp <- spline_adlari(dg)
  dgR <- r_dugumleri(d$R)
  g_tip <- c(list(all = NULL, quintile = "q5", decile = "q10"), if (gyka) list(deprivation = "yoksun"))
  g_pay <- c(list(all = NULL, quintile = "q5"), if (gyka) list(deprivation = "yoksun"))
  tipler <- j1_tipler(d, g_tip)
  paylar <- data.table::rbindlist(lapply(names(J_ESIKLER), function(en) {
    p <- j1_paylar(d, g_pay, J_ESIKLER[[en]])
    p[, definition := en]
    p
  }))
  bagimsiz <- j1_bagimsiz(d, paylar)
  lpm <- data.table::rbindlist(lapply(names(J_ESIKLER), function(en) {
    k <- j1_lpm(d, dg, J_ESIKLER[[en]])
    k[, definition := en]
    k
  }))
  clogit <- data.table::rbindlist(lapply(names(J_ESIKLER), function(en) {
    data.table::rbindlist(lapply(J_KAYDIRMALAR, function(s) {
      data.table::rbindlist(lapply(c(FALSE, TRUE), function(yas) {
        x <- j1_clogit(d, dg, s, J_ESIKLER[[en]], yas)
        x[, definition := en]
        x
      }))
    }))
  }))
  j2pay <- j2_paylar(d, list(all = NULL, quintile = "q5"))
  j2lpm <- j2_lpm(d, dg)
  j3 <- j3_benzerlik(d)
  j3m <- j3_etkilesim(d, dg)
  egri <- donus_noktasi(d, dgR, kaydirma = J_KAYDIRMALAR, egri_dondur = TRUE)
  log_yaz("J: ", etiket, " nokta tahminleri bitti; bootstrap başlıyor")
  ist <- j_istatistik_kur(sp, dgR, J_KAYDIRMALAR, yoksun = gyka)
  bs <- hane_bootstrap(d, ist, B = B, ilerleme = 500L)
  log_yaz("J: ", etiket, " ana bootstrap ", round(bs$sure_sn, 1), " sn")
  t1 <- Sys.time()
  db <- donus_bootstrap(d, dgR, kaydirmalar = J_KAYDIRMALAR, B = B, basamak = 3L)
  log_yaz("J: ", etiket, " dönüş bootstrap'i ", round(as.numeric(difftime(Sys.time(), t1, units = "secs")), 1), " sn")
  don <- j2_donus_tablosu(db, nrow(d))
  list(kod = kod, etiket = etiket, d = d, dg = dg, dgR = dgR, tipler = tipler, paylar = paylar, bagimsiz = bagimsiz, lpm = lpm,
       clogit = clogit, j2pay = j2pay, j2lpm = j2lpm, j3 = j3, j3m = j3m, egri = egri, bs = bs, db = db, don = don,
       gelir = j_gelir_gruplari(d, etiket), sure = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

j_gyka50 <- function(g, B) {
  t0 <- Sys.time()
  d <- data.table::copy(g$d)
  d[, ikisi50 := k_yas >= 50 & e_yas >= 50]
  d50 <- d[ikisi50 == TRUE]
  dg50 <- yas_dugumleri(d50)
  sp <- spline_adlari(dg50)
  tam <- data.table::copy(d)
  tam[ikisi50 == FALSE, c("k_yas", "e_yas") := NA_real_]
  tam <- yas_spline_ekle(tam, dg50)
  tam[, `:=`(k_yas = d$k_yas, e_yas = d$e_yas)]
  d50 <- tam[ikisi50 == TRUE]
  j2pay <- j2_paylar(d50, list(all = NULL, quintile = "q5"))
  j2lpm <- j2_lpm(d50, dg50)
  ist <- j_istatistik_kur(sp, g$dgR, J_KAYDIRMALAR, j1 = FALSE, j3 = FALSE, egri = FALSE)
  bs <- hane_bootstrap(tam, ist, B = B, alt_kume = "ikisi50", ilerleme = 500L)
  db <- donus_bootstrap(tam, g$dgR, kaydirmalar = J_KAYDIRMALAR, B = B, alt_kume = "ikisi50", basamak = 3L)
  don <- j2_donus_tablosu(db, nrow(d50))
  egri <- donus_noktasi(d50, g$dgR, kaydirma = J_KAYDIRMALAR)
  list(kod = "gyka50", etiket = J_ETIKET_GYKA50, n = nrow(d50), n_hane = data.table::uniqueN(d50$hane), dg = dg50,
       j2pay = j2pay, j2lpm = j2lpm, bs = bs, db = db, don = don, egri = egri,
       sure = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

j_denetimler <- function(sonuc, g50) {
  satir <- function(denetim, anket, deger, beklenen, tamam) {
    data.table::data.table(check = denetim, survey = anket, value = as.character(deger), expected = as.character(beklenen),
                           result = if (isTRUE(tamam)) "TAMAM" else "HATA")
  }
  liste <- list()
  for (s in sonuc) {
    e0 <- cift_esikleri(s$d)
    liste[[length(liste) + 1L]] <- satir("couple type at shift 0 equals stored tip, uyumsuz and k_buyuk", s$etiket,
      "", "", identical(as.integer(e0$tip), as.integer(s$d$tip)) && identical(as.integer(e0$uyumsuz), as.integer(s$d$uyumsuz)) &&
        identical(as.integer(e0$k_buyuk), as.integer(s$d$k_buyuk)))
    nu <- s$paylar[definition == "obesity" & shift_kg_m2 == 0 & grouping == "all", n_uyumsuz]
    if (s$kod == "gyka") liste[[length(liste) + 1L]] <- satir("discordant couples, unweighted (gate, instruction definition)", s$etiket, nu, J_DUMAN$uyumsuz, nu == J_DUMAN$uyumsuz)
    p0 <- s$paylar[definition == "obesity" & shift_kg_m2 == 0 & grouping == "all", pay]
    b0 <- s$bs$tahmin[["j1_obesity_pay_all_shift_000"]]
    liste[[length(liste) + 1L]] <- satir("bootstrap full-sample share (wife among discordant) equals direct estimate", s$etiket,
                                         signif(b0 - p0, 3), 0, abs(b0 - p0) < 1e-12)
    l0 <- s$lpm[definition == "obesity" & shift_kg_m2 == 0, tahmin] / 100
    lb <- s$bs$tahmin[["j1_obesity_egim_shift_000"]]
    liste[[length(liste) + 1L]] <- satir("bootstrap full-sample LPM slope equals obez_es_kadin_lpm", s$etiket,
                                         signif(lb - l0, 3), 0, abs(lb - l0) < 1e-10)
    k0 <- s$j2lpm[shift_kg_m2 == 0, tahmin] / 100
    kb <- s$bs$tahmin[["j2_egim_shift_000"]]
    liste[[length(liste) + 1L]] <- satir("bootstrap full-sample slope (wife's BMI higher) equals kadin_buyuk_lpm", s$etiket,
                                         signif(kb - k0, 3), 0, abs(kb - k0) < 1e-10)
    r0 <- s$j3[group == "all", correlation]
    liste[[length(liste) + 1L]] <- satir("clustered correlation estimate equals weighted correlation used in bootstrap", s$etiket,
                                         signif(r0 - s$bs$tahmin[["j3_kor_all"]], 3), 0, abs(r0 - s$bs$tahmin[["j3_kor_all"]]) < 1e-12)
    eb <- es_benzerlik(s$d, grup = "q5")
    liste[[length(liste) + 1L]] <- satir("odds ratios by quintile equal es_benzerlik", s$etiket,
      signif(max(abs(s$j3[group != "all", odds_ratio] - eb[grup != "tum", odds_orani])), 3), 0,
      max(abs(s$j3[group != "all", odds_ratio] - eb[grup != "tum", odds_orani])) < 1e-10)
    liste[[length(liste) + 1L]] <- satir("conditional logistic equals weighted logistic among discordant couples (largest coefficient difference)",
                                         s$etiket, signif(max(s$clogit$logistic_check_diff), 3), "< 1e-6", max(s$clogit$logistic_check_diff) < 1e-6)
    dn0 <- s$egri$donus[kaydirma == 0, donus]
    liste[[length(liste) + 1L]] <- satir("crossover from donus_bootstrap equals donus_noktasi (shift 0)", s$etiket,
      signif(s$don[shift_kg_m2 == 0, crossover] - dn0, 3), 0,
      isTRUE(all.equal(s$don[shift_kg_m2 == 0, crossover], dn0, tolerance = 1e-12)) || (is.na(dn0) && is.na(s$don[shift_kg_m2 == 0, crossover])))
    liste[[length(liste) + 1L]] <- satir("bootstrap curve at shift 0 equals donus_noktasi curve on the grid", s$etiket,
      "", "", max(abs(s$bs$tahmin[grepl("^egri_", names(s$bs$tahmin))] -
                       s$egri$egri$tahmin[match(round(J_IZGARA * 1000), round(s$egri$egri$R * 1000))])) < 1e-10)
    if (s$kod == "gyka") {
      liste[[length(liste) + 1L]] <- satir("smoke test: GYKA crossover at shift 0 (rounded to 3 decimals)", s$etiket,
                                           round(dn0, 4), J_DUMAN$donus, round(dn0, 3) == J_DUMAN$donus)
      db200 <- donus_bootstrap(s$d, s$dgR, kaydirmalar = 0, B = J_DUMAN$B)$tablo
      liste[[length(liste) + 1L]] <- satir("smoke test: GYKA crossover bootstrap interval with B = 200 (same seed)", s$etiket,
                                           paste0(round(db200$boot_alt, 4), "; ", round(db200$boot_ust, 4)),
                                           paste0(J_DUMAN$boot_alt, "; ", J_DUMAN$boot_ust),
                                           abs(db200$boot_alt - J_DUMAN$boot_alt) < 1e-4 && abs(db200$boot_ust - J_DUMAN$boot_ust) < 1e-4)
      kv <- j3_or_svy_denetimi(s$d)
      liste[[length(liste) + 1L]] <- satir("hand-linearized log odds ratio and standard error equal survey::svyglm (all couples)", s$etiket,
                                           signif(kv, 3), "< 1e-6", kv < 1e-6)
    }
  }
  liste[[length(liste) + 1L]] <- satir("GYKA both 50+: bootstrap full-sample crossover equals donus_noktasi on subset", J_ETIKET_GYKA50,
    signif(g50$don[shift_kg_m2 == 0, crossover] - g50$egri[kaydirma == 0, donus], 3), 0,
    isTRUE(all.equal(g50$don[shift_kg_m2 == 0, crossover], g50$egri[kaydirma == 0, donus], tolerance = 1e-12)))
  liste[[length(liste) + 1L]] <- satir("GYKA both 50+: bootstrap full-sample slope equals kadin_buyuk_lpm on subset", J_ETIKET_GYKA50,
    signif(g50$bs$tahmin[["j2_egim_shift_000"]] - g50$j2lpm[shift_kg_m2 == 0, tahmin] / 100, 3), 0,
    abs(g50$bs$tahmin[["j2_egim_shift_000"]] - g50$j2lpm[shift_kg_m2 == 0, tahmin] / 100) < 1e-10)
  data.table::rbindlist(liste)
}

j3_or_svy_denetimi <- function(d) {
  d2 <- data.table::copy(d)
  d2[, `:=`(k_ob = as.integer(k_bki >= 30), e_ob = as.integer(e_bki >= 30))]
  tasarim <- survey::svydesign(ids = ~hane, weights = ~w, data = d2)
  m <- survey::svyglm(e_ob ~ k_ob, design = tasarim, family = stats::quasibinomial())
  h <- j_or_kume(d2$k_ob == 1L, d2$e_ob == 1L, d2$w, d2$hane)
  max(abs(c(stats::coef(m)[["k_ob"]] - h$log_or, sqrt(stats::vcov(m)["k_ob", "k_ob"]) - h$se)))
}

j_ci_ekle <- function(kayit, anahtar, k, basamak, birim, yuzde = FALSE, n = NULL, arti = FALSE) {
  aralik_ekle(kayit, anahtar, k$tahmin, k$alt, k$ust, aralik_etiketi("ci"), basamak = basamak, birim = birim, n = n,
              yuzde = yuzde, arti = arti,
              ek = list(se = if (yuzde) 100 * k$se else k$se, mdd = if (is.null(k$sek)) NULL else k$sek,
                        excluded_magnitude = if (is.null(k$dislanan_buyukluk)) NULL else k$dislanan_buyukluk,
                        overturning_deff = if (is.null(k$cevirme_etkisi)) NULL else k$cevirme_etkisi,
                        n_households = if (is.null(k$n_hane)) NULL else k$n_hane))
}

j_boot_anahtar <- function(kayit, anahtar, tahmin, a, basamak, birim, yuzde = FALSE, n = NULL, arti = FALSE, olcek = 1,
                           ek_alan = NULL) {
  aralik_ekle(kayit, anahtar, tahmin * olcek, a$boot_alt * olcek, a$boot_ust * olcek, aralik_etiketi("bootstrap"),
              basamak = basamak, birim = birim, n = n, yuzde = yuzde, arti = arti,
              ek = c(list(bootstrap_se = if (yuzde) 100 * a$bootstrap_se * olcek else a$bootstrap_se * olcek,
                          B = a$B, B_valid = a$B_gecerli), ek_alan))
}

j_pay_n <- function(n_uyumsuz, n_wife, n_husband) {
  m <- min(n_wife, n_husband)
  if (m < MIN_N) m else n_uyumsuz
}

j_sayilar <- function(kayit, s) {
  kod <- s$kod
  for (k in J_KAYDIRMALAR) {
    kk <- j_kayma_kodu(k)
    ta <- s$tipler[shift_kg_m2 == k & grouping == "all"]
    for (tp in J_TIPLER) {
      sayi_ekle(kayit, paste0("J1.couple_type_share.", kod, ".", tp, ".", kk), ta[[paste0("share_", tp)]], basamak = 1,
                yuzde = TRUE, n = pay_n_alani(ta[[paste0("n_", tp)]]))
    }
    for (en in names(J_ESIKLER)) {
      onek <- if (en == "obesity") "J1." else "J1.overweight_"
      p <- s$paylar[definition == en & shift_kg_m2 == k]
      sayi_ekle(kayit, paste0(onek, "n_discordant.", kod, ".", kk), p[grouping == "all", n_uyumsuz], basamak = 0,
                n = p[grouping == "all", n_uyumsuz], birim = "couples")
      for (gr in p$group) {
        x <- p[group == gr]
        kx <- data.table::data.table(tahmin = x$pay, se = x$se, alt = x$alt, ust = x$ust, n_hane = x$n_hane)
        j_ci_ekle(kayit, paste0(onek, "share_wife.", kod, ".", gr, ".", kk), kx, 1, NULL, yuzde = TRUE,
                  n = j_pay_n(x$n_uyumsuz, x$n_wife, x$n_husband))
        bn <- paste0("j1_", en, "_pay_", gr, "_", kk)
        if (bn %in% names(s$bs$tahmin)) {
          j_boot_anahtar(kayit, paste0(onek, "share_wife_boot.", kod, ".", gr, ".", kk), x$pay, j_boot(s$bs, bn), 1, NULL,
                         yuzde = TRUE, n = j_pay_n(x$n_uyumsuz, x$n_wife, x$n_husband))
        }
      }
      l <- s$lpm[definition == en & shift_kg_m2 == k]
      j_ci_ekle(kayit, paste0(onek, "lpm_slope.", kod, ".", kk), l, 1, "percentage points", n = l$n_cift, arti = TRUE)
      j_boot_anahtar(kayit, paste0(onek, "lpm_slope_boot.", kod, ".", kk), l$tahmin / 100,
                     j_boot(s$bs, paste0("j1_", en, "_egim_", kk)), 1, "percentage points", n = l$n_cift, arti = TRUE, olcek = 100)
      for (adj in c("unadjusted", "age_adjusted")) {
        cl <- s$clogit[definition == en & shift_kg_m2 == k][if (adj == "unadjusted") 1L else 2L]
        aralik_ekle(kayit, paste0(onek, "clogit_or.", kod, ".", adj, ".", kk), cl$or_wife_R, cl$or_ci_lower, cl$or_ci_upper,
                    aralik_etiketi("ci"), basamak = 2, birim = "odds ratio, R = 1 versus R = 0", n = cl$n_discordant,
                    ek = list(log_or = cl$log_or_wife_R, se_log_or = cl$se, mdd_log_or = cl$mdd_log_or,
                              excluded_magnitude_log_or = if (is.na(cl$excluded_magnitude_log_or)) NULL else cl$excluded_magnitude_log_or,
                              overturning_deff = if (is.na(cl$overturning_deff)) NULL else cl$overturning_deff,
                              n_households = cl$n_households))
      }
    }
    p2 <- s$j2pay[shift_kg_m2 == k]
    for (gr in p2$group) {
      x <- p2[group == gr]
      kx <- data.table::data.table(tahmin = x$pay, se = x$se, alt = x$alt, ust = x$ust, n_hane = x$n_hane)
      nn <- if (min(x$n_wife_higher, x$n_wife_not_higher) < MIN_N) min(x$n_wife_higher, x$n_wife_not_higher) else x$n_cift
      j_ci_ekle(kayit, paste0("J2.share_wife_higher.", kod, ".", gr, ".", kk), kx, 1, NULL, yuzde = TRUE, n = nn)
      j_boot_anahtar(kayit, paste0("J2.share_wife_higher_boot.", kod, ".", gr, ".", kk), x$pay,
                     j_boot(s$bs, paste0("j2_pay_", gr, "_", kk)), 1, NULL, yuzde = TRUE, n = nn)
    }
    l2 <- s$j2lpm[shift_kg_m2 == k]
    j_ci_ekle(kayit, paste0("J2.slope.", kod, ".", kk), l2, 1, "percentage points", n = l2$n_cift, arti = TRUE)
    j_boot_anahtar(kayit, paste0("J2.slope_boot.", kod, ".", kk), l2$tahmin / 100, j_boot(s$bs, paste0("j2_egim_", kk)), 1,
                   "percentage points", n = l2$n_cift, arti = TRUE, olcek = 100)
    x <- s$don[shift_kg_m2 == k]
    aralik_ekle(kayit, paste0("J2.crossover.", kod, ".", kk), x$crossover, x$boot_lower, x$boot_upper, aralik_etiketi("bootstrap"),
                basamak = 3, birim = "household income rank", n = x$n_couples,
                ek = list(status = x$status, boot_lower_text = x$boot_lower_text, boot_upper_text = x$boot_upper_text,
                          share_replicates_without_crossover = x$share_replicates_without_crossover,
                          share_replicates_positive_throughout = x$share_replicates_positive_throughout,
                          share_replicates_not_positive = x$share_replicates_not_positive,
                          share_replicates_upward_only = x$share_replicates_upward_only,
                          share_replicates_multiple_sign_changes = x$share_replicates_multiple_sign_changes,
                          B = x$B, B_in_percentiles = x$B_in_percentiles))
  }
  if (!is.null(s$j3)) {
    for (gr in s$j3$group) {
      x <- s$j3[group == gr]
      nmin <- min(x$n_couples, x$n_both, x$n_wife_only, x$n_husband_only, x$n_neither)
      n_or <- if (nmin < MIN_N) nmin else x$n_couples
      aralik_ekle(kayit, paste0("J3.correlation.", kod, ".", gr), x$correlation, x$correlation_ci_lower, x$correlation_ci_upper,
                  aralik_etiketi("ci"), basamak = 3, birim = "Pearson correlation", n = x$n_couples,
                  ek = list(se = x$correlation_se, n_households = x$n_households))
      j_boot_anahtar(kayit, paste0("J3.correlation_boot.", kod, ".", gr), x$correlation, j_boot(s$bs, paste0("j3_kor_", gr)), 3,
                     "Pearson correlation", n = x$n_couples)
      aralik_ekle(kayit, paste0("J3.odds_ratio.", kod, ".", gr), x$odds_ratio, x$odds_ratio_ci_lower, x$odds_ratio_ci_upper,
                  aralik_etiketi("ci"), basamak = 2, birim = "odds ratio", n = n_or,
                  ek = list(se_log_or = x$log_or_se, n_min_cell = nmin, n_households = x$n_households))
      j_boot_anahtar(kayit, paste0("J3.odds_ratio_boot.", kod, ".", gr), x$odds_ratio, j_boot(s$bs, paste0("j3_or_", gr)), 2,
                     "odds ratio", n = n_or, ek_alan = list(n_min_cell = nmin))
    }
    m <- s$j3m$tablo
    bmi <- m[model == "standardized BMI (linear)"]
    ob <- m[model != "standardized BMI (linear)"]
    adlar <- c("at_R0", "interaction", "at_R1")
    for (i in 1:3) {
      j_ci_ekle(kayit, paste0("J3.similarity_bmi.", kod, ".", adlar[i]), bmi[i], 3, "SD of husband's BMI per SD of wife's BMI",
                n = bmi$n_cift[i], arti = i == 2L)
      aralik_ekle(kayit, paste0("J3.similarity_obesity_or.", kod, ".", adlar[i]), ob$odds_ratio[i], ob$odds_ratio_ci_lower[i],
                  ob$odds_ratio_ci_upper[i], aralik_etiketi("ci"), basamak = 2,
                  birim = if (i == 2L) "ratio of odds ratios, R = 1 versus R = 0" else "odds ratio", n = ob$n_cift[i],
                  ek = list(log_scale_estimate = ob$tahmin[i], se_log = ob$se[i], mdd_log = ob$sek[i],
                            excluded_magnitude_log = ob$dislanan_buyukluk[i], overturning_deff = ob$cevirme_etkisi[i]))
    }
  }
  if (!is.null(s$bagimsiz)) {
    for (k in J_KAYDIRMALAR) {
      kk <- j_kayma_kodu(k)
      b <- s$bagimsiz[shift_kg_m2 == k]
      for (gr in b$group) {
        x <- b[group == gr]
        sayi_ekle(kayit, paste0("J1.share_wife_independent.", kod, ".", gr, ".", kk), x$share_wife_expected, basamak = 1,
                  yuzde = TRUE, n = x$n_couples)
      }
      q1 <- b[group == "q1"]
      q5 <- b[group == "q5"]
      sayi_ekle(kayit, paste0("J1.share_wife_independent.", kod, ".q5_minus_q1_observed.", kk),
                100 * (q5$share_wife_observed - q1$share_wife_observed), basamak = 1, birim = "percentage points",
                n = min(q1$n_discordant, q5$n_discordant), arti = TRUE)
      sayi_ekle(kayit, paste0("J1.share_wife_independent.", kod, ".q5_minus_q1_expected.", kk),
                100 * (q5$share_wife_expected - q1$share_wife_expected), basamak = 1, birim = "percentage points",
                n = min(q1$n_couples, q5$n_couples), arti = TRUE)
    }
  }
  invisible(kayit)
}

j_sayilar_gyka50 <- function(kayit, s) {
  kod <- "gyka50"
  for (k in J_KAYDIRMALAR) {
    kk <- j_kayma_kodu(k)
    p2 <- s$j2pay[shift_kg_m2 == k]
    for (gr in p2$group) {
      x <- p2[group == gr]
      kx <- data.table::data.table(tahmin = x$pay, se = x$se, alt = x$alt, ust = x$ust, n_hane = x$n_hane)
      nn <- if (min(x$n_wife_higher, x$n_wife_not_higher) < MIN_N) min(x$n_wife_higher, x$n_wife_not_higher) else x$n_cift
      j_ci_ekle(kayit, paste0("J2.share_wife_higher.", kod, ".", gr, ".", kk), kx, 1, NULL, yuzde = TRUE, n = nn)
      j_boot_anahtar(kayit, paste0("J2.share_wife_higher_boot.", kod, ".", gr, ".", kk), x$pay,
                     j_boot(s$bs, paste0("j2_pay_", gr, "_", kk)), 1, NULL, yuzde = TRUE, n = nn)
    }
    l2 <- s$j2lpm[shift_kg_m2 == k]
    j_ci_ekle(kayit, paste0("J2.slope.", kod, ".", kk), l2, 1, "percentage points", n = l2$n_cift, arti = TRUE)
    j_boot_anahtar(kayit, paste0("J2.slope_boot.", kod, ".", kk), l2$tahmin / 100, j_boot(s$bs, paste0("j2_egim_", kk)), 1,
                   "percentage points", n = l2$n_cift, arti = TRUE, olcek = 100)
    x <- s$don[shift_kg_m2 == k]
    aralik_ekle(kayit, paste0("J2.crossover.", kod, ".", kk), x$crossover, x$boot_lower, x$boot_upper, aralik_etiketi("bootstrap"),
                basamak = 3, birim = "household income rank", n = x$n_couples,
                ek = list(status = x$status, boot_lower_text = x$boot_lower_text, boot_upper_text = x$boot_upper_text,
                          share_replicates_without_crossover = x$share_replicates_without_crossover,
                          share_replicates_positive_throughout = x$share_replicates_positive_throughout,
                          share_replicates_not_positive = x$share_replicates_not_positive,
                          share_replicates_upward_only = x$share_replicates_upward_only,
                          share_replicates_multiple_sign_changes = x$share_replicates_multiple_sign_changes,
                          B = x$B, B_in_percentiles = x$B_in_percentiles))
  }
  sayi_ekle(kayit, "J2.n_couples.gyka50", s$n, basamak = 0, n = s$n, birim = "couples")
  invisible(kayit)
}

j_sayilar_bant <- function(kayit, bant) {
  for (i in seq_len(nrow(bant))) {
    x <- bant[i]
    on <- paste0("J2.crossover_band.tsa.", j_kayma_kodu(x$shift_kg_m2), ".", x$point, ".")
    sayi_ekle(kayit, paste0(on, "equivalized_income"), x$equivalized_income_tl_month, basamak = 0,
              birim = "TL per month, equivalized income of the group of couples at this income rank", n = x$n_couples_in_group)
    sayi_ekle(kayit, paste0(on, "income_rank_group_lower"), x$income_rank_group_lower, basamak = 3,
              birim = "household income rank", n = x$n_couples_in_group)
    sayi_ekle(kayit, paste0(on, "income_rank_group_upper"), x$income_rank_group_upper, basamak = 3,
              birim = "household income rank", n = x$n_couples_in_group)
    sayi_ekle(kayit, paste0(on, "household_income_band"), x$main_household_income_band, basamak = 0,
              birim = "monthly household income band (1–20) holding most of the weight of the group", n = x$n_couples_in_main_band)
    sayi_ekle(kayit, paste0(on, "band_midpoint"), x$band_midpoint_tl_month, basamak = 0,
              birim = "TL per month, midpoint of that household income band", n = x$n_couples_in_main_band)
    sayi_ekle(kayit, paste0(on, "share_of_group_in_band"), x$share_of_group_in_main_band, basamak = 1, yuzde = TRUE,
              n = pay_n_alani(x$n_couples_in_main_band))
  }
  invisible(kayit)
}

j_lpm_tablo <- function(l, etiket, bs, onek) {
  t <- l[, list(survey = etiket, definition = if ("definition" %in% names(l)) definition else "wife's BMI higher than husband's",
                shift_kg_m2, estimate_pp = tahmin, se_pp = se, ci_lower = alt, ci_upper = ust, interval_type = aralik_turu,
                mdd_pp = sek, excluded_magnitude_pp = dislanan_buyukluk, overturning_deff = cevirme_etkisi,
                n_couples = n_cift, n_households = n_hane)]
  adlar <- if ("definition" %in% names(l)) paste0(onek, l$definition, "_egim_", j_kayma_kodu(l$shift_kg_m2)) else paste0(onek, "egim_", j_kayma_kodu(l$shift_kg_m2))
  t <- j_boot_ekle(t, bs, adlar)
  for (s in c("boot_lower", "boot_upper", "boot_se")) data.table::set(t, j = s, value = 100 * t[[s]])
  t[]
}

j_tablolar <- function(kayit, sonuc, g50, bant) {
  tip <- data.table::rbindlist(lapply(sonuc, function(s) data.table::data.table(survey = s$etiket, s$tipler)), use.names = TRUE)
  tip[, group := j_grup_etiketi(group)]
  data.table::setcolorder(tip, c("survey", "shift_kg_m2", "grouping", "group", "n_couples"))
  tablo_ekle(kayit, "J1_couple_types", tip, "Supplementary", n_sutunlari = c("n_couples", paste0("n_", J_TIPLER)),
             baslik = "Couple types (neither spouse with obesity, only the wife, only the husband, both) by household income rank group, with constants added to wives' BMI",
             dipnot = "Shares are weighted (couple weight). Obesity: BMI ≥ 30 kg/m². shift_kg_m2: constant added to every wife's self-reported BMI before classification (0 = reported values). Cells with an unweighted n below 20 are shown as <20. group: income rank quintile or decile number (1 = lowest household income rank), or meal-affordability deprivation (GYKA 2025).")
  pay <- data.table::rbindlist(lapply(sonuc, function(s) {
    p <- data.table::copy(s$paylar)
    adlar <- ifelse(p$group %in% c("all", paste0("q", 1:5), "deprived", "not_deprived"),
                    paste0("j1_", p$definition, "_pay_", p$group, "_", j_kayma_kodu(p$shift_kg_m2)), NA_character_)
    adlar[!adlar %in% names(s$bs$tahmin)] <- NA_character_
    t <- p[, list(survey = s$etiket, definition, shift_kg_m2, grouping, group, n_couples = n_cift, n_discordant = n_uyumsuz,
                  n_wife_with_obesity = n_wife, n_husband_with_obesity = n_husband, n_households = n_hane,
                  share_wife = pay, se, ci_lower = alt, ci_upper = ust, interval_type = aralik_turu)]
    t <- j_boot_ekle(t, s$bs, adlar)
    t[, group := j_grup_etiketi(group)]
    t[]
  }), use.names = TRUE)
  tablo_ekle(kayit, "J1_share_wife_among_discordant", pay, "Supplementary",
             n_sutunlari = c("n_discordant", "n_wife_with_obesity", "n_husband_with_obesity"),
             baslik = "Share of discordant couples (only one spouse with obesity) in which the spouse with obesity is the wife, by household income rank quintile, with constants added to wives' BMI",
             dipnot = "definition = overweight repeats the computation with BMI ≥ 25 kg/m² (only one spouse with overweight). Two interval types are given in separate columns: 95% CI, household-clustered, and 95% bootstrap interval, region-stratified household bootstrap (B = 2000). group: income rank quintile or decile number (1 = lowest household income rank), or meal-affordability deprivation (GYKA 2025).")
  bag <- data.table::rbindlist(lapply(sonuc, function(s) {
    s$bagimsiz[, list(survey = s$etiket, shift_kg_m2, grouping = ifelse(group == "all", "all", "quintile"), group = j_grup_etiketi(group),
                      n_couples, n_discordant, wife_obesity_share = p_wife, husband_obesity_share = p_husband,
                      share_wife_observed, share_wife_expected_independent = share_wife_expected)]
  }), use.names = TRUE)
  tablo_ekle(kayit, "J1_share_wife_independence", bag, "Supplementary", n_sutunlari = c("n_couples", "n_discordant"),
             baslik = "Share of discordant couples in which the spouse with obesity is the wife: observed and expected if the obesity of wives and husbands were independent, by household income rank quintile, with constants added to wives' BMI",
             dipnot = "Obesity: BMI ≥ 30 kg/m². wife_obesity_share (p_w) and husband_obesity_share (p_h): weighted shares of wives and husbands with obesity among all couples of the group. share_wife_expected_independent = p_w(1 − p_h) / [p_w(1 − p_h) + p_h(1 − p_w)]. share_wife_observed: weighted share among discordant couples. shift_kg_m2: constant added to every wife's self-reported BMI before classification.")
  bag_fark <- data.table::rbindlist(lapply(sonuc, function(s) {
    data.table::rbindlist(lapply(J_KAYDIRMALAR, function(k) {
      b <- s$bagimsiz[shift_kg_m2 == k]
      data.table::data.table(survey = s$etiket, shift_kg_m2 = k,
                             observed_q5_minus_q1_pp = 100 * (b[group == "q5"]$share_wife_observed - b[group == "q1"]$share_wife_observed),
                             expected_q5_minus_q1_pp = 100 * (b[group == "q5"]$share_wife_expected - b[group == "q1"]$share_wife_expected))
    }))
  }), use.names = TRUE)
  tablo_ekle(kayit, "J1_share_wife_independence_q5_q1", bag_fark, "Supplementary",
             baslik = "Difference between the highest and the lowest household income rank quintile in the share of discordant couples in which the spouse with obesity is the wife, observed and expected under independence (percentage points)",
             dipnot = "Quintile 5 minus quintile 1 of the observed share and of the share expected if the obesity of wives and husbands were independent (J1_share_wife_independence).")
  lpm <- data.table::rbindlist(lapply(sonuc, function(s) j_lpm_tablo(s$lpm, s$etiket, s$bs, "j1_")), use.names = TRUE)
  tablo_ekle(kayit, "J1_lpm_slope", lpm, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Linear probability model among discordant couples: slope of the indicator 'the spouse with obesity is the wife' on the household income rank (percentage points, R = 1 versus R = 0), adjusted for natural splines of both spouses' ages",
             dipnot = "n_couples is the number of discordant couples. mdd_pp: minimum detectable difference (2.8 × standard error). excluded_magnitude_pp: max(|lower|, |upper|) when the CI includes zero. overturning_deff: factor by which the variance would have to grow for the CI to reach zero, (|estimate| / (1.96 × standard error))², given when the CI excludes zero.")
  cl <- data.table::rbindlist(lapply(sonuc, function(s) data.table::data.table(survey = s$etiket, s$clogit)), use.names = TRUE)
  cl[, logistic_check_diff := NULL]
  data.table::setcolorder(cl, c("survey", "definition", "shift_kg_m2", "adjustment"))
  tablo_ekle(kayit, "J1_conditional_logistic", cl, "Supplementary", n_sutunlari = "n_discordant",
             baslik = "Conditional logistic model with couple strata: wife indicator × household income rank (odds ratio, R = 1 versus R = 0)",
             dipnot = "Only discordant couples carry information in couple-stratified conditional logistic models; the model is fitted to them (two rows per couple). Rows are weighted by the couple weight; robust standard errors clustered on the household. se, mdd_log_or, excluded_magnitude_log_or: log odds ratio scale. mdd_log_or: minimum detectable difference (2.8 × standard error). excluded_magnitude_log_or: max(|lower|, |upper|) when the CI includes zero. overturning_deff: (|log odds ratio| / (1.96 × standard error))², given when the CI excludes zero.")
  p2 <- data.table::rbindlist(c(lapply(sonuc, function(s) {
    t <- s$j2pay[, list(survey = s$etiket, shift_kg_m2, grouping, group, n_couples = n_cift, n_wife_higher, n_wife_not_higher,
                        n_households = n_hane, share_wife_higher = pay, se, ci_lower = alt, ci_upper = ust, interval_type = aralik_turu)]
    t <- j_boot_ekle(t, s$bs, paste0("j2_pay_", s$j2pay$group, "_", j_kayma_kodu(s$j2pay$shift_kg_m2)))
    t[, group := j_grup_etiketi(group)]
    t[]
  }), list({
    t <- g50$j2pay[, list(survey = g50$etiket, shift_kg_m2, grouping, group, n_couples = n_cift, n_wife_higher, n_wife_not_higher,
                          n_households = n_hane, share_wife_higher = pay, se, ci_lower = alt, ci_upper = ust, interval_type = aralik_turu)]
    t <- j_boot_ekle(t, g50$bs, paste0("j2_pay_", g50$j2pay$group, "_", j_kayma_kodu(g50$j2pay$shift_kg_m2)))
    t[, group := j_grup_etiketi(group)]
    t[]
  })), use.names = TRUE)
  tablo_ekle(kayit, "J2_share_wife_bmi_higher", p2, "Supplementary", n_sutunlari = c("n_couples", "n_wife_higher", "n_wife_not_higher"),
             baslik = "Share of couples in which the wife's BMI is higher than the husband's, by household income rank quintile, with constants added to wives' BMI",
             dipnot = "In GYKA 2025 couples with both spouses aged 50+ the income rank and its quintiles are those of all GYKA 2025 couples. group: income rank quintile number (1 = lowest household income rank).")
  l2 <- data.table::rbindlist(c(lapply(sonuc, function(s) j_lpm_tablo(s$j2lpm, s$etiket, s$bs, "j2_")),
                               list(j_lpm_tablo(g50$j2lpm, g50$etiket, g50$bs, "j2_"))), use.names = TRUE)
  tablo_ekle(kayit, "J2_lpm_slope", l2, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Linear probability model: slope of the indicator 'the wife's BMI is higher than the husband's' on the household income rank (percentage points, R = 1 versus R = 0), adjusted for natural splines of both spouses' ages",
             dipnot = "GYKA 2025 couples with both spouses aged 50+ have their own age-spline knots; the income rank is that of all GYKA 2025 couples.")
  don <- data.table::rbindlist(c(lapply(sonuc, function(s) data.table::data.table(survey = s$etiket, s$don)),
                                 list(data.table::data.table(survey = g50$etiket, g50$don))), use.names = TRUE)
  data.table::setcolorder(don, c("survey", "shift_kg_m2", "n_couples", "crossover", "status"))
  tablo_ekle(kayit, "J2_crossover", don, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Household income rank at which the fitted within-couple BMI difference (wife minus husband) changes sign from positive to negative, with constants added to wives' BMI",
             dipnot = "Fitted curve: weighted regression of the within-couple difference on a natural cubic spline of R (4 degrees of freedom, no age adjustment). Replicates whose curve is positive on [0, 1] enter the percentiles as >1, replicates whose curve is nowhere positive as <0; boot_lower_text and boot_upper_text show censored limits. No interval is given when the full-sample curve has no crossover.")
  tablo_ekle(kayit, "J2_tsa_crossover_income_band", bant, "Supplementary", n_sutunlari = c("n_couples_in_group", "n_couples_in_main_band"),
             baslik = "TSA 2022: equivalized income group and monthly household income band at the crossover and at the bootstrap limits",
             dipnot = "Income in TSA 2022 is recorded in 20 bands; R is the weighted rank of the band midpoint divided by the modified OECD scale, so each equivalized income value spans an interval of R (income_rank_group_lower to income_rank_group_upper). main_household_income_band: the band (1–20) holding most of the weight of that group.")
  j3 <- data.table::rbindlist(lapply(sonuc, function(s) {
    t <- data.table::data.table(survey = s$etiket, s$j3)
    t[, `:=`(correlation_boot_lower = NA_real_, correlation_boot_upper = NA_real_, odds_ratio_boot_lower = NA_real_, odds_ratio_boot_upper = NA_real_)]
    for (i in seq_len(nrow(t))) {
      a <- j_boot(s$bs, paste0("j3_kor_", t$group[i])); b <- j_boot(s$bs, paste0("j3_or_", t$group[i]))
      data.table::set(t, i, c("correlation_boot_lower", "correlation_boot_upper", "odds_ratio_boot_lower", "odds_ratio_boot_upper"),
                      list(a$boot_alt, a$boot_ust, b$boot_alt, b$boot_ust))
    }
    t[, boot_interval_type := aralik_etiketi("bootstrap")]
    t[, group := j_grup_etiketi(group)]
    t
  }), use.names = TRUE)
  tablo_ekle(kayit, "J3_spousal_similarity_quintiles", j3, "Supplementary",
             n_sutunlari = c("n_couples", "n_both", "n_wife_only", "n_husband_only", "n_neither"),
             baslik = "Spousal similarity by household income rank quintile: weighted Pearson correlation of the spouses' BMI and odds ratio of the husband's obesity by the wife's obesity",
             dipnot = "Correlation CI: household-clustered linearization on the Fisher z scale. Odds ratio CI: household-clustered linearization of the log odds ratio. Bootstrap intervals are given in separate columns. group: income rank quintile number (1 = lowest household income rank).")
  j3m <- data.table::rbindlist(lapply(sonuc, function(s) {
    m <- data.table::copy(s$j3m$tablo)
    m[, list(survey = s$etiket, model, quantity, estimate = tahmin, se, ci_lower = alt, ci_upper = ust, interval_type = aralik_turu,
             odds_ratio, odds_ratio_ci_lower, odds_ratio_ci_upper, mdd = sek, excluded_magnitude = dislanan_buyukluk,
             overturning_deff = cevirme_etkisi, n_couples = n_cift, n_households = n_hane)]
  }), use.names = TRUE)
  tablo_ekle(kayit, "J3_similarity_interaction_models", j3m, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Change in spousal similarity across the household income rank: husband's standardized BMI on wife's standardized BMI × R, and husband's obesity on wife's obesity × R (logistic), adjusted for natural splines of both spouses' ages",
             dipnot = "BMI standardized within sex with the weighted mean and SD of the survey's analytic sample. Logistic rows: estimate on the log odds ratio scale; odds ratio columns are its exponent.")
  gelir <- data.table::rbindlist(lapply(sonuc, function(s) s$gelir), use.names = TRUE)
  data.table::setcolorder(gelir, c("survey", "grouping", "group"))
  tablo_ekle(kayit, "J_income_rank_groups", gelir, "Supplementary", n_sutunlari = "n_couples",
             baslik = "Household income rank groups used in J1–J3: number of couples, weighted share and equivalized income limits",
             dipnot = "Equivalized income units differ by survey (GYKA 2025 annual TL for 2024; TSA 2022 monthly TL, band midpoint; TYPA 2023 monthly TL). The lowest limit of the first group and the highest limit of the last group are not shown. group: income rank quintile or decile number (1 = lowest household income rank).")
  invisible(kayit)
}

j_figur_verileri <- function(sonuc, g50) {
  dir.create(YOL$figur_verileri, recursive = TRUE, showWarnings = FALSE)
  egri <- data.table::rbindlist(lapply(sonuc, function(s) {
    adlar <- paste0("egri_", sprintf("%03d", as.integer(round(100 * J_IZGARA))))
    a <- s$bs$aralik[match(adlar, istatistik)]
    data.table::data.table(survey = s$etiket, income_rank = J_IZGARA, fitted_difference_wife_minus_husband_kg_m2 = a$tahmin,
                           pointwise_boot_lower = a$boot_alt, pointwise_boot_upper = a$boot_ust,
                           interval_type = aralik_etiketi("bootstrap"), n_couples = nrow(s$d), B = a$B)
  }))
  n_denetle(egri$n_couples, "J2 eğri figür verisi")
  figur_verisi_yaz(egri, "J2_fig2b_difference_curve_by_income_rank.csv")
  don <- data.table::rbindlist(lapply(sonuc, function(s) data.table::data.table(survey = s$etiket, s$don)), use.names = TRUE)
  don <- don[, list(survey, shift_kg_m2, crossover_income_rank = crossover, status, boot_lower, boot_upper, boot_lower_text,
                    boot_upper_text, share_replicates_without_crossover, share_replicates_positive_throughout,
                    share_replicates_not_positive, share_replicates_upward_only, share_replicates_multiple_sign_changes,
                    B, B_in_percentiles, interval_type, n_couples)]
  n_denetle(don$n_couples, "J2 dönüş figür verisi")
  figur_verisi_yaz(don, "J2_fig2b_crossover_by_shift.csv")
  figur_verisi_yaz(don[survey == "GYKA 2025"], "J2_fig2a_crossover_gyka_by_shift.csv")
  oek <- data.table::rbindlist(lapply(sonuc, function(s) {
    p <- s$paylar[definition == "obesity" & grouping == "quintile"]
    t <- p[, list(survey = s$etiket, shift_kg_m2, income_quintile = as.integer(sub("^q", "", group)), n_discordant = n_uyumsuz,
                  n_wife_with_obesity = n_wife, n_husband_with_obesity = n_husband, share_wife = pay,
                  ci_lower_household_clustered = alt, ci_upper_household_clustered = ust)]
    b <- j_boot_ekle(t, s$bs, paste0("j1_obesity_pay_", p$group, "_", j_kayma_kodu(p$shift_kg_m2)))
    data.table::setnames(b, c("boot_lower", "boot_upper"), c("boot_lower_region_stratified", "boot_upper_region_stratified"))
    b[, boot_se := NULL]
    b[, boot_interval_type := NULL]
    b
  }), use.names = TRUE)
  n_denetle(c(oek$n_discordant, oek$n_wife_with_obesity, oek$n_husband_with_obesity), "J1 figür verisi")
  figur_verisi_yaz(oek, "J1_fig2c_share_wife_among_discordant_by_quintile.csv")
  invisible(c(nrow(egri), nrow(don), nrow(oek)))
}

modul_J <- function() {
  t0 <- Sys.time()
  B <- j_B()
  if (B != B_BOOTSTRAP) log_yaz("J: geliştirme koşusu, B = ", B, " (son koşu B = ", B_BOOTSTRAP, ")")
  kayit <- yeni_kayit("J")
  sonuc <- lapply(seq_len(nrow(J_ANKETLER)), function(i) j_anket(J_ANKETLER$kod[i], J_ANKETLER$dosya[i], J_ANKETLER$etiket[i], B))
  names(sonuc) <- J_ANKETLER$kod
  g50 <- j_gyka50(sonuc$gyka, B)
  log_yaz("J: GYKA ikisi de 50+ bitti (", round(g50$sure, 1), " sn)")
  den <- j_denetimler(sonuc, g50)
  tablo_ekle(kayit, "J_checks", den, "denetim")
  for (i in seq_len(nrow(den))) log_yaz("J denetim [", den$result[i], "] ", den$survey[i], ": ", den$check[i], " = ", den$value[i])
  if (any(den$result != "TAMAM")) stop("J: iç denetim tutmadı: ", paste(den[result != "TAMAM", paste(survey, check)], collapse = "; "))
  for (s in sonuc) j_sayilar(kayit, s)
  j_sayilar_gyka50(kayit, g50)
  for (s in sonuc) sayi_ekle(kayit, paste0("J0.n_couples.", s$kod), nrow(s$d), basamak = 0, n = nrow(s$d), birim = "couples")
  bant <- j2_tsa_bant(sonuc$tsa$d, sonuc$tsa$don)
  j_sayilar_bant(kayit, bant)
  bo <- j2_tsa_bant_ozet(sonuc$tsa$d)
  for (i in seq_len(nrow(bo$ozet))) {
    x <- bo$ozet[i]
    aralik_ekle(kayit, paste0("J2.tsa_band_mean_difference.band_", gsub("\u2013", "_", x$band)), x$mean_difference, x$ci_lower,
                x$ci_upper, x$ci_type, basamak = 2, birim = "kg/m\u00b2", n = x$n_couples,
                ek = list(se = x$se, weight_share = x$weight_share, n_households = x$n_households))
  }
  for (i in seq_len(nrow(bo$pay))) {
    x <- bo$pay[i]
    sayi_ekle(kayit, paste0("J2.tsa_top_band_share.", x$group), x$share, basamak = 1, yuzde = TRUE, n = x$n_couples)
  }
  tablo_ekle(kayit, "J2_tsa_band_mean_difference", bo$ozet, "Supplementary", n_sutunlari = c("n_couples", "n_households"),
             deger_sutunlari = c("weight_share", "mean_difference", "se", "ci_lower", "ci_upper"),
             baslik = "TSA 2022: weighted mean within-couple BMI difference (wife minus husband) by monthly household income band",
             dipnot = "Bands with fewer than 20 couples are merged with the next higher band (the last with the next lower band). Weighted means with 95% CI, household-clustered; no shift. weight_share: weighted share of the analysis couples in the band.")
  tablo_ekle(kayit, "J2_tsa_top_band_share", bo$pay, "Supplementary",
             baslik = "TSA 2022: weighted share of couples in the top monthly household income band, among all analysis couples and in income rank quintile 5",
             dipnot = "n_couples: couples in the denominator (all analysis couples, or couples in quintile 5).")
  tablo_ekle(kayit, "J2_tsa_band_checks", bo$ic_ice, "denetim")
  tablo_ekle(kayit, "J2_tsa_band_count_pairs", bo$fark, "denetim")
  log_yaz("J2 bant özeti: ", nrow(bo$ozet), " bant grubu; sayım çifti farkı 1–19 olan (bant ile diğer TSA sayımları): ", nrow(bo$fark),
          ", bunlardan iç içe olan (farkı bir hücre veren): ", sum(bo$fark$nested))
  j_tablolar(kayit, sonuc, g50, bant)
  j_figur_verileri(sonuc, g50)
  sure <- data.table::data.table(part = c(J_ANKETLER$etiket, J_ETIKET_GYKA50, "total"),
                                 seconds = c(vapply(sonuc, function(s) s$sure, numeric(1)), g50$sure,
                                             as.numeric(difftime(Sys.time(), t0, units = "secs"))), B = B)
  tablo_ekle(kayit, "J_run_times", sure, "denetim")
  log_yaz("J: bitti, ", length(kayit$sayilar), " sayı, ", length(kayit$tablolar), " tablo")
  kayit
}
