spline_dugumleri <- function(x, df = 4L, sinir = NULL) {
  x <- as.numeric(x)
  x <- x[!is.na(x) & is.finite(x)]
  if (length(x) == 0L) stop("spline_dugumleri: dolu değer yok.")
  df <- as.integer(df)
  if (df < 1L) stop("spline_dugumleri: df en az 1 olmalı.")
  oranlar <- seq(0, 1, length.out = df + 1L)[-c(1L, df + 1L)]
  ic <- if (length(oranlar) > 0L) unname(stats::quantile(x, oranlar, type = 7, names = FALSE)) else numeric(0)
  if (is.null(sinir)) sinir <- range(x)
  if (any(duplicated(c(sinir[1], ic, sinir[2])))) stop("spline_dugumleri: düğümler çakışıyor, df küçültülmeli ya da örneklem gözden geçirilmeli.")
  list(ic = ic, sinir = as.numeric(sinir), df = df, n = length(x))
}

yas_dugumleri <- function(veri, degiskenler = c("k_yas", "e_yas"), df = 4L) {
  eksik <- setdiff(degiskenler, names(veri))
  if (length(eksik) > 0L) stop("yas_dugumleri: sütun yok: ", paste(eksik, collapse = ", "))
  sonuc <- lapply(degiskenler, function(d) spline_dugumleri(veri[[d]], df = df))
  names(sonuc) <- degiskenler
  sonuc
}

r_dugumleri <- function(R, df = 4L) spline_dugumleri(R, df = df, sinir = c(0, 1))

spline_taban <- function(x, dugum) {
  taban <- splines::ns(as.numeric(x), knots = dugum$ic, Boundary.knots = dugum$sinir, intercept = FALSE)
  taban <- unclass(taban)
  attributes(taban) <- list(dim = dim(taban))
  taban
}

spline_adlari <- function(dugumler) {
  unlist(lapply(names(dugumler), function(d) paste0(d, "_ns", seq_len(dugumler[[d]]$df))), use.names = FALSE)
}

yas_spline_ekle <- function(veri, dugumler, kopya = TRUE) {
  veri <- if (kopya) data.table::copy(data.table::as.data.table(veri)) else data.table::as.data.table(veri)
  for (d in names(dugumler)) {
    if (!d %in% names(veri)) stop("yas_spline_ekle: sütun yok: ", d)
    taban <- matrix(NA_real_, nrow(veri), dugumler[[d]]$df)
    dolu <- !is.na(veri[[d]])
    if (any(dolu)) taban[dolu, ] <- spline_taban(veri[[d]][dolu], dugumler[[d]])
    adlar <- paste0(d, "_ns", seq_len(dugumler[[d]]$df))
    for (j in seq_along(adlar)) data.table::set(veri, j = adlar[j], value = taban[, j])
  }
  veri
}

tasarim_rank_denetle <- function(X, etiket = "", tolerans = 1e-7, dur = TRUE) {
  X <- as.matrix(X)
  if (nrow(X) == 0L) stop("tasarım matrisi boş: ", etiket)
  olcek <- sqrt(colSums(X^2))
  olcek[olcek == 0] <- 1
  r <- qr(sweep(X, 2, olcek, "/"), tol = tolerans)$rank
  tam <- r == ncol(X)
  if (!tam && dur) {
    stop("Tasarım matrisi tam ranklı değil (", r, " / ", ncol(X), "): ", etiket)
  }
  invisible(list(rank = r, sutun = ncol(X), tam = tam))
}

esas_formul <- function(sonuc = "D", maruziyet = "R", dugumler, ek_terimler = NULL) {
  terimler <- c(maruziyet, ek_terimler, spline_adlari(dugumler))
  stats::as.formula(paste(sonuc, "~", paste(terimler, collapse = " + ")), env = globalenv())
}

model_verisi <- function(formul, veri, agirlik, kume) {
  degiskenler <- unique(c(all.vars(formul), agirlik, kume))
  eksik <- setdiff(degiskenler, names(veri))
  if (length(eksik) > 0L) stop("model verisinde olmayan sütun: ", paste(eksik, collapse = ", "))
  tam <- stats::complete.cases(as.data.frame(veri)[, degiskenler, drop = FALSE])
  w <- veri[[agirlik]]
  kullanilan <- tam & !is.na(w) & is.finite(w) & w > 0
  list(veri = data.table::as.data.table(veri)[kullanilan], kullanilan = kullanilan)
}

kume_vcov <- function(X, artik, w, kume) {
  B <- solve(crossprod(X * sqrt(w)))
  U <- rowsum(X * (w * artik), as.character(kume), reorder = FALSE)
  G <- nrow(U)
  if (G < 2L) stop("kume_vcov: en az iki küme gerekir.")
  et <- crossprod(U) * (G / (G - 1))
  V <- B %*% et %*% B
  dimnames(V) <- list(colnames(X), colnames(X))
  list(V = V, G = G)
}

aralik_etiketi <- function(tur = c("ci", "bootstrap")) {
  tur <- match.arg(tur)
  switch(tur, ci = "95% CI, household-clustered",
         bootstrap = "95% bootstrap interval, region-stratified household bootstrap")
}

model_kume <- function(formul, veri, agirlik = "w", kume = "hane", yontem = c("elle", "survey"),
                       rank_denetimi = TRUE, z = 1.96, ayrinti = TRUE) {
  yontem <- match.arg(yontem)
  if (is.character(formul)) formul <- stats::as.formula(formul, env = globalenv())
  mv <- model_verisi(formul, veri, agirlik, kume)
  d <- mv$veri
  if (nrow(d) == 0L) stop("model_kume: tam gözlem yok.")
  mf <- stats::model.frame(formul, data = d, na.action = stats::na.fail)
  X <- stats::model.matrix(formul, data = mf)
  y <- stats::model.response(mf)
  w <- d[[agirlik]]
  if (rank_denetimi) tasarim_rank_denetle(X, deparse1(formul))
  if (yontem == "elle") {
    uyum <- stats::lm.wfit(X, y, w)
    b <- uyum$coefficients
    artik <- as.numeric(y - X %*% b)
    kv <- kume_vcov(X, artik, w, d[[kume]])
    V <- kv$V
    G <- kv$G
  } else {
    tasarim <- survey::svydesign(ids = stats::as.formula(paste0("~", kume)),
                                 weights = stats::as.formula(paste0("~", agirlik)), data = d)
    uyum <- survey::svyglm(formul, design = tasarim, family = stats::gaussian())
    b <- stats::coef(uyum)
    V <- stats::vcov(uyum)
    V <- matrix(as.numeric(V), nrow(V), dimnames = list(names(b), names(b)))
    artik <- as.numeric(y - X %*% b)
    G <- length(unique(d[[kume]]))
  }
  se <- sqrt(diag(V))
  katsayi <- data.table::data.table(terim = names(b), tahmin = as.numeric(b), se = as.numeric(se),
                                    alt = as.numeric(b - z * se), ust = as.numeric(b + z * se),
                                    aralik_turu = aralik_etiketi("ci"))
  sonuc <- list(katsayi = katsayi, b = b, V = V, n_cift = nrow(d), n_hane = G, yontem = yontem,
                formul = formul, terimler = stats::delete.response(stats::terms(formul)),
                rank = qr(X)$rank, kullanilan = mv$kullanilan, agirlik = agirlik, kume = kume, z = z,
                aralik_turu = aralik_etiketi("ci"), dugumler = NULL)
  if (ayrinti) {
    sonuc$artik <- artik
    sonuc$uyum <- as.numeric(X %*% b)
    sonuc$w <- w
    sonuc$kume_degeri <- d[[kume]]
  }
  class(sonuc) <- c("model_kume", "list")
  sonuc
}

sek <- function(se) 2.8 * se

varyans_carpani <- function(tahmin, se) (abs(tahmin) / (1.96 * se))^2

sifir_icinde <- function(alt, ust) !is.na(alt) & !is.na(ust) & alt <= 0 & ust >= 0

cevirme_etkisi <- function(tahmin, se, alt = tahmin - 1.96 * se, ust = tahmin + 1.96 * se) {
  ifelse(sifir_icinde(alt, ust) | is.na(alt) | is.na(ust), NA_real_, varyans_carpani(tahmin, se))
}

dislanan_buyukluk <- function(alt, ust) {
  ifelse(sifir_icinde(alt, ust), pmax(abs(alt), abs(ust)), NA_real_)
}

belirsizlik_olcutleri <- function(tablo) {
  k <- data.table::copy(data.table::as.data.table(tablo))
  eksik <- setdiff(c("tahmin", "se", "alt", "ust"), names(k))
  if (length(eksik) > 0L) stop("belirsizlik_olcutleri: sütun yok: ", paste(eksik, collapse = ", "))
  k[, `:=`(sek = sek(se), sifir_icinde = sifir_icinde(alt, ust), varyans_carpani = varyans_carpani(tahmin, se),
           cevirme_etkisi = cevirme_etkisi(tahmin, se, alt, ust), dislanan_buyukluk = dislanan_buyukluk(alt, ust))]
  k[]
}

katsayi_al <- function(model, terim) {
  i <- match(terim, model$katsayi$terim)
  if (anyNA(i)) stop("Modelde olmayan terim: ", paste(terim[is.na(i)], collapse = ", "))
  k <- belirsizlik_olcutleri(model$katsayi[i])
  k[, `:=`(n_cift = model$n_cift, n_hane = model$n_hane)]
  k[]
}

dogrusal_kombinasyon <- function(model, L, ad = NULL) {
  L <- matrix(L, ncol = length(model$b))
  if (ncol(L) != length(model$b)) stop("dogrusal_kombinasyon: L sütun sayısı katsayı sayısına eşit olmalı.")
  tahmin <- as.numeric(L %*% model$b)
  se <- sqrt(pmax(rowSums((L %*% model$V) * L), 0))
  data.table::data.table(ad = if (is.null(ad)) paste0("L", seq_len(nrow(L))) else ad,
                         tahmin = tahmin, se = se, alt = tahmin - model$z * se, ust = tahmin + model$z * se,
                         aralik_turu = aralik_etiketi("ci"), n_cift = model$n_cift, n_hane = model$n_hane)
}

ortalama_tahmin <- function(model, veri, degisiklik, ad = NULL, dugumler = model$dugumler, tolerans = 1e-8) {
  veri <- data.table::as.data.table(veri)
  if (length(model$kullanilan) != nrow(veri)) {
    stop("ortalama_tahmin: veri modele verilen veriyle aynı satırları taşımıyor (", nrow(veri), " satır, model ",
         length(model$kullanilan), "); modele verilen veri çerçevesi verilmeli.")
  }
  d <- data.table::copy(veri[model$kullanilan])
  tasarim <- function(v) {
    if (!is.null(dugumler) && all(names(dugumler) %in% names(v))) v <- yas_spline_ekle(v, dugumler, kopya = FALSE)
    eksik <- setdiff(all.vars(model$terimler), names(v))
    if (length(eksik) > 0L) stop("ortalama_tahmin: sütun yok: ", paste(eksik, collapse = ", "))
    stats::model.matrix(model$terimler, data = v)
  }
  w <- d[[model$agirlik]]
  if (!is.null(model$w) && (length(model$w) != length(w) || max(abs(model$w - w)) > 0)) {
    stop("ortalama_tahmin: ağırlıklar modeldekiyle aynı değil; satır düzeni farklı.")
  }
  if (!is.null(model$kume_degeri) && !identical(as.character(model$kume_degeri), as.character(d[[model$kume]]))) {
    stop("ortalama_tahmin: küme kimlikleri modeldekiyle aynı değil; satır düzeni farklı.")
  }
  if (!is.null(model$uyum)) {
    X0 <- tasarim(data.table::copy(d))
    sapma <- max(abs(as.numeric(X0 %*% model$b) - model$uyum))
    if (!is.finite(sapma) || sapma > tolerans * max(1, max(abs(model$uyum)))) {
      stop("ortalama_tahmin: veriden kurulan tasarım modelin uyum değerlerini vermiyor (sapma ", signif(sapma, 3),
           "); düğümler ya da satır düzeni farklı.")
    }
  }
  for (v in names(degisiklik)) data.table::set(d, j = v, value = rep_len(degisiklik[[v]], nrow(d)))
  X <- tasarim(d)
  L <- matrix(colSums(X * w) / sum(w), nrow = 1L)
  dogrusal_kombinasyon(model, L, ad = ad)
}

ekk_katsayi <- function(X, y, w) {
  ok <- !is.na(y) & !is.na(w) & w > 0 & stats::complete.cases(X)
  stats::lm.wfit(X[ok, , drop = FALSE], y[ok], w[ok])$coefficients
}

esas_model <- function(veri, dugumler, sonuc = "D", maruziyet = "R", ek_terimler = NULL, agirlik = "w",
                       kume = "hane", yontem = c("elle", "survey")) {
  yontem <- match.arg(yontem)
  d <- yas_spline_ekle(veri, dugumler)
  m <- model_kume(esas_formul(sonuc, maruziyet, dugumler, ek_terimler), d, agirlik = agirlik, kume = kume, yontem = yontem)
  m$dugumler <- dugumler
  m
}

es_egimleri <- function(veri, maruziyet = "R", dugumler, k_sonuc = "k_bki", e_sonuc = "e_bki",
                        ek_terimler = NULL, agirlik = "w", kume = "hane", yontem = c("elle", "survey")) {
  yontem <- match.arg(yontem)
  d <- yas_spline_ekle(veri, dugumler)
  d[, .fark := get(k_sonuc) - get(e_sonuc)]
  sag <- paste(c(maruziyet, ek_terimler, spline_adlari(dugumler)), collapse = " + ")
  ortak <- unique(c(all.vars(stats::as.formula(paste("~", sag))), k_sonuc, e_sonuc, agirlik, kume))
  tam <- stats::complete.cases(as.data.frame(d)[, ortak, drop = FALSE]) & d[[agirlik]] > 0
  d <- d[tam]
  modeller <- list(
    wife = model_kume(paste(k_sonuc, "~", sag), d, agirlik, kume, yontem),
    husband = model_kume(paste(e_sonuc, "~", sag), d, agirlik, kume, yontem),
    difference = model_kume(paste(".fark ~", sag), d, agirlik, kume, yontem)
  )
  terimler <- setdiff(modeller$difference$katsayi$terim, c("(Intercept)", spline_adlari(dugumler)))
  tablo <- data.table::rbindlist(lapply(names(modeller), function(s) {
    k <- katsayi_al(modeller[[s]], terimler)
    k[, sonuc := s]
    k
  }))
  data.table::setcolorder(tablo, c("terim", "sonuc"))
  bk <- modeller$wife$b
  be <- modeller$husband$b
  bd <- modeller$difference$b
  sapma_tum <- (bk - be) - bd
  list(tablo = tablo[], esitlik_sapmasi = sapma_tum[terimler], esitlik_sapmasi_max = max(abs(sapma_tum)),
       modeller = modeller, n_cift = nrow(d), n_hane = modeller$difference$n_hane)
}

yigilmis_egim <- function(veri, maruziyet = "R", dugumler, k_sonuc = "k_bki", e_sonuc = "e_bki",
                          ek_terimler = NULL, agirlik = "w", kume = "hane", cift = "cift", z = 1.96) {
  d <- yas_spline_ekle(veri, dugumler)
  sag <- c(maruziyet, ek_terimler, spline_adlari(dugumler))
  X0 <- stats::model.matrix(stats::as.formula(paste("~", paste(sag, collapse = " + "))),
                            data = stats::model.frame(stats::as.formula(paste("~", paste(sag, collapse = " + "))),
                                                      data = d, na.action = stats::na.pass))
  gerekli <- c(k_sonuc, e_sonuc, agirlik, kume, cift)
  tam <- stats::complete.cases(X0) & stats::complete.cases(as.data.frame(d)[, gerekli, drop = FALSE]) & d[[agirlik]] > 0
  X0 <- X0[tam, , drop = FALSE]
  d <- d[tam]
  colnames(X0)[colnames(X0) == "(Intercept)"] <- "kadin"
  colnames(X0)[colnames(X0) != "kadin"] <- paste0("kadin:", colnames(X0)[colnames(X0) != "kadin"])
  n <- nrow(d)
  y <- c(d[[k_sonuc]], d[[e_sonuc]])
  kadin <- rep(c(1, 0), each = n)
  X <- rbind(X0, X0 * 0)
  w <- rep(d[[agirlik]], 2L)
  grup <- rep(as.character(d[[cift]]), 2L)
  hane <- rep(d[[kume]], 2L)
  if (anyDuplicated(d[[cift]])) stop("yigilmis_egim: çift kimliği tekil değil.")
  ort <- function(v) {
    tw <- rowsum(w, grup, reorder = FALSE)
    tv <- rowsum(v * w, grup, reorder = FALSE)
    m <- tv / as.numeric(tw)
    v - m[match(grup, rownames(m)), , drop = FALSE]
  }
  y_ic <- as.numeric(ort(matrix(y, ncol = 1L)))
  X_ic <- ort(X)
  colnames(X_ic) <- colnames(X)
  tasarim_rank_denetle(X_ic, "yığılmış model (çift sabit etkili)")
  b <- stats::lm.wfit(X_ic, y_ic, w)$coefficients
  artik <- as.numeric(y_ic - X_ic %*% b)
  kv <- kume_vcov(X_ic, artik, w, hane)
  se <- sqrt(diag(kv$V))
  terim <- paste0("kadin:", maruziyet)
  i <- match(terim, names(b))
  data.table::data.table(terim = maruziyet, tahmin = as.numeric(b[i]), se = as.numeric(se[i]),
                         alt = as.numeric(b[i] - z * se[i]), ust = as.numeric(b[i] + z * se[i]),
                         n_satir = 2L * n, n_cift = n, n_hane = kv$G)
}

yigilmis_dogrula <- function(veri, maruziyet = "R", dugumler, k_sonuc = "k_bki", e_sonuc = "e_bki",
                             ek_terimler = NULL, agirlik = "w", kume = "hane", cift = "cift", es = NULL) {
  if (is.null(es)) es <- es_egimleri(veri, maruziyet, dugumler, k_sonuc, e_sonuc, ek_terimler, agirlik, kume)
  yig <- yigilmis_egim(veri, maruziyet, dugumler, k_sonuc, e_sonuc, ek_terimler, agirlik, kume, cift)
  fark <- es$tablo[sonuc == "difference" & terim %in% maruziyet]
  fark <- fark[match(yig$terim, fark$terim)]
  list(yigilmis = yig, cift_ici = fark,
       sapma_tahmin = yig$tahmin - fark$tahmin, sapma_se = yig$se - fark$se,
       ayni_ornek = yig$n_cift == fark$n_cift)
}

hane_bootstrap <- function(veri, istatistik, B = B_BOOTSTRAP, katman = "katman", kume = "hane", agirlik = "w",
                           tohum = TOHUM$bootstrap, sira_yeniden = TRUE, gelir = "gelir_es", sira = "R",
                           alt_kume = NULL, sira_toleransi = 1e-12, ilerleme = 0L) {
  t0 <- Sys.time()
  veri <- data.table::copy(data.table::as.data.table(veri))
  gerekli <- c(katman, kume, agirlik, if (sira_yeniden) c(gelir, sira))
  eksik <- setdiff(gerekli, names(veri))
  if (length(eksik) > 0L) stop("hane_bootstrap: sütun yok: ", paste(eksik, collapse = ", "))
  if (anyNA(veri[[katman]]) || anyNA(veri[[kume]]) || anyNA(veri[[agirlik]])) {
    stop("hane_bootstrap: katman, küme ya da ağırlıkta boş değer var; önce analiz örneklemi seçilmeli.")
  }
  if (sira_yeniden) {
    sapma <- max(abs(veri[[sira]] - gelir_sirasi(veri[[gelir]], veri[[agirlik]])))
    if (!is.finite(sapma) || sapma >= sira_toleransi) {
      stop("hane_bootstrap: saklanan ", sira, " verilen satırlardaki gelir sırasıyla aynı değil (en büyük sapma ",
           signif(sapma, 3), "). Veri, R'nin tanımlandığı analiz örneklemi olmalı; alt örneklem için alt_kume kullanın.")
    }
  }
  if (is.null(alt_kume)) {
    secim <- rep(TRUE, nrow(veri))
  } else if (is.character(alt_kume) && length(alt_kume) == 1L) {
    if (!alt_kume %in% names(veri)) stop("hane_bootstrap: alt küme sütunu yok: ", alt_kume)
    secim <- veri[[alt_kume]]
  } else {
    secim <- alt_kume
  }
  if (length(secim) != nrow(veri) || anyNA(secim) || !all(as.numeric(secim) %in% c(0, 1))) {
    stop("hane_bootstrap: alt_kume, veriyle aynı uzunlukta, boş değersiz mantıksal ya da 0/1 bir vektör (ya da sütun adı) olmalı.")
  }
  data.table::set(veri, j = ".alt_kume", value = as.logical(secim))
  if (!any(veri$.alt_kume)) stop("hane_bootstrap: alt kümede satır yok.")
  sira_anahtari <- c(katman, kume, intersect(c("cift", "fert"), names(veri)))
  data.table::setorderv(veri, sira_anahtari)
  haneler <- unique(data.table::data.table(h = as.character(veri[[kume]]), k = as.character(veri[[katman]])))
  if (anyDuplicated(haneler$h)) stop("hane_bootstrap: bir hane birden çok katmanda.")
  data.table::setorderv(haneler, c("k", "h"))
  hidx <- match(as.character(veri[[kume]]), haneler$h)
  katman_haneleri <- split(seq_len(nrow(haneler)), haneler$k)
  H <- nrow(haneler)
  w0 <- veri[[agirlik]]
  tam <- istatistik(veri[veri$.alt_kume])
  if (!is.numeric(tam)) stop("hane_bootstrap: istatistik sayısal bir vektör döndürmeli.")
  k <- length(tam)
  adlar <- if (is.null(names(tam))) paste0("t", seq_len(k)) else names(tam)
  tekrarlar <- matrix(NA_real_, B, k, dimnames = list(NULL, adlar))
  eski <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(eski)) assign(".Random.seed", eski, envir = globalenv()), add = TRUE)
  set.seed(tohum)
  m <- integer(H)
  for (b in seq_len(B)) {
    for (hs in katman_haneleri) {
      n <- length(hs)
      m[hs] <- tabulate(sample.int(n, n, replace = TRUE), n)
    }
    mr <- m[hidx]
    sec <- mr > 0L
    vb <- veri[sec]
    data.table::set(vb, j = agirlik, value = w0[sec] * mr[sec])
    if (sira_yeniden) data.table::set(vb, j = sira, value = gelir_sirasi(vb[[gelir]], vb[[agirlik]]))
    sonuc <- istatistik(vb[vb$.alt_kume])
    if (length(sonuc) != k) stop("hane_bootstrap: istatistiğin uzunluğu tekrarda değişti.")
    tekrarlar[b, ] <- as.numeric(sonuc)
    if (ilerleme > 0L && b %% ilerleme == 0L) log_yaz("bootstrap ", b, " / ", B)
  }
  yuzdelik <- function(x, p) if (all(is.na(x))) NA_real_ else stats::quantile(x, p, na.rm = TRUE, type = 7, names = FALSE)
  aralik <- data.table::data.table(
    istatistik = adlar, tahmin = as.numeric(tam),
    boot_alt = apply(tekrarlar, 2, yuzdelik, p = 0.025),
    boot_ust = apply(tekrarlar, 2, yuzdelik, p = 0.975),
    bootstrap_se = apply(tekrarlar, 2, function(x) { x <- x[is.finite(x)]; if (length(x) > 1L) stats::sd(x) else NA_real_ }),
    B = B, B_gecerli = colSums(!is.na(tekrarlar)), na_payi = colMeans(is.na(tekrarlar)),
    aralik_turu = aralik_etiketi("bootstrap")
  )
  list(tahmin = tam, tekrarlar = tekrarlar, aralik = aralik[], B = B, tohum = tohum,
       katman_sayisi = length(katman_haneleri), hane_sayisi = H, satir_sayisi = nrow(veri),
       alt_kume_satir = sum(veri$.alt_kume), aralik_turu = aralik_etiketi("bootstrap"),
       sure_sn = as.numeric(difftime(Sys.time(), t0, units = "secs")))
}

cift_esikleri <- function(veri, kaydirma = 0, esik = 30, k_bki = "k_bki", e_bki = "e_bki") {
  kb <- veri[[k_bki]] + kaydirma
  eb <- veri[[e_bki]]
  ku <- as.integer(kb >= esik)
  eu <- as.integer(eb >= esik)
  uy <- as.integer(ku + eu == 1L)
  list(k_bki = kb, e_bki = eb, D = kb - eb, k_ust = ku, e_ust = eu, uyumsuz = uy,
       ust_es_kadin = ifelse(uy == 1L, ku, NA_integer_), k_buyuk = as.integer(kb > eb),
       tip = 1L + ku + 2L * eu)
}

ortalama_kume <- function(y, veri, agirlik = "w", kume = "hane", z = 1.96) {
  w <- veri[[agirlik]]
  h <- veri[[kume]]
  ok <- !is.na(y) & !is.na(w) & w > 0 & !is.na(h)
  n <- sum(ok)
  if (n == 0L) return(data.table::data.table(n = 0L, n_hane = 0L, tahmin = NA_real_, se = NA_real_, alt = NA_real_, ust = NA_real_,
                                             aralik_turu = aralik_etiketi("ci")))
  y <- y[ok]; w <- w[ok]; h <- as.character(h[ok])
  sw <- sum(w)
  m <- sum(w * y) / sw
  u <- rowsum(w * (y - m), h, reorder = FALSE)
  G <- nrow(u)
  se <- if (G > 1L) sqrt(sum(u^2) * G / (G - 1)) / sw else NA_real_
  data.table::data.table(n = n, n_hane = G, tahmin = m, se = se, alt = m - z * se, ust = m + z * se,
                         aralik_turu = aralik_etiketi("ci"))
}

grup_uygula <- function(veri, grup, islev) {
  if (is.null(grup)) {
    s <- islev(veri)
    s[, grup := "tum"]
    data.table::setcolorder(s, "grup")
    return(s[])
  }
  g <- veri[[grup]]
  duzeyler <- sort(unique(g[!is.na(g)]))
  parcalar <- lapply(duzeyler, function(dz) {
    s <- islev(veri[!is.na(g) & g == dz])
    s[, grup := as.character(dz)]
    s
  })
  tum <- islev(veri)
  tum[, grup := "tum"]
  s <- data.table::rbindlist(c(parcalar, list(tum)), use.names = TRUE)
  data.table::setcolorder(s, "grup")
  s[]
}

cift_tipi_paylari <- function(veri, kaydirma = 0, esik = 30, grup = NULL, agirlik = "w") {
  islev <- function(v) {
    e <- cift_esikleri(v, kaydirma, esik)
    w <- v[[agirlik]]
    ok <- !is.na(e$tip) & !is.na(w) & w > 0
    sw <- sum(w[ok])
    data.table::data.table(
      n_cift = sum(ok),
      n_tip1 = sum(ok & e$tip == 1L), n_tip2 = sum(ok & e$tip == 2L),
      n_tip3 = sum(ok & e$tip == 3L), n_tip4 = sum(ok & e$tip == 4L),
      pay_tip1 = sum(w[ok & e$tip == 1L]) / sw, pay_tip2 = sum(w[ok & e$tip == 2L]) / sw,
      pay_tip3 = sum(w[ok & e$tip == 3L]) / sw, pay_tip4 = sum(w[ok & e$tip == 4L]) / sw
    )
  }
  grup_uygula(veri, grup, islev)
}

obez_es_kadin_payi <- function(veri, kaydirma = 0, esik = 30, grup = NULL, agirlik = "w", kume = "hane") {
  islev <- function(v) {
    e <- cift_esikleri(v, kaydirma, esik)
    s <- ortalama_kume(e$ust_es_kadin, v, agirlik, kume)
    data.table::data.table(n_cift = sum(!is.na(e$tip)), n_uyumsuz = s$n, n_hane = s$n_hane,
                           pay = s$tahmin, se = s$se, alt = s$alt, ust = s$ust, aralik_turu = s$aralik_turu)
  }
  grup_uygula(veri, grup, islev)
}

obez_es_kadin_lpm <- function(veri, dugumler, kaydirma = 0, esik = 30, maruziyet = "R", ek_terimler = NULL,
                              agirlik = "w", kume = "hane", yontem = c("elle", "survey")) {
  yontem <- match.arg(yontem)
  d <- data.table::copy(data.table::as.data.table(veri))
  e <- cift_esikleri(d, kaydirma, esik)
  d[, .ust_es_kadin := e$ust_es_kadin]
  d <- d[!is.na(.ust_es_kadin)]
  d <- yas_spline_ekle(d, dugumler, kopya = FALSE)
  m <- model_kume(esas_formul(".ust_es_kadin", maruziyet, dugumler, ek_terimler), d, agirlik, kume, yontem)
  m$dugumler <- dugumler
  list(katsayi = katsayi_al(m, maruziyet), model = m)
}

kadin_buyuk_payi <- function(veri, kaydirma = 0, grup = NULL, agirlik = "w", kume = "hane") {
  islev <- function(v) {
    e <- cift_esikleri(v, kaydirma)
    s <- ortalama_kume(e$k_buyuk, v, agirlik, kume)
    data.table::data.table(n_cift = s$n, n_hane = s$n_hane, pay = s$tahmin, se = s$se, alt = s$alt, ust = s$ust, aralik_turu = s$aralik_turu)
  }
  grup_uygula(veri, grup, islev)
}

kadin_buyuk_lpm <- function(veri, dugumler, kaydirma = 0, maruziyet = "R", ek_terimler = NULL,
                            agirlik = "w", kume = "hane", yontem = c("elle", "survey")) {
  yontem <- match.arg(yontem)
  d <- data.table::copy(data.table::as.data.table(veri))
  d[, .k_buyuk := cift_esikleri(d, kaydirma)$k_buyuk]
  d <- yas_spline_ekle(d, dugumler, kopya = FALSE)
  m <- model_kume(esas_formul(".k_buyuk", maruziyet, dugumler, ek_terimler), d, agirlik, kume, yontem)
  m$dugumler <- dugumler
  list(katsayi = katsayi_al(m, maruziyet), model = m)
}

donus_egrisi <- function(veri, dugum_R, agirlik = "w", sira = "R", k_bki = "k_bki", e_bki = "e_bki",
                         izgara = seq(0, 1, length.out = 1001L)) {
  y <- veri[[k_bki]] - veri[[e_bki]]
  r <- veri[[sira]]
  w <- veri[[agirlik]]
  ok <- !is.na(y) & !is.na(r) & !is.na(w) & w > 0
  X <- cbind(1, spline_taban(r[ok], dugum_R))
  b <- stats::lm.wfit(X, y[ok], w[ok])$coefficients
  f <- as.numeric(cbind(1, spline_taban(izgara, dugum_R)) %*% b)
  list(b = b, izgara = izgara, f = f, dugum_R = dugum_R, n = sum(ok))
}

donus_durumlari <- function() c(donus = 1L, hep_pozitif = 2L, hep_negatif = 3L, yalniz_yukari = 4L)

donus_bul <- function(egri, kaydirma = 0) {
  f <- egri$f + kaydirma
  g <- egri$izgara
  n <- length(f)
  asagi <- which(f[-n] > 0 & f[-1L] <= 0)
  degisim <- sum(diff(sign(f)) != 0)
  if (length(asagi) == 0L) {
    durum <- if (f[1L] > 0) "hep_pozitif" else if (f[n] <= 0) "hep_negatif" else "yalniz_yukari"
    return(list(donus = NA_real_, durum = durum, n_asagi = 0L, n_degisim = degisim))
  }
  j <- asagi[1L]
  if (f[j + 1L] == 0) return(list(donus = g[j + 1L], durum = "donus", n_asagi = length(asagi), n_degisim = degisim))
  hedef <- function(r) as.numeric(cbind(1, spline_taban(r, egri$dugum_R)) %*% egri$b) + kaydirma
  kok <- stats::uniroot(hedef, c(g[j], g[j + 1L]), tol = 1e-10)$root
  list(donus = kok, durum = "donus", n_asagi = length(asagi), n_degisim = degisim)
}

donus_sansurlu <- function(s) {
  switch(s$durum, donus = s$donus, hep_pozitif = Inf, hep_negatif = -Inf, yalniz_yukari = NA_real_)
}

donus_noktasi <- function(veri, dugum_R, kaydirma = 0, agirlik = "w", sira = "R", egri_dondur = FALSE,
                          izgara = seq(0, 1, length.out = 1001L)) {
  egri <- donus_egrisi(veri, dugum_R, agirlik, sira, izgara = izgara)
  sonuc <- data.table::rbindlist(lapply(kaydirma, function(k) {
    s <- donus_bul(egri, k)
    data.table::data.table(kaydirma = k, donus = s$donus, durum = s$durum, n_asagi = s$n_asagi, n_degisim = s$n_degisim)
  }))
  if (egri_dondur) {
    return(list(donus = sonuc, egri = data.table::data.table(R = egri$izgara, tahmin = egri$f), n = egri$n))
  }
  sonuc
}

donus_bootstrap <- function(veri, dugum_R, kaydirmalar = 0, B = B_BOOTSTRAP, katman = "katman", kume = "hane",
                            agirlik = "w", tohum = TOHUM$bootstrap, alt_kume = NULL, basamak = 3L, ilerleme = 0L) {
  kodlar <- donus_durumlari()
  ek <- format(kaydirmalar, nsmall = 2, trim = TRUE)
  istatistik <- function(v) {
    egri <- donus_egrisi(v, dugum_R, agirlik)
    s <- lapply(kaydirmalar, function(k) donus_bul(egri, k))
    c(stats::setNames(vapply(s, donus_sansurlu, numeric(1)), paste0("donus_", ek)),
      stats::setNames(vapply(s, function(x) as.numeric(kodlar[[x$durum]]), numeric(1)), paste0("durum_", ek)),
      stats::setNames(vapply(s, function(x) as.numeric(x$n_degisim), numeric(1)), paste0("degisim_", ek)))
  }
  bs <- hane_bootstrap(veri, istatistik, B = B, katman = katman, kume = kume, agirlik = agirlik, tohum = tohum,
                       alt_kume = alt_kume, ilerleme = ilerleme)
  metin <- function(x) {
    if (is.na(x)) return("")
    if (x == Inf) return(">1")
    if (x == -Inf) return("<0")
    bicim_sayi(x, basamak)
  }
  tablo <- data.table::rbindlist(lapply(seq_along(kaydirmalar), function(j) {
    td <- bs$tahmin[[paste0("donus_", ek[j])]]
    tdurum <- names(kodlar)[match(bs$tahmin[[paste0("durum_", ek[j])]], kodlar)]
    x <- bs$tekrarlar[, paste0("donus_", ek[j])]
    dr <- bs$tekrarlar[, paste0("durum_", ek[j])]
    dg <- bs$tekrarlar[, paste0("degisim_", ek[j])]
    rapor <- tdurum == "donus"
    q <- if (rapor && any(!is.na(x))) stats::quantile(x, c(0.025, 0.975), na.rm = TRUE, type = 7, names = FALSE) else c(NA_real_, NA_real_)
    data.table::data.table(
      kaydirma = kaydirmalar[j], donus = if (rapor) td else NA_real_, durum = tdurum,
      boot_alt = if (is.finite(q[1])) q[1] else NA_real_, boot_ust = if (is.finite(q[2])) q[2] else NA_real_,
      boot_alt_metin = metin(q[1]), boot_ust_metin = metin(q[2]),
      pay_donuslu = mean(dr == kodlar[["donus"]]), pay_donussuz = mean(dr != kodlar[["donus"]]),
      pay_hep_pozitif = mean(dr == kodlar[["hep_pozitif"]]), pay_hep_negatif = mean(dr == kodlar[["hep_negatif"]]),
      pay_yalniz_yukari = mean(dr == kodlar[["yalniz_yukari"]]), pay_cok_kesisim = mean(dg > 1),
      B = bs$B, B_aralik = sum(!is.na(x)), aralik_turu = aralik_etiketi("bootstrap")
    )
  }))
  list(tablo = tablo, bootstrap = bs)
}

es_benzerlik <- function(veri, grup = NULL, esik = 30, agirlik = "w") {
  islev <- function(v) {
    w <- v[[agirlik]]
    kb <- v$k_bki
    eb <- v$e_bki
    ok <- !is.na(kb) & !is.na(eb) & !is.na(w) & w > 0
    ku <- kb[ok] >= esik
    eu <- eb[ok] >= esik
    ww <- w[ok]
    p11 <- sum(ww[ku & eu]); p10 <- sum(ww[ku & !eu]); p01 <- sum(ww[!ku & eu]); p00 <- sum(ww[!ku & !eu])
    data.table::data.table(
      n_cift = sum(ok), korelasyon = agirlikli_kor(kb[ok], eb[ok], ww),
      odds_orani = if (p10 > 0 && p01 > 0) (p11 * p00) / (p10 * p01) else NA_real_,
      n_ikisi = sum(ku & eu), n_yalniz_kadin = sum(ku & !eu), n_yalniz_koca = sum(!ku & eu), n_hicbiri = sum(!ku & !eu)
    )
  }
  grup_uygula(veri, grup, islev)
}

besin_gosterge_fark <- function(veri, k_gosterge, e_gosterge, grup = NULL, agirlik = "w", kume = "hane") {
  islev <- function(v) {
    k <- v[[k_gosterge]]
    e <- v[[e_gosterge]]
    ikisi <- !is.na(k) & !is.na(e)
    k[!ikisi] <- NA
    e[!ikisi] <- NA
    sk <- ortalama_kume(k, v, agirlik, kume)
    se <- ortalama_kume(e, v, agirlik, kume)
    sf <- ortalama_kume(k - e, v, agirlik, kume)
    data.table::data.table(n_cift = sf$n, n_hane = sf$n_hane,
                           n_kadin_evet = sum(k == 1, na.rm = TRUE), n_koca_evet = sum(e == 1, na.rm = TRUE),
                           pay_kadin = sk$tahmin, pay_koca = se$tahmin,
                           fark = sf$tahmin, se = sf$se, alt = sf$alt, ust = sf$ust, aralik_turu = sf$aralik_turu)
  }
  grup_uygula(veri, grup, islev)
}

ayni_kategori_payi <- function(veri, k_sik, e_sik, grup = NULL, agirlik = "w", kume = "hane") {
  islev <- function(v) {
    k <- v[[k_sik]]
    e <- v[[e_sik]]
    ayni <- ifelse(!is.na(k) & !is.na(e), as.integer(k == e), NA_integer_)
    s <- ortalama_kume(ayni, v, agirlik, kume)
    data.table::data.table(n_cift = s$n, n_hane = s$n_hane, n_ayni = sum(ayni == 1L, na.rm = TRUE),
                           pay = s$tahmin, se = s$se, alt = s$alt, ust = s$ust, aralik_turu = s$aralik_turu)
  }
  grup_uygula(veri, grup, islev)
}

kategori_denetle <- function(kategoriler, degerler, islev = "") {
  if (missing(kategoriler) || is.null(kategoriler)) {
    stop(islev, ": kategoriler zorunlu (sıralı ölçeğin tam kümesi; ör. GYKA et 0:3, meyve ve sebze 0:5, TSA 0:4).")
  }
  kategoriler <- as.numeric(kategoriler)
  if (length(kategoriler) < 2L || anyNA(kategoriler) || any(kategoriler != round(kategoriler)) ||
      any(diff(kategoriler) != 1)) {
    stop(islev, ": kategoriler artan ardışık tamsayılar olmalı (ham anket kodları kabul edilmez; türetilmiş sıralı değişken kullanın).")
  }
  disari <- setdiff(unique(degerler[!is.na(degerler)]), kategoriler)
  if (length(disari) > 0L) {
    stop(islev, ": kategori kümesinin dışında değer var (", paste(sort(disari), collapse = ", "),
         "); ham kodla çağrılmış olabilir.")
  }
  kategoriler
}

agirlikli_kappa <- function(veri, k_sik, e_sik, kategoriler, agirlik = "w", tur = c("dogrusal", "kare", "yok")) {
  tur <- match.arg(tur)
  x <- veri[[k_sik]]
  y <- veri[[e_sik]]
  w <- veri[[agirlik]]
  ok <- !is.na(x) & !is.na(y) & !is.na(w) & w > 0
  kat <- kategori_denetle(kategoriler, c(x[ok], y[ok]), "agirlikli_kappa")
  k <- length(kat)
  bos <- list(kappa = NA_real_, gozlenen = NA_real_, beklenen = NA_real_, n = sum(ok), tur = tur, kategoriler = kat)
  if (k < 2L) return(bos)
  xi <- match(x[ok], kat)
  yi <- match(y[ok], kat)
  ww <- w[ok] / sum(w[ok])
  agr <- tapply(ww, list(factor(xi, levels = seq_len(k)), factor(yi, levels = seq_len(k))), sum)
  agr[is.na(agr)] <- 0
  P <- matrix(as.numeric(agr), k, k, dimnames = list(kadin = kat, koca = kat))
  N <- table(factor(xi, levels = seq_len(k)), factor(yi, levels = seq_len(k)))
  N <- matrix(as.integer(N), k, k, dimnames = list(kadin = kat, koca = kat))
  fark <- abs(outer(seq_len(k), seq_len(k), "-")) / (k - 1)
  W <- switch(tur, dogrusal = 1 - fark, kare = 1 - fark^2, yok = diag(k))
  po <- sum(W * P)
  pe <- sum(W * outer(rowSums(P), colSums(P)))
  list(kappa = (po - pe) / (1 - pe), gozlenen = po, beklenen = pe, n = sum(ok), tur = tur, kategoriler = kat,
       marjinal = data.table::data.table(kategori = kat, n_kadin = tabulate(xi, k), pay_kadin = rowSums(P),
                                         n_koca = tabulate(yi, k), pay_koca = colSums(P)),
       capraz_pay = P, capraz_n = N)
}

seyrek_paylari <- function(veri, k_sik, e_sik, kategoriler, grup = NULL, agirlik = "w", kume = "hane") {
  kategori_denetle(kategoriler, c(veri[[k_sik]], veri[[e_sik]]), "seyrek_paylari")
  islev <- function(v) {
    k <- v[[k_sik]]
    e <- v[[e_sik]]
    ikisi <- !is.na(k) & !is.na(e)
    ks <- ifelse(ikisi, as.integer(k < e), NA_integer_)
    es <- ifelse(ikisi, as.integer(k > e), NA_integer_)
    a <- ortalama_kume(ks, v, agirlik, kume)
    b <- ortalama_kume(es, v, agirlik, kume)
    data.table::data.table(n_cift = a$n, n_hane = a$n_hane,
                           n_kadin_seyrek = sum(ks == 1L, na.rm = TRUE), n_koca_seyrek = sum(es == 1L, na.rm = TRUE),
                           pay_kadin_seyrek = a$tahmin, alt_kadin_seyrek = a$alt, ust_kadin_seyrek = a$ust,
                           pay_koca_seyrek = b$tahmin, alt_koca_seyrek = b$alt, ust_koca_seyrek = b$ust,
                           aralik_turu = a$aralik_turu)
  }
  grup_uygula(veri, grup, islev)
}
