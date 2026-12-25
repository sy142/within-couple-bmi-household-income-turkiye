TS_DIZIN <- file.path(YOL$supplementary, "formatted")
TS_LISTE <- file.path(YOL$supplementary, "supplementary_listesi.csv")
TS_ESLEME <- file.path(YOL$denetim, "TS_kaynak_eslemesi.csv")
TS_DOCX <- file.path(YOL$supplementary, "Supplementary_Tables.docx")
TS_GENISLIK <- c(dikey = 10466L, yatay = 15398L)
TS_SIRA <- c("akis", "uyum", "tanimlar", "dislanan", "yazilim", "gelir_gruplari", "gelir_dilimleri", "birincil_ek",
             "es_egimleri", "cift_tipleri", "obez_es_kadin", "donus_yeri", "benzerlik", "ogun_betimsel", "ogun_gelir",
             "ogun_dort_grup", "sik_gyka", "sik_tsa", "egitim", "kazanc", "ardisik", "egitim_gelir", "cocuk",
             "yetiskinler", "kardesler", "yanitlayan", "kilo_boy", "kaydirma", "basamak", "bolgesel", "duyarlilik_ozet",
             "duyarlilik_sonuc", "duyarlilik_tasarim", "duyarlilik_ornek", "duyarlilik_yas", "duyarlilik_gelir")
TS_ANKET_IC <- stats::setNames(unique(HAM_VERI$anket), c("gyka", "tsa", "typa", "tca"))
TS_DURUM <- new.env(parent = emptyenv())
TS_DURUM$okunan <- list()
TS_DURUM$tablolar <- list()

TL <- function(...) etiket(paste(c("tablolar", "TS", ...), collapse = "."))
TL_VAR <- function(...) {
  d <- tryCatch(TL(...), error = function(e) NULL)
  !is.null(d)
}

ts_oku <- function(yol) {
  if (is.null(TS_DURUM$okunan[[yol]])) {
    d <- data.table::fread(yol, colClasses = "character", na.strings = c("NA", ""), encoding = "UTF-8", header = TRUE)
    d[, `.sat` := seq_len(.N)]
    attr(d, "ts_yol") <- yol
    TS_DURUM$okunan[[yol]] <- d
  }
  TS_DURUM$okunan[[yol]]
}

ts_ek <- function(ad) ts_oku(file.path(YOL$supplementary, paste0(ad, ".csv")))
ts_den <- function(ad) ts_oku(file.path(YOL$denetim, paste0(ad, ".csv")))

ts_sayisal <- function(v) !is.na(suppressWarnings(as.numeric(v)))

ts_yazim <- function(x) {
  if (length(x) == 0L) return(x)
  d <- TS_DURUM$yazim
  if (is.null(d)) {
    d <- list(ara = unlist(TL("yazim", "ara")), yaz = unlist(TL("yazim", "yaz")))
    TS_DURUM$yazim <- d
  }
  for (k in seq_along(d$ara)) x <- gsub(d$ara[[k]], d$yaz[[k]], x, fixed = TRUE)
  ilk <- substr(x, 1, 1)
  kucuk <- !is.na(x) & grepl("^[a-z]", ilk) & x != "not shown"
  x[kucuk] <- paste0(toupper(ilk[kucuk]), substring(x[kucuk], 2))
  x
}

ts_bicimle <- function(tur, v, dec, scale) {
  yok <- etiket("ortak.bicim.yok")
  v[!is.na(v) & v == ""] <- NA_character_
  metinsel <- !is.na(v) & !ts_sayisal(v)
  if (tur == "txt") return(if (is.na(v[1])) yok else ts_yazim(v[1]))
  if (tur == "ints" && any(metinsel)) return(TL("ortak_etiket", "gizli"))
  if (tur == "yn") return(if (is.na(v[1])) yok else if (toupper(v[1]) == "TRUE") "Yes" else "No")
  if (tur == "cross") {
    if (any(metinsel[1:2])) return(v[which(metinsel[1:2])[1]])
    if (is.na(v[1])) return("No sign change")
    if (!is.na(v[3]) && ts_sayisal(v[3])) {
      aralik <- bicim_aralik(as.numeric(v[2]), as.numeric(v[3]), dec, 1)
    } else {
      aralik <- paste0(bicim_sayi(as.numeric(v[2]), dec), " to >1")
    }
    return(paste0(bicim_sayi(as.numeric(v[1]), dec), " (", aralik, ")"))
  }
  if (any(metinsel)) return(v[which(metinsel)[1]])
  if (any(is.na(v))) return(yok)
  x <- as.numeric(v)
  switch(tur,
    ci = bicim_tahmin(x[1], x[2], x[3], dec, scale),
    rng = bicim_aralik(x[1], x[2], dec, scale),
    num = bicim_sayi(x[1] * scale, dec),
    int = bicim_n(x[1]),
    ints = bicim_n(x[1]),
    pn = paste0(bicim_sayi(x[1] * scale, dec), " (", bicim_n(x[2]), ")"),
    stop("Bilinmeyen biçim türü: ", tur)
  )
}

ts_sutun <- function(d, tur, kolonlar, dec = 2, scale = 1, idx = seq_len(nrow(d))) {
  yol <- attr(d, "ts_yol")
  eksik <- setdiff(kolonlar, names(d))
  if (length(eksik) > 0) stop("Kaynak sütun yok (", yol, "): ", paste(eksik, collapse = ", "))
  n <- length(idx)
  metin <- character(n)
  iz <- character(n)
  for (k in seq_len(n)) {
    i <- idx[k]
    if (is.na(i)) {
      metin[k] <- etiket("ortak.bicim.yok")
      next
    }
    v <- vapply(kolonlar, function(s) d[[s]][i], character(1))
    metin[k] <- ts_bicimle(tur, v, dec, scale)
    iz[k] <- paste(yol, d$.sat[i], tur, paste(kolonlar, collapse = ";"), dec, scale, sep = "|")
  }
  list(metin = metin, iz = iz)
}

ts_etiket_sutunu <- function(d, kolon, idx = seq_len(nrow(d))) ts_sutun(d, "txt", kolon, idx = idx)

ts_sabit <- function(metin, n = length(metin)) list(metin = rep_len(metin, n), iz = rep("", n))

ts_ci <- function(d, e = "estimate", lo = "ci_lower", hi = "ci_upper", dec = 2, scale = 1, idx = seq_len(nrow(d))) {
  ts_sutun(d, "ci", c(e, lo, hi), dec, scale, idx)
}
ts_rng <- function(d, lo, hi, dec = 2, scale = 1, idx = seq_len(nrow(d))) ts_sutun(d, "rng", c(lo, hi), dec, scale, idx)
ts_num <- function(d, kol, dec = 2, scale = 1, idx = seq_len(nrow(d))) ts_sutun(d, "num", kol, dec, scale, idx)
ts_int <- function(d, kol, idx = seq_len(nrow(d))) ts_sutun(d, "int", kol, 0, 1, idx)
ts_ints <- function(d, kol, idx = seq_len(nrow(d))) ts_sutun(d, "ints", kol, 0, 1, idx)

ts_blok <- function(kolonlar, tur = "veri", girinti = 0L) {
  n <- length(kolonlar[[1]]$metin)
  list(metin = do.call(cbind, lapply(kolonlar, function(k) k$metin)),
       iz = do.call(cbind, lapply(kolonlar, function(k) k$iz)),
       tur = rep_len(tur, n), girinti = rep_len(as.integer(girinti), n))
}

ts_ozel_satir <- function(metinler, tur, girinti = 0L) {
  m <- matrix(metinler, nrow = 1)
  list(metin = m, iz = matrix("", nrow = 1, ncol = length(metinler)), tur = tur, girinti = as.integer(girinti))
}

ts_bolum <- function(metin, nsut) ts_ozel_satir(c(metin, rep("", nsut - 1L)), "bolum")
ts_grup <- function(metin, nsut) ts_ozel_satir(c(metin, rep("", nsut - 1L)), "grup")
ts_kolon <- function(basliklar) ts_ozel_satir(basliklar, "kolon")

ts_birlestir <- function(...) {
  bl <- Filter(Negate(is.null), list(...))
  list(metin = do.call(rbind, lapply(bl, function(b) b$metin)),
       iz = do.call(rbind, lapply(bl, function(b) b$iz)),
       tur = unlist(lapply(bl, function(b) b$tur)),
       girinti = unlist(lapply(bl, function(b) b$girinti)))
}

ts_genislik <- function(agirliklar, yatay) {
  toplam <- TS_GENISLIK[[if (yatay) "yatay" else "dikey"]]
  g <- floor(agirliklar / sum(agirliklar) * toplam)
  g[1] <- g[1] + (toplam - sum(g))
  as.integer(g)
}

ts_alan_etiketi <- function(ad) etiket(paste0("alan_adlari.etiket.", t_kanonik_alan(ad)))

ts_numara_ata <- function(idler) {
  if (anyDuplicated(TS_SIRA) || !setequal(idler, TS_SIRA)) {
    stop("Supplementary sırası tablo kümesiyle uyuşmuyor: sırada olmayan ", paste(setdiff(idler, TS_SIRA), collapse = ", "),
         "; tanımlanmamış ", paste(setdiff(TS_SIRA, idler), collapse = ", "))
  }
  setNames(paste0("S", match(idler, TS_SIRA)), idler)
}

ts_say <- function(m) suppressWarnings(as.numeric(gsub(",", "", m)))

ts_sutun_basliklari <- function(govde, alt) {
  H <- matrix("", nrow = nrow(govde$metin), ncol = ncol(govde$metin))
  cur <- alt
  for (i in seq_len(nrow(govde$metin))) {
    if (govde$tur[i] == "bolum") cur <- alt
    if (govde$tur[i] == "kolon") cur <- govde$metin[i, ]
    H[i, ] <- cur
  }
  H
}

ts_satir_kurali_gizli <- function(iz) {
  if (is.null(TS_DURUM$satir_kurali)) {
    m <- if (file.exists(SATIR_KURALI_DOSYASI)) data.table::fread(SATIR_KURALI_DOSYASI, colClasses = "character") else NULL
    TS_DURUM$satir_kurali <- if (is.null(m) || nrow(m) == 0L) character(0) else paste(m$file, m$row, m$column, sep = "|")
  }
  if (length(TS_DURUM$satir_kurali) == 0L || !nzchar(iz)) return(FALSE)
  p <- strsplit(iz, "|", fixed = TRUE)[[1]]
  if (length(p) < 4L) return(FALSE)
  any(paste(basename(p[1]), p[2], strsplit(p[4], ";", fixed = TRUE)[[1]], sep = "|") %in% TS_DURUM$satir_kurali)
}

ts_gizlilik <- function(govde, alt, agirlik, hiza, ust, dipnotlar) {
  hane <- c(TL("sutun", "hane_n"), TL("t34", "sutun", "cift_hane_n"))
  yetiskin_et <- TL("t07", "sutun", "yetiskin_n")
  sayac <- c(TL("sutun", "cift_n"), TL("t34", "sutun", "cift_n"), TL("t34", "sutun", "ayri_n"), yetiskin_et)
  kadin <- TL("t07", "sutun", "kadin_n")
  erkek <- TL("t07", "sutun", "erkek_n")
  H <- ts_sutun_basliklari(govde, alt)
  bayrak_hane <- FALSE
  bayrak_cins <- FALSE
  yetiskin <- FALSE
  for (i in which(govde$tur == "veri")) {
    jh <- which(H[i, ] %in% hane)
    jc <- which(H[i, ] %in% sayac)
    if (length(jh) > 0L && length(jc) > 0L) {
      f <- ts_say(govde$metin[i, jc[1]]) - ts_say(govde$metin[i, jh[1]])
      if ((!is.na(f) && f >= 1 && f < MIN_N) || ts_satir_kurali_gizli(govde$iz[i, jh[1]])) {
        bayrak_hane <- TRUE
        if (H[i, jc[1]] == yetiskin_et) yetiskin <- TRUE
      }
    }
    jk <- which(H[i, ] == kadin)
    je <- which(H[i, ] == erkek)
    if (length(jk) > 0L && length(je) > 0L) {
      f <- abs(ts_say(govde$metin[i, jk[1]]) - ts_say(govde$metin[i, je[1]]))
      if ((!is.na(f) && f >= 1 && f < MIN_N) || ts_satir_kurali_gizli(govde$iz[i, jk[1]]) ||
          ts_satir_kurali_gizli(govde$iz[i, je[1]])) bayrak_cins <- TRUE
    }
  }
  if (!bayrak_hane && !bayrak_cins) return(list(govde = govde, alt = alt, agirlik = agirlik, hiza = hiza, ust = ust, dipnotlar = dipnotlar))
  hedef <- c(if (bayrak_hane) hane, if (bayrak_cins) c(kadin, erkek))
  gizle <- matrix(H %in% hedef, nrow = nrow(H))
  gizle[!(govde$tur %in% c("veri", "kolon")), ] <- FALSE
  govde$metin[gizle] <- ""
  govde$iz[gizle] <- ""
  sil <- which(alt %in% hedef & vapply(seq_along(alt), function(j) all(govde$metin[, j] == ""), logical(1)))
  kalan <- setdiff(which(alt %in% hedef), sil)
  if (length(kalan) > 0L) alt[kalan] <- ""
  if (length(sil) > 0L) {
    govde$metin <- govde$metin[, -sil, drop = FALSE]
    govde$iz <- govde$iz[, -sil, drop = FALSE]
    if (length(ust) > 0L) {
      span <- vapply(ust, function(u) as.numeric(u$span), numeric(1))
      for (j in sort(sil, decreasing = TRUE)) {
        g <- which(cumsum(span) >= j)[1]
        span[g] <- span[g] - 1
      }
      for (g in seq_along(ust)) ust[[g]]$span <- as.integer(span[g])
      ust <- ust[span > 0]
    }
    alt <- alt[-sil]
    agirlik <- agirlik[-sil]
    hiza <- hiza[-sil]
  }
  if (bayrak_hane) dipnotlar <- c(dipnotlar, TL("notlar", if (yetiskin) "hane_gizli_yetiskin" else "hane_gizli"))
  if (bayrak_cins) dipnotlar <- c(dipnotlar, TL("notlar", "cinsiyet_n_gizli"))
  list(govde = govde, alt = alt, agirlik = agirlik, hiza = hiza, ust = ust, dipnotlar = dipnotlar)
}

ts_tablo_tanimla <- function(id, baslik, bloklar, ust = NULL, alt, agirlik, hiza = NULL, yatay = FALSE, dipnotlar,
                             kaynak_csv, sayilar_onekleri, kod, boyut = 16L, ilk_sutun_aynen = FALSE) {
  nsut <- length(alt)
  if (is.null(hiza)) hiza <- c("left", rep("center", nsut - 1L))
  govde <- do.call(ts_birlestir, bloklar)
  if (ncol(govde$metin) != nsut) stop("Tablo ", id, ": sütun sayısı başlıkla uyuşmuyor (", ncol(govde$metin), " ve ", nsut, ")")
  if (length(agirlik) != nsut) stop("Tablo ", id, ": genişlik ağırlığı sütun sayısına eşit değil")
  if (is.null(ust)) ust <- list()
  if (length(ust) > 0L && sum(vapply(ust, function(u) u$span, numeric(1))) != nsut) stop("Tablo ", id, ": üst başlık kapsamı hatalı")
  g <- ts_gizlilik(govde, alt, agirlik, hiza, ust, dipnotlar)
  govde <- g$govde; alt <- g$alt; agirlik <- g$agirlik; hiza <- g$hiza; ust <- g$ust; dipnotlar <- g$dipnotlar
  yok <- etiket("ortak.bicim.yok")
  H <- ts_sutun_basliklari(govde, alt)
  for (i in which(govde$tur == "veri")) {
    bos <- which(govde$metin[i, ] == "" & H[i, ] != "")
    bos <- bos[bos > 1L]
    govde$metin[i, bos] <- yok
  }
  izsiz <- govde$iz == "" & govde$metin != ""
  if (ilk_sutun_aynen) izsiz[govde$tur == "veri", 1] <- FALSE
  govde$metin[izsiz] <- ts_yazim(govde$metin[izsiz])
  alt <- ts_yazim(alt)
  if (length(ust) > 0L) for (k in seq_along(ust)) ust[[k]]$metin <- ts_yazim(ust[[k]]$metin)
  if (any(govde$metin == yok, na.rm = TRUE)) {
    yok_notlari <- c(ts_not("yok_na"), TL("notlar", "yok_na_kisa"), TL("notlar", "yok_na_kats"))
    if (!any(dipnotlar %in% yok_notlari)) {
      kats <- any(alt == etiket("alan_adlari.etiket.excluded_magnitude"))
      dipnotlar <- c(dipnotlar, TL("notlar", if (kats) "yok_na_kats" else "yok_na_kisa"))
    }
  }
  gizli <- TL("ortak_etiket", "gizli")
  if (any(govde$metin == gizli, na.rm = TRUE) && !any(grepl("not shown", dipnotlar, ignore.case = TRUE))) dipnotlar <- c(dipnotlar, TL("notlar", "n_gizli"))
  satir_gizli <- any(vapply(which(govde$metin == gizli), function(k) ts_satir_kurali_gizli(govde$iz[k]), logical(1)))
  if (satir_gizli && !(TL("notlar", "n_gizli") %in% dipnotlar)) dipnotlar <- c(dipnotlar, TL("notlar", "n_gizli"))
  kullanilan <- c(baslik, alt, unlist(lapply(ust, function(u) u$metin)), as.vector(govde$metin), dipnotlar)
  tanimli <- c(baslik, dipnotlar)
  if (any(grepl("\\bBMI\\b", kullanilan)) && !any(grepl("(BMI)", tanimli, fixed = TRUE) | grepl("BMI, body mass index", tanimli, fixed = TRUE))) {
    dipnotlar <- c(dipnotlar, TL("notlar", "kisaltma_bmi"))
  }
  if (any(grepl("\\bCIs?\\b", kullanilan)) && !any(grepl("confidence interval", dipnotlar, fixed = TRUE))) {
    dipnotlar <- c(dipnotlar, TL("notlar", "kisaltma_ci"))
  }
  TS_DURUM$tablolar[[id]] <- list(id = id, baslik = baslik, govde = govde, ust = ust, alt = alt,
                                  genislikler = ts_genislik(agirlik, yatay), hiza = hiza, yatay = yatay,
                                  dipnotlar = dipnotlar, kaynak_csv = kaynak_csv, sayilar_onekleri = sayilar_onekleri,
                                  kod = kod, boyut = boyut)
  invisible(id)
}

ts_deger_coz <- function(x) {
  if (!any(grepl("{{V:", x, fixed = TRUE))) return(x)
  if (is.null(TS_DURUM$sayilar)) TS_DURUM$sayilar <- sayilari_oku()
  anahtarlar <- unique(unlist(regmatches(x, gregexpr("\\{\\{V:[A-Za-z0-9_.]+\\}\\}", x))))
  for (a in anahtarlar) {
    k <- sub("^\\{\\{V:(.*)\\}\\}$", "\\1", a)
    s <- TS_DURUM$sayilar[[k]]
    if (is.null(s) || is.null(s$rounded) || identical(s$rounded, MASKE_METNI)) stop("Dipnot değeri sayilar.json'da yok ya da gizli: ", k)
    x <- gsub(a, s$rounded, x, fixed = TRUE)
  }
  x
}

ts_atif_coz <- function(x, numaralar) {
  for (id in names(numaralar)) {
    x <- gsub(paste0("{{S:", id, "}}"), paste0("Table ", numaralar[[id]]), x, fixed = TRUE)
    x <- gsub(paste0("{{N:", id, "}}"), numaralar[[id]], x, fixed = TRUE)
  }
  x <- ts_deger_coz(x)
  if (any(grepl("{{", x, fixed = TRUE))) stop("Çözülemeyen tablo göndermesi: ", paste(x[grepl("{{", x, fixed = TRUE)], collapse = " | "))
  x
}

ts_n_denetle <- function(t) {
  for (j in seq_len(ncol(t$govde$metin))) {
    iz <- t$govde$iz[, j]
    n_sutun <- grepl("\\|ints?\\|", iz)
    for (i in which(n_sutun)) {
      m <- t$govde$metin[i, j]
      x <- suppressWarnings(as.numeric(gsub(",", "", m)))
      if (!is.na(x) && x >= 1 && x < MIN_N) stop("Tablo ", t$id, ": 1-19 arası sayım hücresi (", m, ") satır ", i, " sütun ", j)
    }
    for (i in which(grepl("\\|pn\\|", iz))) {
      m <- t$govde$metin[i, j]
      x <- suppressWarnings(as.numeric(gsub(",", "", sub("^.*\\(([^()]*)\\)$", "\\1", m))))
      if (!is.na(x) && x >= 1 && x < MIN_N) stop("Tablo ", t$id, ": 1-19 arası sayım hücresi (", m, ") satır ", i, " sütun ", j)
    }
  }
  invisible(TRUE)
}

ts_csv_yaz <- function(t, numara, sira) {
  dir.create(TS_DIZIN, recursive = TRUE, showWarnings = FALSE)
  yol <- file.path(TS_DIZIN, paste0(t$id, ".csv"))
  tum <- rbind(t$govde$metin)
  write.table(tum, yol, sep = ",", quote = TRUE, row.names = FALSE, col.names = t$alt, qmethod = "double",
              fileEncoding = "UTF-8", na = "")
  yapi <- list(
    id = paste0("Table", numara), sira = sira, sayfa = paste("Table", numara), konu = "supplementary",
    baslik = t$baslik, ust_baslik = t$ust, alt_baslik = t$alt, genislikler = t$genislikler, hiza = t$hiza,
    satir_turleri = t$govde$tur, girintiler = t$govde$girinti, dipnotlar = as.list(t$dipnotlar), csv = yol,
    yatay = t$yatay, yazi_boyutu = t$boyut, ust_cizgi = TRUE
  )
  yapi_yolu <- file.path(TS_DIZIN, paste0(t$id, "_yapi.json"))
  jsonlite::write_json(yapi, yapi_yolu, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  yapi_yolu
}

ts_esleme_satirlari <- function(t, numara) {
  m <- t$govde$iz
  idx <- which(m != "", arr.ind = TRUE)
  if (nrow(idx) == 0L) return(NULL)
  par <- strsplit(m[idx], "|", fixed = TRUE)
  data.table::data.table(
    table = paste("Table", numara), table_id = t$id, csv_row = idx[, 1], csv_col = idx[, 2],
    cell_text = t$govde$metin[idx],
    source_csv = vapply(par, `[`, character(1), 1), source_row = as.integer(vapply(par, `[`, character(1), 2)),
    kind = vapply(par, `[`, character(1), 3), source_cols = vapply(par, `[`, character(1), 4),
    decimals = as.integer(vapply(par, `[`, character(1), 5)), scale = as.numeric(vapply(par, `[`, character(1), 6))
  )
}

ts_liste_yaz <- function(idler, numaralar) {
  satirlar <- lapply(idler, function(id) {
    t <- TS_DURUM$tablolar[[id]]
    data.table::data.table(numara = numaralar[[id]], id = id, baslik = t$baslik,
                           kaynak_csv = paste(t$kaynak_csv, collapse = ";"),
                           sayilar_json_onekleri = paste(t$sayilar_onekleri, collapse = ";"),
                           kaynak_kod = paste(t$kod, collapse = ";"),
                           bicimlenmis_csv = file.path("Results", "Supplementary", "formatted", paste0(id, ".csv")))
  })
  d <- data.table::rbindlist(satirlar)
  d <- d[order(as.integer(sub("^S", "", numara)))]
  data.table::fwrite(d, TS_LISTE, bom = FALSE)
  invisible(d)
}

ts_python <- function(argumanlar) t_python_calistir(argumanlar)

modul_TS <- function() {
  t_bas <- Sys.time()
  for (f in c("90_T.R", "92_TS_tablolar.R", "93_TS_tablolar_2.R", "94_TS_tablolar_3.R", "95_TS_tablolar_4.R", "96_TS_tablolar_5.R")) dosya_yukle(f, zorla = TRUE)
  TS_DURUM$okunan <- list()
  TS_DURUM$tablolar <- list()
  ts_tum_tablolar()
  idler <- names(TS_DURUM$tablolar)
  numaralar <- ts_numara_ata(idler)
  sira_no <- as.integer(sub("^S", "", numaralar))
  idler <- idler[order(sira_no)]
  eslemeler <- list()
  yapilar <- character(0)
  for (id in idler) {
    t <- TS_DURUM$tablolar[[id]]
    t$baslik <- ts_atif_coz(t$baslik, numaralar)
    t$dipnotlar <- ts_atif_coz(t$dipnotlar, numaralar)
    TS_DURUM$tablolar[[id]] <- t
    ts_n_denetle(t)
    numara <- numaralar[[id]]
    yapilar <- c(yapilar, ts_csv_yaz(t, numara, 100L + as.integer(sub("^S", "", numara))))
    eslemeler[[id]] <- ts_esleme_satirlari(t, numara)
  }
  esleme <- data.table::rbindlist(eslemeler)
  data.table::fwrite(esleme, TS_ESLEME, bom = FALSE)
  ts_liste_yaz(idler, numaralar)
  log_yaz("Supplementary: ", length(idler), " tablo, ", nrow(esleme), " izlenen hücre, eşleme ", TS_ESLEME)
  for (f in setdiff(list.files(TS_DIZIN, pattern = "_yapi\\.json$", full.names = TRUE), yapilar)) file.remove(f)
  t_tablo_xlsx()
  log_yaz("tablolar_tumu.xlsx Supplementary sayfalarıyla yazıldı.")
  sure_tablo <- as.numeric(difftime(Sys.time(), t_bas, units = "secs"))
  if (t_docx_kurulur()) {
    ts_python(c(file.path(T_ARACLAR, "tablo_docx.py"), "--birlesik", TS_DOCX, yapilar))
    if (identical(Sys.getenv("T_WORD", unset = "1"), "0")) {
      log_yaz("T_WORD=0: Word kaydı ve iz temizliği atlandı (belge yalnız üretildi).")
    } else {
      ts_python(c(file.path(T_ARACLAR, "word_hatti.py"), TS_DOCX))
    }
  }
  sure_word <- as.numeric(difftime(Sys.time(), t_bas, units = "secs")) - sure_tablo
  t_bicim_tara <- file.path(YOL$denetim_kod, "T_bicim_tara.py")
  if (file.exists(t_bicim_tara)) {
    ts_python(t_bicim_tara)
  } else {
    log_yaz("Biçim taraması atlandı: ", t_bicim_tara, " yok.")
  }
  sure_kaydet("TS_tablolar", sure_tablo)
  sure_kaydet("TS_word", sure_word)
  log_yaz("Modül TS tamam: ", length(idler), " tablo, ", round(sure_tablo, 1), " sn tablolar, ", round(sure_word, 1), " sn Word hattı")
  invisible(NULL)
}
