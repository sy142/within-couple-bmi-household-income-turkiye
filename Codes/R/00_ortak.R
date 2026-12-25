if (!file.exists(file.path("Codes", "R", "00_ortak.R")) || !dir.exists("R_Data ve Python Data")) {
  stop("Betikler proje kökünden çalıştırılır (Rscript Codes/analiz.R ya da Rscript Codes/R/kos.R <ad>).")
}

Sys.setenv(VECLIB_MAXIMUM_THREADS = "2", OMP_NUM_THREADS = "2", OPENBLAS_NUM_THREADS = "2")
invisible(Sys.setlocale("LC_COLLATE", "C"))
options(stringsAsFactors = FALSE, scipen = 999, warn = 1, encoding = "UTF-8", width = 120)

PAKETLER_TEMEL <- c("data.table", "arrow", "jsonlite", "splines", "tools")
PAKETLER_ANALIZ <- c("survey", "sandwich", "lmtest", "quantreg", "survival", "anthro", "anthroplus",
                     "writexl", "officer", "flextable")

paketleri_yukle <- function(paketler = c(PAKETLER_TEMEL, PAKETLER_ANALIZ)) {
  eksik <- paketler[!vapply(paketler, requireNamespace, logical(1), quietly = TRUE)]
  if (length(eksik) > 0) stop("Kurulu olmayan paket: ", paste(eksik, collapse = ", "))
  for (p in paketler) suppressPackageStartupMessages(library(p, character.only = TRUE))
  invisible(paketler)
}
paketleri_yukle()

IS_PARCACIGI <- 2L
data.table::setDTthreads(IS_PARCACIGI)
arrow::set_cpu_count(IS_PARCACIGI)
arrow::set_io_thread_count(IS_PARCACIGI)

TOHUM <- list(genel = 20261223L, bootstrap = 20261224L, sinama = 20261225L)
RNGkind(kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
set.seed(TOHUM$genel)

B_BOOTSTRAP <- 2000L

VERI_KOK <- "R_Data ve Python Data"
YOL <- list(
  codes = "Codes",
  codes_r = file.path("Codes", "R"),
  denetim_kod = file.path("Codes", "denetim"),
  etiketler = file.path("Codes", "etiketler.json"),
  veri = VERI_KOK,
  ham_kopya = file.path(VERI_KOK, "ham_kopya"),
  turetilmis = file.path(VERI_KOK, "turetilmis"),
  onbellek = file.path(VERI_KOK, "onbellek"),
  figur_verileri = file.path(VERI_KOK, "figur_verileri"),
  dis_tablolar = file.path(VERI_KOK, "dis_tablolar"),
  yerel_yollar = file.path(VERI_KOK, "yerel_yollar.csv"),
  results = "Results",
  tables = file.path("Results", "Tables"),
  supplementary = file.path("Results", "Supplementary"),
  denetim = file.path("Results", "denetim"),
  log = file.path("Results", "log"),
  sayilar = file.path("Results", "sayilar.json"),
  figures = "Figures",
  tasarim_adaylari = file.path("Figures", "tasarim_adaylari"),
  docs = "docs"
)

klasorleri_kur <- function() {
  klasorler <- unlist(YOL[c("codes", "codes_r", "denetim_kod", "veri", "ham_kopya", "turetilmis", "onbellek",
                            "figur_verileri", "dis_tablolar", "results", "tables", "supplementary", "denetim",
                            "log", "figures", "tasarim_adaylari", "docs")], use.names = FALSE)
  for (k in klasorler) dir.create(k, recursive = TRUE, showWarnings = FALSE)
  invisible(klasorler)
}
klasorleri_kur()

HAM_VERI <- data.table::data.table(
  ad = c("gyka2025", "tsa2022", "typa2023_fert", "typa2023_fertlist", "typa2023_hane",
         "tca2022_fert017", "tca2022_fertliste", "tca2022_hane"),
  anket = c("GYKA 2025", "TSA 2022", "TYPA 2023", "TYPA 2023", "TYPA 2023", "TÇA 2022", "TÇA 2022", "TÇA 2022"),
  dosya = c(NA_character_,
            file.path(VERI_KOK, "ham_kopya", "TSA_2022_MIKROVERI_REV.csv"),
            file.path(VERI_KOK, "ham_kopya", "TYPA_FERT_MIKROVERI.csv"),
            file.path(VERI_KOK, "ham_kopya", "TYPA_FERTLIST_MIKROVERI.csv"),
            file.path(VERI_KOK, "ham_kopya", "TYPA_HANE_MIKROVERI.csv"),
            file.path(VERI_KOK, "ham_kopya", "TCA_Fert_0-17_Mikroveri.csv"),
            file.path(VERI_KOK, "ham_kopya", "TCA_Fertliste_Mikroveri.csv"),
            file.path(VERI_KOK, "ham_kopya", "TCA_Hane_Mikroveri.csv")),
  ayrac = c(NA_character_, ";", ";", ";", ";", ";", ";", ";"),
  md5 = c("d2501b2245ffdbeaeedceec92e81f4ed",
          "1b723096cb25628b80b51386cbe8a2cb",
          "ae54bbd0bc898258d9586b01a8539896",
          "a21e514070e1e1aab6b007de156cf24a",
          "da6a3a27a99ebe2130a376205f3f1630",
          "1079f3ed69ae57d7d07fe400cf4428d9",
          "38cfe08d866e81b4df9ee2386d862b01",
          "227be766401550a401308033042fa1ec")
)

gyka_yolu <- function() {
  ortam <- Sys.getenv("GYKA_PARQUET", unset = "")
  if (nzchar(ortam)) {
    if (!file.exists(ortam)) stop("GYKA_PARQUET ortam değişkenindeki dosya bulunamadı.")
    return(ortam)
  }
  if (!file.exists(YOL$yerel_yollar)) {
    stop("GYKA parquet yolu tanımlı değil: ", YOL$yerel_yollar, " dosyasına 'gyka2025' satırı ya da GYKA_PARQUET ortam değişkeni gerekir.")
  }
  yollar <- data.table::fread(YOL$yerel_yollar, encoding = "UTF-8")
  yol <- yollar[ad == "gyka2025", yol]
  if (length(yol) != 1L) stop(YOL$yerel_yollar, " içinde tek bir 'gyka2025' satırı olmalı.")
  if (!file.exists(yol)) stop("GYKA parquet dosyası yerel yolda bulunamadı.")
  yol
}

yerel_yol <- function(hedef, ortam = "") {
  if (nzchar(ortam)) {
    deger <- Sys.getenv(ortam, unset = "")
    if (nzchar(deger)) return(deger)
  }
  if (!file.exists(YOL$yerel_yollar)) return(NA_character_)
  yollar <- data.table::fread(YOL$yerel_yollar, encoding = "UTF-8", colClasses = "character")
  yol <- yollar[["yol"]][yollar[["ad"]] == hedef]
  if (length(yol) != 1L || is.na(yol) || !nzchar(yol)) NA_character_ else yol
}

ad_satiri <- function(tablo, hedef) {
  i <- which(tablo[["ad"]] == hedef)
  if (length(i) != 1L) stop("Bilinmeyen ad: ", hedef, ". Geçerli adlar: ", paste(tablo[["ad"]], collapse = ", "))
  tablo[i]
}

ham_yol <- function(ad) {
  satir <- ad_satiri(HAM_VERI, ad)
  yol <- if (is.na(satir$dosya)) gyka_yolu() else satir$dosya
  if (!file.exists(yol)) stop("Ham veri dosyası yok: ", ad)
  yol
}

ham_yol_gorunen <- function(ad) {
  satir <- ad_satiri(HAM_VERI, ad)
  if (is.na(satir$dosya)) "özgün GYKA parquet (yerel_yollar.csv)" else satir$dosya
}

md5_hesapla <- function(yol) unname(tools::md5sum(yol))

md5_dogrula <- function(yol, beklenen) {
  bulunan <- md5_hesapla(yol)
  !is.na(bulunan) && identical(tolower(bulunan), tolower(beklenen))
}

ham_veri_dogrula <- function(adlar = HAM_VERI$ad, dur = TRUE, yaz = TRUE) {
  sonuc <- data.table::rbindlist(lapply(adlar, function(a) {
    satir <- ad_satiri(HAM_VERI, a)
    t0 <- Sys.time()
    yol <- ham_yol(a)
    bulunan <- md5_hesapla(yol)
    data.table::data.table(
      ad = a, anket = satir$anket, dosya = ham_yol_gorunen(a),
      boyut_mb = round(file.size(yol) / 1024^2, 2),
      md5_beklenen = satir$md5, md5_bulunan = bulunan,
      tutuyor = identical(tolower(bulunan), satir$md5),
      sure_sn = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)
    )
  }))
  if (yaz) data.table::fwrite(sonuc, file.path(YOL$denetim, "ham_veri_md5.csv"))
  if (dur && !all(sonuc$tutuyor)) {
    stop("MD5 tutmayan ham veri: ", paste(sonuc[tutuyor == FALSE, ad], collapse = ", "))
  }
  sonuc
}

BOY_ALT <- 120
BOY_UST <- 220
BKI_ALT <- 12
BKI_UST <- 60

bki_hesapla <- function(kilo_kg, boy_cm) kilo_kg / (boy_cm / 100)^2

akla_yatkin <- function(boy_cm, kilo_kg, bki_alt = BKI_ALT, bki_ust = BKI_UST, boy_alt = BOY_ALT, boy_ust = BOY_UST) {
  bki <- bki_hesapla(kilo_kg, boy_cm)
  sonuc <- !is.na(boy_cm) & !is.na(kilo_kg) & !is.na(bki) &
    boy_cm >= boy_alt & boy_cm <= boy_ust &
    bki >= bki_alt & bki <= bki_ust &
    kilo_kg < boy_cm
  sonuc & !is.na(sonuc)
}

son_basamak_0_5 <- function(x, tolerans = 1e-8) {
  tam <- round(x)
  sonuc <- !is.na(x) & abs(x - tam) < tolerans & (tam %% 5 == 0)
  sonuc & !is.na(sonuc)
}

agirlik_gecerli <- function(x, w) !is.na(x) & !is.na(w) & is.finite(w) & w > 0

agirlikli_ortalama <- function(x, w) {
  ok <- agirlik_gecerli(x, w)
  if (!any(ok)) return(NA_real_)
  sum(w[ok] * x[ok]) / sum(w[ok])
}

agirlikli_pay <- function(x, w) {
  x <- as.numeric(x)
  ok <- agirlik_gecerli(x, w)
  if (any(!(x[ok] %in% c(0, 1)))) stop("agirlikli_pay yalnız 0/1 ya da mantıksal değer alır.")
  if (!any(ok)) return(NA_real_)
  sum(w[ok] * x[ok]) / sum(w[ok])
}

agirlikli_sd <- function(x, w) {
  ok <- agirlik_gecerli(x, w)
  if (sum(ok) < 2L) return(NA_real_)
  m <- sum(w[ok] * x[ok]) / sum(w[ok])
  sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok]))
}

agirlikli_kor <- function(x, y, w) {
  ok <- agirlik_gecerli(x, w) & !is.na(y)
  if (sum(ok) < 3L) return(NA_real_)
  x <- x[ok]; y <- y[ok]; w <- w[ok] / sum(w[ok])
  mx <- sum(w * x); my <- sum(w * y)
  sum(w * (x - mx) * (y - my)) / sqrt(sum(w * (x - mx)^2) * sum(w * (y - my)^2))
}

agirlikli_nicel <- function(x, w, p) {
  ok <- agirlik_gecerli(x, w)
  if (!any(ok)) return(rep(NA_real_, length(p)))
  o <- order(x[ok])
  xs <- x[ok][o]
  kum <- cumsum(w[ok][o]) / sum(w[ok])
  vapply(p, function(pp) xs[which(kum >= pp - 1e-12)[1L]], numeric(1))
}

agirlikli_ozet <- function(x, w) {
  ok <- agirlik_gecerli(x, w)
  data.table::data.table(
    n = sum(ok),
    w_toplam = sum(w[ok]),
    ortalama = agirlikli_ortalama(x, w),
    sd = agirlikli_sd(x, w)
  )
}

agirlikli_sira <- function(x, w) {
  if (length(x) != length(w)) stop("agirlikli_sira: x ile w aynı uzunlukta olmalı.")
  sonuc <- rep(NA_real_, length(x))
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok)) return(sonuc)
  if (any(w[ok] < 0) || any(!is.finite(w[ok]))) stop("agirlikli_sira: ağırlıklar sonlu ve negatif olmayan sayılar olmalı.")
  toplam <- sum(w[ok])
  if (toplam <= 0) stop("agirlikli_sira: toplam ağırlık sıfır.")
  dt <- data.table::data.table(x = x[ok], w = w[ok])[, list(w = sum(w)), keyby = x]
  dt[, sira := (cumsum(w) - w / 2) / toplam]
  sonuc[ok] <- dt$sira[match(x[ok], dt$x)]
  sonuc
}

GELIR_SIRA_ONDALIK <- 6

gelir_sirasi <- function(gelir, w) agirlikli_sira(round(gelir, GELIR_SIRA_ONDALIK), w)

dilim_kes <- function(R, k) {
  d <- as.integer(pmin(k, floor(R * k) + 1))
  d[is.na(R)] <- NA_integer_
  d
}

OECD_ILK <- 1
OECD_YETISKIN <- 0.5
OECD_COCUK <- 0.3
OECD_YAS_SINIRI <- 14

oecd_olcegi_sayidan <- function(n_14ustu, n_14alti) {
  ifelse(n_14ustu >= 1,
         OECD_ILK + OECD_YETISKIN * (n_14ustu - 1) + OECD_COCUK * n_14alti,
         OECD_ILK + OECD_COCUK * (n_14alti - 1))
}

oecd_olcegi <- function(hane, yas) {
  if (length(hane) != length(yas)) stop("oecd_olcegi: hane ile yas aynı uzunlukta olmalı.")
  dt <- data.table::data.table(hane = hane, yas = yas)
  s <- dt[, list(n_uye = .N,
                 n_14ustu = sum(yas >= OECD_YAS_SINIRI, na.rm = TRUE),
                 n_14alti = sum(yas < OECD_YAS_SINIRI, na.rm = TRUE),
                 yas_eksik = sum(is.na(yas))), keyby = hane]
  s[, olcek := oecd_olcegi_sayidan(n_14ustu, n_14alti)]
  s[yas_eksik > 0L, olcek := NA_real_]
  s[]
}

EKSI <- "\u2212"
ENDASH <- "\u2013"
CARPI <- "\u00d7"
UST_RAKAM <- c("0" = "\u2070", "1" = "\u00b9", "2" = "\u00b2", "3" = "\u00b3", "4" = "\u2074",
               "5" = "\u2075", "6" = "\u2076", "7" = "\u2077", "8" = "\u2078", "9" = "\u2079", "-" = "\u207b")

yuvarla <- function(x, basamak = 0) {
  k <- 10^basamak
  sign(x) * floor(abs(x) * k + 0.5 + 1e-9) / k
}

binlik_ayir <- function(tam) {
  uzun <- nchar(tam) >= 5
  tam[uzun] <- gsub("(\\d)(?=(\\d{3})+$)", "\\1,", tam[uzun], perl = TRUE)
  tam
}

bicim_sayi <- function(x, basamak = 0, arti = FALSE, na = "") {
  x <- as.numeric(x)
  if (length(basamak) > 1L) {
    basamak <- rep_len(basamak, length(x))
    return(vapply(seq_along(x), function(i) bicim_sayi(x[i], basamak[i], arti = arti, na = na), character(1)))
  }
  sonuc <- rep(na, length(x))
  ok <- !is.na(x) & is.finite(x)
  if (!any(ok)) return(sonuc)
  y <- yuvarla(x[ok], basamak)
  mutlak <- formatC(abs(y), format = "f", digits = basamak, big.mark = "")
  tam <- sub("\\..*$", "", mutlak)
  kesir <- ifelse(grepl(".", mutlak, fixed = TRUE), sub("^[^.]*", "", mutlak), "")
  isaret <- ifelse(y < 0, EKSI, ifelse(y > 0 & arti, "+", ""))
  sonuc[ok] <- paste0(isaret, binlik_ayir(tam), kesir)
  sonuc
}

bicim_n <- function(n, na = "") bicim_sayi(n, 0, na = na)

bicim_yuzde <- function(p, basamak = 1, olcek = 100, arti = FALSE, simge = FALSE, na = "") {
  s <- bicim_sayi(as.numeric(p) * olcek, basamak, arti = arti, na = na)
  if (simge) s[!is.na(p)] <- paste0(s[!is.na(p)], "%")
  s
}

bicim_aralik <- function(alt, ust, basamak = 2, olcek = 1, na = "") {
  a <- bicim_sayi(as.numeric(alt) * olcek, basamak, na = NA_character_)
  u <- bicim_sayi(as.numeric(ust) * olcek, basamak, na = NA_character_)
  negatif <- startsWith(a, EKSI) | startsWith(u, EKSI)
  sonuc <- paste0(a, ifelse(negatif, " to ", ENDASH), u)
  sonuc[is.na(a) | is.na(u)] <- na
  sonuc
}

bicim_tahmin <- function(tahmin, alt, ust, basamak = 2, olcek = 1, arti = FALSE, na = "") {
  t <- bicim_sayi(as.numeric(tahmin) * olcek, basamak, arti = arti, na = NA_character_)
  ar <- bicim_aralik(alt, ust, basamak, olcek, na = NA_character_)
  sonuc <- ifelse(is.na(ar), t, paste0(t, " (", ar, ")"))
  sonuc[is.na(t)] <- na
  sonuc
}

bicim_bilimsel <- function(x, basamak = 1, na = "") {
  x <- as.numeric(x)
  sonuc <- rep(na, length(x))
  ok <- !is.na(x) & is.finite(x) & x != 0
  if (!any(ok)) return(sonuc)
  us <- floor(log10(abs(x[ok])))
  mant <- yuvarla(x[ok] / 10^us, basamak)
  tasan <- abs(mant) >= 10
  mant[tasan] <- mant[tasan] / 10
  us[tasan] <- us[tasan] + 1
  us_metin <- vapply(strsplit(as.character(us), ""), function(k) paste0(UST_RAKAM[k], collapse = ""), character(1))
  sonuc[ok] <- paste0(bicim_sayi(mant, basamak), " ", CARPI, " 10", us_metin)
  sonuc
}

MIN_N <- 20L
MASKE_METNI <- "<20"

n_yeterli <- function(n, esik = MIN_N) {
  sonuc <- !is.na(n) & n >= esik
  sonuc & !is.na(sonuc)
}

maske_n <- function(deger, n, esik = MIN_N, metin = MASKE_METNI) {
  d <- as.character(deger)
  d[!n_yeterli(n, esik)] <- metin
  d
}

tablo_maskele <- function(dt, n_sutunlari, deger_sutunlari = NULL, esik = MIN_N, metin = MASKE_METNI) {
  dt <- data.table::copy(data.table::as.data.table(dt))
  eksik <- setdiff(n_sutunlari, names(dt))
  if (length(eksik) > 0) stop("tablo_maskele: n sütunu yok: ", paste(eksik, collapse = ", "))
  if (is.null(deger_sutunlari)) {
    deger_sutunlari <- setdiff(names(dt)[vapply(dt, is.numeric, logical(1))], n_sutunlari)
  }
  kucuk <- Reduce(`|`, lapply(n_sutunlari, function(s) !n_yeterli(dt[[s]], esik)))
  if (!any(kucuk)) return(dt)
  for (s in union(n_sutunlari, deger_sutunlari)) {
    v <- dt[[s]]
    if (!is.character(v)) v <- ifelse(is.na(v), NA_character_, as.character(v))
    v[kucuk] <- metin
    data.table::set(dt, j = s, value = v)
  }
  dt
}

fark_maskele <- function(fark, sayim = TRUE, esik = MIN_N, metin = MASKE_METNI) {
  fark <- as.numeric(fark)
  sayim <- rep_len(as.logical(sayim), length(fark))
  sonuc <- ifelse(is.na(fark), "", as.character(fark))
  kucuk <- sayim & !is.na(fark) & abs(fark) >= 1 & abs(fark) < esik
  sonuc[kucuk] <- metin
  sonuc
}

zincir_gizle <- function(n, grup, oncelik, esik = MIN_N) {
  n <- as.numeric(n)
  gizle <- rep(FALSE, length(n))
  if (length(n) == 0L) return(gizle)
  for (g in unique(grup[!is.na(grup)])) {
    satirlar <- which(!is.na(grup) & grup == g & !is.na(n))
    satirlar <- satirlar[order(oncelik[satirlar])]
    gorunen <- numeric(0)
    for (i in satirlar) {
      d <- abs(n[i] - gorunen)
      if (all(d == 0 | d >= esik)) {
        gorunen <- c(gorunen, n[i])
      } else {
        gizle[i] <- TRUE
      }
    }
  }
  gizle
}

zincir_listesinden <- function(adim, zincirler) {
  grup <- rep(NA_character_, length(adim))
  oncelik <- rep(NA_real_, length(adim))
  for (z in seq_along(zincirler)) {
    i <- match(zincirler[[z]], adim)
    if (anyNA(i)) stop("Zincirde bulunmayan adım: ", paste(zincirler[[z]][is.na(i)], collapse = ", "))
    grup[i] <- paste0("z", z)
    oncelik[i] <- seq_along(i)
  }
  list(grup = grup, oncelik = oncelik)
}

ZINCIR_NOTU <- " (iç içe adımlarda farkı 20'den küçük olduğu için gösterilmez)"

n_denetle <- function(n, etiket = "", esik = MIN_N) {
  if (any(!n_yeterli(n, esik))) stop("Ağırlıksız n < ", esik, " olan hücre çıktıya giremez: ", etiket)
  invisible(TRUE)
}

yeni_kayit <- function(modul) {
  k <- new.env(parent = emptyenv())
  k$modul <- modul
  k$sayilar <- list()
  k$tablolar <- list()
  class(k) <- c("kayit", class(k))
  k
}

anahtar_denetle <- function(kayit, anahtar) {
  if (!grepl("^[A-Z][A-Za-z0-9]*(\\.[A-Za-z0-9_]+)+$", anahtar)) {
    stop("Geçersiz sayilar.json anahtarı: ", anahtar, " (biçim: A0.beta, J1.share_wife.q1)")
  }
  if (nchar(kayit$modul) == 1L && substr(anahtar, 1, 1) != kayit$modul) {
    stop("Anahtar modül harfiyle başlamalı: ", anahtar, " (modül ", kayit$modul, ")")
  }
  invisible(TRUE)
}

n_alani <- function(n) if (is.null(n)) NULL else as.numeric(n)

pay_n_alani <- function(hucreler, payda = NULL) {
  h <- as.numeric(hucreler)
  h <- h[!is.na(h)]
  if (length(h) > 0L && any(!n_yeterli(h))) return(min(h))
  payda
}

sayi_ekle <- function(kayit, anahtar, deger, basamak = 2, birim = NULL, n = NULL, yuzde = FALSE, arti = FALSE) {
  anahtar_denetle(kayit, anahtar)
  if (!is.null(n) && any(!n_yeterli(n))) {
    warning("n < ", MIN_N, " olduğu için maskelendi: ", anahtar)
    kayit$sayilar[[anahtar]] <- list(value = NULL, rounded = MASKE_METNI, unit = birim, n = MASKE_METNI, module = kayit$modul)
    return(invisible(kayit))
  }
  kayit$sayilar[[anahtar]] <- c(
    list(value = as.numeric(deger)),
    if (yuzde) list(percent = 100 * as.numeric(deger)) else NULL,
    list(rounded = if (yuzde) bicim_yuzde(deger, basamak, arti = arti) else bicim_sayi(deger, basamak, arti = arti),
         unit = if (yuzde && is.null(birim)) "percent" else birim,
         n = n_alani(n), module = kayit$modul)
  )
  invisible(kayit)
}

aralik_ekle <- function(kayit, anahtar, tahmin, alt, ust, aralik_turu, basamak = 2, birim = NULL, n = NULL,
                        yuzde = FALSE, arti = FALSE, ek = NULL) {
  anahtar_denetle(kayit, anahtar)
  if (missing(aralik_turu) || !nzchar(aralik_turu)) stop("aralik_ekle: aralik_turu zorunlu (ör. 95% CI, household-clustered).")
  if (!is.null(n) && any(!n_yeterli(n))) {
    warning("n < ", MIN_N, " olduğu için maskelendi: ", anahtar)
    kayit$sayilar[[anahtar]] <- list(estimate = NULL, rounded = MASKE_METNI, interval_type = aralik_turu,
                                     unit = birim, n = MASKE_METNI, module = kayit$modul)
    return(invisible(kayit))
  }
  olcek <- if (yuzde) 100 else 1
  kayit$sayilar[[anahtar]] <- c(
    list(estimate = as.numeric(tahmin), lower = as.numeric(alt), upper = as.numeric(ust)),
    if (yuzde) list(estimate_percent = 100 * tahmin, lower_percent = 100 * alt, upper_percent = 100 * ust) else NULL,
    list(interval_type = aralik_turu,
         rounded_estimate = bicim_sayi(tahmin * olcek, if (yuzde) 1 else basamak, arti = arti),
         rounded_interval = bicim_aralik(alt, ust, if (yuzde) 1 else basamak, olcek),
         rounded = bicim_tahmin(tahmin, alt, ust, if (yuzde) 1 else basamak, olcek, arti = arti),
         unit = if (yuzde && is.null(birim)) "percent" else birim,
         n = n_alani(n), module = kayit$modul),
    ek
  )
  invisible(kayit)
}

tablo_ekle <- function(kayit, ad, dt, yer = c("Tables", "Supplementary", "denetim"), n_sutunlari = NULL,
                       deger_sutunlari = NULL, baslik = NULL, dipnot = NULL) {
  yer <- match.arg(yer)
  if (!grepl("^[A-Za-z0-9_]+$", ad)) stop("Tablo adı yalnız harf, rakam ve alt çizgi içerir: ", ad)
  dt <- data.table::as.data.table(dt)
  if (!is.null(n_sutunlari)) dt <- tablo_maskele(dt, n_sutunlari, deger_sutunlari)
  kayit$tablolar[[ad]] <- list(veri = dt, yer = yer, baslik = baslik, dipnot = dipnot)
  invisible(kayit)
}

sayilari_oku <- function(dosya = YOL$sayilar) {
  if (!file.exists(dosya)) return(list())
  jsonlite::fromJSON(dosya, simplifyVector = FALSE)
}

dosya_kilidi_al <- function(yol, bekle = 300) {
  kilit <- paste0(yol, ".kilit")
  t0 <- Sys.time()
  while (!dir.create(kilit, showWarnings = FALSE)) {
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > bekle) stop("Dosya kilidi alınamadı: ", kilit)
    Sys.sleep(0.25)
  }
  kilit
}

SAYIM_ALANLARI <- c("n", "couple_n", "n_women", "n_men", "n_min_cell", "n_shared_households", "n_households")
SAYIM_BIRLIKTE <- list(c("n_women", "n_men"))
FARK_KURALI_DOSYASI <- file.path("Results", "denetim", "sayilar_fark_kurali.csv")

sayim_sayisi_mi <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x)

sayim_farki_uygula <- function(girdi, esik = MIN_N) {
  bos <- character(0)
  if (!is.list(girdi)) return(list(girdi = girdi, alanlar = bos))
  var <- SAYIM_ALANLARI[vapply(SAYIM_ALANLARI, function(a) sayim_sayisi_mi(girdi[[a]]), logical(1))]
  if (length(var) < 2L) return(list(girdi = girdi, alanlar = bos))
  kucuk <- function(a, b) {
    d <- abs(girdi[[a]] - girdi[[b]])
    d >= 1 & d < esik
  }
  gizle <- character(0)
  for (ikili in SAYIM_BIRLIKTE) {
    if (all(ikili %in% var) && kucuk(ikili[1], ikili[2])) gizle <- union(gizle, ikili)
  }
  gorunen <- character(0)
  for (a in setdiff(var, gizle)) {
    if (length(gorunen) == 0L || !any(vapply(gorunen, function(b) kucuk(a, b), logical(1)))) {
      gorunen <- c(gorunen, a)
    } else {
      gizle <- c(gizle, a)
    }
  }
  for (a in gizle) girdi[a] <- list(NULL)
  list(girdi = girdi, alanlar = gizle)
}

KISI_CIFT_ALANLARI <- c("n_women", "n_men")
KISI_CIFT_REFERANS <- "nested_couple_counts"

kisi_cift_ic_ice_mi <- function(n_kisi, n_cift, esik = MIN_N) {
  d <- as.numeric(n_kisi) - as.numeric(n_cift)
  !is.na(d) & d >= 1 & d < esik
}

kisi_cift_kurali_uygula <- function(girdi, esik = MIN_N) {
  bos <- character(0)
  if (!is.list(girdi) || is.null(girdi[[KISI_CIFT_REFERANS]])) return(list(girdi = girdi, alanlar = bos))
  ref <- girdi[[KISI_CIFT_REFERANS]]
  girdi[[KISI_CIFT_REFERANS]] <- NULL
  var <- KISI_CIFT_ALANLARI[vapply(KISI_CIFT_ALANLARI, function(a) sayim_sayisi_mi(girdi[[a]]), logical(1))]
  ic_ice <- any(vapply(var, function(a) !is.null(ref[[a]]) && kisi_cift_ic_ice_mi(girdi[[a]], ref[[a]], esik), logical(1)))
  if (!ic_ice) return(list(girdi = girdi, alanlar = bos))
  for (a in var) girdi[a] <- list(NULL)
  list(girdi = girdi, alanlar = var)
}

sayim_alani_gizle <- function(girdi, alanlar) {
  alanlar <- intersect(alanlar, SAYIM_ALANLARI)
  for (a in alanlar) if (sayim_sayisi_mi(girdi[[a]])) girdi[a] <- list(NULL)
  girdi
}

kayit_fark_kurali <- function(kayit) {
  satirlar <- list()
  for (a in names(kayit$sayilar)) {
    k <- kisi_cift_kurali_uygula(kayit$sayilar[[a]])
    kayit$sayilar[[a]] <- k$girdi
    s <- sayim_farki_uygula(kayit$sayilar[[a]])
    gizli <- union(k$alanlar, s$alanlar)
    if (length(gizli) > 0L) {
      kayit$sayilar[[a]] <- s$girdi
      satirlar[[length(satirlar) + 1L]] <- data.table::data.table(module = kayit$modul, sayilar_key = a, field = gizli)
    }
  }
  sonuc <- data.table::rbindlist(satirlar)
  if (nrow(sonuc) == 0L) sonuc <- data.table::data.table(module = character(0), sayilar_key = character(0), field = character(0))
  eski <- if (file.exists(FARK_KURALI_DOSYASI)) data.table::fread(FARK_KURALI_DOSYASI, colClasses = "character") else NULL
  if (!is.null(eski) && nrow(eski) > 0L) eski <- eski[module != kayit$modul]
  tum <- data.table::rbindlist(list(eski, sonuc), fill = TRUE)
  if (nrow(tum) > 0L) data.table::setorder(tum, module, sayilar_key, field)
  data.table::fwrite(tum, FARK_KURALI_DOSYASI, bom = FALSE)
  if (nrow(sonuc) > 0L) {
    log_yaz("Fark kuralı (sayım alanları): ", data.table::uniqueN(sonuc$sayilar_key), " anahtarda ", nrow(sonuc),
            " alan null yazıldı (", paste(names(table(sonuc$field)), table(sonuc$field), sep = " ", collapse = ", "), ")")
  }
  invisible(sonuc)
}

SATIR_BIRIM <- c("n", "n_couples", "couples", "n_adults", "n_pairs", "n_discordant", "n_assessed", "n_cases", "n_couples_in_group",
                 "n_couples_in_main_band")
SATIR_CINS <- list(c("n_women", "n_men"), c("n_wives", "n_husbands"))
SATIR_DIGER <- c("n_min_cell", "n_in_group", "n_excluded")
SATIR_HANE <- c("n_households", "n_shared_households", "n_couple_households", "n_pair_households")
SATIR_KURALI_DOSYASI <- file.path("Results", "denetim", "ham_sayim_fark_kurali.csv")

satir_sayim_maskesi <- function(dt, esik = MIN_N) {
  bos <- data.table::data.table(satir = integer(0), sutun = character(0))
  ad <- names(dt)
  sira <- c(intersect(SATIR_BIRIM, ad), intersect(unlist(SATIR_CINS), ad), intersect(SATIR_DIGER, ad), intersect(SATIR_HANE, ad))
  if (length(sira) < 2L || nrow(dt) == 0L) return(bos)
  X <- vapply(sira, function(s) {
    v <- dt[[s]]
    if (is.numeric(v)) as.numeric(v) else suppressWarnings(as.numeric(gsub(",", "", as.character(v), fixed = TRUE)))
  }, numeric(nrow(dt)))
  if (is.null(dim(X))) X <- matrix(X, nrow = 1L, dimnames = list(NULL, sira))
  sonuc <- list()
  for (i in seq_len(nrow(X))) {
    x <- X[i, ]
    kucuk <- function(a, b) {
      d <- abs(x[[a]] - x[[b]])
      !is.na(d) && d >= 1 && d < esik
    }
    gizle <- character(0)
    for (ikili in SATIR_CINS) if (all(ikili %in% sira) && kucuk(ikili[1], ikili[2])) gizle <- c(gizle, ikili)
    gorunen <- character(0)
    for (a in setdiff(sira[!is.na(x)], gizle)) {
      if (any(vapply(gorunen, function(b) kucuk(a, b), logical(1)))) gizle <- c(gizle, a) else gorunen <- c(gorunen, a)
    }
    if (length(gizle) > 0L) sonuc[[length(sonuc) + 1L]] <- data.table::data.table(satir = i, sutun = gizle)
  }
  if (length(sonuc) == 0L) return(bos)
  data.table::rbindlist(sonuc)
}

satir_sayim_kurali <- function(dt, metin = NULL, esik = MIN_N) {
  dt <- data.table::copy(data.table::as.data.table(dt))
  m <- satir_sayim_maskesi(dt, esik)
  if (nrow(m) == 0L) return(list(veri = dt, maske = m))
  for (s in unique(m$sutun)) {
    v <- dt[[s]]
    i <- m$satir[m$sutun == s]
    if (is.null(metin)) {
      if (is.character(v)) v[i] <- NA_character_ else v[i] <- NA
    } else {
      if (!is.character(v)) v <- ifelse(is.na(v), NA_character_, as.character(v))
      v[i] <- metin
    }
    data.table::set(dt, j = s, value = v)
  }
  list(veri = dt, maske = m)
}

FIGUR_ANKET_ADLARI <- function() {
  a <- function(k) etiket(paste0("ortak.anketler.", k))
  list(c("GYKA 2025 (both spouses aged 50+)", a("gyka_50")), c("GYKA 2025, both spouses aged 50+", a("gyka_50")),
       c("TYPA 2023 (both spouses aged 50+)", a("typa_cift")), c("GYKA 2025", a("gyka")), c("TSA 2022", a("tsa")),
       c("TYPA 2023", a("typa")), c("TÇA 2022", a("tca")))
}

figur_verisi_yaz <- function(dt, ad, klasor = YOL$figur_verileri) {
  dt <- data.table::copy(data.table::as.data.table(dt))
  adlar <- FIGUR_ANKET_ADLARI()
  for (s in names(dt)[vapply(dt, is.character, logical(1))]) {
    v <- dt[[s]]
    for (p in adlar) v <- gsub(p[1], p[2], v, fixed = TRUE)
    data.table::set(dt, j = s, value = v)
  }
  k <- satir_sayim_kurali(dt)
  if (nrow(k$maske) > 0L) log_yaz("Figür verisi ", ad, ": aynı satırda farkı 1–19 olan ", nrow(k$maske), " sayım hücresi boş yazıldı")
  dir.create(klasor, recursive = TRUE, showWarnings = FALSE)
  yol <- file.path(klasor, ad)
  data.table::fwrite(k$veri, yol, bom = FALSE)
  invisible(yol)
}

kayit_satir_kurali <- function(kayit) {
  gizli <- etiket("tablolar.TS.ortak_etiket.gizli")
  satirlar <- list()
  for (ad in names(kayit$tablolar)) {
    t <- kayit$tablolar[[ad]]
    if (!identical(t$yer, "Supplementary")) next
    k <- satir_sayim_kurali(t$veri, gizli)
    if (nrow(k$maske) == 0L) next
    kayit$tablolar[[ad]]$veri <- k$veri
    satirlar[[length(satirlar) + 1L]] <- data.table::data.table(module = kayit$modul, file = paste0(ad, ".csv"),
                                                                row = k$maske$satir, column = k$maske$sutun)
  }
  sonuc <- data.table::rbindlist(satirlar)
  if (nrow(sonuc) == 0L) sonuc <- data.table::data.table(module = character(0), file = character(0), row = integer(0), column = character(0))
  eski <- if (file.exists(SATIR_KURALI_DOSYASI)) data.table::fread(SATIR_KURALI_DOSYASI, colClasses = "character") else NULL
  if (!is.null(eski) && nrow(eski) > 0L) eski <- eski[module != kayit$modul]
  if (!is.null(eski)) eski[, row := as.integer(row)]
  tum <- data.table::rbindlist(list(eski, sonuc), fill = TRUE)
  if (nrow(tum) > 0L) data.table::setorder(tum, module, file, row, column)
  data.table::fwrite(tum, SATIR_KURALI_DOSYASI, bom = FALSE)
  if (nrow(sonuc) > 0L) log_yaz("Satır içi sayım kuralı: ", data.table::uniqueN(sonuc$file), " ham tabloda ", nrow(sonuc), " hücre gösterilmedi")
  invisible(sonuc)
}

kayit_yaz <- function(kayit, sayilar_dosyasi = YOL$sayilar) {
  if (!inherits(kayit, "kayit")) stop("kayit_yaz: kayıt nesnesi bekleniyor.")
  kilit <- dosya_kilidi_al(sayilar_dosyasi)
  on.exit(unlink(kilit, recursive = TRUE), add = TRUE)
  kayit_fark_kurali(kayit)
  kayit_satir_kurali(kayit)
  mevcut <- sayilari_oku(sayilar_dosyasi)
  ayni_modul <- vapply(mevcut, function(s) identical(s$module, kayit$modul), logical(1))
  mevcut <- mevcut[!ayni_modul]
  for (a in names(kayit$sayilar)) mevcut[[a]] <- kayit$sayilar[[a]]
  if (length(mevcut) > 0) mevcut <- mevcut[order(names(mevcut))]
  gecici <- paste0(sayilar_dosyasi, ".yaziliyor")
  jsonlite::write_json(if (length(mevcut) == 0) structure(list(), names = character(0)) else mevcut,
                       gecici, auto_unbox = TRUE, digits = NA, pretty = TRUE, null = "null", na = "null")
  if (!file.rename(gecici, sayilar_dosyasi)) stop("sayilar.json yazılamadı: ", sayilar_dosyasi)
  yazilan <- character(0)
  for (ad in names(kayit$tablolar)) {
    t <- kayit$tablolar[[ad]]
    klasor <- switch(t$yer, Tables = YOL$tables, Supplementary = YOL$supplementary, denetim = YOL$denetim)
    yol <- file.path(klasor, paste0(ad, ".csv"))
    data.table::fwrite(t$veri, yol, bom = FALSE)
    yazilan <- c(yazilan, yol)
  }
  invisible(list(sayilar = length(kayit$sayilar), tablolar = yazilan))
}

turetilmis_yol <- function(ad) {
  if (!grepl("^[a-z0-9_]+$", ad)) stop("Türetilmiş dosya adı küçük harf, rakam ve alt çizgi içerir: ", ad)
  file.path(YOL$turetilmis, paste0(ad, ".parquet"))
}

kimlik_metin <- function(x) {
  if (is.character(x)) return(x)
  sonuc <- sprintf("%.0f", as.numeric(x))
  sonuc[is.na(x)] <- NA_character_
  sonuc
}

sozde_bolge <- function(x) {
  sonuc <- sprintf("S%02d", as.integer(x))
  sonuc[is.na(x)] <- NA_character_
  sonuc
}

turetilmis_yaz <- function(dt, ad) {
  yol <- turetilmis_yol(ad)
  arrow::write_parquet(data.table::as.data.table(dt), yol, compression = "zstd")
  invisible(list(ad = ad, satir = nrow(dt), sutun = ncol(dt), yol = yol))
}

turetilmis_oku <- function(ad, sutunlar = NULL) {
  yol <- turetilmis_yol(ad)
  if (!file.exists(yol)) stop("Türetilmiş dosya yok, önce okuma adımını çalıştırın: ", ad)
  tablo <- arrow::read_parquet(yol, as_data_frame = FALSE)
  if (!is.null(sutunlar)) {
    eksik <- setdiff(sutunlar, names(tablo))
    if (length(eksik) > 0) stop("Türetilmiş dosyada olmayan sütun (", ad, "): ", paste(eksik, collapse = ", "))
    tablo <- tablo[, sutunlar]
  }
  data.table::as.data.table(as.data.frame(tablo))
}

turetilmis_var <- function(ad) file.exists(turetilmis_yol(ad))

onbellek_yaz <- function(nesne, ad) {
  yol <- file.path(YOL$onbellek, paste0(ad, ".rds"))
  saveRDS(nesne, yol)
  invisible(yol)
}

onbellek_oku <- function(ad) {
  yol <- file.path(YOL$onbellek, paste0(ad, ".rds"))
  if (!file.exists(yol)) return(NULL)
  readRDS(yol)
}

akis_gizle_bayragi <- function(akis, zincirler = NULL) {
  gizle <- if ("gizle" %in% names(akis)) !is.na(akis$gizle) & akis$gizle else rep(FALSE, nrow(akis))
  zgizle <- rep(FALSE, nrow(akis))
  if (length(zincirler) > 0L) {
    z <- zincir_listesinden(akis$adim, zincirler)
    zgizle <- zincir_gizle(akis$n, z$grup, z$oncelik) & !gizle
  }
  list(gizle = gizle | zgizle, zincir = zgizle)
}

akis_kaydet <- function(akis, anket, zincirler = NULL) {
  akis <- data.table::as.data.table(akis)
  gerekli <- c("adim", "aciklama", "n", "birim")
  if (!all(gerekli %in% names(akis))) stop("akis_kaydet: sütunlar ", paste(gerekli, collapse = ", "), " olmalı.")
  data.table::fwrite(akis, file.path(YOL$onbellek, paste0("akis_", anket, ".csv")))
  bayrak <- akis_gizle_bayragi(akis, zincirler)
  gorunen <- data.table::copy(akis)
  gorunen[, n := data.table::fifelse(!is.na(n) & n == 0, "0", maske_n(n, n))]
  gorunen[bayrak$zincir, aciklama := paste0(aciklama, ZINCIR_NOTU)]
  gorunen[bayrak$gizle, n := ""]
  if ("kapi_degeri" %in% names(gorunen)) gorunen[bayrak$gizle, kapi_degeri := NA_real_]
  if ("gizle" %in% names(gorunen)) gorunen[, gizle := NULL]
  data.table::fwrite(gorunen, file.path(YOL$denetim, paste0("akis_", anket, ".csv")))
  invisible(akis)
}

akis_oku <- function(anket) {
  yol <- file.path(YOL$onbellek, paste0("akis_", anket, ".csv"))
  if (!file.exists(yol)) stop("Akış dosyası yok, önce okuma adımını çalıştırın: ", anket)
  data.table::fread(yol, encoding = "UTF-8")
}

ORTAK_DURUM <- new.env(parent = emptyenv())
ORTAK_DURUM$log_baglanti <- NULL

zaman_damgasi <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

log_yaz <- function(...) {
  cat("[", zaman_damgasi(), "] ", ..., "\n", sep = "")
  invisible(NULL)
}

log_baslat <- function(ad) {
  if (!is.null(ORTAK_DURUM$log_baglanti)) log_bitir()
  yol <- file.path(YOL$log, paste0(ad, ".log"))
  baglanti <- file(yol, open = "wt", encoding = "UTF-8")
  sink(baglanti, split = TRUE)
  ORTAK_DURUM$log_baglanti <- baglanti
  ORTAK_DURUM$log_yolu <- yol
  log_yaz("Başladı: ", ad)
  invisible(yol)
}

log_bitir <- function() {
  if (is.null(ORTAK_DURUM$log_baglanti)) return(invisible(NULL))
  log_yaz("Bitti.")
  sink()
  close(ORTAK_DURUM$log_baglanti)
  ORTAK_DURUM$log_baglanti <- NULL
  invisible(ORTAK_DURUM$log_yolu)
}

sure_kaydet <- function(adim, saniye) {
  yol <- file.path(YOL$log, "sureler.csv")
  satir <- data.table::data.table(zaman = zaman_damgasi(), adim = adim, saniye = round(saniye, 1))
  data.table::fwrite(satir, yol, append = file.exists(yol))
  invisible(satir)
}

ETIKET_ONBELLEK <- new.env(parent = emptyenv())

etiket <- function(anahtar) {
  if (is.null(ETIKET_ONBELLEK$liste)) {
    if (!file.exists(YOL$etiketler)) stop("Etiket dosyası yok: ", YOL$etiketler)
    ETIKET_ONBELLEK$liste <- jsonlite::fromJSON(YOL$etiketler, simplifyVector = FALSE)
  }
  parcalar <- strsplit(anahtar, ".", fixed = TRUE)[[1]]
  d <- ETIKET_ONBELLEK$liste
  for (p in parcalar) {
    if (is.null(d[[p]])) stop("Etiket bulunamadı: ", anahtar)
    d <- d[[p]]
  }
  d
}

ADIMLAR <- data.table::data.table(
  ad = c("gyka", "tsa", "typa", "tca", "kapi", "A", "J", "B", "C", "E", "M", "S", "K", "T", "TS"),
  dosya = c("01_oku_gyka.R", "02_oku_tsa.R", "03_oku_typa.R", "04_oku_tca.R", "05_kapi.R",
            "10_A.R", "20_J.R", "30_B.R", "40_C.R", "50_E.R", "60_M.R", "70_S.R", "80_K.R", "90_T.R", "91_TS.R"),
  giris = c("oku_gyka", "oku_tsa", "oku_typa", "oku_tca", "kapi",
            "modul_A", "modul_J", "modul_B", "modul_C", "modul_E", "modul_M", "modul_S", "modul_K", "modul_T", "modul_TS"),
  tahmin_gerekir = c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
)

ORTAK_DURUM$yuklenen <- character(0)

dosya_yukle <- function(dosya, zorla = FALSE) {
  yol <- file.path(YOL$codes_r, dosya)
  if (!file.exists(yol)) return(FALSE)
  if (zorla || !(dosya %in% ORTAK_DURUM$yuklenen)) {
    sys.source(yol, envir = globalenv(), keep.source = FALSE)
    ORTAK_DURUM$yuklenen <- union(ORTAK_DURUM$yuklenen, dosya)
  }
  TRUE
}

OKUMA_ADIMLARI <- list(
  gyka = list(ham = "gyka2025", akis = "gyka2025",
              cikti = c("ciftler_gyka2025", "yetiskinler_gyka2025", "kardesler_gyka2025")),
  tsa = list(ham = "tsa2022", akis = "tsa2022",
             cikti = c("ciftler_tsa2022", "yetiskinler_tsa2022", "kardesler_tsa2022")),
  typa = list(ham = c("typa2023_fert", "typa2023_fertlist", "typa2023_hane"), akis = "typa2023",
              cikti = c("ciftler_typa2023", "yetiskinler_typa2023")),
  tca = list(ham = c("tca2022_fert017", "tca2022_fertliste", "tca2022_hane"), akis = "tca2022",
             cikti = "kardesler_tca2022")
)

okuma_anahtari <- function(ad) {
  o <- OKUMA_ADIMLARI[[ad]]
  kod <- file.path(YOL$codes_r, c("00_ortak.R", ad_satiri(ADIMLAR, ad)$dosya))
  paste(c(HAM_VERI$md5[match(o$ham, HAM_VERI$ad)], unname(tools::md5sum(kod))), collapse = "|")
}

okuma_anahtar_yolu <- function(ad) file.path(YOL$onbellek, paste0("okuma_anahtari_", ad, ".txt"))

okuma_guncel <- function(ad) {
  o <- OKUMA_ADIMLARI[[ad]]
  if (is.null(o)) return(FALSE)
  yol <- okuma_anahtar_yolu(ad)
  file.exists(yol) && all(vapply(o$cikti, turetilmis_var, logical(1))) &&
    file.exists(file.path(YOL$onbellek, paste0("akis_", o$akis, ".csv"))) &&
    identical(readLines(yol, warn = FALSE)[1], okuma_anahtari(ad))
}

adim_calistir <- function(ad, zorunlu = FALSE, onbellek = FALSE) {
  satir <- ad_satiri(ADIMLAR, ad)
  if (onbellek && okuma_guncel(ad)) {
    log_yaz("Önbellekten: ", ad, " (ham veri MD5'i, okuma kodu ve ortak kod değişmedi; türetilmiş dosyalar yerinde)")
    return(invisible(NULL))
  }
  if (satir$tahmin_gerekir) dosya_yukle("06_tahmin.R")
  if (!dosya_yukle(satir$dosya, zorla = TRUE)) {
    if (zorunlu) stop("Adım dosyası yok: ", satir$dosya)
    log_yaz("Atlandı (dosya henüz yok): ", satir$dosya)
    return(invisible(NULL))
  }
  if (!exists(satir$giris, envir = globalenv(), mode = "function")) {
    stop(satir$dosya, " içinde giriş işlevi tanımlı değil: ", satir$giris, "()")
  }
  log_yaz("Adım başladı: ", ad, " (", satir$dosya, ")")
  t0 <- Sys.time()
  set.seed(TOHUM$genel)
  sonuc <- get(satir$giris, envir = globalenv())()
  if (inherits(sonuc, "kayit")) kayit_yaz(sonuc)
  saniye <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (!is.null(OKUMA_ADIMLARI[[ad]])) writeLines(okuma_anahtari(ad), okuma_anahtar_yolu(ad))
  sure_kaydet(ad, saniye)
  log_yaz("Adım bitti: ", ad, " (", round(saniye, 1), " sn)")
  invisible(sonuc)
}

PAKETLER_ATIF <- c("data.table", "arrow", "survey", "sandwich", "lmtest", "quantreg", "survival",
                   "anthro", "anthroplus", "jsonlite")

oturum_yaz <- function() {
  writeLines(capture.output(sessionInfo()), file.path(YOL$results, "sessionInfo.txt"))
  atiflar <- c(paste0("R: ", format(citation(), style = "text")), unlist(lapply(PAKETLER_ATIF, function(p) {
    paste0(p, " ", as.character(utils::packageVersion(p)), ": ", format(citation(p), style = "text"))
  })))
  writeLines(atiflar, file.path(YOL$results, "paket_atiflari.txt"))
  invisible(TRUE)
}
