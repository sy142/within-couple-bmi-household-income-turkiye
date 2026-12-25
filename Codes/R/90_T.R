T_PYTHON <- local({
  yol <- yerel_yol("t_python", ortam = "T_PYTHON")
  if (is.na(yol)) "python3" else yol
})
T_ARACLAR <- file.path("Codes", "araclar")
T_ESLEME_DOSYASI <- file.path(YOL$denetim, "T_kaynak_eslemesi.csv")
T_XLSX <- file.path(YOL$results, "tablolar_tumu.xlsx")
T_SAYFA_GENISLIK <- 10466L

T1_SUTUNLAR <- data.table::data.table(
  kod = c("gyka_tum", "gyka_yoksun_degil", "gyka_yoksun", "tsa_tum", "typa_tum"),
  anket = c("gyka", "gyka", "gyka", "tsa", "typa"),
  grup = c("all", "not_deprived", "deprived", "all", "all"),
  veri = c("ciftler_gyka2025", "ciftler_gyka2025", "ciftler_gyka2025", "ciftler_tsa2022", "ciftler_typa2023")
)

T1_DEGISKENLER <- data.table::data.table(
  kod = c("age", "edu_1", "edu_2", "edu_3", "edu_4", "working", "labor_income", "height", "weight", "bmi", "obesity",
          "underweight", "meat_rare", "fruit_daily", "veg_daily", "self_answered"),
  tur = c("ort", "pay", "pay", "pay", "pay", "pay", "pay", "ort", "ort", "ort", "pay", "pay", "pay", "pay", "pay", "pay"),
  sutun = c("yas", "egitim4", "egitim4", "egitim4", "egitim4", "calisiyor", "emek_var", "boy_cm", "kilo_kg", "bki", "obez",
            "zayif", "et_seyrek", "meyve_hergun", "sebze_hergun", "kendisi"),
  deger = c(NA, 1, 2, 3, 4, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA),
  birim = c("years", "percent", "percent", "percent", "percent", "percent", "percent", "cm", "kg", "kg/m²", "percent",
            "percent", "percent", "percent", "percent", "percent"),
  etiket_anahtar = c("yas", "egitim_e1", "egitim_e2", "egitim_e3", "egitim_e4", "calisiyor", "emek_geliri", "boy", "kilo",
                     "bki", "obezite", "zayif", "et_seyrek", "meyve_hergun", "sebze_hergun", "kendisi_yanitladi"),
  gyka = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
  tsa = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, FALSE),
  typa = c(TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, TRUE)
)

t_etiket_sayfa <- function(...) etiket(paste(c(...), collapse = "."))

t_kanonik_alan <- function(ad) {
  k <- etiket("alan_adlari.kanonik")[[ad]]
  if (!is.null(k)) return(k)
  sonekler <- etiket("alan_adlari.sonek_kurallari")
  for (sn in names(sonekler)) {
    if (endsWith(ad, sn)) return(sonekler[[sn]])
  }
  stop("Alan adı etiket dosyasında yok: ", ad)
}

t_alan_oku <- function(girdi, kanonik) {
  adlar <- names(girdi)
  eslesen <- adlar[vapply(adlar, function(a) {
    k <- tryCatch(t_kanonik_alan(a), error = function(e) NA_character_)
    identical(k, kanonik)
  }, logical(1))]
  if (length(eslesen) != 1L) stop("Alan bulunamadı ya da birden çok eşleşti (", kanonik, "): ", paste(eslesen, collapse = ", "))
  list(ad = eslesen, deger = girdi[[eslesen]])
}

t_ciftler <- function(ad) turetilmis_oku(ad)[analiz == 1L]

t_json_oku <- function(sayilar, anahtar) {
  g <- sayilar[[anahtar]]
  if (is.null(g)) stop("sayilar.json anahtarı yok: ", anahtar)
  g
}

t1_hucre_hesapla <- function(d, es, v) {
  kol <- paste0(es, "_", v$sutun)
  if (!(kol %in% names(d))) stop("Table 1: sütun yok: ", kol)
  x <- as.numeric(d[[kol]])
  if (!is.na(v$deger)) x <- ifelse(is.na(x), NA_real_, as.numeric(x == v$deger))
  w <- d$w
  ok <- agirlik_gecerli(x, w)
  n_gecerli <- sum(ok)
  n_eksik <- if (v$sutun == "et_seyrek") sum(is.na(d[[paste0(es, "_et_sik")]])) else nrow(d) - n_gecerli
  if (v$tur == "ort") {
    return(list(deger = agirlikli_ortalama(x, w), sd = agirlikli_sd(x, w), n = n_gecerli, n_hucre = n_gecerli, n_eksik = n_eksik))
  }
  poz <- sum(ok & x == 1, na.rm = TRUE)
  list(deger = agirlikli_pay(x, w), sd = NA_real_, n = n_gecerli, n_hucre = min(poz, n_gecerli - poz), n_eksik = n_eksik)
}

t1_eksik_sinifi <- function(n) if (n == 0) "0" else if (n < MIN_N) "1-19" else "20+"

t1_maskeli <- function(h) h$n < MIN_N || (h$n_hucre >= 1 && h$n_hucre < MIN_N)

t1_metin <- function(h, v) {
  if (t1_maskeli(h)) return(MASKE_METNI)
  if (v$tur == "ort") paste0(bicim_sayi(h$deger, 1), " ", etiket("ortak.bicim.arti_eksi"), " ", bicim_sayi(h$sd, 1))
  else bicim_yuzde(h$deger, 1)
}

t1_hesapla <- function(kayit) {
  veriler <- list(ciftler_gyka2025 = t_ciftler("ciftler_gyka2025"), ciftler_tsa2022 = t_ciftler("ciftler_tsa2022"),
                  ciftler_typa2023 = t_ciftler("ciftler_typa2023"))
  yok <- etiket("ortak.bicim.yok")
  sonuc <- list()
  n_cift <- list()
  for (i in seq_len(nrow(T1_SUTUNLAR))) {
    s <- T1_SUTUNLAR[i]
    d <- veriler[[s$veri]]
    if (s$kod == "gyka_yoksun_degil") d <- d[yoksun == 0L]
    if (s$kod == "gyka_yoksun") d <- d[yoksun == 1L]
    n_denetle(nrow(d), paste("Table 1 çift sayısı", s$kod))
    n_cift[[s$kod]] <- nrow(d)
    sayi_ekle(kayit, paste("T1", s$anket, s$grup, "n_couples", sep = "."), nrow(d), basamak = 0, birim = "couples", n = nrow(d))
    for (es in c("k", "e")) {
      es_adi <- c(k = "wife", e = "husband")[[es]]
      for (j in seq_len(nrow(T1_DEGISKENLER))) {
        v <- T1_DEGISKENLER[j]
        kullanilabilir <- v[[s$anket]]
        anahtar <- paste("T1", s$anket, s$grup, es_adi, v$kod, sep = ".")
        if (!kullanilabilir) {
          if (paste0(es, "_", v$sutun) %in% names(d)) stop("Table 1: ankette bulunmayan olarak işaretli değişken veride var: ", anahtar)
          sonuc[[length(sonuc) + 1L]] <- data.table::data.table(sutun = s$kod, kisi = es_adi, degisken = v$kod, metin = yok, anahtar = NA_character_,
                                                               alan = NA_character_, eksik_sinifi = NA_character_)
          next
        }
        h <- t1_hucre_hesapla(d, es, v)
        metin <- t1_metin(h, v)
        if (v$tur == "ort") {
          sayi_ekle(kayit, paste0(anahtar, ".mean"), h$deger, basamak = 1, birim = v$birim, n = h$n)
          sayi_ekle(kayit, paste0(anahtar, ".sd"), h$sd, basamak = 1, birim = v$birim, n = h$n)
          alan <- "mean;sd"
        } else {
          n_mask <- if (h$n_hucre == 0) h$n else h$n_hucre
          sayi_ekle(kayit, paste0(anahtar, ".share"), h$deger, basamak = 1, birim = "percent", n = pay_n_alani(c(n_mask, h$n)),
                    yuzde = TRUE)
          alan <- "share"
        }
        sonuc[[length(sonuc) + 1L]] <- data.table::data.table(sutun = s$kod, kisi = es_adi, degisken = v$kod, metin = metin,
                                                             anahtar = anahtar, alan = alan, eksik_sinifi = t1_eksik_sinifi(h$n_eksik))
      }
    }
  }
  g <- veriler$ciftler_gyka2025
  evet <- as.integer(!is.na(g$resmi_nikah) & g$resmi_nikah == 1L)
  if (min(sum(evet), nrow(g) - sum(evet)) < MIN_N) {
    suppressWarnings(sayi_ekle(kayit, "T1.gyka.formal_marriage_share", NA, n = 0))
  } else {
    sayi_ekle(kayit, "T1.gyka.formal_marriage_share", sum(g$w * evet) / sum(g$w), basamak = 1, yuzde = TRUE)
  }
  list(hucreler = data.table::rbindlist(sonuc), n_cift = n_cift)
}

t1_json_degeri <- function(kayit, anahtar, alan) {
  if (alan == "mean;sd") {
    paste0(kayit$sayilar[[paste0(anahtar, ".mean")]]$rounded, " ", etiket("ortak.bicim.arti_eksi"), " ",
           kayit$sayilar[[paste0(anahtar, ".sd")]]$rounded)
  } else {
    paste0(kayit$sayilar[[paste0(anahtar, ".share")]]$rounded)
  }
}

t1_tablo_kur <- function(kayit) {
  h <- t1_hesapla(kayit)
  hu <- h$hucreler
  sut_kod <- T1_SUTUNLAR$kod
  sut_ad <- unname(vapply(sut_kod, function(k) etiket(paste0("tablolar.T1.sutunlar.", k)), character(1)))
  ust <- c(etiket("tablolar.T1.ust_baslik.gyka"), etiket("tablolar.T1.ust_baslik.tsa"), etiket("tablolar.T1.ust_baslik.typa"))
  sut_csv <- c(etiket("tablolar.T1.sutunlar.ozellik"),
               paste0(c(rep(ust[1], 3), ust[2], ust[3]), ": ", sut_ad))
  satir_etiketi <- function(a) etiket(paste0("tablolar.T1.satirlar.", a))
  bolum_etiketi <- function(a) etiket(paste0("tablolar.T1.bolumler.", a))
  satirlar <- list()
  ekle <- function(etiket_metni, tur, girinti, degerler, es = NA_character_, degisken = NA_character_) {
    satirlar[[length(satirlar) + 1L]] <<- list(etiket = etiket_metni, tur = tur, girinti = girinti, degerler = degerler,
                                              es = es, degisken = degisken)
  }
  bos <- rep("", length(sut_kod))
  ekle(bolum_etiketi("cift_sayisi"), "veri", 0L, unname(vapply(sut_kod, function(k) bicim_n(h$n_cift[[k]]), character(1))))
  for (es in c("wife", "husband")) {
    ekle(bolum_etiketi(c(wife = "kadin", husband = "koca")[[es]]), "bolum", 0L, bos)
    deger_al <- function(dk) unname(vapply(sut_kod, function(k) hu[sutun == k & kisi == es & degisken == dk, metin], character(1)))
    ekle(satir_etiketi("yas"), "veri", 0L, deger_al("age"), es, "age")
    ekle(satir_etiketi("egitim"), "grup", 0L, bos)
    for (e in 1:4) ekle(satir_etiketi(paste0("egitim_e", e)), "alt", 1L, deger_al(paste0("edu_", e)), es, paste0("edu_", e))
    ekle(satir_etiketi("calisiyor"), "veri", 0L, deger_al("working"), es, "working")
    ekle(satir_etiketi("emek_geliri"), "veri", 0L, deger_al("labor_income"), es, "labor_income")
    ekle(satir_etiketi("boy"), "veri", 0L, deger_al("height"), es, "height")
    ekle(satir_etiketi("kilo"), "veri", 0L, deger_al("weight"), es, "weight")
    ekle(satir_etiketi("bki"), "veri", 0L, deger_al("bmi"), es, "bmi")
    ekle(satir_etiketi("obezite"), "veri", 0L, deger_al("obesity"), es, "obesity")
    ekle(satir_etiketi("zayif"), "veri", 0L, deger_al("underweight"), es, "underweight")
    ekle(satir_etiketi("besin_sikligi"), "grup", 0L, bos)
    ekle(satir_etiketi("et_seyrek"), "alt", 1L, deger_al("meat_rare"), es, "meat_rare")
    ekle(satir_etiketi("meyve_hergun"), "alt", 1L, deger_al("fruit_daily"), es, "fruit_daily")
    ekle(satir_etiketi("sebze_hergun"), "alt", 1L, deger_al("veg_daily"), es, "veg_daily")
    ekle(satir_etiketi("kendisi_yanitladi"), "veri", 0L, deger_al("self_answered"), es, "self_answered")
  }
  govde <- data.table::rbindlist(lapply(satirlar, function(s) {
    d <- data.table::as.data.table(as.list(c(s$etiket, unname(s$degerler))))
    data.table::setnames(d, sut_csv)
    d
  }))
  eslesme <- data.table::rbindlist(lapply(seq_along(satirlar), function(i) {
    s <- satirlar[[i]]
    if (is.na(s$degisken)) {
      if (s$tur == "veri") {
        return(data.table::data.table(tablo = "Table1", satir = s$etiket, sutun = sut_csv[-1], hucre = unname(s$degerler),
                                      sayilar_anahtari = paste("T1", T1_SUTUNLAR$anket, T1_SUTUNLAR$grup, "n_couples", sep = "."),
                                      alan = "value", json_degeri = vapply(seq_along(sut_kod), function(q) kayit$sayilar[[paste("T1", T1_SUTUNLAR$anket[q], T1_SUTUNLAR$grup[q], "n_couples", sep = ".")]]$rounded, character(1))))
      }
      return(NULL)
    }
    r <- hu[kisi == s$es & degisken == s$degisken]
    r <- r[match(sut_kod, sutun)]
    tam_anahtar <- ifelse(is.na(r$anahtar), NA_character_,
                          ifelse(r$alan == "mean;sd", paste0(r$anahtar, ".mean;", r$anahtar, ".sd"), paste0(r$anahtar, ".share")))
    tam_alan <- ifelse(is.na(r$anahtar), NA_character_, ifelse(r$alan == "mean;sd", "rounded;rounded", "rounded"))
    data.table::data.table(tablo = "Table1", satir = paste(c(wife = "Wives", husband = "Husbands")[[s$es]], s$etiket, sep = " | "),
                           sutun = sut_csv[-1], hucre = r$metin, sayilar_anahtari = tam_anahtar, alan = tam_alan,
                           json_degeri = vapply(seq_len(nrow(r)), function(q) {
                             if (is.na(r$anahtar[q])) NA_character_ else t1_json_degeri(kayit, r$anahtar[q], r$alan[q])
                           }, character(1)))
  }), fill = TRUE)
  uyusmayan <- eslesme[!is.na(json_degeri) & hucre != json_degeri]
  if (nrow(uyusmayan) > 0L) stop("Table 1: hücre metni ile sayilar.json yuvarlanmış değeri uyuşmuyor (", nrow(uyusmayan), " hücre).")
  dip <- etiket("tablolar.T1.dipnotlar")
  ortak <- etiket("tablolar.ortak")
  eksik <- hu[!is.na(eksik_sinifi), list(column = sutun, spouse = kisi, variable = degisken, missing_class = eksik_sinifi)]
  tablo_ekle(kayit, "T1_missing_classes", eksik, "denetim")
  deger_notu <- if (all(eksik$missing_class == "0")) dip$deger_eksiksiz else dip$deger
  nikah <- kayit$sayilar[["T1.gyka.formal_marriage_share"]]
  nikah_notu <- if (is.null(nikah) || identical(nikah$rounded, MASKE_METNI)) NULL else gsub("{{V:T1.gyka.formal_marriage_share}}", nikah$rounded, dip$nikah, fixed = TRUE)
  dipnotlar <- c(dip$ornek, nikah_notu, deger_notu, dip$yas, ortak$boy_kilo_dipnot, ortak$gyka_yanitlayan_dipnot, ortak$agirlik_dipnot,
                 ortak$ogun_dipnot, dip$karsilastirilamaz, dip$besin, if (any(hu$metin == MASKE_METNI)) ortak$n_kucuk_dipnot, ortak$yok_dipnot)
  ust_baslik <- list(list(metin = "", span = 1L), list(metin = ust[1], span = 3L), list(metin = ust[2], span = 1L),
                     list(metin = ust[3], span = 1L))
  yapi <- list(
    id = "Table1", sira = 1L, sayfa = "Table 1", konu = "main",
    baslik = etiket("tablolar.T1.baslik"),
    ust_baslik = ust_baslik,
    alt_baslik = c(etiket("tablolar.T1.sutunlar.ozellik"), unname(sut_ad)),
    genislikler = c(3300L, 1433L, 1433L, 1433L, 1433L, 1433L),
    hiza = c("left", rep("center", 5)),
    satir_turleri = vapply(satirlar, function(s) s$tur, character(1)),
    girintiler = vapply(satirlar, function(s) s$girinti, integer(1)),
    dipnotlar = dipnotlar,
    csv = file.path(YOL$tables, "Table1.csv")
  )
  list(govde = govde, yapi = yapi, eslesme = eslesme)
}

T2_SATIRLAR <- data.table::data.table(
  kod = c("birincil", "model2", "model3", "tsa", "typa", "gyka50", "ogun"),
  onek = c("A0.primary", "A0.model2", "A0.model3", "A1.tsa", "A1.typa", "A1.gyka50", NA),
  kadin = c("A0.primary.wife", "A0.model2.wife", "A0.model3.wife", "A1.tsa.wife", "A1.typa.wife", "A1.gyka50.wife", "B0.delta_wife"),
  koca = c("A0.primary.husband", "A0.model2.husband", "A0.model3.husband", "A1.tsa.husband", "A1.typa.husband",
           "A1.gyka50.husband", "B0.delta_husband"),
  fark = c("A0.primary.difference", "A0.model2.difference", "A0.model3.difference", "A1.tsa.difference", "A1.typa.difference",
           "A1.gyka50.difference", "B0.delta"),
  n_cift = c("A0.primary.n_couples", "A0.model2.n_couples", "A0.model3.n_couples", "A1.tsa.n_couples", "A1.typa.n_couples",
             "A1.gyka50.n_couples", "B0.n_couples"),
  n_hane = c("A0.primary.n_households", "A0.model2.n_households", "A0.model3.n_households", "A1.tsa.n_households",
             "A1.typa.n_households", "A1.gyka50.n_households", "B0.n_households")
)

t2_tahmin_metni <- function(g) {
  bicim_tahmin(g$estimate, g$lower, g$upper, basamak = 2)
}

t2_tablo_kur <- function(sayilar) {
  ci_etiketi <- etiket("ortak.araliklar.ci_hane")
  sutun_adlari <- c(etiket("tablolar.T2.sutunlar.model"), etiket("tablolar.T2.sutunlar.cift"), etiket("tablolar.T2.sutunlar.hane"),
                    etiket("tablolar.T2.sutunlar.kadin"), etiket("tablolar.T2.sutunlar.koca"), etiket("tablolar.T2.sutunlar.fark"))
  satir_ad <- function(a) etiket(paste0("tablolar.T2.satirlar.", a))
  satirlar <- list()
  eslesme <- list()
  esle <- function(satir, sutun, hucre, anahtar, alan, json_degeri) {
    eslesme[[length(eslesme) + 1L]] <<- data.table::data.table(tablo = "Table2", satir = satir, sutun = sutun, hucre = hucre,
                                                              sayilar_anahtari = anahtar, alan = alan, json_degeri = json_degeri)
  }
  ekle <- function(etiket_metni, tur, girinti, degerler) {
    satirlar[[length(satirlar) + 1L]] <<- list(etiket = etiket_metni, tur = tur, girinti = girinti, degerler = degerler)
  }
  es_kolonlari <- c(kadin = 4L, koca = 5L, fark = 6L)
  for (i in seq_len(nrow(T2_SATIRLAR))) {
    s <- T2_SATIRLAR[i]
    ad <- satir_ad(s$kod)
    anahtarlar <- c(kadin = s$kadin, koca = s$koca, fark = s$fark)
    girdi <- lapply(anahtarlar, function(a) t_json_oku(sayilar, a))
    for (q in names(girdi)) {
      if (!identical(girdi[[q]]$interval_type, ci_etiketi)) stop("Table 2: aralık türü hane kümeli CI değil: ", anahtarlar[[q]])
      if (!identical(girdi[[q]]$unit, "kg/m²")) stop("Table 2: birim kg/m² değil: ", anahtarlar[[q]])
    }
    n_cift <- t_json_oku(sayilar, s$n_cift)
    n_hane <- t_json_oku(sayilar, s$n_hane)
    cift_metni <- bicim_n(n_cift$value)
    hane_metni <- bicim_n(n_hane$value)
    if (!identical(cift_metni, n_cift$rounded) || !identical(hane_metni, n_hane$rounded)) {
      stop("Table 2: çift ya da hane sayısının yuvarlanmış metni sayilar.json ile aynı değil: ", s$kod)
    }
    est <- vapply(girdi, t2_tahmin_metni, character(1))
    for (q in names(girdi)) {
      js <- sub("^\\+", "", girdi[[q]]$rounded)
      if (!identical(est[[q]], js)) stop("Table 2: tahmin metni sayilar.json yuvarlanmış değerinden farklı: ", anahtarlar[[q]])
    }
    if (s$kod %in% c("birincil", "ogun")) {
      ekle(satir_ad(if (s$kod == "birincil") "grup_gelir" else "grup_ogun"), "bolum", 0L, rep("", 5L))
    }
    ekle(ad, "veri", 0L, c(cift_metni, hane_metni, unname(est)))
    esle(ad, sutun_adlari[2], cift_metni, s$n_cift, "value", n_cift$rounded)
    esle(ad, sutun_adlari[3], hane_metni, s$n_hane, "value", n_hane$rounded)
    for (q in names(girdi)) {
      esle(ad, sutun_adlari[es_kolonlari[[q]]], est[[q]], anahtarlar[[q]], "estimate;lower;upper", girdi[[q]]$rounded)
    }
  }
  govde <- data.table::rbindlist(lapply(satirlar, function(s) {
    d <- data.table::as.data.table(as.list(c(s$etiket, unname(s$degerler))))
    data.table::setnames(d, c("Model and sample", "Couples, n", "Households, n", "Wives", "Husbands",
                              "Within-couple difference (wife minus husband)"))
    d
  }))
  dip <- etiket("tablolar.T2.dipnotlar")
  ortak <- etiket("tablolar.ortak")
  yapi <- list(
    id = "Table2", sira = 2L, sayfa = "Table 2", konu = "main",
    baslik = etiket("tablolar.T2.baslik"),
    ust_baslik = list(list(metin = "", span = 3L), list(metin = etiket("tablolar.T2.sutunlar.tahmin_ust"), span = 3L)),
    alt_baslik = sutun_adlari,
    genislikler = c(2366L, 1050L, 1350L, 1900L, 1900L, 1900L),
    hiza = c("left", rep("center", 5)),
    satir_turleri = vapply(satirlar, function(s) s$tur, character(1)),
    girintiler = vapply(satirlar, function(s) s$girinti, integer(1)),
    dipnotlar = c(dip$kisaltma, dip$model, dip$ogun, dip$aralik),
    csv = file.path(YOL$tables, "Table2.csv")
  )
  list(govde = govde, yapi = yapi, eslesme = data.table::rbindlist(eslesme))
}

t_csv_yaz <- function(govde, yapi) {
  data.table::fwrite(govde, yapi$csv, bom = FALSE)
  yapi_yolu <- sub("\\.csv$", "_yapi.json", yapi$csv)
  jsonlite::write_json(yapi, yapi_yolu, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  invisible(yapi_yolu)
}

t_tablo_xlsx <- function(yol = T_XLSX) {
  yollar <- c(Sys.glob(file.path(YOL$tables, "*_yapi.json")), Sys.glob(file.path(YOL$supplementary, "*_yapi.json")),
             Sys.glob(file.path(YOL$supplementary, "formatted", "*_yapi.json")))
  if (length(yollar) == 0L) stop("Hiç tablo yapı dosyası yok.")
  yapilar <- lapply(yollar, function(y) jsonlite::fromJSON(y, simplifyVector = FALSE))
  sira <- vapply(yapilar, function(y) as.numeric(y$sira), numeric(1))
  yapilar <- yapilar[order(sira)]
  sayfalar <- list()
  for (y in yapilar) {
    govde <- data.table::fread(y$csv, colClasses = "character", na.strings = NULL, encoding = "UTF-8", header = TRUE)
    nk <- ncol(govde)
    satir <- function(v) {
      v <- as.character(unlist(v))
      c(v, rep("", nk - length(v)))
    }
    ust <- unlist(lapply(y$ust_baslik, function(u) c(u$metin, rep("", as.integer(u$span) - 1L))))
    parcalar <- list(satir(y$baslik), satir(character(0)), satir(ust), satir(unlist(y$alt_baslik)))
    for (i in seq_len(nrow(govde))) parcalar[[length(parcalar) + 1L]] <- satir(unlist(govde[i]))
    parcalar[[length(parcalar) + 1L]] <- satir(character(0))
    for (d in y$dipnotlar) parcalar[[length(parcalar) + 1L]] <- satir(d)
    m <- do.call(rbind, parcalar)
    df <- as.data.frame(m, stringsAsFactors = FALSE)
    names(df) <- paste0("V", seq_len(nk))
    df[1, 1] <- paste0(y$sayfa, ". ", y$baslik)
    sayfalar[[y$sayfa]] <- df
  }
  writexl::write_xlsx(sayfalar, yol, col_names = FALSE)
  invisible(yol)
}

t_python_calistir <- function(argumanlar) {
  cikti <- suppressWarnings(system2(T_PYTHON, argumanlar, stdout = TRUE, stderr = TRUE))
  durum <- attr(cikti, "status")
  for (satir in cikti) cat(satir, "\n", sep = "")
  if (!is.null(durum) && durum != 0L) stop("Python adımı hata verdi (", durum, "): ", paste(argumanlar, collapse = " "))
  invisible(cikti)
}

T_SABLON <- "Article.docx"

t_docx_kurulur <- function() {
  if (identical(Sys.getenv("T_DOCX", unset = "1"), "0")) {
    log_yaz("UYARI: T_DOCX=0: .docx kurulumu ve Word hattı atlandı; csv ve xlsx yazıldı.")
    return(FALSE)
  }
  if (!file.exists(T_SABLON)) {
    log_yaz("UYARI: Word sayfa şablonu yok (", T_SABLON, "): .docx kurulumu ve Word hattı atlandı; csv ve xlsx yazıldı.")
    return(FALSE)
  }
  TRUE
}

t_word_hatti <- function(yapi_yollari) {
  docx <- sub("_yapi\\.json$", ".docx", yapi_yollari)
  if (!t_docx_kurulur()) return(invisible(character(0)))
  t_python_calistir(c(file.path(T_ARACLAR, "tablo_docx.py"), yapi_yollari))
  if (identical(Sys.getenv("T_WORD", unset = "1"), "0")) {
    log_yaz("T_WORD=0: Word kaydı ve iz temizliği atlandı (belgeler yalnız üretildi).")
    return(invisible(docx))
  }
  t_python_calistir(c(file.path(T_ARACLAR, "word_hatti.py"), docx))
  invisible(docx)
}

modul_T <- function() {
  t_bas <- Sys.time()
  kayit <- yeni_kayit("T")
  sayilar <- sayilari_oku()
  if (length(sayilar) == 0L) stop("Modül T önce A, B ve diğer modüllerin sayilar.json çıktısına ihtiyaç duyar.")

  t1 <- t1_tablo_kur(kayit)
  for (k in list(c("ciftler_gyka2025", "A0.primary.n_couples"), c("ciftler_tsa2022", "A1.tsa.n_couples"), c("ciftler_typa2023", "A1.typa.n_couples"))) {
    beklenen <- t_json_oku(sayilar, k[2])$value
    bulunan <- nrow(t_ciftler(k[1]))
    if (bulunan != beklenen) stop("Table 1 örneklemi modül çıktısıyla aynı değil: ", k[1], " ", bulunan, " ", beklenen)
  }
  if (kayit$sayilar[["T1.gyka.deprived.n_couples"]]$value != t_json_oku(sayilar, "B0.n_deprived_couples")$value) {
    stop("Table 1: öğün yoksunu çift sayısı B0 ile aynı değil.")
  }
  t2 <- t2_tablo_kur(sayilar)

  yapi1 <- t_csv_yaz(t1$govde, t1$yapi)
  yapi2 <- t_csv_yaz(t2$govde, t2$yapi)
  tablo_ekle(kayit, "Table1", t1$govde, "Tables")
  tablo_ekle(kayit, "Table2", t2$govde, "Tables")

  eslesme <- data.table::rbindlist(list(t2$eslesme, t1$eslesme), fill = TRUE)
  data.table::setnames(eslesme, c("tablo", "satir", "sutun", "hucre", "sayilar_anahtari", "alan", "json_degeri"),
                       c("table", "row", "column", "cell_text", "sayilar_key", "field", "sayilar_rounded"))
  data.table::fwrite(eslesme, T_ESLEME_DOSYASI, bom = FALSE)
  log_yaz("Eşleme dosyası: ", nrow(eslesme), " hücre -> ", T_ESLEME_DOSYASI)

  t_tablo_xlsx()
  log_yaz("tablolar_tumu.xlsx yazıldı.")

  sure_tablo <- as.numeric(difftime(Sys.time(), t_bas, units = "secs"))
  t_word_hatti(c(yapi1, yapi2))
  sure_word <- as.numeric(difftime(Sys.time(), t_bas, units = "secs")) - sure_tablo
  t_bicim_tara <- file.path(YOL$denetim_kod, "T_bicim_tara.py")
  if (file.exists(t_bicim_tara)) {
    t_python_calistir(t_bicim_tara)
  } else {
    log_yaz("Biçim taraması atlandı: ", t_bicim_tara, " yok.")
  }
  sure_kaydet("T_tablolar", sure_tablo)
  sure_kaydet("T_word", sure_word)
  log_yaz("Modül T tamam: ", length(kayit$sayilar), " sayı, ", length(kayit$tablolar), " tablo, ", round(sure_tablo, 1),
          " sn tablolar, ", round(sure_word, 1), " sn Word hattı")
  kayit
}
