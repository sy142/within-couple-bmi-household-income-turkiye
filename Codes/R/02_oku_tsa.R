TSA_ANKET <- "TSA 2022"
TSA_AD <- "tsa2022"

TSA_SOZLUK_YOLU <- function() {
  yol <- yerel_yol("tsa_sozluk", ortam = "TSA_SOZLUK")
  if (is.na(yol)) "" else yol
}

TSA_SUTUNLAR <- c("hane", "FERTNO", "FERTFAKTOR", "CINSIYET", "YAS", "YAKINLIK", "EGITIM", "FERTNO_ES",
                  "FERTNO_ANNE", "FERTNO_BABA", "MEDENI_DURUM", "CALISMA_DURUM", "HANEHALKI_TIP",
                  "HANE_GELIR_GRUP", "BOY", "KILO", "GUNLUK_FAALIYETDURUM", "SPOR_GUN", "MEYVE_YEMESIKLIK",
                  "MEYVE_PORSIYON", "SEBZE_SALATA_YEMESIKLIK", "SEBZE_SALATA_PORSIYON", "MEYVE_SEBZE_SUYU",
                  "LIMONATA_KOLA", "TUTUN_KULLANIM_DURUM", "IBBS1_SOZDE", "IBBS2_SOZDE")

TSA_KOD <- list(
  erkek = 1L, kadin = 2L,
  evli = 2L, hic_evlenmedi = 1L, bosandi = 3L, esi_oldu = 4L,
  uye_degil = 99L,
  egitim4 = list(`1` = c(6L, 1L, 2L), `2` = c(31L, 32L, 33L), `3` = 4L, `4` = c(511L, 512L, 52L, 53L)),
  egitim_bilinmeyen = 99L,
  calisiyor = c(11L, 12L, 13L),
  efor_oturarak = 1L, efor_bedensel = c(2L, 3L),
  tutun_hergun = 1L,
  siklik_kodlari = c(7L, 3L, 4L, 5L, 6L),
  siklik_sira = c(`6` = 0L, `5` = 1L, `4` = 2L, `3` = 3L, `7` = 4L),
  siklik_hergun = 7L,
  boszaman_hic = 0L
)

TSA_GELIR_BANTLARI <- data.table::data.table(
  bant = 1:20,
  alt = c(0, 1647, 2213, 2571, 2884, 3173, 3473, 3775, 4112, 4463, 4853, 5269, 5714, 6200, 6795, 7511, 8373,
          9540, 11357, 14813),
  ust = c(1646, 2212, 2570, 2883, 3172, 3472, 3774, 4111, 4462, 4852, 5268, 5713, 6199, 6794, 7510, 8372, 9539,
          11356, 14812, NA)
)
TSA_GELIR_BANTLARI[, orta := ifelse(is.na(ust), 1.25 * alt, (alt + ust) / 2)]

TSA_ARANAN_DEGISKENLER <- c("VEKIL", "CEVAP", "YANIT", "GORUSME", "GORUSULEN", "TELEFON", "YUZYUZE", "CATI",
                            "CAPI", "GEBE", "HAMILE", "DOGUM_SON", "EMZIR")

tsa_sayi <- function(x) {
  x <- trimws(as.character(x))
  x[x == ""] <- NA_character_
  suppressWarnings(as.numeric(x))
}

tsa_ham_oku <- function() {
  yol <- ham_yol(TSA_AD)
  t0 <- Sys.time()
  baslik <- names(data.table::fread(yol, sep = ";", nrows = 0L, encoding = "UTF-8"))
  ham <- data.table::fread(yol, sep = ";", select = TSA_SUTUNLAR, colClasses = "character", encoding = "UTF-8",
                           na.strings = NULL, showProgress = FALSE)
  okuma_sn <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  nitelik <- data.table::data.table(
    degisken = c("BOY", "KILO", "FERTFAKTOR"),
    bos = vapply(c("BOY", "KILO", "FERTFAKTOR"), function(v) sum(trimws(ham[[v]]) == ""), numeric(1)),
    virgullu = vapply(c("BOY", "KILO", "FERTFAKTOR"), function(v) sum(grepl(",", ham[[v]], fixed = TRUE)), numeric(1)),
    noktali = vapply(c("BOY", "KILO", "FERTFAKTOR"), function(v) sum(grepl(".", ham[[v]], fixed = TRUE)), numeric(1)),
    tamsayi = vapply(c("BOY", "KILO", "FERTFAKTOR"), function(v) sum(grepl("^[0-9]+$", trimws(ham[[v]]))), numeric(1))
  )
  if (any(nitelik$virgullu > 0)) stop("TSA: BOY, KILO ya da FERTFAKTOR içinde virgüllü değer var, ondalık ayırıcı yeniden denetlenmeli.")
  aranan <- baslik[grepl(paste(TSA_ARANAN_DEGISKENLER, collapse = "|"), toupper(baslik))]
  list(ham = ham, satir = nrow(ham), sutun = length(baslik), okuma_sn = okuma_sn, md5 = md5_hesapla(yol),
       ondalik = nitelik, aranan = aranan, baslik = baslik)
}

tsa_kmap_oku <- function(yol = TSA_SOZLUK_YOLU()) {
  if (!file.exists(yol)) return(NULL)
  satirlar <- readLines(yol, encoding = "UTF-8", warn = FALSE)
  satirlar <- satirlar[grepl("^kmap\\[\\[\"", satirlar)]
  ifadeler <- lapply(satirlar, function(s) parse(text = s, keep.source = FALSE)[[1]])
  sonuc <- lapply(ifadeler, function(e) {
    ad <- as.character(e[[2]][[3]])
    liste <- e[[3]]
    kodlar <- vapply(as.list(liste[[2]])[-1], as.character, character(1))
    etiketler <- vapply(as.list(liste[[3]])[-1], as.character, character(1))
    data.table::data.table(degisken = ad, kod = kodlar, kmap_etiket = etiketler)
  })
  data.table::rbindlist(sonuc)
}

tsa_kod_dogrula <- function(ham) {
  kmap <- tsa_kmap_oku()
  yas <- tsa_sayi(ham$YAS)
  denetlenen <- c("CINSIYET", "MEDENI_DURUM", "EGITIM", "CALISMA_DURUM", "YAKINLIK", "HANE_GELIR_GRUP",
                  "MEYVE_YEMESIKLIK", "SEBZE_SALATA_YEMESIKLIK", "MEYVE_SEBZE_SUYU", "LIMONATA_KOLA",
                  "TUTUN_KULLANIM_DURUM", "GUNLUK_FAALIYETDURUM", "HANEHALKI_TIP")
  kullanim <- list(
    CINSIYET = c(`1` = "erkek (e_)", `2` = "kadın (k_)"),
    MEDENI_DURUM = c(`1` = "grup 2", `2` = "evli; FERTNO_ES dolu değilse grup 4", `3` = "grup 3", `4` = "grup 3"),
    EGITIM = c(`6` = "egitim4 = 1", `1` = "egitim4 = 1", `2` = "egitim4 = 1", `31` = "egitim4 = 2", `32` = "egitim4 = 2",
               `33` = "egitim4 = 2", `4` = "egitim4 = 3", `511` = "egitim4 = 4", `512` = "egitim4 = 4",
               `52` = "egitim4 = 4", `53` = "egitim4 = 4", `99` = "NA"),
    CALISMA_DURUM = c(`11` = "calisiyor = 1", `12` = "calisiyor = 1", `13` = "calisiyor = 1"),
    MEYVE_YEMESIKLIK = c(`7` = "sik = 4, hergun = 1", `3` = "sik = 3", `4` = "sik = 2", `5` = "sik = 1", `6` = "sik = 0"),
    SEBZE_SALATA_YEMESIKLIK = c(`7` = "sik = 4, hergun = 1", `3` = "sik = 3", `4` = "sik = 2", `5` = "sik = 1", `6` = "sik = 0"),
    MEYVE_SEBZE_SUYU = c(`7` = "sik = 4", `3` = "sik = 3", `4` = "sik = 2", `5` = "sik = 1", `6` = "sik = 0"),
    LIMONATA_KOLA = c(`7` = "sik = 4", `3` = "sik = 3", `4` = "sik = 2", `5` = "sik = 1", `6` = "sik = 0"),
    TUTUN_KULLANIM_DURUM = c(`1` = "tutun_gunluk = 1", `2` = "tutun_gunluk = 0", `3` = "tutun_gunluk = 0", `4` = "tutun_gunluk = 0"),
    GUNLUK_FAALIYETDURUM = c(`1` = "efor3 = 2 (çalışıyorsa)", `2` = "efor3 = 3 (çalışıyorsa)", `3` = "efor3 = 3 (çalışıyorsa)")
  )
  tablolar <- lapply(denetlenen, function(v) {
    x <- trimws(ham[[v]][!is.na(yas) & yas >= 15])
    t <- data.table::data.table(kod = ifelse(x == "", "(boş)", x))[, list(n_15ustu = .N), by = kod]
    t[, degisken := v]
    t
  })
  sonuc <- data.table::rbindlist(tablolar, use.names = TRUE)
  if (!is.null(kmap)) {
    sonuc <- merge(sonuc, kmap, by = c("degisken", "kod"), all.x = TRUE)
  } else {
    sonuc[, kmap_etiket := NA_character_]
  }
  sonuc[, kmap_var := !is.na(kmap_etiket) | kod == "(boş)"]
  sonuc[, kullanim := vapply(seq_len(.N), function(i) {
    k <- kullanim[[degisken[i]]]
    if (is.null(k) || is.na(k[kod[i]])) "" else unname(k[kod[i]])
  }, character(1))]
  eksik_kod <- if (is.null(kmap)) character(0) else {
    tanimli <- unique(kmap[degisken %in% denetlenen, list(degisken, kod)])
    gozlenen <- unique(sonuc[, list(degisken, kod)])
    tanimli[!gozlenen, on = c("degisken", "kod")][, paste(degisken, kod)]
  }
  eslesme_hatasi <- character(0)
  if (!is.null(kmap)) {
    for (v in names(kullanim)) {
      kodlar <- names(kullanim[[v]])
      yok <- setdiff(kodlar, kmap[degisken == v, kod])
      if (length(yok) > 0) eslesme_hatasi <- c(eslesme_hatasi, paste(v, yok))
    }
  }
  sonuc[, n_15ustu_gorunen := maske_n(n_15ustu, n_15ustu)]
  data.table::setcolorder(sonuc, c("degisken", "kod", "kmap_etiket", "kmap_var", "n_15ustu", "n_15ustu_gorunen", "kullanim"))
  data.table::setorder(sonuc, degisken, kod)
  list(tablo = sonuc, kmap_bulundu = !is.null(kmap), kmap = kmap,
       kmap_disi = sonuc[kmap_var == FALSE, paste(degisken, kod)], gozlenmeyen = eksik_kod,
       eslesme_hatasi = eslesme_hatasi)
}

tsa_bant_dogrula <- function(kmap) {
  if (is.null(kmap)) return(NA)
  etiket <- kmap[degisken == "HANE_GELIR_GRUP"][order(as.integer(kod))]
  sayilar <- regmatches(etiket$kmap_etiket, gregexpr("[0-9]+", etiket$kmap_etiket))
  alt <- vapply(sayilar, function(s) as.numeric(s[1]), numeric(1))
  ust <- vapply(sayilar, function(s) if (length(s) >= 2) as.numeric(s[2]) else NA_real_, numeric(1))
  isTRUE(all.equal(alt, TSA_GELIR_BANTLARI$alt)) && isTRUE(all.equal(ust, TSA_GELIR_BANTLARI$ust))
}

tsa_siklik_sira <- function(kod) unname(TSA_KOD$siklik_sira[as.character(kod)])

tsa_kisi_kur <- function(ham) {
  k <- data.table::data.table(
    hane = tsa_sayi(ham$hane), fert = as.integer(tsa_sayi(ham$FERTNO)), w = tsa_sayi(ham$FERTFAKTOR),
    cinsiyet = as.integer(tsa_sayi(ham$CINSIYET)), yas = tsa_sayi(ham$YAS), yakinlik = as.integer(tsa_sayi(ham$YAKINLIK)),
    egitim_kod = as.integer(tsa_sayi(ham$EGITIM)), es_no = as.integer(tsa_sayi(ham$FERTNO_ES)),
    anne_no = as.integer(tsa_sayi(ham$FERTNO_ANNE)), baba_no = as.integer(tsa_sayi(ham$FERTNO_BABA)),
    medeni = as.integer(tsa_sayi(ham$MEDENI_DURUM)), calisma_kod = as.integer(tsa_sayi(ham$CALISMA_DURUM)),
    hane_tipi_kod = as.integer(tsa_sayi(ham$HANEHALKI_TIP)), gelir_bant = as.integer(tsa_sayi(ham$HANE_GELIR_GRUP)),
    boy_cm = tsa_sayi(ham$BOY), kilo_kg = tsa_sayi(ham$KILO), faaliyet_kod = as.integer(tsa_sayi(ham$GUNLUK_FAALIYETDURUM)),
    spor_gun = tsa_sayi(ham$SPOR_GUN), meyve_kod = as.integer(tsa_sayi(ham$MEYVE_YEMESIKLIK)),
    meyve_porsiyon = tsa_sayi(ham$MEYVE_PORSIYON), sebze_kod = as.integer(tsa_sayi(ham$SEBZE_SALATA_YEMESIKLIK)),
    sebze_porsiyon = tsa_sayi(ham$SEBZE_SALATA_PORSIYON), meyvesuyu_kod = as.integer(tsa_sayi(ham$MEYVE_SEBZE_SUYU)),
    sekerli_kod = as.integer(tsa_sayi(ham$LIMONATA_KOLA)), tutun_kod = as.integer(tsa_sayi(ham$TUTUN_KULLANIM_DURUM)),
    ibbs1 = as.integer(tsa_sayi(ham$IBBS1_SOZDE)), ibbs2 = as.integer(tsa_sayi(ham$IBBS2_SOZDE))
  )
  if (anyDuplicated(k[, list(hane, fert)])) stop("TSA: hane ve FERTNO birlikte tekil değil.")
  k[, gorusme := as.integer(!is.na(yas) & yas >= 15 & !is.na(medeni))]
  k[, kadin := data.table::fifelse(cinsiyet == TSA_KOD$kadin, 1L, data.table::fifelse(cinsiyet == TSA_KOD$erkek, 0L, NA_integer_))]
  k[, akla_yatkin := as.integer(akla_yatkin(boy_cm, kilo_kg))]
  k[, bki := data.table::fifelse(akla_yatkin == 1L, bki_hesapla(kilo_kg, boy_cm), NA_real_)]
  k[, obez := data.table::fifelse(akla_yatkin == 1L, as.integer(bki >= 30), NA_integer_)]
  k[, fazla := data.table::fifelse(akla_yatkin == 1L, as.integer(bki >= 25), NA_integer_)]
  k[, zayif := data.table::fifelse(akla_yatkin == 1L, as.integer(bki < 18.5), NA_integer_)]
  k[, egitim4 := NA_integer_]
  for (d in names(TSA_KOD$egitim4)) k[egitim_kod %in% TSA_KOD$egitim4[[d]], egitim4 := as.integer(d)]
  k[, calisiyor := data.table::fifelse(is.na(calisma_kod), NA_integer_, as.integer(calisma_kod %in% TSA_KOD$calisiyor))]
  k[, efor3 := data.table::fifelse(is.na(calisiyor), NA_integer_,
                                   data.table::fifelse(calisiyor == 0L, 1L,
                                                       data.table::fifelse(faaliyet_kod == TSA_KOD$efor_oturarak, 2L,
                                                                           data.table::fifelse(faaliyet_kod %in% TSA_KOD$efor_bedensel, 3L, NA_integer_))))]
  k[, boszaman_hic := data.table::fifelse(is.na(spor_gun), NA_integer_, as.integer(spor_gun == TSA_KOD$boszaman_hic))]
  k[, tutun_gunluk := data.table::fifelse(is.na(tutun_kod), NA_integer_, as.integer(tutun_kod == TSA_KOD$tutun_hergun))]
  k[, kilo_yuvarlak := data.table::fifelse(is.na(kilo_kg), NA_integer_, as.integer(son_basamak_0_5(kilo_kg)))]
  k[, boy_yuvarlak := data.table::fifelse(is.na(boy_cm), NA_integer_, as.integer(son_basamak_0_5(boy_cm)))]
  k[, meyve_sik := tsa_siklik_sira(meyve_kod)]
  k[, sebze_sik := tsa_siklik_sira(sebze_kod)]
  k[, sekerli_sik := tsa_siklik_sira(sekerli_kod)]
  k[, meyvesuyu_sik := tsa_siklik_sira(meyvesuyu_kod)]
  k[, meyve_hergun := data.table::fifelse(is.na(meyve_kod), NA_integer_, as.integer(meyve_kod == TSA_KOD$siklik_hergun))]
  k[, sebze_hergun := data.table::fifelse(is.na(sebze_kod), NA_integer_, as.integer(sebze_kod == TSA_KOD$siklik_hergun))]
  k[meyve_hergun == 0L, meyve_porsiyon := NA_real_]
  k[sebze_hergun == 0L, sebze_porsiyon := NA_real_]
  k[, yas18 := as.integer(!is.na(yas) & yas >= 18)]
  k[]
}

tsa_gelir_kur <- function(k) {
  hane_gelir <- k[, list(bant_sayisi = data.table::uniqueN(gelir_bant[!is.na(gelir_bant)]),
                         gelir_bant = if (all(is.na(gelir_bant))) NA_integer_ else max(gelir_bant, na.rm = TRUE)), by = hane]
  if (any(hane_gelir$bant_sayisi > 1L)) stop("TSA: aynı hanede farklı HANE_GELIR_GRUP değerleri var.")
  olcek <- oecd_olcegi(k$hane, k$yas)
  hane_gelir <- merge(hane_gelir, olcek[, list(hane, n_uye, n_14ustu, n_14alti, olcek)], by = "hane", all.x = TRUE)
  hane_gelir[, gelir_orta := TSA_GELIR_BANTLARI$orta[match(gelir_bant, TSA_GELIR_BANTLARI$bant)]]
  hane_gelir[, gelir_es := gelir_orta / olcek]
  hane_gelir[, hane_0_17 := k[, list(n = sum(yas < 18, na.rm = TRUE)), keyby = hane][J(hane_gelir$hane), n]]
  hane_gelir[]
}

tsa_cift_kur <- function(k, gelir) {
  kisi15 <- k[gorusme == 1L]
  evli <- kisi15[medeni == TSA_KOD$evli]
  bagli <- kisi15[!is.na(es_no) & es_no != TSA_KOD$uye_degil]
  anahtar <- k[, list(hane, fert, es_geri = es_no, es_cinsiyet = cinsiyet, es_gorusme = gorusme)]
  bagli <- merge(bagli, anahtar, by.x = c("hane", "es_no"), by.y = c("hane", "fert"), all.x = TRUE)
  bagli[, es_dosyada := !is.na(es_cinsiyet)]
  bagli[, karsilikli := es_dosyada & !is.na(es_geri) & es_geri == fert]
  evli_bagli <- bagli[medeni == TSA_KOD$evli]
  karsilikli_kisi <- bagli[karsilikli == TRUE]
  ayni_cins <- karsilikli_kisi[cinsiyet == es_cinsiyet]
  kadin_satir <- karsilikli_kisi[kadin == 1L & es_cinsiyet == TSA_KOD$erkek]
  sutunlar_kisi <- c("fert", "yas", "boy_cm", "kilo_kg", "bki", "obez", "fazla", "zayif", "egitim4", "calisiyor", "efor3",
                     "boszaman_hic", "tutun_gunluk", "kilo_yuvarlak", "boy_yuvarlak", "meyve_sik", "meyve_hergun",
                     "sebze_sik", "sebze_hergun", "meyve_porsiyon", "sebze_porsiyon", "sekerli_sik", "meyvesuyu_sik",
                     "akla_yatkin", "gorusme", "w", "medeni")
  kad <- kadin_satir[, c("hane", "es_no", sutunlar_kisi), with = FALSE]
  data.table::setnames(kad, sutunlar_kisi, paste0("k_", sutunlar_kisi))
  erk <- k[kadin == 0L, c("hane", sutunlar_kisi), with = FALSE]
  data.table::setnames(erk, sutunlar_kisi, paste0("e_", sutunlar_kisi))
  cf <- merge(kad, erk, by.x = c("hane", "es_no"), by.y = c("hane", "e_fert"), all.x = FALSE, all.y = FALSE)
  data.table::setnames(cf, "es_no", "e_fert")
  data.table::setorder(cf, hane, k_fert)
  cf[, cift := .I]
  cf[, anket := TSA_ANKET]
  ilk <- k[, list(ibbs1 = ibbs1[1L], ibbs2 = ibbs2[1L]), by = hane]
  cf <- merge(cf, ilk, by = "hane", all.x = TRUE)
  cf <- merge(cf, gelir[, list(hane, gelir_bant, gelir_orta, olcek, gelir_es, hane_0_17, hane_buyukluk = n_uye)],
              by = "hane", all.x = TRUE)
  bosluk <- k[, list(fert_bosluk = as.integer(max(fert) > .N)), by = hane]
  cf <- merge(cf, bosluk, by = "hane", all.x = TRUE)
  data.table::setorder(cf, cift)
  cf[, w := (k_w + e_w) / 2]
  cf[, katman := ibbs1]
  cf[, iki_gorusme := as.integer(k_gorusme == 1L & e_gorusme == 1L)]
  cf[, yas18 := as.integer(k_yas >= 18 & e_yas >= 18)]
  cf[, akla_yatkin := as.integer(k_akla_yatkin == 1L & e_akla_yatkin == 1L)]
  cf[, gelir_dolu := as.integer(!is.na(gelir_es) & is.finite(gelir_es) & gelir_es > 0)]
  cf[, analiz := iki_gorusme * yas18 * akla_yatkin * gelir_dolu]
  cf[, D := data.table::fifelse(akla_yatkin == 1L, k_bki - e_bki, NA_real_)]
  cf[, tip := data.table::fifelse(akla_yatkin == 1L, 1L + k_obez + 2L * e_obez, NA_integer_)]
  cf[, uyumsuz := data.table::fifelse(is.na(tip), NA_integer_, as.integer(tip %in% c(2L, 3L)))]
  cf[, obez_es_kadin := data.table::fifelse(uyumsuz == 1L, as.integer(tip == 2L), NA_integer_)]
  cf[, k_buyuk := data.table::fifelse(akla_yatkin == 1L, as.integer(k_bki > e_bki), NA_integer_)]
  cf[, R := NA_real_]
  cf[analiz == 1L, R := gelir_sirasi(gelir_es, w)]
  cf[, q5 := dilim_kes(R, 5L)]
  cf[, q10 := dilim_kes(R, 10L)]
  cf[, c("k_akla_yatkin", "e_akla_yatkin", "k_gorusme", "e_gorusme", "k_w", "e_w", "k_medeni", "e_medeni") := NULL]
  sira <- c("anket", "hane", "cift", "k_fert", "e_fert", "w", "katman", "ibbs1", "ibbs2",
            "iki_gorusme", "yas18", "akla_yatkin", "gelir_dolu", "analiz",
            paste0("k_", setdiff(sutunlar_kisi, c("fert", "akla_yatkin", "gorusme", "w", "medeni"))),
            paste0("e_", setdiff(sutunlar_kisi, c("fert", "akla_yatkin", "gorusme", "w", "medeni"))),
            "D", "tip", "uyumsuz", "obez_es_kadin", "k_buyuk", "gelir_bant", "gelir_orta", "olcek", "gelir_es",
            "R", "q5", "q10", "hane_0_17", "hane_buyukluk", "fert_bosluk")
  data.table::setcolorder(cf, sira)
  kapsam <- list(
    evli_15 = nrow(evli),
    evli_es_dolu = nrow(evli_bagli),
    evli_es_99 = sum(evli$es_no == TSA_KOD$uye_degil, na.rm = TRUE),
    evli_es_dosyada = sum(evli_bagli$es_dosyada),
    evli_karsilikli = sum(evli_bagli$karsilikli),
    es_dolu_evli_degil = nrow(bagli[medeni != TSA_KOD$evli]),
    es_dolu_toplam = nrow(bagli),
    es_dosyada_toplam = sum(bagli$es_dosyada),
    es_dosyada_degil = sum(!bagli$es_dosyada),
    karsilikli_degil_dosyada = sum(bagli$es_dosyada & !bagli$karsilikli),
    karsilikli_kisi = nrow(karsilikli_kisi),
    karsilikli_cift = nrow(karsilikli_kisi) / 2,
    karsilikli_esin_medeni_evli_degil = sum(karsilikli_kisi$medeni != TSA_KOD$evli),
    ayni_cins_cift = nrow(ayni_cins) / 2,
    kadin_erkek_cift = nrow(cf)
  )
  list(cf = cf, kapsam = kapsam)
}

tsa_yetiskin_kur <- function(k, gelir) {
  y <- k[gorusme == 1L, list(anket = TSA_ANKET, hane, fert, w, kadin, yas, bki, obez, fazla, akla_yatkin, yas18,
                             es_no, medeni, ibbs1, egitim4, calisiyor,
                             ebeveyn_hanede = as.integer((!is.na(anne_no) & anne_no != TSA_KOD$uye_degil) |
                                                         (!is.na(baba_no) & baba_no != TSA_KOD$uye_degil)))]
  y <- merge(y, gelir[, list(hane, gelir_es, hane_0_17)], by = "hane", all.x = TRUE)
  y[, grup := data.table::fifelse(!is.na(es_no) & es_no != TSA_KOD$uye_degil, 1L,
                                  data.table::fifelse(medeni == TSA_KOD$hic_evlenmedi, 2L,
                                                      data.table::fifelse(medeni %in% c(TSA_KOD$bosandi, TSA_KOD$esi_oldu), 3L,
                                                                          data.table::fifelse(medeni == TSA_KOD$evli, 4L, NA_integer_))))]
  y[, katman := ibbs1]
  y[, R := NA_real_]
  y[yas18 == 1L & akla_yatkin == 1L & !is.na(gelir_es) & gelir_es > 0, R := gelir_sirasi(gelir_es, w)]
  y[, c("es_no", "medeni") := NULL]
  data.table::setorder(y, hane, fert)
  data.table::setcolorder(y, c("anket", "hane", "fert", "w", "kadin", "yas", "bki", "obez", "fazla", "akla_yatkin",
                               "yas18", "R", "grup", "ibbs1", "katman", "gelir_es"))
  y[]
}

tsa_kardes_kur <- function(k, gelir) {
  aday <- k[gorusme == 1L & medeni == TSA_KOD$hic_evlenmedi & yas >= 18 & yas <= 34 & !is.na(kadin)]
  aday[, ebeveyn := data.table::fifelse(!is.na(anne_no) & anne_no != TSA_KOD$uye_degil, paste0("A", anne_no),
                                        data.table::fifelse(!is.na(baba_no) & baba_no != TSA_KOD$uye_degil, paste0("B", baba_no),
                                                            NA_character_))]
  aday <- aday[!is.na(ebeveyn)]
  sut <- c("fert", "yas", "bki", "akla_yatkin", "w")
  kiz <- aday[kadin == 1L, c("hane", "ebeveyn", sut), with = FALSE]
  data.table::setnames(kiz, sut, paste0("kiz_", sut))
  erkek <- aday[kadin == 0L, c("hane", "ebeveyn", sut), with = FALSE]
  data.table::setnames(erkek, sut, paste0("erkek_", sut))
  kd <- merge(kiz, erkek, by = c("hane", "ebeveyn"), allow.cartesian = TRUE)
  if (nrow(kd) == 0L) return(kd)
  kd[, ebeveyn_turu := data.table::fifelse(substr(ebeveyn, 1, 1) == "A", "anne", "baba")]
  kd[, ebeveyn := NULL]
  kd <- merge(kd, gelir[, list(hane, gelir_es)], by = "hane", all.x = TRUE)
  kd <- merge(kd, k[, list(ibbs1 = ibbs1[1L]), by = hane], by = "hane", all.x = TRUE)
  kd[, akla_yatkin := as.integer(kiz_akla_yatkin == 1L & erkek_akla_yatkin == 1L)]
  kd[, gelir_dolu := as.integer(!is.na(gelir_es) & gelir_es > 0)]
  kd[, analiz := akla_yatkin * gelir_dolu]
  kd[, cift_sayisi := sum(analiz == 1L), by = hane]
  kd[, w := data.table::fifelse(analiz == 1L, ((kiz_w + erkek_w) / 2) / cift_sayisi, NA_real_)]
  kd[, D := data.table::fifelse(akla_yatkin == 1L, kiz_bki - erkek_bki, NA_real_)]
  kd[, yas_farki := kiz_yas - erkek_yas]
  kd[, ort_yas := (kiz_yas + erkek_yas) / 2]
  kd[, R := NA_real_]
  kd[analiz == 1L, R := gelir_sirasi(gelir_es, w)]
  kd[, anket := TSA_ANKET]
  kd[, katman := ibbs1]
  kd[, c("kiz_akla_yatkin", "erkek_akla_yatkin", "kiz_w", "erkek_w") := NULL]
  data.table::setorder(kd, hane, kiz_fert, erkek_fert)
  kd[, kardes := .I]
  data.table::setcolorder(kd, c("anket", "hane", "kardes", "kiz_fert", "erkek_fert", "w", "katman", "ibbs1",
                                "ebeveyn_turu", "cift_sayisi", "akla_yatkin", "gelir_dolu", "analiz",
                                "kiz_yas", "erkek_yas", "kiz_bki", "erkek_bki", "D", "yas_farki", "ort_yas",
                                "gelir_es", "R"))
  kd[]
}

tsa_akis_kur <- function(k, cf, kapsam, kardes) {
  satir <- function(adim, aciklama, n, birim) data.table::data.table(adim = adim, aciklama = aciklama, n = n, birim = birim)
  a <- cf[analiz == 1L]
  uyumsuz_sayi <- function(d) sum(d$uyumsuz == 1L, na.rm = TRUE)
  hane_bilgi <- k[, list(n = .N, max_fert = max(fert), bas = sum(yakinlik == 1L, na.rm = TRUE)), by = hane]
  gevsek <- function(boy, kilo) { b <- kilo / (boy / 100)^2; !is.na(boy) & !is.na(b) & boy >= BOY_ALT & boy <= BOY_UST & b >= BKI_ALT & b <= BKI_UST }
  kilo_kosulsuz <- cf$iki_gorusme == 1L & gevsek(cf$k_boy_cm, cf$k_kilo_kg) & gevsek(cf$e_boy_cm, cf$e_kilo_kg)
  akis <- data.table::rbindlist(list(
    satir(1L, "Bütün fertler (dosya satırı)", nrow(k), "kişi"),
    satir(2L, "Hane", data.table::uniqueN(k$hane), "hane"),
    satir(3L, "15 yaş ve üzeri, bireysel bölümü olan fert", sum(k$gorusme == 1L), "kişi"),
    satir(4L, "Evli olduğunu bildiren 15+ fert (MEDENI_DURUM = 2)", kapsam$evli_15, "kişi"),
    satir(5L, "Evli ve FERTNO_ES dolu (99 değil)", kapsam$evli_es_dolu, "kişi"),
    satir(6L, "Evli ve FERTNO_ES = 99 (eşi hanehalkı üyesi değil)", kapsam$evli_es_99, "kişi"),
    satir(7L, "Evli, FERTNO_ES dolu ve eşi aynı hanede dosyada bulunuyor", kapsam$evli_es_dosyada, "kişi"),
    satir(8L, "Evli, eşi dosyada ve bağ karşılıklı", kapsam$evli_karsilikli, "kişi"),
    satir(9L, "FERTNO_ES dolu, medeni durumu evli olmayan", kapsam$es_dolu_evli_degil, "kişi"),
    satir(10L, "Eşi hanede (FERTNO_ES dolu, bütün 15+ fertler)", kapsam$es_dolu_toplam, "kişi"),
    satir(11L, "FERTNO_ES dolu ama gösterilen fert dosyada yok", kapsam$es_dosyada_degil, "kişi"),
    satir(12L, "Gösterilen fert dosyada ama bağ karşılıklı değil", kapsam$karsilikli_degil_dosyada, "kişi"),
    satir(13L, "Karşılıklı bağlı çift (bütün cinsiyet bileşimleri)", kapsam$karsilikli_cift, "çift"),
    satir(14L, "Aynı cinsiyetten karşılıklı bağlı çift (analiz dışı)", kapsam$ayni_cins_cift, "çift"),
    satir(15L, "Karşılıklı bağlı kadın-erkek çifti", nrow(cf), "çift"),
    satir(16L, "İki eşi de görüşülmüş (15+ bireysel bölüm)", sum(cf$iki_gorusme), "çift"),
    satir(17L, "Yaş koşulu olmadan: boy-kilosu akla yatkın", sum(cf$iki_gorusme == 1L & cf$akla_yatkin == 1L), "çift"),
    satir(18L, "Yaş koşulu olmadan: akla yatkın ve yalnız bir eşi obez", uyumsuz_sayi(cf[iki_gorusme == 1L & akla_yatkin == 1L]), "çift"),
    satir(19L, "İki eş de 18 yaş ve üzeri", sum(cf$iki_gorusme == 1L & cf$yas18 == 1L), "çift"),
    satir(20L, "18+ ve boy-kilosu akla yatkın", sum(cf$iki_gorusme == 1L & cf$yas18 == 1L & cf$akla_yatkin == 1L), "çift"),
    satir(21L, "18+, akla yatkın ve gelir bilgisi dolu (analiz örneklemi)", nrow(a), "çift"),
    satir(22L, "Analiz örneklemi: hane", data.table::uniqueN(a$hane), "hane"),
    satir(23L, "Analiz örneklemi: birden çok çiftli hane", sum(a[, .N, by = hane]$N > 1L), "hane"),
    satir(24L, "Analiz örneklemi: yalnız bir eşi obez", uyumsuz_sayi(a), "çift"),
    satir(25L, "Analiz örneklemi: eşlerden biri 18 yaşından küçük olduğu için çıkan çift", sum(cf$iki_gorusme == 1L & cf$yas18 == 0L), "çift"),
    satir(26L, "Boy-kilo akla yatkın değil ya da eksik (18+ çiftler)", sum(cf$iki_gorusme == 1L & cf$yas18 == 1L & cf$akla_yatkin == 0L), "çift"),
    satir(27L, "Gelir bandı boş (18+, akla yatkın çiftler)", sum(cf$iki_gorusme == 1L & cf$yas18 == 1L & cf$akla_yatkin == 1L & cf$gelir_dolu == 0L), "çift"),
    satir(28L, "Gelir bandı boş hane (bütün dosya)", sum(k[, all(is.na(gelir_bant)), by = hane]$V1), "hane"),
    satir(29L, "Fert sıra numarasında boşluk olan hane (en büyük FERTNO > satır sayısı)", sum(hane_bilgi$max_fert > hane_bilgi$n), "hane"),
    satir(30L, "Hanehalkı sorumlusu (YAKINLIK = 1) satırı olmayan hane", sum(hane_bilgi$bas == 0L), "hane"),
    satir(31L, "18–34 yaş, hiç evlenmemiş, aynı anne (yoksa aynı baba) kız-erkek kardeş çifti", nrow(kardes), "çift"),
    satir(32L, "Kardeş çifti: boy-kilo akla yatkın ve gelir dolu", if (nrow(kardes) > 0L) sum(kardes$analiz) else 0L, "çift"),
    satir(33L, "Kardeş çifti: hane", if (nrow(kardes) > 0L) data.table::uniqueN(kardes[analiz == 1L]$hane) else 0L, "hane"),
    satir(34L, "18+ ve akla yatkın: yalnız bir eşi obez", uyumsuz_sayi(cf[iki_gorusme == 1L & yas18 == 1L & akla_yatkin == 1L]), "çift"),
    satir(35L, "Yaş koşulu olmadan, kilo < boy koşulu aranmadan (boy 120–220, BKİ 12–60) akla yatkın", sum(kilo_kosulsuz), "çift")
  ))
  ayni <- kapsam$ayni_cins_cift
  akis[, gizle := adim %in% c(12L, 13L) & ayni > 0 & ayni < MIN_N]
  akis[gizle == TRUE, aciklama := paste0(aciklama, " (aynı cinsiyetten çift sayısı farktan okunmasın diye gösterilmez)")]
  akis[]
}

TSA_ZINCIRLER <- list(c(21L, 20L, 16L, 15L, 19L, 17L, 35L), c(8L, 7L, 5L, 4L, 10L), c(32L, 31L))

TSA_KAPI <- data.table::data.table(
  buyukluk = c("TSA 2022 satır", "TSA 2022 hane", "TSA karşılıklı bağlı kadın-erkek çifti",
               "TSA boy-kilosu akla yatkın çift", "TSA yalnız bir eşi obez çift"),
  talimat = c(29761, 10028, 7040, 7039, 2291)
)

tsa_kapi_kur <- function(akis) {
  n <- function(i) akis[adim == i, n]
  tablo <- data.table::copy(TSA_KAPI)
  tablo[, bizim_yas_kosulsuz := c(n(1L), n(2L), n(15L), n(17L), n(18L))]
  tablo[, bizim_18 := c(n(1L), n(2L), n(19L), n(20L), n(34L))]
  tablo[, bizim_18_gelir_dolu := c(NA, NA, NA, n(21L), n(24L))]
  tablo[, tutuyor := bizim_yas_kosulsuz == talimat]
  tablo[, fark_nedeni := data.table::fifelse(
    tutuyor,
    data.table::fifelse(bizim_18 == talimat, "", "Yaş koşulu olmadan tutuyor; 18+ koşulu eşlerden biri 15–17 yaşında olan çiftleri çıkarır"),
    "Tutmuyor: notlar_tsa.md")]
  if (n(35L) == TSA_KAPI$talimat[4L] && !tablo$tutuyor[4L]) {
    tablo[4L, fark_nedeni := paste0("Ön analizde kilo < boy koşulu uygulanmadı; bu koşul aranmadan sayı ", n(35L),
                                    " ve kapıyla aynı. Talimat Bölüm 4.2 kuralı (kilo < boy) uygulandı; 18+ koşulu ayrıca ",
                                    if (n(17L) - n(20L) < MIN_N) "20'den az" else n(17L) - n(20L), " çift çıkarır")]
  }
  tablo[]
}

TSA_SINIF <- c(
  K = "kaynak değişkenin kendisi ya da birebir yeniden kodlaması (gerekçe gerekmez)",
  A = "dış standart (DSÖ, AB, EHIS, OECD)",
  B = "aynı veriyle yayımlanmış bir çalışmada kullanılan kural",
  C = "dış ölçütü olmayan, önceden ilan edilen sınır ya da çalışma tanımı",
  Y = "değişken bu ankette yok"
)

tsa_sozluk_satirlari <- function() {
  s <- function(ad, tanim, kaynak, esleme, sinif) list(ad = ad, tanim = tanim, kaynak_degisken = kaynak, kod_esleme = esleme, sinif = sinif)
  siklik_esleme <- "6 → 0 hiç; 5 → 1 haftada birden az; 4 → 2 haftada 1–3; 3 → 3 haftada 4–6; 7 → 4 günde bir ve üzeri"
  kisi <- list(
    s("yas", "yaşı (yıl)", "YAS", "değer aynen", "K"),
    s("boy_cm", "beyan boyu (cm), akla yatkın olmayan değerler dahil", "BOY", "tam sayı, ondalık yok; 15 yaş altında boş", "K"),
    s("kilo_kg", "beyan kilosu (kg), akla yatkın olmayan değerler dahil", "KILO", "tam sayı, ondalık yok; 15 yaş altında boş", "K"),
    s("bki", "BKİ (kg/m²)", "BOY, KILO", "kilo / (boy/100)²; akla yatkın değilse boş", "K"),
    s("obez", "obez", "bki", "1: BKİ ≥ 30; 0: BKİ < 30; BKİ boşsa boş", "A"),
    s("fazla", "fazla kilolu", "bki", "1: BKİ ≥ 25; 0: BKİ < 25; BKİ boşsa boş", "A"),
    s("zayif", "zayıf", "bki", "1: BKİ < 18,5; 0: değilse; BKİ boşsa boş", "A"),
    s("egitim4", "eğitimi, dört düzey", "EGITIM", "6, 1, 2 → 1 ilkokul ve altı; 31, 32, 33 → 2 ortaokul ya da ilköğretim; 4 → 3 lise; 511, 512, 52, 53 → 4 yükseköğretim; 99 → boş", "K"),
    s("calisiyor", "çalışıyor", "CALISMA_DURUM", "11, 12, 13 → 1; 21, 22, 231, 232, 24, 25, 26 → 0", "K"),
    s("efor3", "işte bedensel efor, üç düzey", "CALISMA_DURUM, GUNLUK_FAALIYETDURUM",
      "çalışmıyor → 1; çalışıyor ve GUNLUK_FAALIYETDURUM = 1 (çoğunlukla oturan veya duran) → 2 oturarak ya da ayakta; çalışıyor ve 2, 3 → 3 bedensel (GYKA ile aynı üç düzey, EHIS kategorileri). TSA'da soru işe değil günlük faaliyete aittir ve ayakta durmayı oturmayla birlikte sorar", "C"),
    s("boszaman_hic", "boş zamanda hiç etkinlik yok", "SPOR_GUN", "0 gün → 1; 1–7 gün → 0", "C"),
    s("tutun_gunluk", "her gün tütün kullanıyor", "TUTUN_KULLANIM_DURUM", "1 → 1; 2, 3, 4 → 0", "K"),
    s("kilo_yuvarlak", "kilosu 0 ya da 5 ile bitiyor", "KILO", "son basamak 0 ya da 5 → 1; kilo boşsa boş", "C"),
    s("boy_yuvarlak", "boyu 0 ya da 5 ile bitiyor", "BOY", "son basamak 0 ya da 5 → 1; boy boşsa boş", "C"),
    s("meyve_sik", "meyve yeme sıklığı (sıralı)", "MEYVE_YEMESIKLIK", siklik_esleme, "K"),
    s("meyve_hergun", "her gün meyve", "MEYVE_YEMESIKLIK", "7 → 1; 3, 4, 5, 6 → 0", "A"),
    s("sebze_sik", "sebze ya da salata yeme sıklığı (sıralı)", "SEBZE_SALATA_YEMESIKLIK", "meyve_sik ile aynı eşleme", "K"),
    s("sebze_hergun", "her gün sebze ya da salata", "SEBZE_SALATA_YEMESIKLIK", "7 → 1; 3, 4, 5, 6 → 0", "A"),
    s("meyve_porsiyon", "günlük meyve porsiyonu", "MEYVE_PORSIYON", "değer aynen; yalnız her gün meyve yiyenlerde dolu", "K"),
    s("sebze_porsiyon", "günlük sebze ya da salata porsiyonu", "SEBZE_SALATA_PORSIYON", "değer aynen; yalnız her gün yiyenlerde dolu", "K"),
    s("sekerli_sik", "şekerli meşrubat (limonata, kola) içme sıklığı (sıralı)", "LIMONATA_KOLA", "meyve_sik ile aynı eşleme", "K"),
    s("meyvesuyu_sik", "%100 saf meyve ya da sebze suyu içme sıklığı (sıralı)", "MEYVE_SEBZE_SUYU", "meyve_sik ile aynı eşleme", "K")
  )
  kisi_dt <- data.table::rbindlist(kisi)
  k_dt <- data.table::copy(kisi_dt)[, `:=`(ad = paste0("k_", ad), tanim = paste0("Kadının ", tanim))]
  e_dt <- data.table::copy(kisi_dt)[, `:=`(ad = paste0("e_", ad), tanim = paste0("Kocanın ", tanim))]
  bant <- "1–20 bant; orta nokta (alt + üst) / 2, son bantta (14813+) alt sınırın 1,25 katı"
  cift_bas <- data.table::rbindlist(list(
    s("anket", "Anket adı", "-", "TSA 2022", "K"),
    s("hane", "Hane kimliği (metin)", "hane", "değer aynen, metin olarak yazılır", "K"),
    s("cift", "Çift kimliği", "hane, FERTNO", "hane ve kadının fert no sırasıyla 1, 2, ...", "K"),
    s("k_fert", "Kadının fert sıra no", "FERTNO", "değer aynen", "K"),
    s("e_fert", "Kocanın fert sıra no", "FERTNO", "değer aynen", "K"),
    s("w", "Çift ağırlığı: iki eşin kişi ağırlığının ortalaması", "FERTFAKTOR", "(kadının FERTFAKTOR + kocanın FERTFAKTOR) / 2 (talimat Bölüm 2)", "C"),
    s("katman", "Bootstrap katmanı", "IBBS1_SOZDE", "S önekli metin kod (S01–S12) (talimat Bölüm 2)", "K"),
    s("ibbs1", "İBBS-1 sözde bölge kodu (12 bölge, etiketsiz)", "IBBS1_SOZDE", "S önekli metin kod (S01–S12)", "K"),
    s("ibbs2", "İBBS-2 sözde bölge kodu (26 bölge, etiketsiz)", "IBBS2_SOZDE", "S önekli metin kod (S01–S26)", "K"),
    s("iki_gorusme", "İki eşin de 15+ bireysel bölümü var", "YAS, MEDENI_DURUM", "ikisinde de YAS ≥ 15 ve MEDENI_DURUM dolu → 1", "K"),
    s("yas18", "İki eş de 18 yaş ve üzeri", "YAS", "ikisinde de YAS ≥ 18 → 1", "C"),
    s("akla_yatkin", "İki eşin de boy ve kilosu akla yatkın", "BOY, KILO", "ikisinde de boy 120–220 cm, BKİ 12–60 ve kilo < boy → 1", "C"),
    s("gelir_dolu", "Eşdeğer gelir hesaplanabildi", "HANE_GELIR_GRUP, YAS", "gelir bandı ve OECD ölçeği dolu → 1", "K"),
    s("analiz", "Analiz örneklemi", "bayraklar", "iki_gorusme × yas18 × akla_yatkin × gelir_dolu", "C")
  ))
  cift_son <- data.table::rbindlist(list(
    s("D", "Çift içi BKİ farkı, kadın eksi koca (kg/m²)", "k_bki, e_bki", "k_bki − e_bki", "K"),
    s("tip", "Çift tipi", "k_obez, e_obez", "1 hiçbiri obez değil; 2 yalnız kadın; 3 yalnız koca; 4 ikisi de", "A"),
    s("uyumsuz", "Yalnız bir eşi obez (uyumsuz çift)", "tip", "tip 2 ya da 3 → 1", "A"),
    s("obez_es_kadin", "Uyumsuz çiftlerde obez eş kadın", "tip", "tip 2 → 1; tip 3 → 0; öteki çiftlerde boş", "A"),
    s("k_buyuk", "Kadının BKİ'si kocanınkinden büyük", "k_bki, e_bki", "k_bki > e_bki → 1", "K"),
    s("gelir_bant", "Hane aylık net gelir bandı (2022 TL)", "HANE_GELIR_GRUP", "değer aynen (1–20)", "K"),
    s("gelir_orta", "Gelir bandının orta noktası (TL)", "HANE_GELIR_GRUP", bant, "B"),
    s("olcek", "Değiştirilmiş OECD eşdeğerlik ölçeği", "YAS (hanedeki bütün fertler)", "ilk 14+ üye 1, diğer 14+ üyeler 0,5, 14 yaş altı 0,3; dosyada bulunan fertlerden", "A"),
    s("gelir_es", "Eşdeğer hane geliri (aylık TL, 2022, bant orta noktası); birim ankete göre farklıdır, anketler arasında yalnız R karşılaştırılır", "gelir_orta, olcek", "gelir_orta / olcek (talimat Bölüm 4.3)", "B"),
    s("R", "Eşdeğer gelirin analiz örneklemindeki çiftler içinde w ağırlıklı kesirli sırası", "gelir_es, w", "(küçüklerin ağırlığı + bağ grubunun ağırlığının yarısı) / toplam ağırlık; analiz = 0 ise boş", "C"),
    s("q5", "Gelir beşliği", "R", "min(5, ⌊5R⌋ + 1); bantlı gelir yüzünden beşlikler eşit büyüklükte değildir", "C"),
    s("q10", "Gelir ondalığı", "R", "min(10, ⌊10R⌋ + 1)", "C"),
    s("hane_0_17", "Hanedeki 18 yaşından küçük fert sayısı", "YAS", "dosyadaki fertlerden sayım", "K"),
    s("hane_buyukluk", "Hane büyüklüğü", "hane", "dosyadaki fert satırı sayısı", "K"),
    s("fert_bosluk", "Hanede fert sıra numarasında boşluk var", "FERTNO", "hanedeki en büyük FERTNO > dosyadaki fert satırı sayısı → 1", "K")
  ))
  cift <- rbind(cift_bas, k_dt, e_dt, cift_son)[, dosya := "ciftler_tsa2022"]
  yet <- data.table::rbindlist(list(
    s("anket", "Anket adı", "-", "TSA 2022", "K"),
    s("hane", "Hane kimliği (metin)", "hane", "değer aynen, metin olarak yazılır", "K"),
    s("fert", "Fert sıra no", "FERTNO", "değer aynen", "K"),
    s("w", "Kişi ağırlığı", "FERTFAKTOR", "değer aynen", "K"),
    s("kadin", "Kadın", "CINSIYET", "2 → 1; 1 → 0", "K"),
    s("yas", "Yaş (yıl)", "YAS", "değer aynen", "K"),
    s("bki", "BKİ (kg/m²)", "BOY, KILO", "kilo / (boy/100)²; akla yatkın değilse boş", "K"),
    s("obez", "Obez", "bki", "1: BKİ ≥ 30; BKİ boşsa boş", "A"),
    s("fazla", "Fazla kilolu", "bki", "1: BKİ ≥ 25; BKİ boşsa boş", "A"),
    s("akla_yatkin", "Boy ve kilo akla yatkın", "BOY, KILO", "çiftlerdeki kural", "C"),
    s("yas18", "18 yaş ve üzeri", "YAS", "YAS ≥ 18 → 1", "C"),
    s("R", "Eşdeğer gelirin 18+ ve akla yatkın yetişkinler içinde FERTFAKTOR ağırlıklı kesirli sırası", "gelir_es, w", "çiftlerdeki sıra tanımı", "C"),
    s("grup", "Eş durumu grubu", "FERTNO_ES, MEDENI_DURUM", "FERTNO_ES dolu ve 99 değil → 1 eşi hanede; değilse MEDENI_DURUM 1 → 2 hiç evlenmemiş; 3, 4 → 3 boşanmış ya da eşi ölmüş; 2 → 4 evli ve eşi hanede değil", "K"),
    s("ibbs1", "İBBS-1 sözde bölge kodu", "IBBS1_SOZDE", "S önekli metin kod (S01–S12)", "K"),
    s("katman", "Bootstrap katmanı", "IBBS1_SOZDE", "S önekli metin kod (S01–S12)", "K"),
    s("gelir_es", "Eşdeğer hane geliri (aylık TL, 2022, bant orta noktası)", "HANE_GELIR_GRUP, YAS", "çiftlerdeki tanım", "B"),
    s("egitim4", "Eğitim düzeyi, dört düzey", "EGITIM", "6, 1, 2 → 1 ilkokul ve altı; 31, 32, 33 → 2 ortaokul ya da ilköğretim; 4 → 3 lise; 511, 512, 52, 53 → 4 yükseköğretim; 99 → boş", "K"),
    s("calisiyor", "Çalışıyor", "CALISMA_DURUM", "11, 12, 13 → 1; 21, 22, 231, 232, 24, 25, 26 → 0", "K"),
    s("hane_0_17", "Hanedeki 18 yaşından küçük fert sayısı", "YAS", "dosyadaki fertlerden sayım", "K"),
    s("ebeveyn_hanede", "Annesi ya da babası hanede", "FERTNO_ANNE, FERTNO_BABA", "FERTNO_ANNE ya da FERTNO_BABA dolu ve 99 değil → 1; değilse 0", "C")
  ))[, dosya := "yetiskinler_tsa2022"]
  kar <- data.table::rbindlist(list(
    s("anket", "Anket adı", "-", "TSA 2022", "K"),
    s("hane", "Hane kimliği (metin)", "hane", "değer aynen, metin olarak yazılır", "K"),
    s("kardes", "Kardeş çifti kimliği", "hane, FERTNO", "hane, kızın ve erkeğin fert no sırasıyla 1, 2, ...", "K"),
    s("kiz_fert", "Kız kardeşin fert sıra no", "FERTNO", "değer aynen", "K"),
    s("erkek_fert", "Erkek kardeşin fert sıra no", "FERTNO", "değer aynen", "K"),
    s("w", "Kardeş çifti ağırlığı", "FERTFAKTOR", "iki kardeşin FERTFAKTOR ortalaması / hanedeki analiz = 1 kardeş çifti sayısı (GYKA ve TÇA ile aynı bölen); analiz = 0 ise boş", "C"),
    s("katman", "Bootstrap katmanı", "IBBS1_SOZDE", "S önekli metin kod (S01–S12)", "K"),
    s("ibbs1", "İBBS-1 sözde bölge kodu", "IBBS1_SOZDE", "S önekli metin kod (S01–S12)", "K"),
    s("ebeveyn_turu", "Kardeşliğin dayandığı ebeveyn", "FERTNO_ANNE, FERTNO_BABA", "anne: aynı FERTNO_ANNE (99 değil); baba: FERTNO_ANNE = 99 ve aynı FERTNO_BABA (99 değil); GYKA ile aynı kodlama", "K"),
    s("cift_sayisi", "Hanedeki analiz = 1 kardeş çifti sayısı (ağırlığın böleni)", "türetilmiş", "sayım", "K"),
    s("akla_yatkin", "İki kardeşin de boy ve kilosu akla yatkın", "BOY, KILO", "çiftlerdeki kural", "C"),
    s("gelir_dolu", "Eşdeğer gelir hesaplanabildi", "HANE_GELIR_GRUP, YAS", "dolu → 1", "K"),
    s("analiz", "Analiz örneklemi", "bayraklar", "akla_yatkin × gelir_dolu", "C"),
    s("kiz_yas", "Kız kardeşin yaşı", "YAS", "değer aynen (18–34)", "K"),
    s("erkek_yas", "Erkek kardeşin yaşı", "YAS", "değer aynen (18–34)", "K"),
    s("kiz_bki", "Kız kardeşin BKİ'si", "BOY, KILO", "akla yatkın değilse boş", "K"),
    s("erkek_bki", "Erkek kardeşin BKİ'si", "BOY, KILO", "akla yatkın değilse boş", "K"),
    s("D", "Kardeş içi BKİ farkı, kız eksi erkek (kg/m²)", "kiz_bki, erkek_bki", "kiz_bki − erkek_bki", "K"),
    s("yas_farki", "Yaş farkı, kız eksi erkek", "YAS", "kiz_yas − erkek_yas", "K"),
    s("ort_yas", "İki kardeşin yaş ortalaması", "YAS", "(kiz_yas + erkek_yas) / 2", "K"),
    s("gelir_es", "Eşdeğer hane geliri (aylık TL, 2022, bant orta noktası)", "HANE_GELIR_GRUP, YAS", "çiftlerdeki tanım", "B"),
    s("R", "Eşdeğer gelirin analiz kardeş çiftleri içinde w ağırlıklı kesirli sırası", "gelir_es, w", "çiftlerdeki sıra tanımı", "C")
  ))[, dosya := "kardesler_tsa2022"]
  yok <- data.table::rbindlist(list(
    s("et_sik, et_seyrek, et_hic", "Et, tavuk ya da balık sıklığı", "-", "TSA'da sorulmamış; sütun yok", "Y"),
    s("kendisi", "Görüşmenin kendisiyle yapılması", "-", "TSA'da vekil yanıt ya da yanıtlayan değişkeni yok; sütun yok; M7 kurulamaz", "Y"),
    s("gorusme_bicimi", "Görüşme biçimi (yüz yüze, telefon)", "-", "TSA'da yok", "Y"),
    s("gebelik", "Gebelik", "-", "TSA'da yok; S7'nin TSA kolu kurulamaz", "Y"),
    s("emek, emek_var", "Kişinin emek geliri", "-", "TSA'da kişi düzeyinde gelir yok; sütun yok", "Y"),
    s("yoksun, yoksul60, kalan_gelir", "Öğün yoksunluğu, gelir yoksulluğu, kalan gelir", "-", "TSA'da yok; sütun yok", "Y"),
    s("resmi_nikah", "Resmi nikâh", "-", "TSA'da yok; sütun yok", "Y"),
    s("hane_tipi, cekirdek, bebek_var, cocuk_var", "Hane tipi ve çocuk göstergeleri", "HANEHALKI_TIP",
      "HANEHALKI_TIP yalnız hanehalkı sorumlusu satırında dolu; bu görevde türetilmedi, hane_0_17 ve hane_buyukluk var", "Y")
  ))[, dosya := "ciftler_tsa2022"]
  rbind(cift, yet, kar, yok)
}

tsa_sozluk_kur <- function(cf, y, kd) {
  sozluk <- tsa_sozluk_satirlari()
  if (nrow(kd) == 0L) sozluk <- sozluk[dosya != "kardesler_tsa2022"]
  denetle <- function(d, dosya_adi) {
    eksik <- setdiff(names(d), sozluk[dosya == dosya_adi, ad])
    fazla <- setdiff(sozluk[dosya == dosya_adi & sinif != "Y", ad], names(d))
    if (length(eksik) > 0) stop("TSA sözlüğünde tanımı olmayan sütun (", dosya_adi, "): ", paste(eksik, collapse = ", "))
    if (length(fazla) > 0) stop("TSA sözlüğünde olup dosyada olmayan sütun (", dosya_adi, "): ", paste(fazla, collapse = ", "))
  }
  denetle(cf, "ciftler_tsa2022")
  denetle(y, "yetiskinler_tsa2022")
  if (nrow(kd) > 0L) denetle(kd, "kardesler_tsa2022")
  sozluk[, sinif_aciklama := unname(TSA_SINIF[sinif])]
  kapsam <- c(ciftler_tsa2022 = "analiz örneklemi (analiz = 1)", yetiskinler_tsa2022 = "18+ ve akla yatkın (yas18 = 1, akla_yatkin = 1)",
              kardesler_tsa2022 = "analiz örneklemi (analiz = 1)")
  sozluk[, n_dolu := vapply(seq_len(.N), function(i) {
    if (sinif[i] == "Y") return(NA_real_)
    d <- switch(dosya[i], ciftler_tsa2022 = cf, yetiskinler_tsa2022 = y, kardesler_tsa2022 = kd)
    filtre <- switch(dosya[i], ciftler_tsa2022 = d$analiz == 1L, yetiskinler_tsa2022 = d$yas18 == 1L & d$akla_yatkin == 1L,
                     kardesler_tsa2022 = d$analiz == 1L)
    as.numeric(sum(!is.na(d[[ad[i]]][filtre])))
  }, numeric(1))]
  sozluk[, n_dolu := data.table::fifelse(is.na(n_dolu), "", maske_n(n_dolu, n_dolu))]
  sozluk[, n_dolu_kapsam := data.table::fifelse(sinif == "Y", "", unname(kapsam[dosya]))]
  data.table::setcolorder(sozluk, c("ad", "dosya", "tanim", "kaynak_degisken", "kod_esleme", "sinif", "sinif_aciklama",
                                    "n_dolu", "n_dolu_kapsam"))
  sozluk[]
}

oku_tsa <- function() {
  t0 <- Sys.time()
  okuma <- tsa_ham_oku()
  log_yaz("TSA ham dosya: ", okuma$satir, " satır, ", okuma$sutun, " sütun, okuma ", round(okuma$okuma_sn, 2), " sn, MD5 ",
          okuma$md5, if (identical(okuma$md5, ad_satiri(HAM_VERI, TSA_AD)$md5)) " (tutuyor)" else " (TUTMUYOR)")
  if (!identical(okuma$md5, ad_satiri(HAM_VERI, TSA_AD)$md5)) stop("TSA MD5 tutmuyor.")
  log_yaz("Ondalık denetimi: ", paste0(okuma$ondalik$degisken, ": virgüllü değer ",
                                      ifelse(okuma$ondalik$virgullu > 0, "var", "yok"), ", noktalı değer ",
                                      ifelse(okuma$ondalik$noktali > 0, "var", "yok"), ", dolu değerlerin hepsi tam sayı ",
                                      ifelse(okuma$ondalik$tamsayi == okuma$satir - okuma$ondalik$bos, "evet", "hayır"),
                                      collapse = "; "))
  log_yaz("Vekil yanıt, görüşme biçimi ya da gebelik için aranan sütun adı: ",
          if (length(okuma$aranan) == 0L) "bulunamadı" else paste(okuma$aranan, collapse = ", "))
  kod <- tsa_kod_dogrula(okuma$ham)
  log_yaz("kmap bulundu: ", kod$kmap_bulundu, "; kmap dışı gözlenen kod: ",
          if (length(kod$kmap_disi) == 0L) "yok" else paste(kod$kmap_disi, collapse = ", "),
          "; eşleme kodu kmap'te yok: ", if (length(kod$eslesme_hatasi) == 0L) "yok" else paste(kod$eslesme_hatasi, collapse = ", "))
  bant_ok <- tsa_bant_dogrula(kod$kmap)
  log_yaz("Gelir bandı sınırları kmap ile aynı: ", bant_ok)
  if (isFALSE(bant_ok)) stop("TSA gelir bandı sınırları sözlükle tutmuyor.")
  if (length(kod$eslesme_hatasi) > 0) stop("TSA kod eşlemesi sözlükle tutmuyor: ", paste(kod$eslesme_hatasi, collapse = ", "))
  k <- tsa_kisi_kur(okuma$ham)
  rm(okuma)
  gelir <- tsa_gelir_kur(k)
  log_yaz("OECD ölçeği: yaşı eksik üyesi olan hane ", maske_n(sum(is.na(gelir$olcek)), sum(is.na(gelir$olcek))),
          ", 14+ üyesi olmayan hane ", maske_n(sum(gelir$n_14ustu == 0L, na.rm = TRUE), sum(gelir$n_14ustu == 0L, na.rm = TRUE)))
  cs <- tsa_cift_kur(k, gelir)
  cf <- cs$cf
  y <- tsa_yetiskin_kur(k, gelir)
  kd <- tsa_kardes_kur(k, gelir)
  akis <- tsa_akis_kur(k, cf, cs$kapsam, kd)
  akis_kaydet(akis, TSA_AD, zincirler = TSA_ZINCIRLER)
  kapi <- tsa_kapi_kur(akis)
  data.table::fwrite(kapi, file.path(YOL$denetim, paste0("kapi_", TSA_AD, ".csv")))
  data.table::fwrite(kod$tablo[, list(degisken, kod, kmap_etiket, kmap_var, n_15ustu = n_15ustu_gorunen, kullanim)],
                     file.path(YOL$denetim, paste0("kod_dogrulama_", TSA_AD, ".csv")))
  bant_tablo <- data.table::copy(TSA_GELIR_BANTLARI)
  bant_tablo <- merge(bant_tablo, cf[analiz == 1L, list(cift = .N, w_pay = sum(w)), by = list(bant = gelir_bant)],
                      by = "bant", all.x = TRUE)
  bant_tablo[is.na(cift), cift := 0L]
  bant_tablo[, w_pay := w_pay / sum(w_pay, na.rm = TRUE)]
  bant_tablo[, w_pay := maske_n(round(w_pay, 4), cift)]
  bant_tablo[, cift := maske_n(cift, cift)]
  data.table::fwrite(bant_tablo, file.path(YOL$denetim, paste0("gelir_bantlari_", TSA_AD, ".csv")))
  cf[, `:=`(hane = kimlik_metin(hane), ibbs1 = sozde_bolge(ibbs1), ibbs2 = sozde_bolge(ibbs2), katman = sozde_bolge(katman))]
  y[, `:=`(hane = kimlik_metin(hane), ibbs1 = sozde_bolge(ibbs1), katman = sozde_bolge(katman))]
  if (nrow(kd) > 0L) kd[, `:=`(hane = kimlik_metin(hane), ibbs1 = sozde_bolge(ibbs1), katman = sozde_bolge(katman))]
  turetilmis_yaz(cf, "ciftler_tsa2022")
  turetilmis_yaz(y, "yetiskinler_tsa2022")
  if (nrow(kd) > 0L) {
    turetilmis_yaz(kd, "kardesler_tsa2022")
  } else {
    log_yaz("TSA kardeş çifti kurulamadı (aday yok).")
  }
  sozluk <- tsa_sozluk_kur(cf, y, kd)
  data.table::fwrite(sozluk, file.path(YOL$denetim, paste0("sozluk_", TSA_AD, ".csv")))
  log_yaz("TSA çift dosyası analiz örneklemi ", sum(cf$analiz), " çift; yetişkin dosyası ", nrow(y),
          " kişi; kardeş dosyası analiz örneklemi ", sum(kd$analiz), " çift")
  gizli <- akis_gizle_bayragi(akis, TSA_ZINCIRLER)$gizle
  print(akis[, list(adim, aciklama, n = data.table::fifelse(gizli, "", maske_n(n, n)), birim)])
  log_yaz("oku_tsa süresi: ", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " sn")
  invisible(akis)
}
