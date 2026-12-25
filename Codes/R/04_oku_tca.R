TCA_ANKET <- "TÇA 2022"
TCA_KOD <- "tca2022"
TCA_ADLAR <- c(fert = "tca2022_fert017", liste = "tca2022_fertliste", hane = "tca2022_hane")
TCA_YAS_ALT <- 2L
TCA_YAS_UST <- 17L
TCA_Z_SINIR <- 5
TCA_ANTHRO_AY_UST <- 60L

TCA_KAPI <- data.table::data.table(
  anahtar = c("cocuk", "hane", "kardes_cift", "kardes_hane"),
  buyukluk = c("TÇA 2022 çocuk (0–17 yaş fert dosyası)", "TÇA 2022 hane",
               "TÇA 2–17 yaş kız-erkek kardeş çifti", "TÇA 2–17 yaş kız-erkek kardeş çiftinin hanesi"),
  talimat = c(14705L, 7716L, 4410L, 2440L)
)

tca_sayi <- function(x) suppressWarnings(as.numeric(gsub(",", ".", trimws(x), fixed = TRUE)))

tca_n_metin <- function(n) ifelse(n == 0, "0", maske_n(n, n))

tca_ham_oku <- function(ad) {
  t0 <- Sys.time()
  dt <- data.table::fread(ham_yol(ad), sep = ";", colClasses = "character", encoding = "UTF-8",
                          fill = TRUE, showProgress = FALSE)
  bos <- names(dt)[names(dt) == "" | grepl("^V[0-9]+$", names(dt))]
  if (length(bos) > 0L) dt[, (bos) := NULL]
  sure <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  bilgi <- data.table::data.table(ad = ad, anket = TCA_ANKET, dosya = basename(ham_yol(ad)),
                                  satir = nrow(dt), sutun = ncol(dt), okuma_sn = round(sure, 2))
  list(veri = dt, bilgi = bilgi)
}

tca_bki_z <- function(cinsiyet, yas_ay, kilo_kg, boy_cm) {
  n <- length(cinsiyet)
  z <- rep(NA_real_, n)
  kaynak <- rep(NA_character_, n)
  gecerli <- !is.na(cinsiyet) & cinsiyet %in% c(1, 2) & !is.na(yas_ay) & !is.na(kilo_kg) & !is.na(boy_cm) &
    kilo_kg > 0 & boy_cm > 0
  kucuk <- which(gecerli & yas_ay < TCA_ANTHRO_AY_UST)
  buyuk <- which(gecerli & yas_ay >= TCA_ANTHRO_AY_UST & yas_ay <= 228)
  if (length(kucuk) > 0L) {
    a <- anthro::anthro_zscores(sex = cinsiyet[kucuk], age = yas_ay[kucuk], is_age_in_month = TRUE,
                                weight = kilo_kg[kucuk], lenhei = boy_cm[kucuk])
    z[kucuk] <- a$zbmi
    kaynak[kucuk] <- "WHO 2006"
  }
  if (length(buyuk) > 0L) {
    b <- anthroplus::anthroplus_zscores(sex = cinsiyet[buyuk], age_in_months = yas_ay[buyuk],
                                        height_in_cm = boy_cm[buyuk], weight_in_kg = kilo_kg[buyuk])
    z[buyuk] <- b$zbfa
    kaynak[buyuk] <- "WHO 2007"
  }
  list(z = z, kaynak = kaynak)
}

tca_cocuklar <- function(f, l) {
  cocuk <- f[, list(hane = BIRIMNO, fertno = tca_sayi(FERTNO), cinsiyet = tca_sayi(CINSIYET),
                    yas = tca_sayi(YAS_YIL), yas_ay_bilesen = tca_sayi(YAS_AY),
                    kilo_kg = tca_sayi(KILO), boy_cm = tca_sayi(BOY))]
  liste <- l[, list(hane = BIRIMNO, fertno = tca_sayi(FERTNO), l_cinsiyet = tca_sayi(CINSIYET),
                    l_yas = tca_sayi(YAS_YIL), l_yas_ay = tca_sayi(YAS_AY),
                    anne_evde = tca_sayi(OZ_ANNE_BU_EVDE), anne_fertno = tca_sayi(FERTNO_OZ_ANNE))]
  cocuk <- merge(cocuk, liste, by = c("hane", "fertno"), all.x = TRUE, sort = FALSE)
  uyum <- list(
    listede_yok = sum(is.na(cocuk$l_yas)),
    cinsiyet_uyusmaz = sum(cocuk$cinsiyet != cocuk$l_cinsiyet, na.rm = TRUE),
    yas_uyusmaz = sum(cocuk$yas != cocuk$l_yas | cocuk$yas_ay_bilesen != cocuk$l_yas_ay, na.rm = TRUE)
  )
  anneler <- liste[, list(hane, anne_fertno = fertno, anne_cinsiyet = l_cinsiyet)]
  cocuk <- merge(cocuk, anneler, by = c("hane", "anne_fertno"), all.x = TRUE, sort = FALSE)
  cocuk[, yas_ay := 12 * yas + yas_ay_bilesen]
  cocuk[, bki := bki_hesapla(kilo_kg, boy_cm)]
  cocuk[, anne_hanede := !is.na(anne_fertno) & anne_evde %in% 1 & !is.na(anne_cinsiyet) & anne_cinsiyet == 2 &
          anne_fertno != fertno]
  cocuk[, yas_uygun := !is.na(yas) & yas >= TCA_YAS_ALT & yas <= TCA_YAS_UST]
  z <- tca_bki_z(cocuk$cinsiyet, cocuk$yas_ay, cocuk$kilo_kg, cocuk$boy_cm)
  cocuk[, bkiz := ifelse(yas_uygun, z$z, NA_real_)]
  cocuk[, z_kaynak := ifelse(yas_uygun, z$kaynak, NA_character_)]
  cocuk[, z_var := !is.na(bkiz)]
  cocuk[, z_gecerli := z_var & abs(bkiz) <= TCA_Z_SINIR]
  list(cocuk = cocuk, uyum = uyum, anne_kaydi_yok = sum(!is.na(cocuk$anne_fertno) & cocuk$anne_evde %in% 1 &
                                                           is.na(cocuk$anne_cinsiyet)))
}

tca_gelir <- function(h, l) {
  olcek <- oecd_olcegi(l$BIRIMNO, tca_sayi(l$YAS_YIL))
  hane <- h[, list(hane = BIRIMNO, gelir_hane = tca_sayi(GELIR_HANE), faktor_hane = tca_sayi(FAKTOR_HANE),
                   hane_buyukluk = tca_sayi(HH_BUYUKLUK))]
  hane <- merge(hane, olcek[, list(hane, n_uye, n_14ustu, n_14alti, yas_eksik, olcek)], by = "hane",
                all.x = TRUE, sort = FALSE)
  hane[, gelir_es := gelir_hane / olcek]
  hane[, gelir_dolu := !is.na(gelir_es) & is.finite(gelir_es) & gelir_hane > 0]
  hane
}

tca_ciftler <- function(cocuk, hane) {
  aday <- cocuk[yas_uygun & anne_hanede]
  kiz <- aday[cinsiyet == 2, list(hane, anne_fertno, kiz_fertno = fertno, kiz_yas = yas, kiz_yas_ay = yas_ay,
                                  kiz_bki = bki, kiz_bkiz = bkiz, kiz_z_kaynak = z_kaynak, kiz_z_gecerli = z_gecerli)]
  erkek <- aday[cinsiyet == 1, list(hane, anne_fertno, erkek_fertno = fertno, erkek_yas = yas,
                                    erkek_yas_ay = yas_ay, erkek_bki = bki, erkek_bkiz = bkiz,
                                    erkek_z_kaynak = z_kaynak, erkek_z_gecerli = z_gecerli)]
  ciftler <- merge(kiz, erkek, by = c("hane", "anne_fertno"), allow.cartesian = TRUE, sort = TRUE)
  ciftler <- merge(ciftler, hane, by = "hane", all.x = TRUE, sort = TRUE)
  data.table::setorder(ciftler, hane, kiz_fertno, erkek_fertno)
  ciftler[, cift := seq_len(.N), by = hane]
  ciftler[, z_gecerli := kiz_z_gecerli & erkek_z_gecerli]
  ciftler[, analiz := z_gecerli & gelir_dolu]
  ciftler[, n_cift_hane := sum(analiz), by = hane]
  ciftler[, w := ifelse(analiz, faktor_hane / n_cift_hane, NA_real_)]
  ciftler[, D := kiz_bkiz - erkek_bkiz]
  ciftler[, yas_farki := (kiz_yas_ay - erkek_yas_ay) / 12]
  ciftler[, ort_yas := (kiz_yas_ay + erkek_yas_ay) / 24]
  ciftler[, R := NA_real_]
  ciftler[analiz == TRUE, R := gelir_sirasi(gelir_es, w)]
  ciftler[, q5 := dilim_kes(R, 5L)]
  ciftler[, q10 := dilim_kes(R, 10L)]
  ciftler[, anket := TCA_ANKET]
  ciftler[, `:=`(z_gecerli = as.integer(z_gecerli), gelir_dolu = as.integer(gelir_dolu), analiz = as.integer(analiz),
                 kiz_z_gecerli = NULL, erkek_z_gecerli = NULL, anne_fertno = NULL,
                 kiz_fertno = NULL, erkek_fertno = NULL)]
  data.table::setcolorder(ciftler, c("anket", "hane", "cift", "w", "faktor_hane", "n_cift_hane",
                                     "kiz_yas", "erkek_yas", "kiz_yas_ay", "erkek_yas_ay",
                                     "kiz_bki", "erkek_bki", "kiz_bkiz", "erkek_bkiz", "kiz_z_kaynak", "erkek_z_kaynak",
                                     "D", "yas_farki", "ort_yas", "gelir_hane", "hane_buyukluk", "n_uye", "n_14ustu",
                                     "n_14alti", "yas_eksik", "olcek", "gelir_es", "R", "q5", "q10",
                                     "z_gecerli", "gelir_dolu", "analiz"))
  ciftler[]
}

tca_on_analiz_tanimi <- function(cocuk, hane) {
  v <- cocuk[!is.na(yas) & yas >= 2 & !is.na(bki) & bki >= 10 & bki <= 45 & boy_cm >= 60 & boy_cm <= 210]
  sayim <- merge(v[cinsiyet == 2, list(kiz = .N), by = hane], v[cinsiyet == 1, list(erkek = .N), by = hane],
                 by = "hane")
  list(cift = sum(sayim$kiz * sayim$erkek), hane = nrow(sayim))
}

tca_akis <- function(cocuk, ciftler, hane, l) {
  ay <- ciftler
  hane_say <- function(x) data.table::uniqueN(x)
  akis <- data.table::rbindlist(list(
    list(1L, "Household file: households", nrow(hane), "household"),
    list(2L, "Household roster: members", nrow(l), "person"),
    list(3L, "Household roster: members aged 0–17 years", sum(tca_sayi(l$YAS_YIL) <= 17, na.rm = TRUE), "child"),
    list(4L, "Child file (0–17 years): children", nrow(cocuk), "child"),
    list(5L, "Child file (0–17 years): households", hane_say(cocuk$hane), "household"),
    list(6L, "Children aged 2–17 years", sum(cocuk$yas_uygun), "child"),
    list(7L, "Aged 2–17 years, biological mother listed in the household", sum(cocuk$yas_uygun & cocuk$anne_hanede), "child"),
    list(8L, "Aged 2–17 years, BMI-for-age z-score computable", sum(cocuk$yas_uygun & cocuk$z_var), "child"),
    list(9L, "Aged 2–17 years, |BMI-for-age z-score| > 5 (excluded)", sum(cocuk$yas_uygun & cocuk$z_var & !cocuk$z_gecerli), "child"),
    list(10L, "Aged 2–17 years, plausible BMI-for-age z-score", sum(cocuk$yas_uygun & cocuk$z_gecerli), "child"),
    list(11L, "Sister–brother pairs aged 2–17 years with the same biological mother", nrow(ay), "pair"),
    list(12L, "Households with such pairs (same biological mother)", hane_say(ay$hane), "household"),
    list(13L, "Pairs with plausible z-scores for both siblings", sum(ay$z_gecerli), "pair"),
    list(14L, "Households with pairs with plausible z-scores for both siblings", hane_say(ay[z_gecerli == 1L, hane]), "household"),
    list(15L, "Pairs with household income reported (analysis sample)", sum(ay$analiz), "pair"),
    list(16L, "Households in the analysis sample", hane_say(ay[analiz == 1L, hane]), "household")
  ))
  data.table::setnames(akis, c("adim", "aciklama", "n", "birim"))
  akis[]
}

tca_kapi <- function(cocuk, hane, ciftler, on_tanim) {
  bizim <- c(nrow(cocuk), nrow(hane), on_tanim$cift, on_tanim$hane)
  talimat_tanimi <- c(NA, NA, sum(ciftler$analiz), data.table::uniqueN(ciftler[analiz == 1L, hane]))
  kapi <- data.table::copy(TCA_KAPI)
  kapi[, bizim_on_analiz_tanimi := bizim]
  kapi[, bizim_talimat_tanimi := talimat_tanimi]
  kapi[, tutuyor := talimat == bizim_on_analiz_tanimi]
  kapi[, fark_nedeni := ifelse(!tutuyor, "Tutmuyor: neden araştırılmalı.", c(
    "Fark yok: çocuk dosyasının satır sayısı.",
    "Fark yok: hane dosyasının satır sayısı; çocuk, liste ve hane dosyalarında aynı hane sayısı.",
    paste0("Ön analiz tanımıyla (aynı hanedeki bütün kız × erkek çocuklar, 2–17 yaş, veri içi BKİ 10–45 ve boy 60–210 cm) aynı sayı. ",
           "Talimat 4.8 tanımı (aynı öz anne, DSÖ z puanı, |z| ≤ 5) daha dardır; analiz örneklemi ikinci sütundadır."),
    "Ön analiz tanımıyla aynı; talimat 4.8 tanımındaki hane sayısı ikinci sütundadır."
  ))]
  kapi[]
}

tca_sozluk <- function() {
  data.table::data.table(
    degisken = c("anket", "hane", "cift", "w", "faktor_hane", "n_cift_hane", "kiz_yas", "erkek_yas", "kiz_yas_ay",
                 "erkek_yas_ay", "kiz_bki", "erkek_bki", "kiz_bkiz", "erkek_bkiz", "kiz_z_kaynak", "erkek_z_kaynak",
                 "D", "yas_farki", "ort_yas", "gelir_hane", "hane_buyukluk", "n_uye", "n_14ustu", "n_14alti",
                 "yas_eksik", "olcek", "gelir_es", "R", "q5", "q10", "z_gecerli", "gelir_dolu", "analiz",
                 "katman", "ibbs1", "yoksun"),
    tanim = c("Anket adı",
              "Hane kimliği",
              "Hane içinde çift sıra numarası (kızın, sonra erkeğin fert numarasına göre)",
              "Çift ağırlığı: FAKTOR_HANE bölü hanedeki analiz çifti sayısı; analiz dışı çiftlerde boş",
              "Hane ağırlığı",
              "Hanedeki analiz çifti sayısı",
              "Kızın yaşı (tamamlanmış yıl)",
              "Erkek kardeşin yaşı (tamamlanmış yıl)",
              "Kızın yaşı (ay) = 12 × YAS_YIL + YAS_AY",
              "Erkek kardeşin yaşı (ay) = 12 × YAS_YIL + YAS_AY",
              "Kızın BKİ'si (kg/m²), bakım verenin bildirdiği kilo ve boydan",
              "Erkek kardeşin BKİ'si (kg/m²)",
              "Kızın yaşa göre BKİ z puanı (DSÖ büyüme referansı)",
              "Erkek kardeşin yaşa göre BKİ z puanı (DSÖ büyüme referansı)",
              "Kızın z puanının referansı: WHO 2006 (24–59 ay, anthro) ya da WHO 2007 (60–215 ay, anthroplus)",
              "Erkek kardeşin z puanının referansı",
              "Kardeş içi fark: kiz_bkiz eksi erkek_bkiz (z birimi)",
              "Yaş farkı: (kiz_yas_ay eksi erkek_yas_ay) / 12, yıl",
              "Ortalama yaş: (kiz_yas_ay + erkek_yas_ay) / 24, yıl",
              "Hanenin aylık ortalama net geliri (TL, son 12 ay)",
              "Hanehalkı büyüklüğü (hane dosyası)",
              "Fert listesindeki üye sayısı",
              "14 yaş ve üzeri üye sayısı",
              "14 yaşından küçük üye sayısı",
              "Yaşı eksik üye sayısı",
              "Değiştirilmiş OECD eşdeğerlik ölçeği (ilk 14+ üye 1, diğer 14+ üyeler 0,5, 14 yaş altı 0,3)",
              "Eşdeğer gelir: gelir_hane / olcek",
              "Gelir sırası: analiz çiftleri içinde w ile ağırlıklı kesirli sıra (0 en yoksul, 1 en zengin; bağlarda ortalama sıra)",
              "Gelir beşliği (R'den)",
              "Gelir ondalığı (R'den)",
              "İki kardeşin de z puanı hesaplanabilir ve |z| ≤ 5 (1/0)",
              "Eşdeğer gelir hesaplanabilir ve GELIR_HANE > 0 (1/0)",
              "Analiz örneklemi: z_gecerli × gelir_dolu (1/0)",
              "TÇA'da yok: mikro veride bölge değişkeni bulunmadığından bölge katmanı kurulamaz",
              "TÇA'da yok: mikro veride İBBS değişkeni bulunmaz",
              "TÇA'da yok: öğün karşılanabilirliği maddesi sorulmamış"),
    kaynak = c("", "Hane ve fert dosyaları: BIRIMNO", "", "Hane: FAKTOR_HANE", "Hane: FAKTOR_HANE", "",
               "0–17 fert: YAS_YIL", "0–17 fert: YAS_YIL", "0–17 fert: YAS_YIL, YAS_AY", "0–17 fert: YAS_YIL, YAS_AY",
               "0–17 fert: KILO, BOY", "0–17 fert: KILO, BOY", "0–17 fert: CINSIYET, YAS_YIL, YAS_AY, KILO, BOY",
               "0–17 fert: CINSIYET, YAS_YIL, YAS_AY, KILO, BOY", "", "", "", "", "", "Hane: GELIR_HANE",
               "Hane: HH_BUYUKLUK", "Fert listesi", "Fert listesi: YAS_YIL", "Fert listesi: YAS_YIL",
               "Fert listesi: YAS_YIL", "Fert listesi: YAS_YIL", "", "", "", "", "", "", "", "", "", ""),
    kodlama_birim = c("metin", "metin", "tam sayı", "kişi", "kişi", "tam sayı", "yıl", "yıl", "ay", "ay",
                      "kg/m²", "kg/m²", "z", "z", "metin", "metin", "z", "yıl", "yıl", "TL/ay", "kişi",
                      "kişi", "kişi", "kişi", "kişi", "eşdeğer kişi", "TL/ay", "0–1", "1–5", "1–10",
                      "0/1", "0/1", "0/1", "", "", ""),
    not = c("", "", "", "Talimat Bölüm 2: bir hanede birden çok kardeş çifti varsa ağırlık çift sayısına bölünür",
            "", "", "", "", "Kayıt deseni: YAS_AY ayların yıl dışındaki bileşenidir (0–11)", "",
            "Kilo ve boyu bakım veren bildirmiştir; iki kardeş için aynı kişidir", "",
            "|z| > 5 olan çocuk çiftten çıkarılır (DSÖ işaretleme sınırı)", "", "", "",
            "Sıra hane düzeyindedir: w'nin hane içi toplamı FAKTOR_HANE olduğundan çift ağırlıklı sıra, hane ağırlıklı sıraya eşittir",
            "", "", "Kayıt deseni: sürekli TL tutarı; sıfır ya da boş değer yok", "", "", "", "", "",
            "Ortak işlev oecd_olcegi()", "", "", "Yalnız betimsel gösterim içindir", "", "", "", "",
            "", "", "")
  )
}

TBSA2017_KAYNAK <- "https://hsgm.saglik.gov.tr/depo/birimler/saglikli-beslenme-ve-hareketli-hayat-db/Dokumanlar/Ingilizce_Yayinlar/TBSA_2017_Ozet_Bulgular_ENGpdf.pdf"
TBSA2017_BELGE <- file.path(VERI_KOK, "dis_tablolar", "tbsa2017_belge", "TBSA_2017_Ozet_Bulgular_ENG.pdf")

tbsa2017_tablosu <- function() {
  data.table::data.table(
    ibbs1 = c("TR1", "TR2", "TR3", "TR4", "TR5", "TR6", "TR7", "TR8", "TR9", "TRA", "TRB", "TRC", "TR"),
    bolge = c("İstanbul", "Batı Marmara", "Ege", "Doğu Marmara", "Batı Anadolu", "Akdeniz", "Orta Anadolu",
              "Batı Karadeniz", "Doğu Karadeniz", "Kuzeydoğu Anadolu", "Ortadoğu Anadolu", "Güneydoğu Anadolu",
              "Türkiye"),
    belgedeki_ad = c("Istanbul", "Western Marmara", "Aegean", "East Marmara", "West Anatolia", "Mediterranean",
                     "Central Anatolia", "West Black Sea", "East Black Sea", "Northeast Anatolia",
                     "Central East Anatolia", "Southeast Anatolia", "OVERALL"),
    erkek_obez = c(26.2, 26.5, 28.6, 24.9, 25.8, 25.4, 25.5, 29.1, 22.7, 16.2, 12.6, 17.1, 24.6),
    kadin_obez = c(35.1, 44.0, 37.8, 40.1, 39.0, 39.5, 49.2, 47.1, 48.2, 34.9, 38.3, 32.9, 39.1),
    genel_obez = c(30.7, 33.7, 33.1, 32.0, 32.6, 32.1, 36.9, 37.5, 35.4, 24.7, 24.5, 24.2, 31.5),
    birim = "yüzde, 15 yaş ve üzeri, ölçülmüş BKİ ≥ 30 kg/m²",
    kaynak_sayfa = 2L
  )
}

tbsa2017_belgeden_oku <- function(belge = TBSA2017_BELGE) {
  arac <- Sys.which("pdftotext")
  if (!file.exists(belge) || !nzchar(arac)) return(NULL)
  metin <- suppressWarnings(system2(arac, c("-layout", "-f", "2", "-l", "2", shQuote(belge), "-"),
                                    stdout = TRUE, stderr = FALSE))
  tablo <- tbsa2017_tablosu()
  sonuc <- data.table::rbindlist(lapply(seq_len(nrow(tablo)), function(i) {
    ad <- tablo$belgedeki_ad[i]
    satir <- grep(paste0("^\\s*", ad, "\\s+[0-9]"), metin, value = TRUE)
    if (length(satir) != 1L) {
      return(data.table::data.table(ibbs1 = tablo$ibbs1[i], belge_erkek = NA_real_, belge_kadin = NA_real_,
                                    belge_genel = NA_real_))
    }
    s <- as.numeric(regmatches(satir, gregexpr("[0-9]+\\.[0-9]+", satir))[[1]])
    if (ad == "OVERALL") {
      erkek <- grep("^\\s*Males\\s+[0-9]", metin, value = TRUE)
      kadin <- grep("^\\s*Females\\s+[0-9]", metin, value = TRUE)
      sayi_al <- function(x) as.numeric(regmatches(x, gregexpr("[0-9]+\\.[0-9]+", x))[[1]])
      return(data.table::data.table(ibbs1 = tablo$ibbs1[i], belge_erkek = sayi_al(erkek[1])[2],
                                    belge_kadin = sayi_al(kadin[1])[2], belge_genel = s[2]))
    }
    data.table::data.table(ibbs1 = tablo$ibbs1[i], belge_erkek = s[4], belge_kadin = s[5], belge_genel = s[6])
  }))
  sonuc
}

tbsa2017_yaz <- function() {
  tablo <- tbsa2017_tablosu()
  belge <- tbsa2017_belgeden_oku()
  if (is.null(belge)) {
    tablo[, dogrulama := "Belge okunamadı: talimattaki değerler, doğrulanmadı"]
    log_yaz("TBSA 2017 belgesi okunamadı; talimattaki tablo doğrulanmadan yazıldı.")
  } else {
    k <- merge(tablo, belge, by = "ibbs1", sort = FALSE)
    k[, tutuyor := abs(erkek_obez - belge_erkek) < 1e-9 & abs(kadin_obez - belge_kadin) < 1e-9 &
        abs(genel_obez - belge_genel) < 1e-9]
    k[is.na(tutuyor), tutuyor := FALSE]
    data.table::fwrite(k[, list(ibbs1, bolge, belgedeki_ad, erkek_obez, belge_erkek, kadin_obez, belge_kadin,
                                genel_obez, belge_genel, tutuyor)],
                       file.path(YOL$denetim, "tbsa2017_dogrulama.csv"))
    if (!all(k$tutuyor)) stop("TBSA 2017 tablosu belgeyle tutmuyor: ", paste(k[tutuyor == FALSE, ibbs1], collapse = ", "))
    tablo[, dogrulama := paste0("Belgeden doğrulandı (sayfa 2), MD5 ", md5_hesapla(TBSA2017_BELGE))]
    log_yaz("TBSA 2017: 13 satırın hepsi belgeyle tutuyor.")
  }
  tablo[, kaynak := TBSA2017_KAYNAK]
  data.table::fwrite(tablo, file.path(YOL$dis_tablolar, "tbsa2017_bolge_cinsiyet.csv"), bom = FALSE)
  invisible(tablo)
}

oku_tca <- function() {
  ham_veri_dogrula(adlar = unname(TCA_ADLAR), dur = TRUE, yaz = FALSE)
  okunan <- lapply(TCA_ADLAR, tca_ham_oku)
  bilgiler <- data.table::rbindlist(lapply(okunan, `[[`, "bilgi"))
  data.table::fwrite(bilgiler, file.path(YOL$denetim, "okuma_tca2022.csv"))
  f <- okunan$fert$veri
  l <- okunan$liste$veri
  h <- okunan$hane$veri
  rm(okunan)
  log_yaz("TÇA okundu: ", paste0(bilgiler$dosya, " ", bilgiler$satir, "×", bilgiler$sutun, collapse = "; "))

  co <- tca_cocuklar(f, l)
  cocuk <- co$cocuk
  log_yaz("Çocuk dosyası–fert listesi uyumu: listede olmayan ", tca_n_metin(co$uyum$listede_yok),
          ", cinsiyet uyuşmayan ", tca_n_metin(co$uyum$cinsiyet_uyusmaz), ", yaş uyuşmayan ",
          tca_n_metin(co$uyum$yas_uyusmaz), ", annesi hanede deyip anne kaydı bulunmayan ", tca_n_metin(co$anne_kaydi_yok))
  hane <- tca_gelir(h, l)
  log_yaz("Gelir: GELIR_HANE boş ", tca_n_metin(sum(is.na(hane$gelir_hane))), ", sıfır ya da negatif ",
          tca_n_metin(sum(hane$gelir_hane <= 0, na.rm = TRUE)), ", ölçeği hesaplanamayan ",
          tca_n_metin(sum(is.na(hane$olcek))), ", 14+ üyesi olmayan ", tca_n_metin(sum(hane$n_14ustu == 0, na.rm = TRUE)))

  ciftler <- tca_ciftler(cocuk, hane)
  turetilmis_yaz(ciftler, "kardesler_tca2022")

  akis <- tca_akis(cocuk, ciftler, hane, l)
  akis_kaydet(akis, TCA_KOD)

  on_tanim <- tca_on_analiz_tanimi(cocuk, hane)
  kapi <- tca_kapi(cocuk, hane, ciftler, on_tanim)
  data.table::fwrite(kapi, file.path(YOL$onbellek, "kapi_tca2022.csv"))
  kapi_gorunen <- data.table::copy(kapi)
  kapi_gorunen[, bizim_on_analiz_tanimi := maske_n(bizim_on_analiz_tanimi, bizim_on_analiz_tanimi)]
  kapi_gorunen[!is.na(bizim_talimat_tanimi), bizim_talimat_tanimi := as.integer(bizim_talimat_tanimi)]
  data.table::fwrite(kapi_gorunen, file.path(YOL$denetim, "kapi_tca2022.csv"))

  z_ozet <- cocuk[yas_uygun == TRUE, list(cocuk = .N, z_var = sum(z_var), z_gecerli = sum(z_gecerli),
                                          z_buyuk = sum(z_var & bkiz > TCA_Z_SINIR),
                                          z_kucuk = sum(z_var & bkiz < -TCA_Z_SINIR)), keyby = list(z_kaynak)]
  z_ozet[, z_kaynak := ifelse(is.na(z_kaynak), "hesaplanamadı", z_kaynak)]
  data.table::fwrite(tablo_maskele(z_ozet, c("cocuk"), c("z_var", "z_gecerli", "z_buyuk", "z_kucuk")),
                     file.path(YOL$denetim, "tca2022_z_ozeti.csv"))

  sozluk <- tca_sozluk()
  data.table::fwrite(sozluk, file.path(YOL$denetim, "sozluk_tca2022.csv"), bom = FALSE)

  tbsa2017_yaz()

  log_yaz("Kardeş çiftleri: ", sum(ciftler$analiz), " analiz çifti, ",
          data.table::uniqueN(ciftler[analiz == 1L, hane]), " hane; ön analiz tanımıyla ", on_tanim$cift, " çift, ",
          on_tanim$hane, " hane.")
  invisible(akis)
}
