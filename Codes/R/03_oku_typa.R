TYPA_ANKET <- "TYPA 2023"
TYPA_KAPSAM <- "ikisi de 50+"
TYPA_KAPSAM_DISI <- "en az bir eşi 50 yaşından küçük"
TYPA_ZINCIR_KOD <- list(c("cift_analiz", "cift_akla_yatkin", "cift_yas18", "cift_iki_gorusme", "cift_ikisi_50ustu"),
                        c("hane_analiz", "hane_iki_gorusme"),
                        c("cift_ikisi_kendisi_analiz", "cift_ikisi_kendisi_gorusme"),
                        c("yetiskin_grup_belli", "yetiskin_akla_yatkin", "yetiskin_tum", "fert_gorusme"))
TYPA_GIZLI_KOD <- c("cift_en_az_biri_50alti", "cift_yalniz_kadin_50alti", "cift_yalniz_koca_50alti", "cift_ikisi_50alti")
TYPA_AD <- "typa2023"

TYPA_FERT_SUTUNLAR <- c("BIRIMNO", "FERTNO", "CINSIYET", "YAS_YIL", "MEDENI_DURUM", "EGITIM_DURUM", "CEVAP_VEREN", "ES",
                        "YASLI_ISGUCU_FAAL_DURUM", "FERT_BOY", "FERT_KILO", "TUTUN_KULLANIM", "AKTIFLIK_DURUM",
                        "FIZIKSEL_AKTIVITE_SIKLIK", "FAKTOR_FERT", "IBBS_1")
TYPA_LISTE_SUTUNLAR <- c("BIRIMNO", "FERTNO", "CINSIYET", "YAS_YIL", "FERTNO_ES", "EGITIM_DURUM", "MEDENI_DURUM", "IBBS_1")
TYPA_HANE_SUTUNLAR <- c("BIRIMNO", "HANE_GELIR_AYLIK", "FAKTOR_HANE", "IBBS_1")

TYPA_EGITIM_YUKSEK <- c(511L, 512L, 521L, 522L, 53L)
TYPA_ES_YOK_KODU <- 99L

TYPA_KISI_DEGISKENLERI <- c("yas", "boy_cm", "kilo_kg", "bki", "obez", "fazla", "zayif", "egitim4", "calisiyor", "efor3",
                            "boszaman_hic", "tutun_gunluk", "kilo_yuvarlak", "boy_yuvarlak", "kendisi")

typa_sayi <- function(x, ad = "") {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  y <- suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
  bozuk <- sum(!is.na(x) & is.na(y))
  if (bozuk > 0L) stop("Sayıya çevrilemeyen değer (", ad, "): ", bozuk, " hücre")
  y
}

typa_kod <- function(x, ad = "") {
  y <- typa_sayi(x, ad)
  if (any(!is.na(y) & y != round(y))) stop("Tam sayı olmayan kod: ", ad)
  as.integer(y)
}

typa_egitim4 <- function(kod) {
  data.table::fcase(kod %in% c(1L, 2L), 1L,
                    kod == 3L, 2L,
                    kod == 4L, 3L,
                    kod %in% TYPA_EGITIM_YUKSEK, 4L,
                    default = NA_integer_)
}

typa_ikili <- function(kosul, kod) {
  sonuc <- as.integer(kosul)
  sonuc[is.na(kod)] <- NA_integer_
  sonuc
}

typa_ham_oku <- function() {
  oku <- function(ad, sutunlar) {
    yol <- ham_yol(ad)
    t0 <- Sys.time()
    baslik <- names(data.table::fread(yol, sep = ";", nrows = 0L, encoding = "UTF-8"))
    eksik <- setdiff(sutunlar, baslik)
    if (length(eksik) > 0L) stop(ad, " dosyasında olmayan sütun: ", paste(eksik, collapse = ", "))
    dt <- data.table::fread(yol, sep = ";", select = sutunlar, colClasses = "character", encoding = "UTF-8",
                            na.strings = c("", "NA"))
    satir_toplam <- nrow(dt)
    list(veri = dt,
         boyut = data.table::data.table(ad = ad, dosya = ham_yol_gorunen(ad), satir = satir_toplam,
                                        sutun = length(baslik), md5_tutuyor = md5_dogrula(yol, ad_satiri(HAM_VERI, ad)$md5),
                                        okuma_sn = round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 2)))
  }
  f <- oku("typa2023_fert", TYPA_FERT_SUTUNLAR)
  l <- oku("typa2023_fertlist", TYPA_LISTE_SUTUNLAR)
  h <- oku("typa2023_hane", TYPA_HANE_SUTUNLAR)
  boyut <- data.table::rbindlist(list(f$boyut, l$boyut, h$boyut))
  if (!all(boyut$md5_tutuyor)) stop("TYPA ham dosyalarından birinin MD5 değeri tutmuyor.")
  list(fert = f$veri, liste = l$veri, hane = h$veri, boyut = boyut)
}

typa_liste_hazirla <- function(liste) {
  L <- liste[, list(hane = BIRIMNO,
                    fert = typa_kod(FERTNO, "FERTNO"),
                    cins = typa_kod(CINSIYET, "CINSIYET"),
                    yas = typa_sayi(YAS_YIL, "YAS_YIL"),
                    es_ham = typa_kod(FERTNO_ES, "FERTNO_ES"),
                    egitim_kod = typa_kod(EGITIM_DURUM, "EGITIM_DURUM"),
                    ibbs1_liste = IBBS_1)]
  if (anyDuplicated(L, by = c("hane", "fert")) > 0L) stop("Liste dosyasında hane ve fert numarası tekil değil.")
  if (any(!L$cins %in% c(1L, 2L))) stop("Liste dosyasında 1 ve 2 dışında cinsiyet kodu var.")
  L[, egitim4 := typa_egitim4(egitim_kod)]
  L[, es_no := data.table::fifelse(es_ham == TYPA_ES_YOK_KODU, NA_integer_, es_ham)]
  uyeler <- L[, list(hane, es_no = fert, es_uye = TRUE)]
  L <- merge(L, uyeler, by = c("hane", "es_no"), all.x = TRUE, sort = FALSE)
  L[is.na(es_uye), es_uye := FALSE]
  L[, es_gecerli := !is.na(es_no) & es_uye & es_no != fert]
  data.table::setkey(L, hane, fert)
  L[]
}

typa_kisi_hazirla <- function(fert) {
  F <- fert[, list(hane = BIRIMNO,
                   fert = typa_kod(FERTNO, "FERTNO"),
                   cins_f = typa_kod(CINSIYET, "CINSIYET"),
                   yas_f = typa_sayi(YAS_YIL, "YAS_YIL"),
                   medeni = typa_kod(MEDENI_DURUM, "MEDENI_DURUM"),
                   cevap = typa_kod(CEVAP_VEREN, "CEVAP_VEREN"),
                   es_f = typa_kod(ES, "ES"),
                   faal = typa_kod(YASLI_ISGUCU_FAAL_DURUM, "YASLI_ISGUCU_FAAL_DURUM"),
                   boy_cm = typa_sayi(FERT_BOY, "FERT_BOY"),
                   kilo_kg = typa_sayi(FERT_KILO, "FERT_KILO"),
                   tutun = typa_kod(TUTUN_KULLANIM, "TUTUN_KULLANIM"),
                   aktif = typa_kod(AKTIFLIK_DURUM, "AKTIFLIK_DURUM"),
                   fizik = typa_kod(FIZIKSEL_AKTIVITE_SIKLIK, "FIZIKSEL_AKTIVITE_SIKLIK"),
                   w_fert = typa_sayi(FAKTOR_FERT, "FAKTOR_FERT"),
                   ibbs1_fert = IBBS_1)]
  if (anyDuplicated(F, by = c("hane", "fert")) > 0L) stop("Fert dosyasında hane ve fert numarası tekil değil.")
  F[, akla_yatkin := akla_yatkin(boy_cm, kilo_kg)]
  F[, bki := data.table::fifelse(akla_yatkin, bki_hesapla(kilo_kg, boy_cm), NA_real_)]
  F[, `:=`(obez = as.integer(bki >= 30), fazla = as.integer(bki >= 25), zayif = as.integer(bki < 18.5))]
  F[, calisiyor := typa_ikili(faal == 1L, faal)]
  F[, efor3 := data.table::fcase(calisiyor == 0L, 1L,
                                 calisiyor == 1L & aktif == 1L, 2L,
                                 calisiyor == 1L & aktif %in% c(2L, 3L), 3L,
                                 default = NA_integer_)]
  F[, boszaman_hic := typa_ikili(fizik == 5L, fizik)]
  F[, tutun_gunluk := typa_ikili(tutun == 1L, tutun)]
  F[, kilo_yuvarlak := typa_ikili(son_basamak_0_5(kilo_kg), kilo_kg)]
  F[, boy_yuvarlak := typa_ikili(son_basamak_0_5(boy_cm), boy_cm)]
  F[, kendisi := typa_ikili(cevap == 1L, cevap)]
  data.table::setkey(F, hane, fert)
  F[]
}

typa_hane_hazirla <- function(hane, L) {
  H <- hane[, list(hane = BIRIMNO,
                   hane_gelir = typa_sayi(HANE_GELIR_AYLIK, "HANE_GELIR_AYLIK"),
                   w_hane = typa_sayi(FAKTOR_HANE, "FAKTOR_HANE"),
                   ibbs1 = IBBS_1)]
  if (anyDuplicated(H$hane) > 0L) stop("Hane dosyasında hane numarası tekil değil.")
  O <- oecd_olcegi(L$hane, L$yas)
  H <- merge(H, O[, list(hane, hane_buyukluk = n_uye, oecd_olcek = olcek, yas_eksik)], by = "hane", all.x = TRUE)
  H[, gelir_dolu := !is.na(hane_gelir) & hane_gelir > 0 & !is.na(oecd_olcek)]
  H[, gelir_es := data.table::fifelse(gelir_dolu, hane_gelir / oecd_olcek, NA_real_)]
  data.table::setkey(H, hane)
  H[]
}

typa_esleri_bul <- function(L) {
  E <- L[es_gecerli == TRUE, list(hane, fert, es_no, cins)]
  B <- L[, list(hane, es_no_b = fert, es_of_b = es_no, cins_b = cins)]
  M <- merge(E, B, by.x = c("hane", "es_no"), by.y = c("hane", "es_no_b"), all.x = TRUE, sort = FALSE)
  M[, karsilikli := !is.na(es_of_b) & es_of_b == fert]
  P <- M[karsilikli == TRUE & fert < es_no]
  P[, ayni_cins := cins == cins_b]
  list(baglar = M, ciftler = P)
}

typa_ciftleri_kur <- function(P, L, F, H) {
  KE <- P[ayni_cins == FALSE, list(hane,
                                   k_fert = data.table::fifelse(cins == 2L, fert, es_no),
                                   e_fert = data.table::fifelse(cins == 2L, es_no, fert))]
  liste_es <- function(onek) {
    x <- L[, list(hane, fert, yas, egitim4, ibbs1_liste)]
    data.table::setnames(x, c("fert", "yas", "egitim4", "ibbs1_liste"),
                         paste0(onek, c("fert", "yas", "egitim4", "ibbs1_liste")))
    x
  }
  fert_es <- function(onek) {
    x <- F[, c("hane", "fert", "w_fert", "ibbs1_fert", setdiff(TYPA_KISI_DEGISKENLERI, c("yas", "egitim4"))), with = FALSE]
    x[, gorusme := 1L]
    data.table::setnames(x, setdiff(names(x), "hane"), paste0(onek, setdiff(names(x), "hane")))
    x
  }
  C <- merge(KE, liste_es("k_"), by = c("hane", "k_fert"), all.x = TRUE)
  C <- merge(C, liste_es("e_"), by = c("hane", "e_fert"), all.x = TRUE)
  C <- merge(C, fert_es("k_"), by = c("hane", "k_fert"), all.x = TRUE)
  C <- merge(C, fert_es("e_"), by = c("hane", "e_fert"), all.x = TRUE)
  C[is.na(k_gorusme), k_gorusme := 0L]
  C[is.na(e_gorusme), e_gorusme := 0L]
  C <- merge(C, H[, list(hane, w = w_hane, ibbs1, hane_gelir, hane_buyukluk, oecd_olcek, gelir_dolu, gelir_es)],
             by = "hane", all.x = TRUE)
  C[, katman := ibbs1]
  C[, ikisi_50 := as.integer(k_yas >= 50 & e_yas >= 50)]
  C[, iki_gorusme := as.integer(k_gorusme == 1L & e_gorusme == 1L)]
  C[, yas18 := as.integer(k_yas >= 18 & e_yas >= 18)]
  C[, akla_yatkin := as.integer(iki_gorusme == 1L & !is.na(k_bki) & !is.na(e_bki))]
  C[, gelir_dolu := as.integer(gelir_dolu)]
  C[, analiz := iki_gorusme * yas18 * akla_yatkin * gelir_dolu]
  C[, ikisi_kendisi := data.table::fifelse(iki_gorusme == 1L, as.integer(k_kendisi == 1L & e_kendisi == 1L), NA_integer_)]
  C[, D := k_bki - e_bki]
  C[, tip := data.table::fcase(k_obez == 0L & e_obez == 0L, 1L,
                               k_obez == 1L & e_obez == 0L, 2L,
                               k_obez == 0L & e_obez == 1L, 3L,
                               k_obez == 1L & e_obez == 1L, 4L,
                               default = NA_integer_)]
  C[, uyumsuz := data.table::fifelse(is.na(tip), NA_integer_, as.integer(tip %in% c(2L, 3L)))]
  C[, obez_es_kadin := data.table::fcase(tip == 2L, 1L, tip == 3L, 0L, default = NA_integer_)]
  C[, k_buyuk := data.table::fifelse(is.na(D), NA_integer_, as.integer(k_bki > e_bki))]
  C[, gelir_es := data.table::fifelse(gelir_dolu == 1L, gelir_es, NA_real_)]
  C[, R := NA_real_]
  C[analiz == 1L, R := gelir_sirasi(gelir_es, w)]
  C[, `:=`(q5 = dilim_kes(R, 5L), q10 = dilim_kes(R, 10L))]
  C[, anket := TYPA_ANKET]
  C[, kapsam := data.table::fifelse(ikisi_50 == 1L, TYPA_KAPSAM, TYPA_KAPSAM_DISI)]
  data.table::setorder(C, hane, k_fert)
  C[, cift := seq_len(.N)]
  kisi <- unlist(lapply(c("k_", "e_"), function(o) paste0(o, TYPA_KISI_DEGISKENLERI)))
  sira <- c("anket", "kapsam", "hane", "cift", "k_fert", "e_fert", "w", "katman", "ibbs1",
            "ikisi_50", "iki_gorusme", "yas18", "akla_yatkin", "gelir_dolu", "analiz", "ikisi_kendisi",
            kisi, "D", "tip", "uyumsuz", "obez_es_kadin", "k_buyuk",
            "hane_gelir", "hane_buyukluk", "oecd_olcek", "gelir_es", "R", "q5", "q10")
  denetim <- list(
    ibbs_uyusmaz = C[, sum(k_ibbs1_liste != ibbs1 | e_ibbs1_liste != ibbs1, na.rm = TRUE) +
                       sum((k_gorusme == 1L & k_ibbs1_fert != ibbs1) | (e_gorusme == 1L & e_ibbs1_fert != ibbs1), na.rm = TRUE)],
    w_eksik = C[analiz == 1L, sum(!agirlik_gecerli(rep(1, .N), w))]
  )
  list(ciftler = C[, sira, with = FALSE], denetim = denetim, tum = C)
}

typa_yetiskinleri_kur <- function(L, F, H) {
  Y <- merge(F, L[, list(hane, fert, cins, yas, es_gecerli)], by = c("hane", "fert"), all.x = TRUE)
  if (any(is.na(Y$cins))) stop("Fert dosyasındaki bir kişi liste dosyasında yok.")
  uyusmaz <- Y[, c(cinsiyet = sum(cins != cins_f), yas = sum(abs(yas - yas_f) > 0))]
  Y <- merge(Y, H[, list(hane, w_hane, ibbs1, gelir_dolu, gelir_es)], by = "hane", all.x = TRUE)
  Y[, kadin := as.integer(cins == 2L)]
  Y[, yas18 := as.integer(yas >= 18)]
  Y[, grup := data.table::fcase(es_gecerli, 1L,
                                medeni == 1L, 2L,
                                medeni %in% c(3L, 4L), 3L,
                                medeni == 2L, 4L,
                                default = NA_integer_)]
  Y[, R := NA_real_]
  Y[yas18 == 1L & akla_yatkin & gelir_dolu, R := gelir_sirasi(gelir_es, w_fert)]
  Y[, `:=`(anket = TYPA_ANKET, w = w_fert, katman = ibbs1, akla_yatkin = as.integer(akla_yatkin))]
  es_capraz <- Y[, list(n = .N), keyby = list(es_gecerli, es_f)]
  data.table::setorder(Y, hane, fert)
  sira <- c("anket", "hane", "fert", "w", "kadin", "yas", "bki", "obez", "fazla", "akla_yatkin", "yas18", "R",
            "grup", "ibbs1", "katman", "gelir_es")
  list(yetiskinler = Y[, sira, with = FALSE], uyusmaz = uyusmaz, es_capraz = es_capraz, tum = Y)
}

typa_akis_kur <- function(ham, L, F, H, esler, C, Y) {
  M <- esler$baglar
  P <- esler$ciftler
  K <- C
  ikisi50 <- K[ikisi_50 == 1L]
  gor <- K[iki_gorusme == 1L]
  an <- K[analiz == 1L]
  fert_esi_50alti <- K[, sum(k_yas >= 50 & e_yas < 50 & k_gorusme == 1L) + sum(e_yas >= 50 & k_yas < 50 & e_gorusme == 1L)]
  esi_50alti_kisi <- K[, sum(k_yas >= 50 & e_yas < 50) + sum(e_yas >= 50 & k_yas < 50)]
  satir <- function(kod, aciklama, n, birim, kapi = NA_real_) {
    data.table::data.table(kod = kod, aciklama = aciklama, n = as.numeric(n), birim = birim, kapi_degeri = as.numeric(kapi))
  }
  a <- data.table::rbindlist(list(
    satir("liste_fert", "Fert listesi dosyasındaki fert satırı (bütün yaşlar)", nrow(L), "fert", 51978),
    satir("hane_tum", "Hane dosyasındaki hane satırı", nrow(H), "hane", 18871),
    satir("fert_gorusme", "50+ fert görüşmesi (fert dosyası satırı)", nrow(F), "fert", 29785),
    satir("liste_es_bos", "Listede FERTNO_ES boş", L[, sum(is.na(es_ham))], "fert"),
    satir("liste_es_99", "Listede FERTNO_ES = 99 (eşi hanede değil)", L[, sum(es_ham == TYPA_ES_YOK_KODU, na.rm = TRUE)], "fert"),
    satir("liste_es_dolu", "Listede eşi hanede gösterilen fert (FERTNO_ES dolu ve 99 dışı)", L[, sum(!is.na(es_no))], "fert"),
    satir("liste_es_gecersiz", "FERTNO_ES hanede bulunmayan bir sıra numarasını ya da kişinin kendisini gösteriyor", L[, sum(!is.na(es_no) & !es_gecerli)], "fert"),
    satir("liste_es_gecerli", "Eşi hanede (FERTNO_ES hanedeki bir üyeyi gösteriyor)", L[, sum(es_gecerli)], "fert"),
    satir("liste_es_karsiliksiz", "Eş bağı karşılıklı olmayan fert", M[, sum(!karsilikli)], "fert"),
    satir("cift_karsilikli_tum", "Karşılıklı bağlı çift (bütün cinsiyet bileşimleri)", nrow(P), "çift"),
    satir("cift_ayni_cins", "Aynı cinsiyetten karşılıklı bağlı çift (analiz dışı)", P[, sum(ayni_cins)], "çift"),
    satir("cift_kadin_erkek", "Karşılıklı bağlı kadın-erkek çift (bütün yaşlar)", nrow(K), "çift"),
    satir("cift_en_az_biri_50alti", "Eşlerden en az biri 50 yaşından küçük: fert görüşmesi yapılmadığı için çift kurulamaz", K[, sum(ikisi_50 == 0L)], "çift"),
    satir("cift_yalniz_kadin_50alti", "  yalnız kadın 50 yaşından küçük", K[, sum(k_yas < 50 & e_yas >= 50)], "çift"),
    satir("cift_yalniz_koca_50alti", "  yalnız koca 50 yaşından küçük", K[, sum(k_yas >= 50 & e_yas < 50)], "çift"),
    satir("cift_ikisi_50alti", "  ikisi de 50 yaşından küçük", K[, sum(k_yas < 50 & e_yas < 50)], "çift"),
    satir("cift_50alti_ya_da_analiz_disi", paste0("Karşılıklı bağlı kadın-erkek çiftten analiz örneklemine girmeyen: en az bir eşi 50 yaşından küçük ",
                                                  "(fert görüşmesi yok) ya da boy-kilosu akla yatkın değil ya da geliri eksik (iki neden birlikte ",
                                                  "verilir, çünkü ikinci nedenin sayısı 20'den küçüktür)"), nrow(K) - nrow(an), "çift"),
    satir("fert_esi_50alti", "50+ fert görüşmesi olan ve eşi 50 yaşından küçük olduğu için çift olarak kurulamayan kişi", fert_esi_50alti, "fert"),
    satir("fert_esi_50alti_gorusmesiz", "Eşi 50 yaşından küçük olan 50+ kişilerden fert görüşmesi olmayan", esi_50alti_kisi - fert_esi_50alti, "fert"),
    satir("cift_ikisi_50ustu", "Karşılıklı bağlı kadın-erkek çift, ikisi de 50+ (liste yaşı)", nrow(ikisi50), "çift"),
    satir("cift_ikisi_50ustu_gorusme_eksik", "  ikisi de 50+, en az bir eşin fert görüşmesi yok", ikisi50[, sum(iki_gorusme == 0L)], "çift"),
    satir("cift_iki_gorusme", "İki eşin de fert görüşmesi var (ikisi de 50+)", nrow(gor), "çift", 9666),
    satir("hane_iki_gorusme", "  bu çiftlerin hanesi", gor[, data.table::uniqueN(hane)], "hane"),
    satir("hane_birden_cok_cift", "  birden çok çiftin bulunduğu hane", gor[, .N, by = hane][N > 1L, .N], "hane"),
    satir("cift_yas18", "18 yaş ve üzeri koşulu (ikisi de 50+ olduğu için düşen yok)", gor[, sum(yas18 == 1L)], "çift"),
    satir("cift_akla_yatkin", "İki eşin de boy-kilosu akla yatkın", gor[, sum(yas18 == 1L & akla_yatkin == 1L)], "çift"),
    satir("cift_akla_yatkin_degil", "  en az bir eşin boy-kilosu akla yatkın değil (düşen)", gor[, sum(yas18 == 1L & akla_yatkin == 0L)], "çift"),
    satir("hane_gelir_sifir_bos", "Geliri 0 ya da boş olan hane (bütün haneler)", H[, sum(is.na(hane_gelir) | hane_gelir <= 0)], "hane"),
    satir("hane_olcek_eksik", "OECD ölçeği hesaplanamayan hane (listede yaşı eksik üye)", H[, sum(is.na(oecd_olcek))], "hane"),
    satir("cift_gelir_eksik", "  geliri 0, boş ya da ölçeği eksik olduğu için düşen çift", gor[, sum(yas18 == 1L & akla_yatkin == 1L & gelir_dolu == 0L)], "çift"),
    satir("cift_analiz", "Analiz örneklemi: boy-kilosu akla yatkın ve geliri dolu, ikisi de 50+", nrow(an), "çift", 9663),
    satir("hane_analiz", "  analiz örneklemindeki hane", an[, data.table::uniqueN(hane)], "hane"),
    satir("cift_uyumsuz", "  yalnız bir eşi obez (uyumsuz çift)", an[, sum(uyumsuz == 1L)], "çift", 3651),
    satir("cift_ikisi_kendisi_gorusme", "İki eş de kendisi yanıtlamış, iki eşi görüşülmüş çiftler içinde", gor[, sum(ikisi_kendisi == 1L)], "çift"),
    satir("cift_ikisi_kendisi_analiz", "İki eş de kendisi yanıtlamış, analiz örneklemi içinde", an[, sum(ikisi_kendisi == 1L)], "çift", 7947),
    satir("yetiskin_tum", "Fert dosyasındaki 50+ yetişkin", nrow(Y$tum), "yetişkin"),
    satir("yetiskin_akla_yatkin", "Boy-kilosu akla yatkın 50+ yetişkin", Y$tum[, sum(akla_yatkin == 1L)], "yetişkin"),
    satir("yetiskin_grup_belli", "Boy-kilosu akla yatkın, medeni durum ve eş grubu belli 50+ yetişkin", Y$tum[, sum(akla_yatkin == 1L & !is.na(grup))], "yetişkin"),
    satir("yetiskin_akla_yatkin_kadin", "  kadın (grubu belli)", Y$tum[, sum(akla_yatkin == 1L & !is.na(grup) & kadin == 1L)], "yetişkin"),
    satir("yetiskin_akla_yatkin_erkek", "  erkek (grubu belli)", Y$tum[, sum(akla_yatkin == 1L & !is.na(grup) & kadin == 0L)], "yetişkin"),
    satir("yetiskin_grup1", "  eşi hanede", Y$tum[, sum(akla_yatkin == 1L & grup == 1L, na.rm = TRUE)], "yetişkin"),
    satir("yetiskin_grup2", "  hiç evlenmemiş", Y$tum[, sum(akla_yatkin == 1L & grup == 2L, na.rm = TRUE)], "yetişkin"),
    satir("yetiskin_grup3", "  eşi ölmüş ya da boşanmış", Y$tum[, sum(akla_yatkin == 1L & grup == 3L, na.rm = TRUE)], "yetişkin"),
    satir("yetiskin_grup4", "  evli, eşi hanede değil", Y$tum[, sum(akla_yatkin == 1L & grup == 4L, na.rm = TRUE)], "yetişkin"),
    satir("yetiskin_grup_eksik", "  medeni durumu bilinmeyen, eşi hanede değil", Y$tum[, sum(akla_yatkin == 1L & is.na(grup))], "yetişkin")
  ))
  a[, adim := seq_len(.N)]
  a[, gizle := kod %in% TYPA_GIZLI_KOD]
  a[gizle == TRUE, aciklama := paste0(aciklama, " (bir sonraki satırdaki birleşik sayı ve analiz örneklemiyle farkı 20'den küçük bir sayıyı açtığı için gösterilmez)")]
  data.table::setcolorder(a, c("adim", "kod", "aciklama", "n", "birim", "kapi_degeri", "gizle"))
  a[]
}

typa_sozluk_kur <- function(C, Y) {
  s <- function(dosya, degisken, tanim, kaynak, birim = "") {
    data.table::data.table(dosya = dosya, degisken = degisken, tanim = tanim, kaynak = kaynak, birim = birim)
  }
  cd <- "ciftler_typa2023"
  yd <- "yetiskinler_typa2023"
  kisi <- function(o, kim) {
    data.table::rbindlist(list(
      s(cd, paste0(o, "yas"), paste0(kim, " yaşı"), "Liste YAS_YIL (fert dosyasıyla aynı, uyuşmazlık 0)", "yıl"),
      s(cd, paste0(o, "boy_cm"), paste0(kim, " beyan boyu"), "Fert FERT_BOY (F32), ham değer", "cm"),
      s(cd, paste0(o, "kilo_kg"), paste0(kim, " beyan kilosu"), "Fert FERT_KILO (F33), ham değer", "kg"),
      s(cd, paste0(o, "bki"), paste0(kim, " BKİ; boy-kilo akla yatkın değilse boş"), "kilo / (boy/100)^2; akla yatkınlık: boy 120–220, BKİ 12–60, kilo < boy", "kg/m2"),
      s(cd, paste0(o, "obez"), "BKİ >= 30", "bki", "0/1"),
      s(cd, paste0(o, "fazla"), "BKİ >= 25", "bki", "0/1"),
      s(cd, paste0(o, "zayif"), "BKİ < 18,5", "bki", "0/1"),
      s(cd, paste0(o, "egitim4"), "Eğitim: 1 ilkokul ve altı, 2 ortaokul ya da ilköğretim, 3 lise, 4 yükseköğretim", "Liste EGITIM_DURUM: 1, 2 -> 1; 3 -> 2; 4 -> 3; 511, 512, 521, 522, 53 -> 4", "kod"),
      s(cd, paste0(o, "calisiyor"), "Bir işte çalışıyor", "Fert YASLI_ISGUCU_FAAL_DURUM = 1 (21, 22, 23, 24, 25, 27, 98 -> 0)", "0/1"),
      s(cd, paste0(o, "efor3"), "1 çalışmıyor, 2 çalışıyor ve günü çoğunlukla oturarak ya da ayakta, 3 çalışıyor ve günü bedensel", "calisiyor ve Fert AKTIFLIK_DURUM (F64; 1 -> 2; 2, 3 -> 3). TYPA'da soru işe değil olağan güne aittir", "kod"),
      s(cd, paste0(o, "boszaman_hic"), "Fiziksel etkinlik, egzersiz ya da spor hiçbir zaman", "Fert FIZIKSEL_AKTIVITE_SIKLIK = 5 (32, 13, 33, 31 -> 0)", "0/1"),
      s(cd, paste0(o, "tutun_gunluk"), "Her gün tütün kullanımı", "Fert TUTUN_KULLANIM = 1 (2, 3, 4 -> 0)", "0/1"),
      s(cd, paste0(o, "kilo_yuvarlak"), "Beyan kilosu 0 ya da 5 ile bitiyor", "kilo_kg tam sayı ve 5'in katı", "0/1"),
      s(cd, paste0(o, "boy_yuvarlak"), "Beyan boyu 0 ya da 5 ile bitiyor", "boy_cm tam sayı ve 5'in katı", "0/1"),
      s(cd, paste0(o, "kendisi"), "Fert bilgileri kişinin kendisinden alındı", "Fert CEVAP_VEREN = 1 (öteki kodlar vekil -> 0)", "0/1")
    ))
  }
  ciftler <- data.table::rbindlist(list(
    s(cd, "anket", "Anket adı", "sabit: TYPA 2023"),
    s(cd, "kapsam", "Örneklem kapsamı: ikisi_50 = 1 ise 'ikisi de 50+', değilse 'en az bir eşi 50 yaşından küçük'; analiz örnekleminin hepsi 'ikisi de 50+' (çıktılarda TYPA çiftleri bu etiketle anılır; sütunun kendisi tablo ya da figür etiketi olarak kullanılmaz)", "ikisi_50"),
    s(cd, "hane", "Hane kimliği", "BIRIMNO (karakter)"),
    s(cd, "cift", "Çift sıra numarası (hane ve kadının fert numarasına göre)", "türetilmiş"),
    s(cd, "k_fert", "Kadının fert sıra numarası", "FERTNO"),
    s(cd, "e_fert", "Kocanın fert sıra numarası", "FERTNO"),
    s(cd, "w", "Çift ağırlığı", "Hane FAKTOR_HANE (ondalık virgül noktaya çevrildi)"),
    s(cd, "katman", "Bölge katmanlı hane bootstrap'i için katman", "Hane IBBS_1"),
    s(cd, "ibbs1", "İBBS-1 bölgesi", "Hane IBBS_1 (TR1–TRC)"),
    s(cd, "ikisi_50", "İki eş de liste yaşına göre 50+", "Liste YAS_YIL", "0/1"),
    s(cd, "iki_gorusme", "İki eşin de 50+ fert görüşmesi var", "Fert dosyasında kaydı olması", "0/1"),
    s(cd, "yas18", "İki eş de 18+", "Liste YAS_YIL", "0/1"),
    s(cd, "akla_yatkin", "İki eşin de boy-kilosu akla yatkın", "boy 120–220 cm, BKİ 12–60, kilo (kg) < boy (cm)", "0/1"),
    s(cd, "gelir_dolu", "Hane geliri dolu ve 0'dan büyük, OECD ölçeği hesaplanmış", "Hane HANE_GELIR_AYLIK (H22)", "0/1"),
    s(cd, "analiz", "Analiz örneklemi: iki_gorusme × yas18 × akla_yatkin × gelir_dolu", "türetilmiş", "0/1"),
    s(cd, "ikisi_kendisi", "İki eş de kendisi yanıtlamış (iki eşi görüşülmüş çiftlerde dolu)", "Fert CEVAP_VEREN = 1, iki eşte", "0/1"),
    kisi("k_", "Kadının"),
    kisi("e_", "Kocanın"),
    s(cd, "D", "Çift içi BKİ farkı, kadın eksi koca", "k_bki − e_bki", "kg/m2"),
    s(cd, "tip", "Çift tipi: 1 hiçbiri obez değil, 2 yalnız kadın, 3 yalnız koca, 4 ikisi de", "k_obez, e_obez", "kod"),
    s(cd, "uyumsuz", "Yalnız bir eş obez", "tip 2 ya da 3", "0/1"),
    s(cd, "obez_es_kadin", "Uyumsuz çiftte obez eş kadın (yalnız uyumsuz çiftlerde dolu)", "tip 2 -> 1, tip 3 -> 0", "0/1"),
    s(cd, "k_buyuk", "Kadının BKİ'si kocanınkinden büyük (eşitlikte 0)", "k_bki > e_bki", "0/1"),
    s(cd, "hane_gelir", "Hanenin aylık ortalama geliri", "Hane HANE_GELIR_AYLIK (H22)", "TL/ay"),
    s(cd, "hane_buyukluk", "Hane büyüklüğü (listedeki üye sayısı)", "Liste satır sayısı", "kişi"),
    s(cd, "oecd_olcek", "Değiştirilmiş OECD eşdeğerlik ölçeği", "Liste YAS_YIL: ilk 14+ üye 1, öteki 14+ üyeler 0,5, 14 yaş altı 0,3", "ölçek"),
    s(cd, "gelir_es", "Eşdeğer hane geliri (aylık TL, 2023); birim ankete göre farklıdır, anketler arasında yalnız R karşılaştırılır", "hane_gelir / oecd_olcek", "TL/ay"),
    s(cd, "R", "Gelir sırası: analiz örneklemi içinde w ağırlıklı kesirli sıra (0 en yoksul, 1 en zengin; bağlarda ortalama sıra)", "gelir_es, w", "0–1"),
    s(cd, "q5", "Gelir beşliği (betimsel)", "min(5, floor(5R) + 1)", "1–5"),
    s(cd, "q10", "Gelir ondalığı (betimsel)", "min(10, floor(10R) + 1)", "1–10")
  ))
  yok_cift <- c(paste0(rep(c("k_", "e_"), each = 9),
                       rep(c("emek", "emek_var", "et_sik", "et_seyrek", "et_hic", "meyve_sik", "meyve_hergun", "sebze_sik", "sebze_hergun"), 2)),
                paste0(rep(c("k_", "e_"), each = 4), rep(c("meyve_porsiyon", "sebze_porsiyon", "sekerli_sik", "meyvesuyu_sik"), 2)),
                "ibbs2", "yoksun", "yoksul60", "kalan_gelir", "hane_0_17", "cocuk_var", "bebek_var", "hane_tipi", "cekirdek",
                "resmi_nikah", "gelir_bant")
  yok1 <- s(cd, yok_cift, "TYPA'da yok: sütun dosyada bulunmaz (emek geliri, besin tüketim sıklığı, öğün maddesi, gelir yoksulluğu, İBBS-2, hane tipi, resmi nikâh ve gelir bandı bu ankette sorulmadı ya da kamuya açık dosyada yok; hane_0_17, cocuk_var ve bebek_var yalnız GYKA'da kurulur)", "yok")
  yetiskin <- data.table::rbindlist(list(
    s(yd, "anket", "Anket adı", "sabit: TYPA 2023"),
    s(yd, "hane", "Hane kimliği", "BIRIMNO (karakter)"),
    s(yd, "fert", "Fert sıra numarası", "FERTNO"),
    s(yd, "w", "Kişi ağırlığı", "Fert FAKTOR_FERT (ondalık virgül noktaya çevrildi)"),
    s(yd, "kadin", "Kadın", "CINSIYET = 2", "0/1"),
    s(yd, "yas", "Yaş", "YAS_YIL", "yıl"),
    s(yd, "bki", "BKİ; akla yatkın değilse boş", "FERT_KILO / (FERT_BOY/100)^2", "kg/m2"),
    s(yd, "obez", "BKİ >= 30", "bki", "0/1"),
    s(yd, "fazla", "BKİ >= 25", "bki", "0/1"),
    s(yd, "akla_yatkin", "Boy-kilo akla yatkın", "boy 120–220 cm, BKİ 12–60, kilo (kg) < boy (cm)", "0/1"),
    s(yd, "yas18", "18+ (dosya 50+ olduğu için hepsi 1)", "YAS_YIL", "0/1"),
    s(yd, "R", "Gelir sırası: 18+, akla yatkın ve geliri dolu yetişkinler içinde w ağırlıklı kesirli sıra", "eşdeğer hane geliri (ciftler_typa2023 ile aynı tanım), FAKTOR_FERT", "0–1"),
    s(yd, "grup", "1 eşi hanede, 2 hiç evlenmemiş, 3 eşi ölmüş ya da boşanmış, 4 evli ve eşi hanede değil", "Liste FERTNO_ES hanedeki bir üyeyi gösteriyorsa 1; değilse Fert MEDENI_DURUM 1 -> 2, 3 ve 4 -> 3, 2 -> 4, 99 -> boş", "kod"),
    s(yd, "ibbs1", "İBBS-1 bölgesi", "Hane IBBS_1"),
    s(yd, "katman", "Bootstrap katmanı", "Hane IBBS_1"),
    s(yd, "gelir_es", "Eşdeğer hane geliri; geliri 0 ya da boşsa boş", "hane_gelir / oecd_olcek (ciftler_typa2023 ile aynı tanım)", "TL/ay")
  ))
  yok2 <- s(yd, c("yoksun", "yas15"), "TYPA'da yok: öğün maddesi sorulmadı; dosya 50+ olduğu için 15+ bayrağı kurulmaz", "yok")
  sozluk <- data.table::rbindlist(list(ciftler, yok1, yetiskin, yok2))
  sozluk[, n_dolu := NA_real_]
  ca <- C[analiz == 1L]
  ya <- Y[yas18 == 1L & akla_yatkin == 1L]
  for (i in seq_len(nrow(sozluk))) {
    v <- sozluk$degisken[i]
    if (sozluk$dosya[i] == cd && v %in% names(ca)) data.table::set(sozluk, i, "n_dolu", sum(!is.na(ca[[v]])))
    if (sozluk$dosya[i] == yd && v %in% names(ya)) data.table::set(sozluk, i, "n_dolu", sum(!is.na(ya[[v]])))
  }
  sozluk[, n_dolu_kapsam := data.table::fifelse(dosya == cd, "analiz örneklemi (analiz = 1)", "18+ ve akla yatkın yetişkin")]
  sozluk[kaynak == "yok", n_dolu_kapsam := ""]
  sozluk[, n_dolu := data.table::fifelse(is.na(n_dolu), "", maske_n(n_dolu, n_dolu))]
  sozluk[]
}

oku_typa <- function() {
  t0 <- Sys.time()
  ham <- typa_ham_oku()
  data.table::fwrite(ham$boyut, file.path(YOL$denetim, paste0("ham_boyut_", TYPA_AD, ".csv")))
  log_yaz("TYPA ham dosyalar okundu: ", paste(ham$boyut$ad, ham$boyut$satir, ham$boyut$sutun, sep = " ", collapse = "; "))
  L <- typa_liste_hazirla(ham$liste)
  F <- typa_kisi_hazirla(ham$fert)
  H <- typa_hane_hazirla(ham$hane, L)
  esler <- typa_esleri_bul(L)
  cift <- typa_ciftleri_kur(esler$ciftler, L, F, H)
  yet <- typa_yetiskinleri_kur(L, F, H)
  if (cift$denetim$ibbs_uyusmaz > 0L) stop("TYPA dosyaları arasında İBBS-1 uyuşmazlığı: ", cift$denetim$ibbs_uyusmaz)
  if (cift$denetim$w_eksik > 0L) stop("Analiz örnekleminde geçersiz çift ağırlığı: ", cift$denetim$w_eksik)
  if (any(yet$uyusmaz > 0L)) stop("Fert ve liste dosyaları arasında yaş ya da cinsiyet uyuşmazlığı.")
  akis <- typa_akis_kur(ham, L, F, H, esler, cift$tum, yet)
  turetilmis_yaz(cift$ciftler, paste0("ciftler_", TYPA_AD))
  turetilmis_yaz(yet$yetiskinler, paste0("yetiskinler_", TYPA_AD))
  zincirler <- lapply(TYPA_ZINCIR_KOD, function(z) akis$adim[match(z, akis$kod)])
  akis_kaydet(akis, TYPA_AD, zincirler = zincirler)
  sozluk <- typa_sozluk_kur(cift$ciftler, yet$yetiskinler)
  data.table::fwrite(sozluk, file.path(YOL$denetim, paste0("sozluk_", TYPA_AD, ".csv")))
  es_capraz <- data.table::copy(yet$es_capraz)
  es_capraz[, n := maske_n(n, n)]
  data.table::fwrite(es_capraz, file.path(YOL$denetim, paste0("es_capraz_", TYPA_AD, ".csv")))
  kapi <- akis[!is.na(kapi_degeri), list(kod, aciklama, n, kapi_degeri, tutuyor = n == kapi_degeri, fark = n - kapi_degeri)]
  buyukluk <- c(liste_fert = "TYPA 2023 liste satırı", hane_tum = "TYPA 2023 hane satırı", fert_gorusme = "TYPA 2023 fert satırı",
                cift_iki_gorusme = "TYPA ikisi de 50+ karşılıklı bağlı çift", cift_analiz = "TYPA ikisi de 50+ çift, BKİ ve gelir dolu",
                cift_uyumsuz = "TYPA ikisi de 50+ çift, yalnız bir eşi obez", cift_ikisi_kendisi_analiz = "TYPA iki eş de kendisi yanıtlamış")
  kapi_tablo <- kapi[, list(kod, buyukluk = unname(buyukluk[kod]), talimat = kapi_degeri, bizim = maske_n(n, n), tutuyor, fark,
                            fark_nedeni = data.table::fifelse(tutuyor, "Fark yok. TYPA'da iki eş de 50+ olduğu için 18+ koşulu çift düşürmez; geliri 0 ya da boş hane yoktur.",
                                                              "Fark var: notlara bakınız."))]
  kapi_tablo[kod %in% c("cift_ikisi_kendisi_analiz"), fark_nedeni := paste(fark_nedeni, "Sayı analiz örneklemi içindedir.")]
  kapi_tablo[, fark := fark_maskele(fark)]
  data.table::fwrite(kapi_tablo, file.path(YOL$denetim, paste0("kapi_", TYPA_AD, ".csv")))
  log_yaz("TYPA kapı satırları: ", sum(kapi$tutuyor), " / ", nrow(kapi), " tutuyor")
  log_yaz("TYPA okuma süresi: ", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " sn")
  invisible(akis)
}
