GYKA_YIL <- 2025
GYKA_ANKET <- "GYKA 2025"
GYKA_AD <- "gyka2025"

GYKA_SUTUNLAR <- c(
  "yil", "hane_kimlik", "fert_kimlik", "FERT_ID", "f_kayit", "FK050", "FB030", "HB040", "HB030", "HB031",
  "FK070", "FK090", "FK095", "FK220", "FK230", "FK240", "HB050", "hane_buyuklugu", "hane_0_17",
  "esdeger_hane_buyuklugu", "HE090", "HG110", "esdeger_gelir", "yoksul_60", "FB100", "FB110", "FE030", "FI010",
  "FG010", "FG020", "FG030", "FG040", "MODUL1_F_4", "MODUL1_F_5", "MODUL1_F_6", "MODUL1_F_7", "MODUL1_F_8",
  "MODUL1_F_9", "MODUL1_F_10", "MODUL2_F_5", "bki", "bki_supheli", "meyve_siklik", "sebze_siklik", "gunluk_meyve",
  "gunluk_sebze", "fiziksel_aktivite_siklik", "gunluk_tutun", "et_tavuk_balik_siklik"
)

SIKLIK_SIRA <- c("6" = 0L, "15" = 1L, "14" = 2L, "13" = 3L, "12" = 4L, "11" = 5L)
ET_SIRA <- c("19" = 0L, "15" = 1L, "2" = 2L, "1" = 3L)
OBEZ_ESIK <- 30
FAZLA_ESIK <- 25
ZAYIF_ESIK <- 18.5
KARDES_YAS_ALT <- 18
KARDES_YAS_UST <- 34

kod_sirala <- function(x, esleme) unname(esleme[as.character(x)])

ikili <- function(kosul, dolu) {
  sonuc <- as.integer(kosul)
  sonuc[!dolu] <- NA_integer_
  sonuc
}

gyka_ham_oku <- function() {
  yol <- ham_yol(GYKA_AD)
  t0 <- Sys.time()
  md5 <- ham_veri_dogrula(GYKA_AD, dur = TRUE, yaz = FALSE)
  okuyucu <- arrow::ParquetFileReader$create(yol)
  tum_sutun <- okuyucu$GetSchema()$num_fields
  tum_satir <- okuyucu$num_rows
  eksik <- setdiff(GYKA_SUTUNLAR, okuyucu$GetSchema()$names)
  if (length(eksik) > 0) stop("GYKA parquet dosyasında olmayan sütun: ", paste(eksik, collapse = ", "))
  g <- data.table::as.data.table(arrow::read_parquet(yol, col_select = tidyselect::all_of(GYKA_SUTUNLAR)))
  g <- g[yil == GYKA_YIL]
  sure <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  okuma <- data.table::data.table(
    anket = GYKA_ANKET, dosya = ham_yol_gorunen(GYKA_AD), md5 = md5$md5_bulunan, md5_tutuyor = md5$tutuyor,
    boyut_mb = md5$boyut_mb, satir_uc_yil = tum_satir, sutun_toplam = tum_sutun, sutun_okunan = length(GYKA_SUTUNLAR),
    satir_2025 = nrow(g), hane_2025 = data.table::uniqueN(g$hane_kimlik), okuma_sn = round(sure, 2)
  )
  data.table::fwrite(okuma, file.path(YOL$denetim, "okuma_gyka2025.csv"))
  log_yaz("GYKA okundu: ", nrow(g), " satır (2025), ", tum_sutun, " sütunun ", length(GYKA_SUTUNLAR), "'i, ", round(sure, 1), " sn")
  g[, `:=`(hane = hane_kimlik, fert = fert_kimlik)]
  g[]
}

gyka_kisi_turet <- function(g) {
  g[, gorusme := as.integer(f_kayit == 1)]
  g[, `:=`(
    yas = FK070,
    kadin = as.integer(FK090 == 2),
    boy_cm = data.table::fifelse(gorusme == 1L, MODUL1_F_5, NA_real_),
    kilo_kg = data.table::fifelse(gorusme == 1L, MODUL1_F_4, NA_real_)
  )]
  g[, akla := as.integer(gorusme == 1L & akla_yatkin(boy_cm, kilo_kg))]
  g[, bki := data.table::fifelse(akla == 1L, bki_hesapla(kilo_kg, boy_cm), NA_real_)]
  g[, `:=`(
    obez = ikili(bki >= OBEZ_ESIK, !is.na(bki)),
    fazla = ikili(bki >= FAZLA_ESIK, !is.na(bki)),
    zayif = ikili(bki < ZAYIF_ESIK, !is.na(bki)),
    egitim4 = data.table::fcase(FE030 %in% 0:2, 1L, FE030 %in% 3:4, 2L, FE030 %in% 5:6, 3L, FE030 %in% 7:10, 4L,
                                default = NA_integer_),
    calisiyor = ikili(FI010 %in% 1:4, gorusme == 1L & !is.na(FI010)),
    medeni = as.integer(FB100),
    nikah = as.integer(FB110)
  )]
  g[, efor3 := data.table::fcase(calisiyor == 0L, 1L,
                                 calisiyor == 1L & MODUL1_F_6 %in% 1:2, 2L,
                                 calisiyor == 1L & MODUL1_F_6 %in% 3:4, 3L,
                                 default = NA_integer_)]
  g[, `:=`(
    boszaman_hic = ikili(MODUL1_F_7 == 6, gorusme == 1L & !is.na(MODUL1_F_7)),
    tutun_gunluk = ikili(MODUL1_F_10 == 1, gorusme == 1L & !is.na(MODUL1_F_10)),
    kilo_yuvarlak = ikili(son_basamak_0_5(kilo_kg), !is.na(kilo_kg)),
    boy_yuvarlak = ikili(son_basamak_0_5(boy_cm), !is.na(boy_cm))
  )]
  g[, emek := data.table::fifelse(gorusme == 1L,
                                  data.table::fcoalesce(FG010, 0) + data.table::fcoalesce(FG020, 0) +
                                    data.table::fcoalesce(FG030, 0) + data.table::fcoalesce(FG040, 0),
                                  NA_real_)]
  g[, emek_var := ikili(emek > 0, !is.na(emek))]
  g[, `:=`(
    et_sik = kod_sirala(MODUL2_F_5, ET_SIRA),
    meyve_sik = kod_sirala(MODUL1_F_8, SIKLIK_SIRA),
    sebze_sik = kod_sirala(MODUL1_F_9, SIKLIK_SIRA),
    boszaman_sik = kod_sirala(MODUL1_F_7, SIKLIK_SIRA)
  )]
  g[, `:=`(
    et_seyrek = ikili(et_sik == 1L, !is.na(et_sik) & et_sik > 0L),
    et_hic = ikili(et_sik == 0L, !is.na(et_sik)),
    meyve_hergun = ikili(meyve_sik >= 4L, !is.na(meyve_sik)),
    sebze_hergun = ikili(sebze_sik >= 4L, !is.na(sebze_sik))
  )]
  g[]
}

gyka_hane_turet <- function(g) {
  olcek <- oecd_olcegi(g$hane, g$FK070)
  h <- g[, list(
    w = HB040[1L], ibbs1 = HB030[1L], ibbs2 = HB031[1L], katman = HB031[1L],
    he090 = HE090[1L], hg110 = HG110[1L], gelir_es = esdeger_gelir[1L], yoksul60_p = yoksul_60[1L],
    hane_tipi = as.integer(HB050[1L]), olcek_p = esdeger_hane_buyuklugu[1L],
    hane_0_17_p = hane_0_17[1L], hane_buyukluk_p = hane_buyuklugu[1L],
    hane_0_17 = sum(FK070 < 18), hane_buyukluk = .N, bebek_var = as.integer(any(FK070 <= 0)),
    sabit_w = data.table::uniqueN(HB040), sabit_fk050 = sum(abs(FK050 - HB040) > 1e-9),
    sabit_he090 = data.table::uniqueN(HE090), sabit_gelir = data.table::uniqueN(esdeger_gelir),
    sabit_b30 = data.table::uniqueN(HB030), sabit_b31 = data.table::uniqueN(HB031)
  ), keyby = hane]
  h <- merge(h, olcek[, list(hane, olcek)], by = "hane", all.x = TRUE)
  h[, yoksun := ikili(he090 == 2, !is.na(he090))]
  h[, cocuk_var := as.integer(hane_0_17 > 0)]
  h[, cekirdek := as.integer(hane_tipi %in% c(21L, 22L))]
  medyan <- agirlikli_nicel(g$esdeger_gelir, g$FK050, 0.5)
  h[, yoksul60 := ikili(gelir_es < 0.6 * medyan, !is.na(gelir_es))]
  denetim <- data.table::data.table(
    denetim = c("hane içinde HB040 sabit değil", "FK050 ile HB040 farklı (fert)", "hane içinde HE090 sabit değil",
                "hane içinde esdeger_gelir sabit değil", "hane içinde HB030 sabit değil", "hane içinde HB031 sabit değil",
                "hane_0_17 (FK070 < 18 sayımı) dosyadakinden farklı", "hane büyüklüğü (satır sayısı) dosyadakinden farklı",
                "OECD ölçeği (00_ortak.R) dosyadakinden farklı", "esdeger_gelir, HG110 / OECD ölçeğinden farklı",
                "yoksul_60 yeniden hesapla farklı (FK050 ağırlıklı medyan)", "HG110 sıfır ya da negatif",
                "esdeger_gelir boş"),
    n = c(sum(h$sabit_w > 1L), sum(h$sabit_fk050), sum(h$sabit_he090 > 1L), sum(h$sabit_gelir > 1L),
          sum(h$sabit_b30 > 1L), sum(h$sabit_b31 > 1L),
          sum(h$hane_0_17 != h$hane_0_17_p), sum(h$hane_buyukluk != h$hane_buyukluk_p),
          sum(abs(h$olcek - h$olcek_p) > 1e-9, na.rm = TRUE) + sum(is.na(h$olcek)),
          sum(abs(h$hg110 / h$olcek - h$gelir_es) > 1e-6 * pmax(1, abs(h$gelir_es)), na.rm = TRUE),
          sum(h$yoksul60 != h$yoksul60_p, na.rm = TRUE), sum(h$hg110 <= 0, na.rm = TRUE), sum(is.na(h$gelir_es))),
    birim = c("hane", "fert", rep("hane", 11))
  )
  h <- h[, list(hane, w, ibbs1, ibbs2, katman, yoksun, gelir_es, hg110, yoksul60, hane_0_17, cocuk_var, bebek_var,
                hane_buyukluk, hane_tipi, cekirdek)]
  list(hane = h, denetim = denetim, medyan = medyan)
}

gyka_kisi_denetim <- function(g) {
  gr <- g[gorusme == 1L]
  data.table::data.table(
    denetim = c("bki (benim) ile dosyadaki bki farkı > 1e-8 (akla yatkın fertler)",
                "akla yatkın değil ama bki_supheli = 0", "akla yatkın ama bki_supheli = 1",
                "fert görüşmesi var, boy ya da kilo boş",
                "et_sik dosyadaki et_tavuk_balik_siklik ile farklı", "meyve_sik dosyadaki meyve_siklik ile farklı",
                "sebze_sik dosyadaki sebze_siklik ile farklı", "boszaman_sik dosyadaki fiziksel_aktivite_siklik ile farklı",
                "meyve_hergun dosyadaki gunluk_meyve ile farklı", "sebze_hergun dosyadaki gunluk_sebze ile farklı",
                "tutun_gunluk dosyadaki gunluk_tutun ile farklı",
                "çalışan ama işte bedensel efor boş", "çalışmayan ama işte bedensel efor dolu",
                "emek geliri negatif", "fert görüşmesi var ve FK070 < 15", "fert görüşmesi var ve FB100 boş"),
    n = c(sum(abs(gr$bki - gr$bki.p) > 1e-8, na.rm = TRUE),
          sum(gr$akla == 0L & gr$bki_supheli == 0, na.rm = TRUE), sum(gr$akla == 1L & gr$bki_supheli == 1, na.rm = TRUE),
          sum(is.na(gr$boy_cm) | is.na(gr$kilo_kg)),
          sum(gr$et_sik != gr$et_tavuk_balik_siklik | xor(is.na(gr$et_sik), is.na(gr$et_tavuk_balik_siklik)), na.rm = TRUE),
          sum(gr$meyve_sik != gr$meyve_siklik | xor(is.na(gr$meyve_sik), is.na(gr$meyve_siklik)), na.rm = TRUE),
          sum(gr$sebze_sik != gr$sebze_siklik | xor(is.na(gr$sebze_sik), is.na(gr$sebze_siklik)), na.rm = TRUE),
          sum(gr$boszaman_sik != gr$fiziksel_aktivite_siklik | xor(is.na(gr$boszaman_sik), is.na(gr$fiziksel_aktivite_siklik)), na.rm = TRUE),
          sum(gr$meyve_hergun != gr$gunluk_meyve, na.rm = TRUE), sum(gr$sebze_hergun != gr$gunluk_sebze, na.rm = TRUE),
          sum(gr$tutun_gunluk != gr$gunluk_tutun, na.rm = TRUE),
          sum(gr$calisiyor == 1L & is.na(gr$MODUL1_F_6), na.rm = TRUE),
          sum(gr$calisiyor == 0L & !is.na(gr$MODUL1_F_6), na.rm = TRUE),
          sum(gr$emek < 0, na.rm = TRUE), sum(gr$FK070 < 15), sum(is.na(gr$FB100))),
    birim = "fert"
  )
}

kod_capraz <- function(dt, ham, turetilmis = character(0), evren) {
  sutunlar <- c(ham, turetilmis)
  s <- dt[, .N, by = sutunlar]
  data.table::setnames(s, sutunlar, c("ham_kod", if (length(turetilmis) > 0) paste0("t", seq_along(turetilmis))))
  if (length(turetilmis) < 2L) s[, t2 := NA]
  if (length(turetilmis) < 1L) s[, t1 := NA]
  s[, `:=`(degisken = ham, turetilmis_1 = if (length(turetilmis) > 0) turetilmis[1] else "",
           turetilmis_2 = if (length(turetilmis) > 1) turetilmis[2] else "", evren = evren)]
  data.table::setorder(s, ham_kod, t1, t2)
  s[, list(degisken, evren, ham_kod = as.character(ham_kod), turetilmis_1, deger_1 = as.character(t1),
           turetilmis_2, deger_2 = as.character(t2), n = N)]
}

gyka_kod_denetimi <- function(g, h) {
  gr <- g[gorusme == 1L]
  esli <- g[!is.na(FK240)]
  hh <- merge(g[, list(HE090 = HE090[1L], HB050 = HB050[1L]), keyby = hane],
              h[, list(hane, yoksun, cekirdek)], by = "hane")
  k <- data.table::rbindlist(list(
    kod_capraz(g, "FK090", "kadin", "bütün fertler"),
    kod_capraz(g, "f_kayit", character(0), "bütün fertler"),
    kod_capraz(gr, "FB100", character(0), "fert görüşmesi olanlar"),
    kod_capraz(gr, "FB110", "FB100", "fert görüşmesi olanlar"),
    kod_capraz(esli, "FB100", character(0), "FK240 dolu fertler"),
    kod_capraz(gr, "FE030", "egitim4", "fert görüşmesi olanlar"),
    kod_capraz(gr, "FI010", "calisiyor", "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_6", "efor3", "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_7", c("boszaman_hic", "fiziksel_aktivite_siklik"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_8", c("meyve_sik", "meyve_siklik"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_8", c("meyve_hergun", "gunluk_meyve"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_9", c("sebze_sik", "sebze_siklik"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_9", c("sebze_hergun", "gunluk_sebze"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL1_F_10", c("tutun_gunluk", "gunluk_tutun"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL2_F_5", c("et_sik", "et_tavuk_balik_siklik"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "MODUL2_F_5", c("et_seyrek", "et_hic"), "fert görüşmesi olanlar"),
    kod_capraz(gr, "bki_supheli", "akla", "fert görüşmesi olanlar"),
    kod_capraz(gr[MODUL1_F_4 >= 95 & MODUL1_F_4 <= 101], "MODUL1_F_4", character(0), "fert görüşmesi olanlar, kilo 95–101 (98 ve 99 kayıp kodu mu?)"),
    kod_capraz(g[FK070 >= 95], "FK070", character(0), "bütün fertler, yaş 95+ (98 ve 99 kayıp kodu mu?)"),
    kod_capraz(hh, "HE090", "yoksun", "haneler"),
    kod_capraz(hh, "HB050", "cekirdek", "haneler")
  ), use.names = TRUE)
  k[, n := maske_n(n, n)]
  bilinmeyen <- data.table::rbindlist(lapply(
    c("FK090", "FK070", "FB100", "FB110", "FE030", "FI010", "MODUL1_F_4", "MODUL1_F_5", "MODUL1_F_6", "MODUL1_F_7",
      "MODUL1_F_8", "MODUL1_F_9", "MODUL1_F_10", "MODUL2_F_5", "HE090", "HB050", "HG110", "FG010", "FG020", "FG030", "FG040"),
    function(v) {
      evren <- if (v %in% c("FK090", "FK070")) g else if (v %in% c("HE090", "HB050", "HG110")) g[!duplicated(hane)] else gr
      x <- evren[[v]]
      data.table::data.table(degisken = v, evren_n = length(x), bos = sum(is.na(x)),
                             kod_98 = sum(x == 98, na.rm = TRUE), kod_99 = sum(x == 99, na.rm = TRUE),
                             kod_981 = sum(x == 981, na.rm = TRUE), kod_982 = sum(x == 982, na.rm = TRUE),
                             kod_998_999 = sum(x %in% c(998, 999), na.rm = TRUE))
    }))
  bilinmeyen_gorunen <- data.table::copy(bilinmeyen)
  for (s in c("bos", "kod_98", "kod_99", "kod_981", "kod_982", "kod_998_999")) {
    v <- bilinmeyen_gorunen[[s]]
    data.table::set(bilinmeyen_gorunen, j = s, value = ifelse(v == 0, "0", maske_n(v, v)))
  }
  data.table::fwrite(k, file.path(YOL$denetim, "kod_denetimi_gyka2025.csv"))
  data.table::fwrite(bilinmeyen_gorunen, file.path(YOL$denetim, "bilinmeyen_kod_gyka2025.csv"))
  invisible(list(kod = k, bilinmeyen = bilinmeyen))
}

gyka_bag_durumu <- function(g) {
  b <- g[!is.na(FK240), list(fert, hane, FK090, es = GYKA_YIL * 1e7 + FK240)]
  es <- g[, list(es = fert, es_hane = hane, es_FK090 = FK090, es_es = GYKA_YIL * 1e7 + FK240)]
  b <- merge(b, es, by = "es", all.x = TRUE)
  b[, durum := data.table::fcase(
    is.na(es_hane), "eş satırı yok",
    es_hane != hane, "eş başka hanede",
    is.na(es_es) | es_es != fert, "karşılıklı değil",
    FK090 == es_FK090, "karşılıklı, aynı cinsiyet",
    default = "karşılıklı, kadın-erkek"
  )]
  b[]
}

KISI_ALANLARI <- c("fert", "gorusme", "yas", "boy_cm", "kilo_kg", "akla", "bki", "obez", "fazla", "zayif", "egitim4",
                   "calisiyor", "efor3", "boszaman_hic", "tutun_gunluk", "kilo_yuvarlak", "boy_yuvarlak", "emek", "emek_var",
                   "et_sik", "et_seyrek", "et_hic", "meyve_sik", "meyve_hergun", "sebze_sik", "sebze_hergun", "medeni", "nikah")

gyka_ciftler_kur <- function(g, h, bag) {
  ke <- bag[durum == "karşılıklı, kadın-erkek" & FK090 == 2, list(hane, k_fert = fert, e_fert = es)]
  kisi <- g[, KISI_ALANLARI, with = FALSE]
  kad <- data.table::copy(kisi)
  data.table::setnames(kad, KISI_ALANLARI, paste0("k_", KISI_ALANLARI))
  erk <- data.table::copy(kisi)
  data.table::setnames(erk, KISI_ALANLARI, paste0("e_", KISI_ALANLARI))
  c2 <- merge(ke, kad, by = "k_fert")
  c2 <- merge(c2, erk, by = "e_fert")
  c2 <- merge(c2, h, by = "hane")
  data.table::setnames(c2, c("k_akla", "e_akla"), c("k_akla_yatkin", "e_akla_yatkin"))
  data.table::setorder(c2, hane, k_fert)
  c2[, `:=`(anket = GYKA_ANKET, cift = seq_len(.N))]
  c2[, `:=`(
    iki_gorusme = as.integer(k_gorusme == 1L & e_gorusme == 1L),
    yas18 = as.integer(k_yas >= 18 & e_yas >= 18),
    akla_yatkin = as.integer(k_akla_yatkin == 1L & e_akla_yatkin == 1L),
    gelir_dolu = as.integer(!is.na(gelir_es))
  )]
  c2[, analiz := iki_gorusme * yas18 * akla_yatkin * gelir_dolu]
  c2[, D := k_bki - e_bki]
  c2[, tip := data.table::fcase(k_obez == 0L & e_obez == 0L, 1L, k_obez == 1L & e_obez == 0L, 2L,
                                k_obez == 0L & e_obez == 1L, 3L, k_obez == 1L & e_obez == 1L, 4L, default = NA_integer_)]
  c2[, uyumsuz := ikili(tip %in% 2:3, !is.na(tip))]
  c2[, obez_es_kadin := ikili(tip == 2L, !is.na(tip) & tip %in% 2:3)]
  c2[, k_buyuk := ikili(k_bki > e_bki, !is.na(D))]
  c2[, resmi_nikah := data.table::fcase(k_nikah == 1L & e_nikah == 1L, 1L, k_nikah == 2L & e_nikah == 2L, 0L,
                                        default = NA_integer_)]
  c2[, ayni_besin3 := ikili(k_et_sik == e_et_sik & k_meyve_sik == e_meyve_sik & k_sebze_sik == e_sebze_sik,
                            !is.na(k_et_sik) & !is.na(e_et_sik) & !is.na(k_meyve_sik) & !is.na(e_meyve_sik) &
                              !is.na(k_sebze_sik) & !is.na(e_sebze_sik))]
  c2[, kalan_gelir := hg110 - k_emek - e_emek]
  c2[, R := NA_real_]
  c2[analiz == 1L, R := gelir_sirasi(gelir_es, w)]
  c2[, `:=`(q5 = dilim_kes(R, 5), q10 = dilim_kes(R, 10))]
  c2[, `:=`(k_gorusme = NULL, e_gorusme = NULL, hg110 = NULL)]
  data.table::setnames(c2, c("k_medeni", "e_medeni", "k_nikah", "e_nikah"),
                       c("k_medeni_durum", "e_medeni_durum", "k_resmi_nikah", "e_resmi_nikah"))
  ilk <- c("anket", "hane", "cift", "k_fert", "e_fert", "w", "katman", "ibbs1", "ibbs2",
           "iki_gorusme", "yas18", "akla_yatkin", "gelir_dolu", "analiz")
  data.table::setcolorder(c2, c(ilk, setdiff(names(c2), ilk)))
  c2[]
}

gyka_yetiskinler_kur <- function(g, h, ciftler) {
  y <- g[gorusme == 1L, list(hane, fert, w = FB030, kadin, yas, bki, obez, fazla, akla_yatkin = akla,
                              yas18 = as.integer(yas >= 18), yas15 = as.integer(yas >= 15), FK240, FB100, egitim4, calisiyor,
                              ebeveyn_hanede = as.integer(!is.na(FK230) | !is.na(FK220)))]
  y <- merge(y, h[, list(hane, ibbs1, katman, yoksun, gelir_es, hane_0_17)], by = "hane")
  y[, grup := data.table::fcase(!is.na(FK240), 1L, FB100 == 2, 2L, FB100 %in% c(3, 4), 3L, FB100 == 1, 4L,
                                default = NA_integer_)]
  uyeler <- unique(c(ciftler$k_fert, ciftler$e_fert))
  y[, cift_uyesi := as.integer(fert %in% uyeler)]
  y[, anket := GYKA_ANKET]
  y[, R := NA_real_]
  y[yas18 == 1L & akla_yatkin == 1L & !is.na(gelir_es), R := gelir_sirasi(gelir_es, w)]
  y[, `:=`(FK240 = NULL, FB100 = NULL)]
  data.table::setorder(y, hane, fert)
  ilk <- c("anket", "hane", "fert", "w", "kadin", "yas", "bki", "obez", "fazla", "akla_yatkin", "yas18", "yas15", "R",
           "grup", "cift_uyesi", "ibbs1", "katman", "yoksun", "gelir_es")
  data.table::setcolorder(y, ilk)
  y[]
}

gyka_kardesler_kur <- function(g, h) {
  s <- g[gorusme == 1L & FB100 == 2 & FK070 >= KARDES_YAS_ALT & FK070 <= KARDES_YAS_UST]
  s[, ebeveyn_turu := data.table::fcase(!is.na(FK230), "anne", !is.na(FK220), "baba", default = NA_character_)]
  s[, ebeveyn := data.table::fcase(!is.na(FK230), FK230, !is.na(FK220), FK220, default = NA_real_)]
  s <- s[!is.na(ebeveyn)]
  alan <- c("fert", "yas", "bki", "akla", "obez", "fazla", "et_seyrek", "meyve_hergun", "sebze_hergun")
  kiz <- s[kadin == 1L, c("hane", "ebeveyn_turu", "ebeveyn", alan), with = FALSE]
  data.table::setnames(kiz, alan, paste0("kiz_", alan))
  erkek <- s[kadin == 0L, c("hane", "ebeveyn_turu", "ebeveyn", alan), with = FALSE]
  data.table::setnames(erkek, alan, paste0("erkek_", alan))
  k <- merge(kiz, erkek, by = c("hane", "ebeveyn_turu", "ebeveyn"), allow.cartesian = TRUE)
  k <- merge(k, h[, list(hane, hw = w, katman, ibbs1, yoksun, gelir_es)], by = "hane")
  k[, akla_yatkin := as.integer(kiz_akla == 1L & erkek_akla == 1L)]
  k[, analiz := as.integer(akla_yatkin == 1L & !is.na(gelir_es))]
  k[, `:=`(kiz_akla = NULL, erkek_akla = NULL)]
  k[, D := kiz_bki - erkek_bki]
  k[, `:=`(yas_farki = kiz_yas - erkek_yas, ort_yas = (kiz_yas + erkek_yas) / 2)]
  k[, w := NA_real_]
  k[analiz == 1L, w := hw / .N, by = hane]
  k[, R := NA_real_]
  k[analiz == 1L, R := gelir_sirasi(gelir_es, w)]
  k[, hw := NULL]
  k[, anket := GYKA_ANKET]
  data.table::setorder(k, hane, kiz_fert, erkek_fert)
  ilk <- c("anket", "hane", "kiz_fert", "erkek_fert", "ebeveyn_turu", "w", "katman", "ibbs1", "akla_yatkin", "analiz",
           "kiz_yas", "erkek_yas", "kiz_bki", "erkek_bki", "D", "yas_farki", "ort_yas", "R", "yoksun", "gelir_es")
  data.table::setcolorder(k, ilk)
  k[, ebeveyn := NULL]
  k[]
}

gyka_akis <- function(g, bag, ciftler) {
  c2 <- ciftler
  bag_ke <- bag[durum == "karşılıklı, kadın-erkek"]
  karsiliksiz <- bag[durum != "karşılıklı, kadın-erkek" & durum != "karşılıklı, aynı cinsiyet"]
  ayni <- bag[durum == "karşılıklı, aynı cinsiyet"]
  adim_say <- function(dt) c(nrow(dt), data.table::uniqueN(dt$hane))
  a1 <- c2[iki_gorusme == 1L]
  a2 <- a1[yas18 == 1L]
  a3 <- a2[akla_yatkin == 1L]
  a4 <- a3[gelir_dolu == 1L]
  coklu <- function(dt) sum(table(dt$hane) > 1L)
  data.table::data.table(
    adim = seq_len(20L),
    aciklama = c(
      "Bütün fertler (2025 kesiti)", "Bütün haneler",
      "Fert görüşmesi olan fertler (f_kayit = 1)",
      "Eşi hanede kayıtlı fertler (FK240 dolu; bütün fertler içinde)",
      "Bağı karşılıklı olmayan ya da eş satırı bulunmayan fertler",
      "Bağı karşılıklı olmayan fertlerin bulunduğu haneler",
      "Karşılıklı bağlı aynı cinsiyetten eş kaydı (çift)",
      "Karşılıklı bağlı kadın-erkek çifti", "Karşılıklı bağlı kadın-erkek çiftlerinin bulunduğu haneler",
      "İki eşi de görüşülmüş çift", "İki eşi de görüşülmüş çiftlerin bulunduğu haneler",
      "İki eşi de görüşülmüş çiftlerde birden çok çiftli hane",
      "İkisi de 18+ yaş", "İkisi de 18+ yaş: hane",
      "İkisinin de boy-kilosu akla yatkın", "İkisinin de boy-kilosu akla yatkın: hane",
      "Gelir bilgisi dolu (analiz örneklemi)", "Gelir bilgisi dolu (analiz örneklemi): hane",
      "Analiz örnekleminde birden çok çiftli hane",
      "Analiz örnekleminde öğün yoksunluğu olan hanedeki çift"
    ),
    n = c(nrow(g), data.table::uniqueN(g$hane), sum(g$gorusme == 1L), sum(!is.na(g$FK240)),
          nrow(karsiliksiz), data.table::uniqueN(karsiliksiz$hane), nrow(ayni) / 2,
          adim_say(c2), adim_say(a1), coklu(a1), adim_say(a2), adim_say(a3), adim_say(a4), coklu(a4),
          sum(a4$yoksun == 1L, na.rm = TRUE)),
    birim = c("fert", "hane", "fert", "fert", "fert", "hane", "çift", "çift", "hane", "çift", "hane", "hane",
              "çift", "hane", "çift", "hane", "çift", "hane", "hane", "çift")
  )
}

GYKA_ZINCIRLER <- list(c(17L, 15L, 10L, 8L, 13L), c(18L, 16L, 11L, 9L, 14L), c(19L, 12L))

kapi_satir <- function(buyukluk, on, yeni_on, yeni_tal, basamak, neden = "") {
  data.table::data.table(buyukluk = buyukluk, on_analiz = on, yeniden_on_tanim = yuvarla(yeni_on, basamak),
                         yeniden_talimat_tanim = yuvarla(yeni_tal, basamak), basamak = basamak,
                         ham_on_tanim = yeni_on, ham_talimat_tanim = yeni_tal, fark_nedeni = neden)
}

gyka_kapi <- function(g, ciftler, yetiskinler, kardesler) {
  k_on <- ciftler[iki_gorusme == 1L]
  b_on <- k_on[akla_yatkin == 1L]
  k_tal <- k_on[yas18 == 1L]
  b_tal <- ciftler[analiz == 1L]
  hane_coklu <- function(dt) sum(table(dt$hane) > 1L)
  op <- function(dt, d, s) 100 * agirlikli_pay(dt[yoksun == d][[s]], dt[yoksun == d]$w)
  et_ayni <- function(dt) 100 * agirlikli_pay(as.integer(dt$k_et_sik == dt$e_et_sik), dt$w)
  et_az <- function(dt, s) {
    v <- dt[k_et_sik > 0L & e_et_sik > 0L]
    100 * agirlikli_pay(v[[s]], v$w)
  }
  et_az_tum <- function(dt, s) 100 * agirlikli_pay(as.integer(dt[[s]] == 1L), dt$w)
  NED_ET <- paste0("Kapıdaki değer ön analizin 2. hücresinden: payda 19.717 çiftin tümü, 'hiç, vejetaryen' yanıtı ",
                   "'haftada birden az değil' sayılmış. Talimat 4.4 tanımı (eşlerden biri kod 19 ise çift paydadan çıkar) ",
                   "ön analizin 1. hücresindeki değeri verir; bu satır o tanımdır.")
  yt <- yetiskinler[yas18 == 1L & akla_yatkin == 1L]
  yt15 <- yetiskinler[yas15 == 1L & akla_yatkin == 1L]
  kd_anne <- kardesler[ebeveyn_turu == "anne" & akla_yatkin == 1L]
  kd_tal <- kardesler[analiz == 1L]
  NED_18 <- "Talimat tanımı 18+ koşulunu ekler; ön analizde yaş koşulu yoktu (talimat Bölüm 0, kapı notu)."
  satirlar <- list(
    kapi_satir("GYKA 2025 fert satırı", 80206, nrow(g), nrow(g), 0),
    kapi_satir("GYKA 2025 hane", 25836, data.table::uniqueN(g$hane), data.table::uniqueN(g$hane), 0),
    kapi_satir("GYKA 2025 fert görüşmesi", 61812, sum(g$gorusme == 1L), sum(g$gorusme == 1L), 0),
    kapi_satir("GYKA karşılıklı bağlı kadın-erkek çifti", 19741, nrow(ciftler), sum(ciftler$yas18 == 1L), 0, NED_18),
    kapi_satir("GYKA iki eşi de görüşülmüş çift", 19717, nrow(k_on), nrow(k_tal), 0, NED_18),
    kapi_satir("GYKA iki eşi de görüşülmüş çift: hane", 19266, data.table::uniqueN(k_on$hane), data.table::uniqueN(k_tal$hane), 0, NED_18),
    kapi_satir("GYKA iki eşi de görüşülmüş çift: birden çok çiftli hane", 439, hane_coklu(k_on), hane_coklu(k_tal), 0, NED_18),
    kapi_satir("GYKA boy-kilosu akla yatkın çift", 19656, nrow(b_on), nrow(b_tal), 0, NED_18),
    kapi_satir("GYKA boy-kilosu akla yatkın çift: hane", 19208, data.table::uniqueN(b_on$hane), data.table::uniqueN(b_tal$hane), 0, NED_18),
    kapi_satir("GYKA öğünü karşılayamayan hanede çift (iki eşi görüşülmüş)", 6857, sum(k_on$yoksun == 1L), sum(k_tal$yoksun == 1L), 0, NED_18),
    kapi_satir("GYKA öğünü karşılayamayan hanede çift (akla yatkın BKİ)", 6841, sum(b_on$yoksun == 1L), sum(b_tal$yoksun == 1L), 0, NED_18),
    kapi_satir("GYKA çift içi BKİ farkı, tüm çiftler", 0.08, agirlikli_ortalama(b_on$D, b_on$w), agirlikli_ortalama(b_tal$D, b_tal$w), 2, NED_18),
    kapi_satir("GYKA kadının ortalama BKİ'si", 27.40, agirlikli_ortalama(b_on$k_bki, b_on$w), agirlikli_ortalama(b_tal$k_bki, b_tal$w), 2, NED_18),
    kapi_satir("GYKA kocanın ortalama BKİ'si", 27.32, agirlikli_ortalama(b_on$e_bki, b_on$w), agirlikli_ortalama(b_tal$e_bki, b_tal$w), 2, NED_18),
    kapi_satir("GYKA obez kadın, öğün karşılanamıyor (%)", 30.0, op(b_on, 1L, "k_obez"), op(b_tal, 1L, "k_obez"), 1, NED_18),
    kapi_satir("GYKA obez koca, öğün karşılanamıyor (%)", 20.6, op(b_on, 1L, "e_obez"), op(b_tal, 1L, "e_obez"), 1, NED_18),
    kapi_satir("GYKA obez kadın, öğün karşılanabiliyor (%)", 25.1, op(b_on, 0L, "k_obez"), op(b_tal, 0L, "k_obez"), 1, NED_18),
    kapi_satir("GYKA obez koca, öğün karşılanabiliyor (%)", 23.4, op(b_on, 0L, "e_obez"), op(b_tal, 0L, "e_obez"), 1, NED_18),
    kapi_satir("GYKA yalnız bir eşin obez olduğu çift", 6351, sum(b_on$uyumsuz == 1L), sum(b_tal$uyumsuz == 1L), 0, NED_18),
    kapi_satir("GYKA 18 yaşından küçük üyesi olan hanedeki çift", 10772, sum(b_on$cocuk_var == 1L), sum(b_tal$cocuk_var == 1L), 0, NED_18),
    kapi_satir("GYKA emek geliri olan kadın (%)", 27.7, 100 * agirlikli_pay(b_on$k_emek_var, b_on$w), 100 * agirlikli_pay(b_tal$k_emek_var, b_tal$w), 1, NED_18),
    kapi_satir("GYKA emek geliri olan koca (%)", 73.5, 100 * agirlikli_pay(b_on$e_emek_var, b_on$w), 100 * agirlikli_pay(b_tal$e_emek_var, b_tal$w), 1, NED_18),
    kapi_satir("GYKA et, tavuk ya da balıkta eşlerin aynı kategorisi (%)", 94.1, et_ayni(k_on), et_ayni(k_tal), 1, NED_18),
    kapi_satir("GYKA haftada birden az et: kadın (%), payda bütün çiftler, kod 19 = 0 (ön analiz 2. hücre)", 32.8,
               et_az_tum(k_on, "k_et_sik"), et_az_tum(k_tal, "k_et_sik"), 1, NED_18),
    kapi_satir("GYKA haftada birden az et: koca (%), payda bütün çiftler, kod 19 = 0 (ön analiz 2. hücre)", 32.6,
               et_az_tum(k_on, "e_et_sik"), et_az_tum(k_tal, "e_et_sik"), 1, NED_18),
    kapi_satir("GYKA haftada birden az et: kadın (%), kod 19'lu çiftler paydadan çıkmış (talimat 4.4)", 32.8,
               et_az(k_on, "k_et_seyrek"), et_az(k_tal, "k_et_seyrek"), 1, NED_ET),
    kapi_satir("GYKA haftada birden az et: koca (%), kod 19'lu çiftler paydadan çıkmış (talimat 4.4)", 32.6,
               et_az(k_on, "e_et_seyrek"), et_az(k_tal, "e_et_seyrek"), 1, NED_ET),
    kapi_satir("GYKA eşlerden birinin et yanıtı 'hiç, vejetaryen' olan çift (iki eşi görüşülmüş)", 73,
               sum(k_on$k_et_sik == 0L | k_on$e_et_sik == 0L), sum(k_tal$k_et_sik == 0L | k_tal$e_et_sik == 0L), 0, NED_18),
    kapi_satir("GYKA 18+ ve boy-kilosu akla yatkın yetişkin", 57794, nrow(yt), nrow(yt), 0),
    kapi_satir("GYKA 18+ ve boy-kilosu akla yatkın yetişkin: kadın", 30028, sum(yt$kadin == 1L), sum(yt$kadin == 1L), 0),
    kapi_satir("GYKA 18+ ve boy-kilosu akla yatkın yetişkin: erkek", 27766, sum(yt$kadin == 0L), sum(yt$kadin == 0L), 0),
    kapi_satir("GYKA 18+ ve boy-kilosu akla yatkın yetişkin: eşi hanede", 39394, sum(yt$grup == 1L), sum(yt$grup == 1L), 0),
    kapi_satir("GYKA 15+ ve boy-kilosu akla yatkın fert", 61698, nrow(yt15), nrow(yt15), 0),
    kapi_satir("GYKA 18–34 yaş evlenmemiş kız-erkek kardeş çifti", 1413, nrow(kd_anne), nrow(kd_tal), 0,
               "Talimat 4.8 anne hanede yoksa aynı babayı da kabul eder; ön analiz yalnız anneyi kullandı."),
    kapi_satir("GYKA 18–34 yaş evlenmemiş kız-erkek kardeş çifti: hane", 965, data.table::uniqueN(kd_anne$hane),
               data.table::uniqueN(kd_tal$hane), 0, "Talimat 4.8 anne hanede yoksa aynı babayı da kabul eder; ön analiz yalnız anneyi kullandı.")
  )
  kapi <- data.table::rbindlist(satirlar)
  kapi[, durum_on_tanim := data.table::fifelse(abs(yeniden_on_tanim - on_analiz) < 1e-9, "tutuyor", "tutmuyor")]
  kapi[, fark_talimat := yuvarla(yeniden_talimat_tanim - on_analiz, basamak)]
  kapi[]
}

gyka_ek_betimler <- function(ciftler, bag) {
  a <- ciftler[analiz == 1L]
  nikah_dolu <- a[!is.na(resmi_nikah)]
  medeni <- ciftler[iki_gorusme == 1L, .N, keyby = list(k_medeni_durum, e_medeni_durum)]
  nikah_capraz <- a[, list(n = .N, w = sum(w)), keyby = list(k_resmi_nikah, e_resmi_nikah)]
  nikah_capraz[, pay := 100 * w / sum(w)]
  nikah_capraz[, w := NULL]
  bag_ozet <- bag[, list(fert = .N, hane = data.table::uniqueN(hane)), keyby = durum]
  k_dolu <- a[!is.na(k_resmi_nikah)]
  e_dolu <- a[!is.na(e_resmi_nikah)]
  list(
    nikah_capraz = nikah_capraz,
    resmi_nikah_pay_kadin = agirlikli_pay(as.integer(k_dolu$k_resmi_nikah == 1L), k_dolu$w),
    resmi_nikah_pay_koca = agirlikli_pay(as.integer(e_dolu$e_resmi_nikah == 1L), e_dolu$w),
    resmi_nikah_pay = agirlikli_pay(nikah_dolu$resmi_nikah, nikah_dolu$w),
    resmi_nikah_n_dolu = nrow(nikah_dolu),
    resmi_nikah_n_bos = sum(is.na(a$resmi_nikah)),
    resmi_nikah_n_evet = sum(nikah_dolu$resmi_nikah == 1L),
    medeni = medeni,
    bag_ozet = bag_ozet
  )
}

SOZLUK_SINIF <- c(A = "dış standart (DSÖ, AB, EHIS, OECD)", B = "yayımlanmış bir çalışmada kullanılan kural",
                  C = "dış ölçütü olmayan, önceden ilan edilen sınır ya da çalışma tanımı",
                  K = "kaynak değişkenin kendisi ya da birebir yeniden kodlaması (gerekçe gerekmez)",
                  Y = "değişken bu ankette yok")

gyka_sozluk <- function() {
  s <- function(ad, dosya, tanim, kaynak, kod, sinif) {
    data.table::data.table(ad = ad, dosya = dosya, tanim = tanim, kaynak_degisken = kaynak, kod_esleme = kod,
                           sinif = sinif, sinif_aciklama = unname(SOZLUK_SINIF[sinif]))
  }
  C <- "ciftler_gyka2025"
  Y <- "yetiskinler_gyka2025"
  K <- "kardesler_gyka2025"
  kisi <- function(onek, dosya, kim) {
    data.table::rbindlist(list(
      s(paste0(onek, "fert"), dosya, paste0(kim, " fert kimliği"), "fert_kimlik", "yil × 10.000.000 + FERT_ID", "K"),
      s(paste0(onek, "yas"), dosya, paste0(kim, " yaşı (gelir yılının 31 Aralık tarihindeki)"), "FK070", "değer aynen", "K"),
      s(paste0(onek, "boy_cm"), dosya, paste0(kim, " beyan boyu (cm), akla yatkın olmayan değerler dahil"), "MODUL1_F_5", "fert görüşmesi yoksa boş", "K"),
      s(paste0(onek, "kilo_kg"), dosya, paste0(kim, " beyan kilosu (kg), akla yatkın olmayan değerler dahil"), "MODUL1_F_4", "fert görüşmesi yoksa boş", "K"),
      s(paste0(onek, "akla_yatkin"), dosya, paste0(kim, " boy ve kilosu akla yatkın"), "MODUL1_F_4, MODUL1_F_5", "1: boy 120–220 cm, BKİ 12–60 ve kilo (kg) < boy (cm); 0: değilse ya da boşsa (bki_supheli kuralı)", "C"),
      s(paste0(onek, "bki"), dosya, paste0(kim, " BKİ (kg/m²)"), "MODUL1_F_4, MODUL1_F_5", "kilo / (boy/100)²; akla yatkın değilse boş", "K"),
      s(paste0(onek, "obez"), dosya, paste0(kim, " obez"), "bki", "1: BKİ ≥ 30; 0: BKİ < 30; BKİ boşsa boş", "A"),
      s(paste0(onek, "fazla"), dosya, paste0(kim, " fazla kilolu ya da obez"), "bki", "1: BKİ ≥ 25; 0: BKİ < 25", "A"),
      s(paste0(onek, "zayif"), dosya, paste0(kim, " zayıf (yalnız betimsel)"), "bki", "1: BKİ < 18,5; 0: BKİ ≥ 18,5", "A"),
      s(paste0(onek, "egitim4"), dosya, paste0(kim, " eğitim düzeyi, dört düzey"), "FE030", "0, 1, 2 → 1 ilkokul ve altı; 3, 4 → 2 ortaokul ya da ilköğretim; 5, 6 → 3 lise; 7, 8, 9, 10 → 4 yükseköğretim", "C"),
      s(paste0(onek, "calisiyor"), dosya, paste0(kim, " çalışıyor"), "FI010", "1–4 → 1; 5–10 → 0", "K"),
      s(paste0(onek, "efor3"), dosya, paste0(kim, " işte bedensel efor, üç düzey"), "FI010, MODUL1_F_6", "çalışmıyor → 1; çalışıyor ve MODUL1_F_6 = 1 (çoğunlukla oturuyor) ya da 2 (çoğunlukla ayakta) → 2 oturarak ya da ayakta; çalışıyor ve MODUL1_F_6 = 3 (yürüyor ya da orta düzey bedensel etkinlik), 4 (ağır iş) → 3 bedensel; çalışıyor ve MODUL1_F_6 boşsa boş. Üç düzey EHIS'in işte bedensel efor sorusunun (oturarak ya da ayakta; yürüyerek ya da orta düzey; ağır iş) kategorileriyle ve TSA ile TYPA'daki 'oturan veya duran' seçeneğiyle uyumlu", "C"),
      s(paste0(onek, "boszaman_hic"), dosya, paste0(kim, " boş zamanda hiç fiziksel etkinlik yapmıyor"), "MODUL1_F_7", "6 → 1; 11, 12, 13, 14, 15 → 0", "K"),
      s(paste0(onek, "tutun_gunluk"), dosya, paste0(kim, " her gün tütün ya da ilgili ürün kullanıyor"), "MODUL1_F_10", "1 → 1; 2, 3, 5, 6 → 0", "K"),
      s(paste0(onek, "kilo_yuvarlak"), dosya, paste0(kim, " beyan kilosu 0 ya da 5 ile bitiyor"), "MODUL1_F_4", "tam sayı ve 5'e bölünüyorsa 1", "C"),
      s(paste0(onek, "boy_yuvarlak"), dosya, paste0(kim, " beyan boyu 0 ya da 5 ile bitiyor"), "MODUL1_F_5", "tam sayı ve 5'e bölünüyorsa 1", "C"),
      s(paste0(onek, "emek"), dosya, paste0(kim, " yıllık emek geliri (TL, gelir yılı)"), "FG010, FG020, FG030, FG040", "toplam, boşlar 0; fert görüşmesi yoksa boş", "C"),
      s(paste0(onek, "emek_var"), dosya, paste0(kim, " emek geliri var"), "emek", "emek > 0 → 1; değilse 0", "C"),
      s(paste0(onek, "et_sik"), dosya, paste0(kim, " et, tavuk ya da balık yeme sıklığı (sıralı)"), "MODUL2_F_5", "19 → 0 hiç (vejetaryen ya da vegan); 15 → 1 haftada birden az; 2 → 2 her hafta; 1 → 3 her gün", "K"),
      s(paste0(onek, "et_seyrek"), dosya, paste0(kim, " et, tavuk ya da balığı haftada birden az yiyor"), "MODUL2_F_5", "15 → 1; 1, 2 → 0; 19 → boş (paydadan çıkar, S11'de et_hic ile birleştirilir)", "C"),
      s(paste0(onek, "et_hic"), dosya, paste0(kim, " hiç et yemiyor (vejetaryen ya da vegan)"), "MODUL2_F_5", "19 → 1; 1, 2, 15 → 0", "K"),
      s(paste0(onek, "meyve_sik"), dosya, paste0(kim, " meyve yeme sıklığı (sıralı)"), "MODUL1_F_8", "6 → 0 hiç; 15 → 1; 14 → 2; 13 → 3; 12 → 4 günde bir; 11 → 5 günde iki ve üzeri", "K"),
      s(paste0(onek, "meyve_hergun"), dosya, paste0(kim, " her gün meyve yiyor"), "MODUL1_F_8", "11, 12 → 1; 13, 14, 15, 6 → 0", "A"),
      s(paste0(onek, "sebze_sik"), dosya, paste0(kim, " sebze ya da salata yeme sıklığı (sıralı)"), "MODUL1_F_9", "meyve_sik ile aynı eşleme", "K"),
      s(paste0(onek, "sebze_hergun"), dosya, paste0(kim, " her gün sebze ya da salata yiyor"), "MODUL1_F_9", "11, 12 → 1; 13, 14, 15, 6 → 0", "A"),
      s(paste0(onek, "medeni_durum"), dosya, paste0(kim, " medeni durumu"), "FB100", "1 evli, 2 hiç evlenmedi, 3 eşi öldü, 4 boşandı", "K"),
      s(paste0(onek, "resmi_nikah"), dosya, paste0(kim, " resmi nikâh yanıtı"), "FB110", "1 evet, 2 hayır; FB100 ≠ 1 ise boş", "K")
    ))
  }
  Ytanim <- "GYKA'da yok: sütun dosyada bulunmaz"
  yok_cift <- data.table::rbindlist(list(
    s("k_kendisi, e_kendisi", C, "Fert bilgilerinin kişinin kendisinden alınması", "-",
      paste(Ytanim, "(yanıtlayan ya da vekil değişkeni yok; yalnız TYPA'da CEVAP_VEREN var)"), "Y"),
    s("k_meyve_porsiyon, e_meyve_porsiyon, k_sebze_porsiyon, e_sebze_porsiyon", C, "Günlük meyve ve sebze porsiyonu", "-",
      paste(Ytanim, "(porsiyon sorulmadı; yalnız TSA'da var)"), "Y"),
    s("k_sekerli_sik, e_sekerli_sik, k_meyvesuyu_sik, e_meyvesuyu_sik", C, "Şekerli içecek ve saf meyve suyu sıklığı", "-",
      paste(Ytanim, "(sorulmadı; yalnız TSA'da var)"), "Y"),
    s("gelir_bant", C, "Hane geliri bandı", "-", paste(Ytanim, "(gelir sürekli HG110 olarak var; bant yalnız TSA'da)"), "Y")
  ))
  data.table::rbindlist(list(
    s("anket", C, "Anket adı", "-", "GYKA 2025", "K"),
    s("hane", C, "Hane kimliği (metin)", "hane_kimlik", "yil × 100.000 + BULTEN, metin olarak yazılır", "K"),
    s("cift", C, "Çift sıra numarası (hane ve kadının kimliğine göre sıralı)", "-", "1, 2, ...", "K"),
    s("w", C, "Çift ağırlığı: hane ağırlığı", "HB040", "değer aynen (talimat Bölüm 2)", "K"),
    s("katman", C, "Bootstrap katmanı: İBBS-2", "HB031", "26 bölge kodu", "K"),
    s("ibbs1", C, "İBBS-1 bölgesi", "HB030", "TR1 ... TRC", "K"),
    s("ibbs2", C, "İBBS-2 bölgesi", "HB031", "TR10 ... TRC3", "K"),
    s("iki_gorusme", C, "İki eşin de fert görüşmesi var", "f_kayit", "iki eşte de f_kayit = 1 → 1", "K"),
    s("yas18", C, "İki eş de 18 yaş ve üzeri, gelir yılı sonu (31.12.2024) yaşına göre", "FK070", "iki eşte de FK070 ≥ 18 → 1 (FK070 görüşme günündeki yaş değildir)", "C"),
    s("akla_yatkin", C, "İki eşin de boy ve kilosu akla yatkın", "k_akla_yatkin, e_akla_yatkin", "ikisi de 1 → 1", "C"),
    s("gelir_dolu", C, "Eşdeğer gelir dolu", "esdeger_gelir", "boş değilse 1", "K"),
    s("analiz", C, "Analiz örneklemi", "iki_gorusme, yas18, akla_yatkin, gelir_dolu", "dört bayrağın çarpımı", "C"),
    kisi("k_", C, "Kadının"),
    kisi("e_", C, "Kocanın"),
    s("D", C, "Çift içi BKİ farkı, kadın eksi koca (kg/m²)", "k_bki, e_bki", "k_bki − e_bki", "K"),
    s("tip", C, "Çift tipi", "k_obez, e_obez", "1 hiçbiri obez değil; 2 yalnız kadın; 3 yalnız koca; 4 ikisi de", "A"),
    s("uyumsuz", C, "Uyumsuz çift: yalnız bir eş obez", "tip", "tip 2 ya da 3 → 1; 1 ya da 4 → 0", "A"),
    s("obez_es_kadin", C, "Uyumsuz çiftte obez eş kadın", "tip", "tip 2 → 1; tip 3 → 0; uyumsuz değilse boş", "A"),
    s("k_buyuk", C, "Kadının BKİ'si kocanınkinden büyük", "D", "D > 0 → 1; D ≤ 0 → 0", "K"),
    s("resmi_nikah", C, "Resmi nikâh (betimsel)", "FB110 (iki eş)", "iki eş de 1 → 1; iki eş de 2 → 0; uyuşmaz ya da boşsa boş", "C"),
    s("ayni_besin3", C, "Üç besin maddesinde (et, meyve, sebze) iki eşin sıralı yanıtı birebir aynı (M5)", "et_sik, meyve_sik, sebze_sik", "üçünde de eşit → 1", "C"),
    s("gelir_es", C, "Eşdeğer hane kullanılabilir geliri (yıllık TL, 2024 gelir yılı); birim ankete göre farklıdır, anketler arasında yalnız R karşılaştırılır", "esdeger_gelir", "HG110 / değiştirilmiş OECD ölçeği (dosyadaki değer, yeniden hesapla doğrulandı)", "A"),
    s("kalan_gelir", C, "Hanenin kalan geliri: HG110 eksi iki eşin emek geliri (TL)", "HG110, k_emek, e_emek", "HG110 − k_emek − e_emek", "C"),
    s("R", C, "Eşdeğer gelirin analiz örneklemindeki çiftler içinde HB040 ağırlıklı kesirli sırası", "gelir_es, w", "(küçüklerin ağırlığı + bağ grubunun ağırlığının yarısı) / toplam ağırlık; analiz = 0 ise boş", "C"),
    s("q5", C, "Gelir beşliği (betimsel)", "R", "min(5, floor(5R) + 1)", "C"),
    s("q10", C, "Gelir ondalığı (betimsel)", "R", "min(10, floor(10R) + 1)", "C"),
    s("yoksun", C, "Öğün yoksunluğu: hane iki günde bir et, tavuk ya da balık içeren öğünü karşılayamıyor", "HE090", "2 → 1; 1 → 0", "A"),
    s("yoksul60", C, "Gelir yoksulu: eşdeğer gelir FK050 ağırlıklı medyanın %60'ının altında", "esdeger_gelir, FK050", "< 0,6 × medyan → 1 (dosyadaki yoksul_60 ile aynı)", "A"),
    s("hane_0_17", C, "Hanede 18 yaşından küçük üye sayısı, gelir yılı sonu (31.12.2024) yaşına göre", "FK070", "hanede FK070 < 18 sayısı (FK070 görüşme günündeki yaş değildir)", "K"),
    s("cocuk_var", C, "Hanede 18 yaşından küçük üye var, gelir yılı sonu (31.12.2024) yaşına göre", "hane_0_17", "> 0 → 1", "K"),
    s("bebek_var", C, "Hanede doğum yılı 2024 ya da 2025 olan üye var (görüşmede yaklaşık 0–17 aylık)", "FK070", "hanede FK070 ≤ 0 olan üye varsa 1", "C"),
    s("hane_buyukluk", C, "Hane büyüklüğü", "fert satırları", "hanedeki fert sayısı", "K"),
    s("hane_tipi", C, "Hane tipi", "HB050", "1, 21, 22, 23, 3, 4", "K"),
    s("cekirdek", C, "Çekirdek hane (eşler ya da eşler ve çocuklar)", "HB050", "21, 22 → 1; diğerleri 0", "K"),
    yok_cift,
    s("anket", Y, "Anket adı", "-", "GYKA 2025", "K"),
    s("hane", Y, "Hane kimliği (metin)", "hane_kimlik", "yil × 100.000 + BULTEN, metin olarak yazılır", "K"),
    s("fert", Y, "Fert kimliği", "fert_kimlik", "yil × 10.000.000 + FERT_ID", "K"),
    s("w", Y, "15+ fert ağırlığı", "FB030", "değer aynen", "K"),
    s("kadin", Y, "Kadın", "FK090", "2 → 1; 1 → 0", "K"),
    s("yas", Y, "Yaş (gelir yılının 31 Aralık tarihindeki)", "FK070", "değer aynen", "K"),
    s("bki", Y, "BKİ (kg/m²); akla yatkın değilse boş", "MODUL1_F_4, MODUL1_F_5", "kilo / (boy/100)²", "K"),
    s("obez", Y, "Obez", "bki", "BKİ ≥ 30", "A"),
    s("fazla", Y, "Fazla kilolu ya da obez", "bki", "BKİ ≥ 25", "A"),
    s("akla_yatkin", Y, "Boy ve kilo akla yatkın", "MODUL1_F_4, MODUL1_F_5", "çiftlerdeki kural", "C"),
    s("yas18", Y, "18 yaş ve üzeri, gelir yılı sonu (31.12.2024) yaşına göre", "FK070", "FK070 ≥ 18 → 1", "C"),
    s("yas15", Y, "15 yaş ve üzeri (M6), gelir yılı sonu (31.12.2024) yaşına göre", "FK070", "FK070 ≥ 15 → 1", "C"),
    s("R", Y, "Eşdeğer gelirin 18+ ve akla yatkın yetişkinler içinde FB030 ağırlıklı kesirli sırası", "gelir_es, w", "çiftlerdeki sıra tanımı", "C"),
    s("grup", Y, "Eş durumu grubu", "FK240, FB100", "FK240 dolu → 1 eşi hanede; FK240 boş ve FB100 = 2 → 2 hiç evlenmemiş; FB100 = 3, 4 → 3 eşi ölmüş ya da boşanmış; FB100 = 1 → 4 evli, eşi hanede değil", "C"),
    s("cift_uyesi", Y, "Karşılıklı bağlı kadın-erkek çiftinin üyesi (bayraklardan bağımsız)", "FK240, FK090", "ciftler_gyka2025 dosyasında kadın ya da koca olarak geçiyorsa 1", "K"),
    s("ibbs1", Y, "İBBS-1 bölgesi", "HB030", "TR1 ... TRC", "K"),
    s("katman", Y, "Bootstrap katmanı: İBBS-2", "HB031", "26 bölge kodu", "K"),
    s("yoksun", Y, "Öğün yoksunluğu", "HE090", "2 → 1; 1 → 0", "A"),
    s("gelir_es", Y, "Eşdeğer hane kullanılabilir geliri (yıllık TL, 2024 gelir yılı)", "esdeger_gelir", "değer aynen", "A"),
    s("egitim4", Y, "Eğitim düzeyi, dört düzey", "FE030", "0, 1, 2 → 1 ilkokul ve altı; 3, 4 → 2 ortaokul ya da ilköğretim; 5, 6 → 3 lise; 7, 8, 9, 10 → 4 yükseköğretim", "C"),
    s("calisiyor", Y, "Çalışıyor", "FI010", "1–4 → 1; 5–10 → 0", "K"),
    s("hane_0_17", Y, "Hanede 18 yaşından küçük üye sayısı, gelir yılı sonu (31.12.2024) yaşına göre", "FK070", "hanede FK070 < 18 sayısı (FK070 görüşme günündeki yaş değildir)", "K"),
    s("ebeveyn_hanede", Y, "Annesi ya da babası hanede", "FK230, FK220", "FK230 ya da FK220 dolu → 1; ikisi de boş → 0", "C"),
    s("anket", K, "Anket adı", "-", "GYKA 2025", "K"),
    s("hane", K, "Hane kimliği (metin)", "hane_kimlik", "yil × 100.000 + BULTEN, metin olarak yazılır", "K"),
    s("kiz_fert, erkek_fert", K, "Kız ve erkek kardeşin fert kimliği", "fert_kimlik", "değer aynen", "K"),
    s("ebeveyn_turu", K, "Kardeşliğin dayandığı ebeveyn", "FK230, FK220", "anne hanede (FK230 dolu) → anne; değilse baba hanede (FK220 dolu) → baba", "C"),
    s("w", K, "Kardeş çifti ağırlığı", "HB040", "HB040 / hanedeki analiz kardeş çifti sayısı; analiz = 0 ise boş", "C"),
    s("katman", K, "Bootstrap katmanı: İBBS-2", "HB031", "26 bölge kodu", "K"),
    s("ibbs1", K, "İBBS-1 bölgesi", "HB030", "TR1 ... TRC", "K"),
    s("akla_yatkin", K, "İki kardeşin de boy ve kilosu akla yatkın", "MODUL1_F_4, MODUL1_F_5", "çiftlerdeki kural", "C"),
    s("analiz", K, "Analiz örneklemi", "akla_yatkin, esdeger_gelir", "akla yatkın ve gelir dolu → 1", "C"),
    s("kiz_yas, erkek_yas", K, "Kardeşlerin yaşı, gelir yılı sonu (31.12.2024) yaşına göre (18–34; hiç evlenmemiş, FB100 = 2)", "FK070", "değer aynen", "C"),
    s("kiz_bki, erkek_bki", K, "Kardeşlerin BKİ'si", "MODUL1_F_4, MODUL1_F_5", "akla yatkın değilse boş", "K"),
    s("kiz_obez", K, "Kız kardeş obez", "kiz_bki", "1: BKİ ≥ 30; 0: BKİ < 30; BKİ boşsa boş", "A"),
    s("erkek_obez", K, "Erkek kardeş obez", "erkek_bki", "1: BKİ ≥ 30; 0: BKİ < 30; BKİ boşsa boş", "A"),
    s("kiz_fazla", K, "Kız kardeş fazla kilolu ya da obez", "kiz_bki", "1: BKİ ≥ 25; 0: BKİ < 25; BKİ boşsa boş", "A"),
    s("erkek_fazla", K, "Erkek kardeş fazla kilolu ya da obez", "erkek_bki", "1: BKİ ≥ 25; 0: BKİ < 25; BKİ boşsa boş", "A"),
    s("kiz_et_seyrek, erkek_et_seyrek, kiz_meyve_hergun, erkek_meyve_hergun, kiz_sebze_hergun, erkek_sebze_hergun", K,
      "Kardeşlerin besin sıklığı göstergeleri", "MODUL2_F_5, MODUL1_F_8, MODUL1_F_9", "çiftlerdeki tanımlar", "K"),
    s("D", K, "Kız eksi erkek kardeş BKİ farkı", "kiz_bki, erkek_bki", "kiz_bki − erkek_bki", "K"),
    s("yas_farki", K, "Kız eksi erkek kardeş yaş farkı", "FK070", "kiz_yas − erkek_yas", "K"),
    s("ort_yas", K, "İki kardeşin ortalama yaşı", "FK070", "(kiz_yas + erkek_yas) / 2", "K"),
    s("R", K, "Eşdeğer gelirin analiz kardeş çiftleri içinde w ağırlıklı kesirli sırası", "gelir_es, w", "çiftlerdeki sıra tanımı", "C"),
    s("yoksun", K, "Öğün yoksunluğu", "HE090", "2 → 1; 1 → 0", "A"),
    s("gelir_es", K, "Eşdeğer hane kullanılabilir geliri (yıllık TL, 2024 gelir yılı)", "esdeger_gelir", "değer aynen", "A")
  ))
}

oku_gyka <- function() {
  g <- gyka_ham_oku()
  data.table::setnames(g, "bki", "bki.p")
  g <- gyka_kisi_turet(g)
  hd <- gyka_hane_turet(g)
  kisi_den <- gyka_kisi_denetim(g)
  kod <- gyka_kod_denetimi(g, hd$hane)
  bag <- gyka_bag_durumu(g)
  ciftler <- gyka_ciftler_kur(g, hd$hane, bag)
  yetiskinler <- gyka_yetiskinler_kur(g, hd$hane, ciftler)
  kardesler <- gyka_kardesler_kur(g, hd$hane)
  akis <- gyka_akis(g, bag, ciftler)
  kapi <- gyka_kapi(g, ciftler, yetiskinler, kardesler)
  ek <- gyka_ek_betimler(ciftler, bag)

  tutarlilik <- data.table::rbindlist(list(hd$denetim, kisi_den))
  tutarlilik[, n_gorunen := ifelse(n == 0, "0", maske_n(n, n))]
  data.table::fwrite(tutarlilik[, list(denetim, birim, n = n_gorunen)], file.path(YOL$denetim, "tutarlilik_gyka2025.csv"))

  bag_gorunen <- data.table::copy(ek$bag_ozet)
  bag_gorunen[, `:=`(fert = maske_n(fert, fert), hane = maske_n(hane, hane))]
  data.table::fwrite(bag_gorunen, file.path(YOL$denetim, "esbag_gyka2025.csv"))
  medeni_gorunen <- data.table::copy(ek$medeni)
  medeni_gorunen[, N := maske_n(N, N)]
  data.table::fwrite(medeni_gorunen, file.path(YOL$denetim, "medeni_durum_ciftler_gyka2025.csv"))

  nikah_gorunen <- data.table::copy(ek$nikah_capraz)
  nikah_gorunen[, n_maske := as.numeric(n)]
  gizli_nikah <- !n_yeterli(nikah_gorunen$n)
  ek_gizli <- integer(0)
  if (any(gizli_nikah) && any(!gizli_nikah) && sum(nikah_gorunen$n[gizli_nikah]) < MIN_N) {
    ek_gizli <- which(!gizli_nikah)[which.min(nikah_gorunen$n[!gizli_nikah])]
    nikah_gorunen[ek_gizli, n_maske := 0]
  }
  nikah_gorunen[!n_yeterli(n_maske), pay := NA_real_]
  nikah_gorunen[, `:=`(n = maske_n(n, n_maske), pay = round(pay, 2))]
  if (length(ek_gizli) > 0L) nikah_gorunen[ek_gizli, n := "gösterilmez"]
  nikah_gorunen[, n_maske := NULL]
  data.table::fwrite(nikah_gorunen, file.path(YOL$denetim, "resmi_nikah_ciftler_gyka2025.csv"))

  data.table::fwrite(kapi[, list(buyukluk, on_analiz, yeniden_on_tanim, yeniden_talimat_tanim, durum_on_tanim,
                                 fark_talimat = fark_maskele(fark_talimat, basamak == 0), fark_nedeni,
                                 ham_on_tanim = signif(ham_on_tanim, 6), ham_talimat_tanim = signif(ham_talimat_tanim, 6))],
                     file.path(YOL$denetim, "kapi_gyka2025.csv"))

  sozluk <- gyka_sozluk()
  data.table::fwrite(sozluk, file.path(YOL$denetim, "sozluk_gyka2025.csv"))

  ciftler[, hane := kimlik_metin(hane)]
  yetiskinler[, hane := kimlik_metin(hane)]
  kardesler[, hane := kimlik_metin(hane)]
  turetilmis_yaz(ciftler, "ciftler_gyka2025")
  turetilmis_yaz(yetiskinler, "yetiskinler_gyka2025")
  turetilmis_yaz(kardesler, "kardesler_gyka2025")
  akis_kaydet(akis, GYKA_AD, zincirler = GYKA_ZINCIRLER)

  ozet <- data.table::data.table(
    olcu = c("resmi nikâh payı, kadının yanıtı (analiz çiftleri, FB110 dolu, HB040 ağırlıklı)",
             "resmi nikâh payı, kocanın yanıtı (analiz çiftleri, FB110 dolu, HB040 ağırlıklı)",
             "resmi nikâh payı (analiz çiftleri, iki eşin FB110 yanıtı uyuşan, HB040 ağırlıklı)",
             "resmi nikâh: uyuşan yanıtlı çift", "resmi nikâh: iki eş de evet diyen çift",
             "resmi nikâh: uyuşmaz ya da boş yanıtlı çift", "FK050 ağırlıklı medyan eşdeğer gelir (TL)",
             "analiz örnekleminde gelir_es ≤ 0 olan çift",
             "çift dosyası satır", "yetişkin dosyası satır",
             "kardeş dosyası analiz satırı", "kardeş: analiz çiftlerinde anneye dayanan", "kardeş: analiz çiftlerinde babaya dayanan",
             "yetişkin: grup 1 (18+, akla yatkın)", "yetişkin: grup 2 (18+, akla yatkın)",
             "yetişkin: grup 3 (18+, akla yatkın)", "yetişkin: grup 4 (18+, akla yatkın)",
             "yetişkin: grup boş (18+, akla yatkın)"),
    deger = c(round(100 * ek$resmi_nikah_pay_kadin, 2), round(100 * ek$resmi_nikah_pay_koca, 2),
              round(100 * ek$resmi_nikah_pay, 2), ek$resmi_nikah_n_dolu, ek$resmi_nikah_n_evet, ek$resmi_nikah_n_bos,
              round(hd$medyan, 2), sum(ciftler[analiz == 1L]$gelir_es <= 0),
              nrow(ciftler), nrow(yetiskinler), sum(kardesler$analiz == 1L),
              sum(kardesler[analiz == 1L]$ebeveyn_turu == "anne"), sum(kardesler[analiz == 1L]$ebeveyn_turu == "baba"),
              vapply(1:4, function(i) sum(yetiskinler[yas18 == 1L & akla_yatkin == 1L]$grup == i, na.rm = TRUE), numeric(1)),
              sum(is.na(yetiskinler[yas18 == 1L & akla_yatkin == 1L]$grup)))
  )
  sayim_satiri <- !grepl("payı|medyan", ozet$olcu)
  ozet[, deger_gorunen := as.character(deger)]
  ozet[sayim_satiri & deger > 0, deger_gorunen := maske_n(deger, deger)]
  data.table::fwrite(ozet[, list(olcu, deger = deger_gorunen)], file.path(YOL$denetim, "ozet_gyka2025.csv"))

  log_yaz("Çift dosyası: ", nrow(ciftler), " satır, analiz örneklemi ", sum(ciftler$analiz == 1L))
  log_yaz("Yetişkin dosyası: ", nrow(yetiskinler), " satır; kardeş dosyası analiz örneklemi: ", sum(kardesler$analiz == 1L), " çift")
  log_yaz("Kapı: ", sum(kapi$durum_on_tanim == "tutuyor"), " / ", nrow(kapi), " satır ön analiz tanımıyla tutuyor")
  invisible(akis)
}
