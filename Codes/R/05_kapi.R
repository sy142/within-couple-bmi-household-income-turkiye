KAPI_ANKETLER <- c(gyka = "GYKA 2025", tsa = "TSA 2022", typa = "TYPA 2023", tca = "TÇA 2022")

KAPI_DOSYALAR <- data.table::data.table(
  dosya = c("ciftler_gyka2025", "yetiskinler_gyka2025", "kardesler_gyka2025",
            "ciftler_tsa2022", "yetiskinler_tsa2022", "kardesler_tsa2022",
            "ciftler_typa2023", "yetiskinler_typa2023", "kardesler_tca2022"),
  anket = c(rep("GYKA 2025", 3), rep("TSA 2022", 3), rep("TYPA 2023", 2), "TÇA 2022"),
  tur = c("ciftler", "yetiskinler", "kardesler", "ciftler", "yetiskinler", "kardesler", "ciftler", "yetiskinler",
          "kardesler")
)

kapi_sayi <- function(x) {
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
}

kapi_n_metin <- function(n) {
  n <- as.numeric(n)
  sonuc <- maske_n(n, n)
  sonuc[!is.na(n) & n == 0] <- "0"
  sonuc[is.na(n)] <- ""
  sonuc
}

kapi_kucuk <- function(n) !is.na(n) & n > 0 & n < MIN_N

kapi_csv_oku <- function(ad) {
  yol <- ham_yol(ad)
  t0 <- Sys.time()
  dt <- data.table::fread(yol, sep = ";", colClasses = "character", encoding = "UTF-8", fill = TRUE,
                          na.strings = NULL, showProgress = FALSE)
  bos <- names(dt)[!nzchar(names(dt)) | grepl("^V[0-9]+$", names(dt))]
  if (length(bos) > 0L) dt[, (bos) := NULL]
  sn <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  list(veri = dt, satir = nrow(dt), sutun = ncol(dt), okuma_sn = sn)
}

kapi_karsilikli <- function(hane, fert, es, kadin) {
  d <- data.table::data.table(hane = hane, fert = fert, es = es, kadin = kadin)
  sag <- data.table::data.table(hane = hane, es = fert, es_es = es, es_kadin = kadin)
  b <- merge(d[!is.na(es)], sag, by = c("hane", "es"), all.x = TRUE)
  b[, bulundu := !is.na(es_kadin)]
  b[, karsilikli := bulundu & !is.na(es_es) & es_es == fert & es != fert]
  k <- b[karsilikli == TRUE]
  list(es_dolu = nrow(b), es_bulundu = sum(b$bulundu), karsiliksiz = sum(!b$karsilikli),
       bulundu_karsiliksiz = sum(b$bulundu & !b$karsilikli),
       karsilikli_cift = nrow(k) / 2, ayni_cins = sum(k$kadin == k$es_kadin) / 2,
       kadin_erkek = sum(k$kadin != k$es_kadin) / 2)
}

kapi_ham_oku <- function() {
  gerekli <- c("gyka2025", "tsa2022", "typa2023_fert", "typa2023_fertlist", "typa2023_hane",
               "tca2022_fert017", "tca2022_fertliste", "tca2022_hane")
  md5 <- ham_veri_dogrula(gerekli, dur = TRUE, yaz = FALSE)
  okuma <- list()

  yol <- ham_yol("gyka2025")
  t0 <- Sys.time()
  tablo <- arrow::read_parquet(yol, as_data_frame = FALSE)
  okuma$gyka2025 <- list(satir = tablo$num_rows, sutun = tablo$num_columns,
                         okuma_sn = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  g <- data.table::as.data.table(as.data.frame(tablo[, c("yil", "hane_kimlik", "fert_kimlik", "f_kayit", "FK090", "FK240")]))
  rm(tablo)
  g <- g[yil == 2025]
  gyka <- list(
    fert = nrow(g), hane = data.table::uniqueN(g$hane_kimlik), gorusme = sum(g$f_kayit == 1, na.rm = TRUE),
    bag = kapi_karsilikli(g$hane_kimlik, g$fert_kimlik, ifelse(is.na(g$FK240), NA_real_, 2025 * 1e7 + g$FK240),
                          as.integer(g$FK090 == 2))
  )
  rm(g)

  t <- kapi_csv_oku("tsa2022")
  okuma$tsa2022 <- t[c("satir", "sutun", "okuma_sn")]
  ts <- t$veri[, list(hane = kapi_sayi(hane), fert = kapi_sayi(FERTNO), es = kapi_sayi(FERTNO_ES),
                      kadin = as.integer(kapi_sayi(CINSIYET) == 2), yas = kapi_sayi(YAS),
                      medeni = kapi_sayi(MEDENI_DURUM))]
  rm(t)
  ts[es == 99, es := NA_real_]
  tsa <- list(satir = nrow(ts), hane = data.table::uniqueN(ts$hane),
              gorusme = sum(!is.na(ts$yas) & ts$yas >= 15 & !is.na(ts$medeni)),
              bag = kapi_karsilikli(ts$hane, ts$fert, ts$es, ts$kadin))
  rm(ts)

  f <- kapi_csv_oku("typa2023_fert")
  okuma$typa2023_fert <- f[c("satir", "sutun", "okuma_sn")]
  typa_fert_hane <- data.table::uniqueN(f$veri$BIRIMNO)
  rm(f)
  l <- kapi_csv_oku("typa2023_fertlist")
  okuma$typa2023_fertlist <- l[c("satir", "sutun", "okuma_sn")]
  li <- l$veri[, list(hane = BIRIMNO, fert = kapi_sayi(FERTNO), es = kapi_sayi(FERTNO_ES),
                      kadin = as.integer(kapi_sayi(CINSIYET) == 2))]
  rm(l)
  li[es == 99, es := NA_real_]
  h <- kapi_csv_oku("typa2023_hane")
  okuma$typa2023_hane <- h[c("satir", "sutun", "okuma_sn")]
  typa <- list(fert = okuma$typa2023_fert$satir, fert_hane = typa_fert_hane, liste = nrow(li),
               hane = okuma$typa2023_hane$satir, hane_tekil = data.table::uniqueN(h$veri$BIRIMNO),
               bag = kapi_karsilikli(li$hane, li$fert, li$es, li$kadin))
  rm(h, li)

  cf <- kapi_csv_oku("tca2022_fert017")
  okuma$tca2022_fert017 <- cf[c("satir", "sutun", "okuma_sn")]
  co <- cf$veri[, list(hane = BIRIMNO, cinsiyet = kapi_sayi(CINSIYET), yas = kapi_sayi(YAS_YIL),
                       kilo = kapi_sayi(KILO), boy = kapi_sayi(BOY))]
  rm(cf)
  cl <- kapi_csv_oku("tca2022_fertliste")
  okuma$tca2022_fertliste <- cl[c("satir", "sutun", "okuma_sn")]
  rm(cl)
  ch <- kapi_csv_oku("tca2022_hane")
  okuma$tca2022_hane <- ch[c("satir", "sutun", "okuma_sn")]
  tca_hane_tekil <- data.table::uniqueN(ch$veri$BIRIMNO)
  rm(ch)
  co[, bki := kilo / (boy / 100)^2]
  v <- co[!is.na(yas) & yas >= 2 & !is.na(bki) & bki >= 10 & bki <= 45 & !is.na(boy) & boy >= 60 & boy <= 210]
  sayim <- merge(v[cinsiyet == 2, list(kiz = .N), by = hane], v[cinsiyet == 1, list(erkek = .N), by = hane], by = "hane")
  tca <- list(cocuk = nrow(co), cocuk_hane = data.table::uniqueN(co$hane), hane = okuma$tca2022_hane$satir,
              hane_tekil = tca_hane_tekil, on_cift = sum(sayim$kiz * sayim$erkek), on_hane = nrow(sayim))
  rm(co, v, sayim)

  okuma_dt <- data.table::rbindlist(lapply(names(okuma), function(a) {
    data.table::data.table(ad = a, satir = okuma[[a]]$satir, sutun = okuma[[a]]$sutun,
                           okuma_sn = round(okuma[[a]]$okuma_sn, 2))
  }))
  okuma_dt <- merge(md5[, list(ad, anket, dosya, boyut_mb, md5_beklenen, md5_bulunan, md5_tutuyor = tutuyor)],
                    okuma_dt, by = "ad", sort = FALSE)
  okuma_dt[ad == "gyka2025", `:=`(satir_not = "satır üç yılın toplamı (2023–2025); 2025 kesiti ayrıca sayıldı")]
  list(gyka = gyka, tsa = tsa, typa = typa, tca = tca, okuma = okuma_dt)
}

kapi_satir <- function(anket, buyukluk, birim, kapi, on, tal, basamak = 0, neden = "", not = "", kaynak = "türetilmiş") {
  data.table::data.table(anket = anket, buyukluk = buyukluk, birim = birim, kapi_degeri = kapi,
                         hesaplanan = as.numeric(on), talimat_18 = as.numeric(tal), basamak = basamak,
                         neden = neden, not = not, kaynak = kaynak)
}

KAPI_SUREKLI_BIRIM <- c("%", "kg/m²")

KAPI_N18 <-"Talimat tanımı iki eşte de 18+ koşulunu ekler; ön analizde yaş koşulu yoktu (talimat Bölüm 0, kapı notu)."

kapi_onanaliz_akla <- function(boy, kilo) {
  b <- kilo / (boy / 100)^2
  s <- !is.na(boy) & !is.na(b) & boy >= BOY_ALT & boy <= BOY_UST & b >= BKI_ALT & b <= BKI_UST
  s & !is.na(s)
}

kapi_gyka <- function(ham, cf, yt, kd) {
  A <- "GYKA 2025"
  kon <- cf[iki_gorusme == 1L]
  ktal <- kon[yas18 == 1L]
  bon <- kon[akla_yatkin == 1L]
  btal <- cf[analiz == 1L]
  coklu <- function(d) sum(d[, .N, by = hane]$N > 1L)
  op <- function(d, y, s) 100 * agirlikli_pay(d[yoksun == y][[s]], d[yoksun == y]$w)
  et_tum <- function(d, s) 100 * agirlikli_pay(as.integer(d[[s]] == 1L), d$w)
  et_tal <- function(d, s) {
    v <- d[!is.na(k_et_seyrek) & !is.na(e_et_seyrek)]
    100 * agirlikli_pay(v[[s]], v$w)
  }
  et_ayni <- function(d) 100 * agirlikli_pay(as.integer(d$k_et_sik == d$e_et_sik), d$w)
  y18 <- yt[yas18 == 1L & akla_yatkin == 1L]
  y15 <- yt[yas15 == 1L & akla_yatkin == 1L]
  kd_on <- kd[ebeveyn_turu == "anne" & akla_yatkin == 1L]
  kd_tal <- kd[analiz == 1L]
  N_ET <- paste0("Kapıdaki değer ön analizde paydaya iki eşi görüşülmüş bütün çiftleri alan ve 'hiç, vejetaryen ya da vegan' ",
                 "yanıtını 'haftada birden az değil' sayan tanımdan gelir. Talimat 4.4'te eşlerden biri vejetaryen ya da vegan ",
                 "olan çift paydadan çıkar; talimat değeri bu tanımla ve 18+ koşuluyla hesaplandı.")
  N_KD <- paste0("Talimat 4.8 annesi hanede olmayanlarda aynı babayı da kabul eder; ön analiz yalnız anneyi kullandı. ",
                 "Babaya dayanan çiftler eklenir.")
  data.table::rbindlist(list(
    kapi_satir(A, "Fert satırı", "fert", 80206, ham$fert, ham$fert, kaynak = "ham"),
    kapi_satir(A, "Hane", "hane", 25836, ham$hane, ham$hane, kaynak = "ham"),
    kapi_satir(A, "Fert görüşmesi (f_kayit = 1)", "fert", 61812, ham$gorusme, ham$gorusme, kaynak = "ham"),
    kapi_satir(A, "Karşılıklı bağlı kadın-erkek çifti", "çift", 19741, nrow(cf), sum(cf$yas18 == 1L), neden = KAPI_N18),
    kapi_satir(A, "İki eşi de görüşülmüş çift", "çift", 19717, nrow(kon), nrow(ktal), neden = KAPI_N18),
    kapi_satir(A, "İki eşi de görüşülmüş çift: hane", "hane", 19266, data.table::uniqueN(kon$hane),
               data.table::uniqueN(ktal$hane), neden = KAPI_N18),
    kapi_satir(A, "İki eşi de görüşülmüş çift: birden çok çiftli hane", "hane", 439, coklu(kon), coklu(ktal), neden = KAPI_N18),
    kapi_satir(A, "Boy-kilosu akla yatkın çift", "çift", 19656, nrow(bon), nrow(btal), neden = KAPI_N18,
               not = "Talimat değeri analiz örneklemidir (gelir her çiftte dolu)."),
    kapi_satir(A, "Boy-kilosu akla yatkın çift: hane", "hane", 19208, data.table::uniqueN(bon$hane),
               data.table::uniqueN(btal$hane), neden = KAPI_N18),
    kapi_satir(A, "Öğünü karşılayamayan hanede çift (iki eşi görüşülmüş)", "çift", 6857, sum(kon$yoksun == 1L),
               sum(ktal$yoksun == 1L), neden = KAPI_N18),
    kapi_satir(A, "Öğünü karşılayamayan hanede çift (boy-kilosu akla yatkın)", "çift", 6841, sum(bon$yoksun == 1L),
               sum(btal$yoksun == 1L), neden = KAPI_N18),
    kapi_satir(A, "Çift içi BKİ farkı, kadın eksi koca (ağırlıklı ortalama)", "kg/m²", 0.08,
               agirlikli_ortalama(bon$D, bon$w), agirlikli_ortalama(btal$D, btal$w), 2, KAPI_N18),
    kapi_satir(A, "Kadının BKİ'si (ağırlıklı ortalama)", "kg/m²", 27.40, agirlikli_ortalama(bon$k_bki, bon$w),
               agirlikli_ortalama(btal$k_bki, btal$w), 2, KAPI_N18),
    kapi_satir(A, "Kocanın BKİ'si (ağırlıklı ortalama)", "kg/m²", 27.32, agirlikli_ortalama(bon$e_bki, bon$w),
               agirlikli_ortalama(btal$e_bki, btal$w), 2, KAPI_N18),
    kapi_satir(A, "Obez kadın, öğün karşılanamıyor", "%", 30.0, op(bon, 1L, "k_obez"), op(btal, 1L, "k_obez"), 1, KAPI_N18),
    kapi_satir(A, "Obez koca, öğün karşılanamıyor", "%", 20.6, op(bon, 1L, "e_obez"), op(btal, 1L, "e_obez"), 1, KAPI_N18),
    kapi_satir(A, "Obez kadın, öğün karşılanabiliyor", "%", 25.1, op(bon, 0L, "k_obez"), op(btal, 0L, "k_obez"), 1, KAPI_N18),
    kapi_satir(A, "Obez koca, öğün karşılanabiliyor", "%", 23.4, op(bon, 0L, "e_obez"), op(btal, 0L, "e_obez"), 1, KAPI_N18),
    kapi_satir(A, "Yalnız bir eşin obez olduğu çift", "çift", 6351, sum(bon$uyumsuz == 1L, na.rm = TRUE),
               sum(btal$uyumsuz == 1L, na.rm = TRUE), neden = KAPI_N18),
    kapi_satir(A, "18 yaşından küçük üyesi olan hanedeki çift", "çift", 10772, sum(bon$cocuk_var == 1L),
               sum(btal$cocuk_var == 1L), neden = KAPI_N18),
    kapi_satir(A, "Emek geliri olan kadın", "%", 27.7, 100 * agirlikli_pay(bon$k_emek_var, bon$w),
               100 * agirlikli_pay(btal$k_emek_var, btal$w), 1, KAPI_N18),
    kapi_satir(A, "Emek geliri olan koca", "%", 73.5, 100 * agirlikli_pay(bon$e_emek_var, bon$w),
               100 * agirlikli_pay(btal$e_emek_var, btal$w), 1, KAPI_N18),
    kapi_satir(A, "Et, tavuk ya da balıkta eşlerin aynı kategoride olması", "%", 94.1, et_ayni(kon), et_ayni(ktal), 1, KAPI_N18,
               not = "Payda iki eşi görüşülmüş çiftler (ön analiz Bölüm 3)."),
    kapi_satir(A, "Haftada birden az et, tavuk ya da balık: kadın", "%", 32.8, et_tum(kon, "k_et_sik"),
               et_tal(ktal, "k_et_seyrek"), 1, N_ET),
    kapi_satir(A, "Haftada birden az et, tavuk ya da balık: koca", "%", 32.6, et_tum(kon, "e_et_sik"),
               et_tal(ktal, "e_et_seyrek"), 1, N_ET,
               not = "Kocada iki tanım yuvarlanınca aynı değeri verir; tanım farkı kadın satırında açıklandı."),
    kapi_satir(A, "Eşlerden biri vejetaryen ya da vegan olan çift (talimat 4.4 metni)", "çift", 73,
               sum(kon$k_et_sik == 0L | kon$e_et_sik == 0L, na.rm = TRUE),
               sum(ktal$k_et_sik == 0L | ktal$e_et_sik == 0L, na.rm = TRUE), neden = KAPI_N18),
    kapi_satir(A, "18+ ve boy-kilosu akla yatkın yetişkin", "kişi", 57794, nrow(y18), nrow(y18)),
    kapi_satir(A, "18+ ve boy-kilosu akla yatkın yetişkin: kadın", "kişi", 30028, sum(y18$kadin == 1L), sum(y18$kadin == 1L)),
    kapi_satir(A, "18+ ve boy-kilosu akla yatkın yetişkin: erkek", "kişi", 27766, sum(y18$kadin == 0L), sum(y18$kadin == 0L)),
    kapi_satir(A, "18+ ve boy-kilosu akla yatkın yetişkin: eşi hanede", "kişi", 39394, sum(y18$grup == 1L, na.rm = TRUE),
               sum(y18$grup == 1L, na.rm = TRUE)),
    kapi_satir(A, "15+ ve boy-kilosu akla yatkın fert", "kişi", 61698, nrow(y15), nrow(y15)),
    kapi_satir(A, "18–34 yaş evlenmemiş kız-erkek kardeş çifti", "kardeş çifti", 1413, nrow(kd_on), nrow(kd_tal), neden = N_KD),
    kapi_satir(A, "18–34 yaş evlenmemiş kız-erkek kardeş çifti: hane", "hane", 965, data.table::uniqueN(kd_on$hane),
               data.table::uniqueN(kd_tal$hane), neden = N_KD)
  ))
}

kapi_tsa <- function(ham, cf) {
  A <- "TSA 2022"
  on_akla <- cf[iki_gorusme == 1L & kapi_onanaliz_akla(k_boy_cm, k_kilo_kg) & kapi_onanaliz_akla(e_boy_cm, e_kilo_kg)]
  on_akla[, `:=`(kb = k_kilo_kg / (k_boy_cm / 100)^2, eb = e_kilo_kg / (e_boy_cm / 100)^2)]
  tal <- cf[analiz == 1L]
  N_AKLA <- paste0("Ön analiz akla yatkınlıkta kilo (kg) < boy (cm) koşulunu uygulamadı; talimat 4.2 kuralı bu koşulu içerir. ",
                   "Talimat kuralıyla ve yaş koşulu olmadan sayı ", sum(cf$iki_gorusme == 1L & cf$akla_yatkin == 1L),
                   "; 18+ koşulu da eklenince talimat değeri. Gelir her çiftte dolu.")
  data.table::rbindlist(list(
    kapi_satir(A, "Fert satırı", "fert", 29761, ham$satir, ham$satir, kaynak = "ham"),
    kapi_satir(A, "Hane", "hane", 10028, ham$hane, ham$hane, kaynak = "ham"),
    kapi_satir(A, "Karşılıklı bağlı kadın-erkek çifti", "çift", 7040, nrow(cf), sum(cf$yas18 == 1L), neden = KAPI_N18),
    kapi_satir(A, "Boy-kilosu akla yatkın çift", "çift", 7039, nrow(on_akla), nrow(tal), neden = N_AKLA),
    kapi_satir(A, "Yalnız bir eşin obez olduğu çift", "çift", 2291, sum(xor(on_akla$kb >= 30, on_akla$eb >= 30)),
               sum(tal$uyumsuz == 1L, na.rm = TRUE), neden = N_AKLA,
               not = "Kilo < boy ve 18+ koşullarıyla çıkan çiftlerin hiçbiri uyumsuz değil.")
  ))
}

kapi_typa <- function(ham, cf, yt) {
  A <- "TYPA 2023"
  gor <- cf[iki_gorusme == 1L]
  on <- gor[kapi_onanaliz_akla(k_boy_cm, k_kilo_kg) & kapi_onanaliz_akla(e_boy_cm, e_kilo_kg) & gelir_dolu == 1L]
  on[, `:=`(kb = k_kilo_kg / (k_boy_cm / 100)^2, eb = e_kilo_kg / (e_boy_cm / 100)^2)]
  tal <- cf[analiz == 1L]
  N_TYPA <- "Fark yok: TYPA'da iki eş de 50+ olduğu için 18+ koşulu çift çıkarmaz; geliri 0 ya da boş hane yok."
  data.table::rbindlist(list(
    kapi_satir(A, "Fert satırı (50+ fert dosyası)", "fert", 29785, ham$fert, nrow(yt), kaynak = "ham",
               not = "Talimat sütunu yetişkin dosyasının satır sayısıdır."),
    kapi_satir(A, "Fert listesi satırı", "fert", 51978, ham$liste, ham$liste, kaynak = "ham"),
    kapi_satir(A, "Hane satırı", "hane", 18871, ham$hane, ham$hane, kaynak = "ham"),
    kapi_satir(A, "İkisi de 50+ karşılıklı bağlı çift (iki eşin de fert görüşmesi var)", "çift", 9666, nrow(gor),
               sum(gor$yas18 == 1L), not = N_TYPA),
    kapi_satir(A, "BKİ ve gelir dolu çift", "çift", 9663, nrow(on), nrow(tal),
               not = paste(N_TYPA, "Hesaplanan sütun ön analizin kuralıyladır (kilo < boy koşulu yok); talimat kuralı aynı sayıyı verir.")),
    kapi_satir(A, "Yalnız bir eşin obez olduğu çift", "çift", 3651, sum(xor(on$kb >= 30, on$eb >= 30)),
               sum(tal$uyumsuz == 1L, na.rm = TRUE), not = N_TYPA),
    kapi_satir(A, "İki eş de kendisi yanıtlamış", "çift", 7947, sum(on$ikisi_kendisi == 1L, na.rm = TRUE),
               sum(tal$ikisi_kendisi == 1L, na.rm = TRUE),
               not = "Sayı analiz örneklemi içindedir.")
  ))
}

kapi_tca <- function(ham, kd) {
  A <- "TÇA 2022"
  tal <- kd[analiz == 1L]
  N_TCA <- paste0("Ön analiz aynı hanedeki bütün kız × erkek çocukları (2+ yaş, veri içi BKİ 10–45, boy 60–210 cm) aldı. ",
                  "Talimat 4.8 aynı öz anneyi, DSÖ BKİ z puanını ve |z| ≤ 5 koşulunu ister; talimat değeri analiz örneklemidir.")
  data.table::rbindlist(list(
    kapi_satir(A, "Çocuk (0–17 yaş fert dosyası)", "çocuk", 14705, ham$cocuk, ham$cocuk, kaynak = "ham"),
    kapi_satir(A, "Hane", "hane", 7716, ham$hane, ham$hane, kaynak = "ham"),
    kapi_satir(A, "2–17 yaş kız-erkek kardeş çifti", "kardeş çifti", 4410, ham$on_cift, nrow(tal), neden = N_TCA, kaynak = "ham"),
    kapi_satir(A, "2–17 yaş kız-erkek kardeş çifti: hane", "hane", 2440, ham$on_hane, data.table::uniqueN(tal$hane),
               neden = N_TCA, kaynak = "ham")
  ))
}

kapi_tablosu_kur <- function(ham, v) {
  k <- data.table::rbindlist(list(
    kapi_gyka(ham$gyka, v$ciftler_gyka2025, v$yetiskinler_gyka2025, v$kardesler_gyka2025),
    kapi_tsa(ham$tsa, v$ciftler_tsa2022),
    kapi_typa(ham$typa, v$ciftler_typa2023, v$yetiskinler_typa2023),
    kapi_tca(ham$tca, v$kardesler_tca2022)
  ))
  k[, sira := .I]
  k[, hesaplanan_yuvarlak := yuvarla(hesaplanan, basamak)]
  k[, talimat_18_yuvarlak := yuvarla(talimat_18, basamak)]
  k[, tutuyor := abs(hesaplanan_yuvarlak - kapi_degeri) < 1e-9]
  k[, fark_talimat := yuvarla(talimat_18_yuvarlak - kapi_degeri, basamak)]
  k[, fark_nedeni := data.table::fifelse(
    !tutuyor, "TUTMUYOR: neden bulunamadı",
    data.table::fifelse(abs(fark_talimat) < 1e-9,
                        data.table::fifelse(nzchar(not), not, "Fark yok."),
                        data.table::fifelse(nzchar(not), paste(neden, not), neden)))]
  k[]
}

kapi_akis <- function(ham, v) {
  satir <- function(anket, aciklama, n, birim, zincir = NA_character_, oncelik = NA_real_) {
    data.table::data.table(anket = anket, aciklama = aciklama, n = as.numeric(n), birim = birim,
                           zincir = zincir, oncelik = as.numeric(oncelik))
  }
  cift_adimlari <- function(anket, cf, ek = NULL) {
    gor <- cf[iki_gorusme == 1L]
    y18 <- gor[yas18 == 1L]
    akla <- y18[akla_yatkin == 1L]
    an <- cf[analiz == 1L]
    data.table::rbindlist(c(ek, list(
      satir(anket, "İki eşi de görüşülmüş çift", nrow(gor), "çift", "cift", 3),
      satir(anket, "İki eş de 18 yaş ve üzeri", nrow(y18), "çift", "cift", 5),
      satir(anket, "İki eşin de boy-kilosu akla yatkın", nrow(akla), "çift", "cift", 2),
      satir(anket, "Gelir bilgisi dolu: analiz örneklemi", nrow(an), "çift", "cift", 1),
      satir(anket, "Analiz örneklemi: hane", data.table::uniqueN(an$hane), "hane"),
      satir(anket, "Analiz örneklemi: birden çok çiftli hane", sum(an[, .N, by = hane]$N > 1L), "hane"),
      satir(anket, "Analiz örneklemi: yalnız bir eşi obez (uyumsuz çift)", sum(an$uyumsuz == 1L, na.rm = TRUE), "çift")
    )))
  }
  bag_adimlari <- function(anket, b, kadin_erkek, evli_ile_gizle = FALSE, kapsam = "bütün fertler") {
    gizle <- kapi_kucuk(b$ayni_cins)
    not_evli <- ": talimat 3.4'ün istediği evli fert sayılarıyla (akis_tsa2022.csv) farkı 20'den küçük olduğu için gösterilmez"
    list(
      satir(anket, paste0("Eşi hanede gösterilen fert (eş sıra numarası dolu; ", kapsam, ")", if (evli_ile_gizle) not_evli else ""),
            if (evli_ile_gizle) NA_real_ else b$es_dolu, "fert"),
      satir(anket, paste0("Gösterilen eş aynı hanede kayıtlı", if (evli_ile_gizle) not_evli else ""),
            if (evli_ile_gizle) NA_real_ else b$es_bulundu, "fert"),
      satir(anket, paste0("Gösterilen eş aynı hanede kayıtlı, bağ karşılıklı değil", if (gizle) ": aynı nedenle gösterilmez" else ""),
            if (gizle) NA_real_ else b$bulundu_karsiliksiz, "fert"),
      satir(anket, paste0("Karşılıklı bağlı çift (bütün cinsiyet bileşimleri)",
                          if (gizle) ": aynı cinsiyetten çift sayısı farktan okunmasın diye gösterilmez" else ""),
            if (gizle) NA_real_ else b$karsilikli_cift, "çift"),
      satir(anket, "Aynı cinsiyetten karşılıklı bağlı çift (analiz dışı)", b$ayni_cins, "çift"),
      satir(anket, "Karşılıklı bağlı kadın-erkek çifti", kadin_erkek, "çift", "cift", 4)
    )
  }
  g <- ham$gyka
  t <- ham$tsa
  y <- ham$typa
  cy <- v$ciftler_typa2023
  gyka <- cift_adimlari("GYKA 2025", v$ciftler_gyka2025, c(list(
    satir("GYKA 2025", "Bütün fertler (2025 kesiti)", g$fert, "fert"),
    satir("GYKA 2025", "Hane", g$hane, "hane"),
    satir("GYKA 2025", "Fert görüşmesi olan fert (f_kayit = 1, 15+)", g$gorusme, "fert")),
    bag_adimlari("GYKA 2025", g$bag, nrow(v$ciftler_gyka2025))))
  tsa <- cift_adimlari("TSA 2022", v$ciftler_tsa2022, c(list(
    satir("TSA 2022", "Bütün fertler (dosya satırı)", t$satir, "fert"),
    satir("TSA 2022", "Hane", t$hane, "hane"),
    satir("TSA 2022", "15+ bireysel bölümü olan fert", t$gorusme, "fert")),
    bag_adimlari("TSA 2022", t$bag, nrow(v$ciftler_tsa2022), evli_ile_gizle = TRUE)))
  typa <- cift_adimlari("TYPA 2023", cy, c(list(
    satir("TYPA 2023", "Bütün fertler (fert listesi satırı)", y$liste, "fert"),
    satir("TYPA 2023", "Hane", y$hane, "hane"),
    satir("TYPA 2023", "50+ fert görüşmesi (fert dosyası satırı)", y$fert, "fert")),
    bag_adimlari("TYPA 2023", y$bag, nrow(cy), kapsam = "fert listesi, bütün yaşlar"),
    list(satir("TYPA 2023", paste0("Analiz örneklemine girmeyen: en az bir eşi 50 yaşından küçük (fert görüşmesi olmadığı için çift kurulamaz) ",
                                   "ya da boy-kilosu akla yatkın değil (iki neden birlikte verilir, çünkü ikincisinin sayısı 20'den küçüktür)"),
               nrow(cy) - sum(cy$analiz == 1L), "çift"),
         satir("TYPA 2023", "İkisi de 50+ olup en az bir eşin fert görüşmesi yok", sum(cy$ikisi_50 == 1L & cy$iki_gorusme == 0L), "çift"))))
  kd_g <- v$kardesler_gyka2025
  kd_t <- v$kardesler_tsa2022
  kd_c <- v$kardesler_tca2022
  ebeveyn <- function(anket, kd) {
    a <- sum(kd$analiz == 1L & kd$ebeveyn_turu == "anne")
    b <- sum(kd$analiz == 1L & kd$ebeveyn_turu == "baba")
    gizle <- kapi_kucuk(a) || kapi_kucuk(b)
    list(satir(anket, paste0("  analiz örnekleminde anneye dayanan", if (gizle) ": babaya dayanan sayı farktan okunmasın diye gösterilmez" else ""),
               if (gizle) NA_real_ else a, "kardeş çifti"),
         satir(anket, "  analiz örnekleminde babaya dayanan", b, "kardeş çifti"))
  }
  kardes <- data.table::rbindlist(c(
    list(satir("GYKA 2025 kardeş", "18–34 yaş, hiç evlenmemiş, aynı anne (yoksa aynı baba) kız-erkek kardeş çifti", nrow(kd_g), "kardeş çifti", "kardes", 2),
    satir("GYKA 2025 kardeş", "İki kardeşin de boy-kilosu akla yatkın ve gelir dolu: analiz örneklemi", sum(kd_g$analiz == 1L), "kardeş çifti", "kardes", 1)),
    ebeveyn("GYKA 2025 kardeş", kd_g), list(
    satir("GYKA 2025 kardeş", "Analiz örneklemi: hane", data.table::uniqueN(kd_g[analiz == 1L]$hane), "hane"),
    satir("TSA 2022 kardeş", "18–34 yaş, hiç evlenmemiş, aynı anne (yoksa aynı baba) kız-erkek kardeş çifti", nrow(kd_t), "kardeş çifti", "kardes", 2),
    satir("TSA 2022 kardeş", "İki kardeşin de boy-kilosu akla yatkın ve gelir dolu: analiz örneklemi", sum(kd_t$analiz == 1L), "kardeş çifti", "kardes", 1)),
    ebeveyn("TSA 2022 kardeş", kd_t), list(
    satir("TSA 2022 kardeş", "Analiz örneklemi: hane", data.table::uniqueN(kd_t[analiz == 1L]$hane), "hane"),
    satir("TÇA 2022 kardeş", "Bütün çocuklar (0–17 yaş fert dosyası)", ham$tca$cocuk, "çocuk"),
    satir("TÇA 2022 kardeş", "Hane", ham$tca$hane, "hane"),
    satir("TÇA 2022 kardeş", "2–17 yaş, aynı öz anneye bağlı kız-erkek kardeş çifti", nrow(kd_c), "kardeş çifti"),
    satir("TÇA 2022 kardeş", "İki kardeşin de BKİ z puanı geçerli (|z| ≤ 5)", sum(kd_c$z_gecerli == 1L), "kardeş çifti"),
    satir("TÇA 2022 kardeş", "Gelir dolu: analiz örneklemi", sum(kd_c$analiz == 1L), "kardeş çifti"),
    satir("TÇA 2022 kardeş", "Analiz örneklemi: hane", data.table::uniqueN(kd_c[analiz == 1L]$hane), "hane")
  )))
  a <- data.table::rbindlist(list(gyka, tsa, typa, kardes))
  a[, adim := seq_len(.N), by = anket]
  data.table::setcolorder(a, c("anket", "adim", "aciklama", "n", "birim"))
  a[]
}

KAPI_IKILI <- c("iki_gorusme", "yas18", "akla_yatkin", "gelir_dolu", "analiz", "uyumsuz", "obez_es_kadin", "k_buyuk",
                "yoksun", "yoksul60", "cocuk_var", "bebek_var", "cekirdek", "resmi_nikah", "ayni_besin3", "ikisi_50",
                "ikisi_kendisi", "kadin", "obez", "fazla", "yas15", "cift_uyesi", "z_gecerli")
KAPI_KISI_IKILI <- c("obez", "fazla", "zayif", "calisiyor", "boszaman_hic", "tutun_gunluk", "kilo_yuvarlak", "boy_yuvarlak",
                     "emek_var", "et_seyrek", "et_hic", "meyve_hergun", "sebze_hergun", "kendisi", "akla_yatkin")

kapi_kontrol <- function(liste, kontrol, anket, dosya, ihlal, not = "", tur = "denetim") {
  liste[[length(liste) + 1L]] <- data.table::data.table(kontrol = kontrol, anket = anket, dosya = dosya,
                                                        ihlal = as.numeric(ihlal), tur = tur, not = not)
  liste
}

kapi_sema_denetimi <- function(v, ham) {
  L <- list()
  fark <- function(a, b) sum(xor(is.na(a), is.na(b)) | (!is.na(a) & !is.na(b) & abs(a - b) > 1e-9))
  for (d in names(v)) {
    x <- v[[d]]
    an <- KAPI_DOSYALAR[dosya == d, anket]
    for (s in intersect(names(x), c(KAPI_IKILI, paste0("k_", KAPI_KISI_IKILI), paste0("e_", KAPI_KISI_IKILI),
                                    paste0("kiz_", KAPI_KISI_IKILI), paste0("erkek_", KAPI_KISI_IKILI)))) {
      L <- kapi_kontrol(L, paste0(s, " yalnız 0 ve 1 alır"), an, d, sum(!is.na(x[[s]]) & !(x[[s]] %in% c(0, 1))))
    }
    if ("R" %in% names(x)) {
      L <- kapi_kontrol(L, "R 0 ile 1 arasında", an, d, sum(!is.na(x$R) & (x$R < 0 | x$R > 1)))
    }
    if (all(c("q5", "R") %in% names(x))) {
      L <- kapi_kontrol(L, "q5 ve q10 = dilim_kes(R)", an, d, fark(x$q5, dilim_kes(x$R, 5L)) + fark(x$q10, dilim_kes(x$R, 10L)))
    }
  }
  for (d in c("ciftler_gyka2025", "ciftler_tsa2022", "ciftler_typa2023")) {
    x <- v[[d]]
    an <- KAPI_DOSYALAR[dosya == d, anket]
    L <- kapi_kontrol(L, "analiz = iki_gorusme × yas18 × akla_yatkin × gelir_dolu", an, d,
                      fark(x$analiz, x$iki_gorusme * x$yas18 * x$akla_yatkin * x$gelir_dolu))
    L <- kapi_kontrol(L, "yas18 = iki eş de 18+", an, d, fark(x$yas18, as.integer(x$k_yas >= 18 & x$e_yas >= 18)))
    ak <- as.integer(akla_yatkin(x$k_boy_cm, x$k_kilo_kg) & akla_yatkin(x$e_boy_cm, x$e_kilo_kg))
    L <- kapi_kontrol(L, "akla_yatkin = iki eşte de talimat 4.2 kuralı (iki eşi görüşülmüş çiftlerde)", an, d,
                      fark(x$akla_yatkin[x$iki_gorusme == 1L], ak[x$iki_gorusme == 1L]))
    for (o in c("k_", "e_")) {
      b <- x[[paste0(o, "kilo_kg")]] / (x[[paste0(o, "boy_cm")]] / 100)^2
      ok <- akla_yatkin(x[[paste0(o, "boy_cm")]], x[[paste0(o, "kilo_kg")]])
      L <- kapi_kontrol(L, paste0(o, "bki = kilo / (boy/100)², akla yatkın değilse boş"), an, d,
                        fark(x[[paste0(o, "bki")]], ifelse(ok, b, NA_real_)))
      L <- kapi_kontrol(L, paste0(o, "obez, fazla, zayif BKİ'den"), an, d,
                        fark(x[[paste0(o, "obez")]], as.integer(x[[paste0(o, "bki")]] >= 30)) +
                          fark(x[[paste0(o, "fazla")]], as.integer(x[[paste0(o, "bki")]] >= 25)) +
                          fark(x[[paste0(o, "zayif")]], as.integer(x[[paste0(o, "bki")]] < 18.5)))
      bm <- stats::median(x[[paste0(o, "boy_cm")]], na.rm = TRUE)
      km <- stats::median(x[[paste0(o, "kilo_kg")]], na.rm = TRUE)
      L <- kapi_kontrol(L, paste0(o, "boy cm, kilo kg biriminde (medyan boy 140–200, medyan kilo 40–120)"), an, d,
                        as.integer(!(bm >= 140 & bm <= 200)) + as.integer(!(km >= 40 & km <= 120)))
    }
    L <- kapi_kontrol(L, "D = k_bki − e_bki", an, d, fark(x$D, x$k_bki - x$e_bki))
    tip <- data.table::fcase(x$k_obez == 0L & x$e_obez == 0L, 1L, x$k_obez == 1L & x$e_obez == 0L, 2L,
                             x$k_obez == 0L & x$e_obez == 1L, 3L, x$k_obez == 1L & x$e_obez == 1L, 4L, default = NA_integer_)
    L <- kapi_kontrol(L, "tip, uyumsuz, obez_es_kadin, k_buyuk tanımla uyumlu", an, d,
                      fark(x$tip, tip) + fark(x$uyumsuz, ifelse(is.na(tip), NA, as.integer(tip %in% 2:3))) +
                        fark(x$obez_es_kadin, ifelse(tip %in% 2:3, as.integer(tip == 2L), NA)) +
                        fark(x$k_buyuk, ifelse(is.na(x$D), NA, as.integer(x$D > 0))))
    L <- kapi_kontrol(L, "egitim4 1–4, efor3 1–3, tip 1–4", an, d,
                      sum(!is.na(x$k_egitim4) & !(x$k_egitim4 %in% 1:4)) + sum(!is.na(x$e_egitim4) & !(x$e_egitim4 %in% 1:4)) +
                        sum(!is.na(x$k_efor3) & !(x$k_efor3 %in% 1:3)) + sum(!is.na(x$e_efor3) & !(x$e_efor3 %in% 1:3)) +
                        sum(!is.na(x$tip) & !(x$tip %in% 1:4)))
    a <- x[analiz == 1L]
    L <- kapi_kontrol(L, "analiz örnekleminde ağırlık sonlu ve pozitif", an, d, sum(!agirlik_gecerli(rep(1, nrow(a)), a$w)))
    L <- kapi_kontrol(L, "R yalnız analiz örnekleminde dolu", an, d, sum(xor(is.na(x$R), x$analiz == 0L)))
    L <- kapi_kontrol(L, "bir kişi en çok bir çiftte", an, d,
                      sum(duplicated(x[, list(hane, k_fert)])) + sum(duplicated(x[, list(hane, e_fert)])) +
                        nrow(merge(unique(x[, list(hane, f = k_fert)]), unique(x[, list(hane, f = e_fert)]), by = c("hane", "f"))))
  }
  ham_bag <- c(ciftler_gyka2025 = ham$gyka$bag$kadin_erkek, ciftler_tsa2022 = ham$tsa$bag$kadin_erkek,
               ciftler_typa2023 = ham$typa$bag$kadin_erkek)
  for (d in names(ham_bag)) {
    L <- kapi_kontrol(L, "ham dosyadan bağımsız sayılan karşılıklı kadın-erkek çifti = çift dosyasının satırı",
                      KAPI_DOSYALAR[dosya == d, anket], d, abs(ham_bag[[d]] - nrow(v[[d]])))
  }
  for (d in c("kardesler_gyka2025", "kardesler_tsa2022")) {
    x <- v[[d]]
    an <- KAPI_DOSYALAR[dosya == d, anket]
    L <- kapi_kontrol(L, "D = kiz_bki − erkek_bki", an, d, fark(x$D, x$kiz_bki - x$erkek_bki))
    L <- kapi_kontrol(L, "yas_farki ve ort_yas yıl biriminde", an, d,
                      fark(x$yas_farki, x$kiz_yas - x$erkek_yas) + fark(x$ort_yas, (x$kiz_yas + x$erkek_yas) / 2))
    L <- kapi_kontrol(L, "ebeveyn_turu yalnız 'anne' ya da 'baba'", an, d, sum(!(x$ebeveyn_turu %in% c("anne", "baba"))))
    L <- kapi_kontrol(L, "kardeşler 18–34 yaş", an, d, sum(x$kiz_yas < 18 | x$kiz_yas > 34 | x$erkek_yas < 18 | x$erkek_yas > 34))
    L <- kapi_kontrol(L, "analiz örnekleminde ağırlık sonlu ve pozitif", an, d,
                      sum(!agirlik_gecerli(rep(1, sum(x$analiz == 1L)), x[analiz == 1L]$w)))
  }
  x <- v$kardesler_gyka2025
  L <- kapi_kontrol(L, "hane içindeki analiz kardeş çiftlerinin ağırlığı eşit (HB040 / çift sayısı)", "GYKA 2025",
                    "kardesler_gyka2025", sum(x[analiz == 1L, list(s = data.table::uniqueN(round(w, 6))), by = hane]$s > 1L))
  x <- v$kardesler_tca2022
  L <- kapi_kontrol(L, "D = kiz_bkiz − erkek_bkiz (z birimi)", "TÇA 2022", "kardesler_tca2022", fark(x$D, x$kiz_bkiz - x$erkek_bkiz))
  L <- kapi_kontrol(L, "z_gecerli = iki kardeşte |z| ≤ 5", "TÇA 2022", "kardesler_tca2022",
                    fark(x$z_gecerli, as.integer(abs(x$kiz_bkiz) <= 5 & abs(x$erkek_bkiz) <= 5)))
  L <- kapi_kontrol(L, "ağırlığın hane toplamı = FAKTOR_HANE (analiz örneklemi)", "TÇA 2022", "kardesler_tca2022",
                    sum(abs(x[analiz == 1L, list(s = sum(w), f = faktor_hane[1L]), by = hane][, s - f]) > 1e-6))
  for (d in c("yetiskinler_gyka2025", "yetiskinler_tsa2022", "yetiskinler_typa2023")) {
    x <- v[[d]]
    an <- KAPI_DOSYALAR[dosya == d, anket]
    L <- kapi_kontrol(L, "yas18 = yas ≥ 18", an, d, fark(x$yas18, as.integer(x$yas >= 18)))
    L <- kapi_kontrol(L, "bki yalnız akla yatkınlarda dolu; obez = BKİ ≥ 30", an, d,
                      sum(xor(is.na(x$bki), x$akla_yatkin == 0L)) + fark(x$obez, as.integer(x$bki >= 30)))
    L <- kapi_kontrol(L, "grup 1–4", an, d, sum(!is.na(x$grup) & !(x$grup %in% 1:4)))
    L <- kapi_kontrol(L, "R yalnız 18+ ve akla yatkın yetişkinlerde dolu", an, d, sum(!is.na(x$R) & !(x$yas18 == 1L & x$akla_yatkin == 1L)))
  }
  R_satir <- function(d, x, filtre, w_ad = "w") {
    a <- x[filtre]
    r0 <- agirlikli_sira(a$gelir_es, a[[w_ad]])
    r6 <- agirlikli_sira(round(a$gelir_es, 6), a[[w_ad]])
    an <- KAPI_DOSYALAR[dosya == d, anket]
    L <<- kapi_kontrol(L, "R = agirlikli_sira(round(gelir_es, 6), w): en büyük mutlak fark", an, d, max(abs(a$R - r6)),
                       tur = "bilgi", not = paste0("yuvarlamasız sırayla en büyük mutlak fark ", signif(max(abs(a$R - r0)), 3)))
  }
  R_satir("ciftler_gyka2025", v$ciftler_gyka2025, v$ciftler_gyka2025$analiz == 1L)
  R_satir("ciftler_tsa2022", v$ciftler_tsa2022, v$ciftler_tsa2022$analiz == 1L)
  R_satir("ciftler_typa2023", v$ciftler_typa2023, v$ciftler_typa2023$analiz == 1L)
  R_satir("kardesler_gyka2025", v$kardesler_gyka2025, v$kardesler_gyka2025$analiz == 1L)
  R_satir("kardesler_tsa2022", v$kardesler_tsa2022, v$kardesler_tsa2022$analiz == 1L)
  R_satir("kardesler_tca2022", v$kardesler_tca2022, v$kardesler_tca2022$analiz == 1L)
  yg <- v$yetiskinler_gyka2025
  R_satir("yetiskinler_gyka2025", yg, !is.na(yg$R))
  yt <- v$yetiskinler_tsa2022
  R_satir("yetiskinler_tsa2022", yt, !is.na(yt$R))
  yy <- v$yetiskinler_typa2023
  if ("gelir_es" %in% names(yy)) R_satir("yetiskinler_typa2023", yy, !is.na(yy$R))
  data.table::rbindlist(L)
}

KAPI_BILINEN <- c(
  hane = "Kimlik, dört ankette de metin (GYKA'da yil × 100.000 + BULTEN, TSA'da hane, TYPA ve TÇA'da BIRIMNO). Yalnız anket içinde birleştirmede ve hane kümelemesinde kullanılır.",
  fert = "GYKA'da yıl × 10.000.000 + FERT_ID (anket içinde tekil); TSA ve TYPA'da hane içi sıra numarası (hane ile birlikte tekil).",
  k_fert = "fert satırına bakınız.", e_fert = "fert satırına bakınız.", kiz_fert = "fert satırına bakınız.", erkek_fert = "fert satırına bakınız.",
  w = "Talimat Bölüm 2: GYKA HB040 (çift) ve FB030 (kişi); TSA iki eşin FERTFAKTOR ortalaması ve FERTFAKTOR; TYPA FAKTOR_HANE ve FAKTOR_FERT; kardeşlerde hane ağırlığı (TSA'da iki kardeşin FERTFAKTOR ortalaması) bölü hanedeki analiz = 1 kardeş çifti sayısı, üç ankette aynı bölen. Ad aynı, kaynak ankete göre farklı (talimat gereği).",
  katman = "Talimat Bölüm 2: GYKA'da İBBS-2 (HB031, 26 bölge), TSA'da sözde İBBS-1 (IBBS1_SOZDE, 12, S01–S12), TYPA'da İBBS-1 (IBBS_1, 12). Üç ankette metin. TÇA'da bölge değişkeni yok.",
  ibbs1 = "Üç ankette metin: GYKA ve TYPA'da TR1–TRC kodu; TSA'da etiketsiz sözde kod S01–S12. TSA bölgeleri adla eşlenemez.",
  ibbs2 = "GYKA'da TR10–TRC3 kodu; TSA'da etiketsiz sözde kod S01–S26 (metin).",
  gelir_es = "Değiştirilmiş OECD ölçeğine bölünmüş hane geliri. Birim farklı: GYKA yıllık TL (2024 gelir yılı), TSA aylık TL (2022, bant orta noktası), TYPA aylık TL (2023), TÇA aylık TL (2022). Anketler arasında yalnız R karşılaştırılır.",
  R = "Aynı tanım: analiz örnekleminde ağırlıklı kesirli sıra, bağlarda ortalama sıra (0–1).",
  q5 = "R'den, ortak dilim_kes(); yalnız betimsel.", q10 = "R'den, ortak dilim_kes(); yalnız betimsel.",
  efor3 = "Aynı üç düzey (1 çalışmıyor, 2 oturarak ya da ayakta, 3 bedensel; EHIS kategorileri), farklı soru: GYKA işteki bedensel efor (yalnız çalışanlar; 'çoğunlukla ayakta' oturmayla birlikte 2), TSA günlük faaliyet ve TYPA olağan gün ('oturan veya duran' tek seçenek). TSA ve TYPA'da soru işe değil olağan güne aittir.",
  meyve_sik = "Aynı yön (0 hiç). GYKA'da 0–5 (4 günde bir, 5 günde iki ve üzeri), TSA'da 0–4 (4 günde bir ve üzeri). Alt dört kategori aynı anlamda; her gün göstergesi iki ankette aynı.",
  sebze_sik = "meyve_sik ile aynı not.",
  boszaman_hic = "GYKA olağan bir haftada 10 dakikalık boş zaman etkinliği hiç (MODUL1_F_7 = 6), TSA SPOR_GUN = 0 gün, TYPA fiziksel etkinlik hiçbir zaman (5).",
  egitim4 = "Aynı dört düzey, ankete özgü ham kodlardan (talimat 4.5).",
  yas = "GYKA'da gelir yılı sonundaki yaş (FK070, 31.12.2024; görüşme Şubat–Haziran 2025), TSA YAS, TYPA YAS_YIL (görüşme günü), TÇA tamamlanmış yıl. GYKA'daki 18+, 50+, 15+ ve 18 yaş altı sınırları bu yaşa göredir.",
  D = "Çiftlerde ve GYKA ile TSA kardeşlerinde kg/m²; TÇA kardeşlerinde DSÖ BKİ z puanı farkı (şema gereği).",
  cift = "Çift dosyalarında anket içi sıra numarası; TÇA kardeş dosyasında hane içi sıra numarası.",
  kendisi = "Yalnız TYPA (CEVAP_VEREN = 1).",
  yas18 = "TYPA'da iki eş de 50+ olduğu için hep 1.",
  hane_buyukluk = "GYKA ve TSA'da dosyadaki fert satırı, TYPA'da liste satırı, TÇA'da HH_BUYUKLUK.",
  hane_0_17 = "Aynı tanım (hanede 18 yaşından küçük üye sayısı); GYKA'da gelir yılı sonu yaşına (FK070), TSA'da görüşme yaşına göre. Sayım değişkeni olduğu için değer kümesi ankete göre değişir.",
  ebeveyn_turu = "'anne' ya da 'baba'."
)

kapi_sema_karsilastirma <- function(v) {
  sinif_ozet <- function(x) if (is.character(x)) "metin" else if (is.numeric(x)) "sayı" else class(x)[1]
  kume <- function(x) {
    u <- sort(unique(x[!is.na(x)]))
    if (length(u) == 0L) return("boş")
    if (length(u) <= 12L) {
      if (any(table(x[!is.na(x)]) < MIN_N)) return(paste0(length(u), " değer; en az biri n < 20"))
      return(paste(u, collapse = "|"))
    }
    if (is.numeric(x)) return(paste0("sürekli ya da çok düzeyli (", length(u), " değer)"))
    paste0("metin, ", length(u), " değer")
  }
  data.table::rbindlist(lapply(unique(KAPI_DOSYALAR$tur), function(tr) {
    ds <- KAPI_DOSYALAR[tur == tr]
    sutunlar <- unique(unlist(lapply(ds$dosya, function(d) names(v[[d]]))))
    data.table::rbindlist(lapply(sutunlar, function(s) {
      var <- ds$dosya[vapply(ds$dosya, function(d) s %in% names(v[[d]]), logical(1))]
      siniflar <- vapply(var, function(d) sinif_ozet(v[[d]][[s]]), character(1))
      kumeler <- vapply(var, function(d) if (s == "anket") "sabit" else kume(v[[d]][[s]]), character(1))
      ham_kume <- lapply(var, function(d) {
        x <- v[[d]][[s]]
        u <- sort(unique(x[!is.na(x)]))
        if (length(u) <= 12L && s != "anket") as.character(u) else NULL
      })
      kat <- !vapply(ham_kume, is.null, logical(1))
      ikili <- all(kat) && all(vapply(ham_kume, function(u) all(u %in% c("0", "1")), logical(1)))
      taban <- sub("^(k_|e_|kiz_|erkek_)", "", s)
      not <- if (!is.na(KAPI_BILINEN[s])) KAPI_BILINEN[[s]] else if (!is.na(KAPI_BILINEN[taban])) KAPI_BILINEN[[taban]] else ""
      data.table::data.table(
        dosya_turu = tr, sutun = s, anket_sayisi = length(var),
        anketler = paste(KAPI_DOSYALAR[match(var, dosya), anket], collapse = "; "),
        sinif = paste(paste0(KAPI_DOSYALAR[match(var, dosya), anket], ": ", siniflar), collapse = "; "),
        degerler = paste(paste0(KAPI_DOSYALAR[match(var, dosya), anket], ": ", kumeler), collapse = "; "),
        ayni_sinif = length(unique(siniflar)) == 1L,
        kume_uyumlu = if (!any(kat)) NA else if (ikili) TRUE else all(kat) &&
          length(unique(vapply(ham_kume, paste, character(1), collapse = "|"))) == 1L,
        not = not
      )
    }))
  }))
}

KAPI_SINIF_ACIKLAMA <- c(A = "dış standart (DSÖ, AB, EHIS, OECD)", B = "yayımlanmış bir çalışmada kullanılan kural",
                         C = "dış ölçütü olmayan, önceden ilan edilen sınır ya da çalışma tanımı",
                         K = "kaynak değişkenin kendisi ya da birebir yeniden kodlaması", Y = "değişken bu ankette yok")

KAPI_SINIF_EK <- c(kapsam = "K", ikisi_50 = "C", ikisi_kendisi = "K", k_kendisi = "K", e_kendisi = "K", hane_gelir = "K",
                   oecd_olcek = "A", faktor_hane = "K", n_cift_hane = "K", kiz_yas_ay = "K", erkek_yas_ay = "K",
                   kiz_bkiz = "A", erkek_bkiz = "A", kiz_z_kaynak = "A", erkek_z_kaynak = "A", gelir_hane = "K",
                   n_uye = "K", n_14ustu = "K", n_14alti = "K", yas_eksik = "K", z_gecerli = "A", cift = "K",
                   hane_buyukluk = "K", olcek = "A", q5 = "C", q10 = "C")

kapi_sozluk <- function(v) {
  oku <- function(ad) data.table::fread(file.path(YOL$denetim, paste0("sozluk_", ad, ".csv")), colClasses = "character",
                                       encoding = "UTF-8", na.strings = NULL)
  g <- oku("gyka2025")
  t <- oku("tsa2022")
  y <- oku("typa2023")
  c4 <- oku("tca2022")
  bos <- function(n) rep("", n)
  parca <- data.table::rbindlist(list(
    g[, list(anket = "GYKA 2025", dosya, degisken = ad, tanim, kaynak_degisken, kod_esleme, birim = bos(.N), sinif,
             not = bos(.N), sozluk_parcasi = "sozluk_gyka2025.csv")],
    t[, list(anket = "TSA 2022", dosya, degisken = ad, tanim, kaynak_degisken, kod_esleme, birim = bos(.N), sinif,
             not = bos(.N), sozluk_parcasi = "sozluk_tsa2022.csv")],
    y[, list(anket = "TYPA 2023", dosya, degisken, tanim, kaynak_degisken = data.table::fifelse(kaynak == "yok", "", kaynak),
             kod_esleme = bos(.N), birim, sinif = data.table::fifelse(kaynak == "yok", "Y", ""), not = bos(.N),
             sozluk_parcasi = "sozluk_typa2023.csv")],
    c4[, list(anket = "TÇA 2022", dosya = "kardesler_tca2022", degisken, tanim, kaynak_degisken = kaynak, kod_esleme = bos(.N),
              birim = kodlama_birim, sinif = data.table::fifelse(startsWith(tanim, "TÇA'da yok"), "Y", ""), not,
              sozluk_parcasi = "sozluk_tca2022.csv")]
  ), use.names = TRUE)
  parca <- parca[, list(degisken = trimws(unlist(strsplit(degisken, ",", fixed = TRUE)))),
                 by = setdiff(names(parca), "degisken")]
  data.table::setcolorder(parca, c("anket", "dosya", "degisken"))
  referans <- unique(parca[sinif %in% c("A", "B", "C", "K"), list(tur = sub("_[a-z]+[0-9]{4}$", "", dosya), degisken, ref = sinif)],
                     by = c("tur", "degisken"))
  parca[, tur := sub("_[a-z]+[0-9]{4}$", "", dosya)]
  parca <- merge(parca, referans, by = c("tur", "degisken"), all.x = TRUE, sort = FALSE)
  parca[!nzchar(sinif) & !is.na(ref), sinif := ref]
  parca[!nzchar(sinif) & degisken %in% names(KAPI_SINIF_EK), sinif := unname(KAPI_SINIF_EK[degisken])]
  parca[, ref := NULL]
  parca[, sinif_aciklama := data.table::fifelse(nzchar(sinif), unname(KAPI_SINIF_ACIKLAMA[sinif]), "")]
  parca[is.na(sinif_aciklama), sinif_aciklama := ""]
  parca[, dosyada_var := vapply(seq_len(.N), function(i) {
    d <- dosya[i]
    if (is.null(v[[d]])) return("dosya yok")
    if (degisken[i] %in% names(v[[d]])) "evet" else "hayır"
  }, character(1))]
  kapsam_filtre <- function(d) {
    x <- v[[d]]
    if (startsWith(d, "yetiskinler")) x$yas18 == 1L & x$akla_yatkin == 1L else x$analiz == 1L
  }
  parca[, n_dolu := vapply(seq_len(.N), function(i) {
    if (dosyada_var[i] != "evet") return("")
    x <- v[[dosya[i]]]
    kapi_n_metin(sum(!is.na(x[[degisken[i]]][kapsam_filtre(dosya[i])])))
  }, character(1))]
  parca[, n_dolu_kapsam := data.table::fifelse(dosyada_var == "evet",
                                               data.table::fifelse(startsWith(dosya, "yetiskinler"), "18+ ve akla yatkın yetişkin",
                                                                   "analiz örneklemi (analiz = 1)"), "")]
  parca[, tur := NULL]
  eksik <- data.table::rbindlist(lapply(names(v), function(d) {
    yok <- setdiff(names(v[[d]]), parca[dosya == d, degisken])
    if (length(yok) == 0L) return(NULL)
    data.table::data.table(dosya = d, degisken = yok)
  }))
  sira <- c("anket", "dosya", "degisken", "tanim", "kaynak_degisken", "kod_esleme", "birim", "sinif", "sinif_aciklama",
            "dosyada_var", "n_dolu", "n_dolu_kapsam", "not", "sozluk_parcasi")
  data.table::setcolorder(parca, sira)
  parca[, anket_sira := match(anket, KAPI_ANKETLER)]
  parca[, dosya_sira := match(dosya, KAPI_DOSYALAR$dosya)]
  parca[, satir_sira := seq_len(.N)]
  data.table::setorder(parca, anket_sira, dosya_sira, satir_sira)
  parca[, c("anket_sira", "dosya_sira", "satir_sira") := NULL]
  list(sozluk = parca, eksik = eksik, sinifsiz = parca[!nzchar(sinif)])
}

kapi_uyumlastirma <- function(v) {
  say <- function(d) {
    x <- v[[d]][analiz == 1L]
    c(n = nrow(x), h = data.table::uniqueN(x$hane))
  }
  g <- say("ciftler_gyka2025")
  t <- say("ciftler_tsa2022")
  y <- say("ciftler_typa2023")
  k <- say("kardesler_tca2022")
  g50 <- v$ciftler_gyka2025[analiz == 1L & k_yas >= 50 & e_yas >= 50]
  typa_kendisi <- sum(v$ciftler_typa2023[analiz == 1L]$ikisi_kendisi == 1L, na.rm = TRUE)
  ta <- v$ciftler_tsa2022[analiz == 1L]
  ust_bant <- 100 * agirlikli_pay(as.integer(ta$gelir_bant >= 19L), ta$w)
  data.table::data.table(
    anket = c("GYKA 2025", "TSA 2022", "TYPA 2023", "TÇA 2022"),
    tam_adi = c("Gelir ve Yaşam Koşulları Araştırması", "Türkiye Sağlık Araştırması", "Türkiye Yaşlı Profili Araştırması",
                "Türkiye Çocuk Araştırması"),
    yil = c("2025 (alan Şubat–Haziran 2025; gelir referansı 2024)", "2022", "2023", "2022 (alan 10 Ekim–16 Aralık 2022)"),
    anket_yas_kapsami = c("Bütün hane üyeleri listede; fert görüşmesi 15 yaş ve üzeri (f_kayit = 1)",
                          "Bütün hane üyeleri listede; bireysel bölüm 15 yaş ve üzeri",
                          "Bütün hane üyeleri listede; fert soru formu 50 yaş ve üzeri",
                          "0–17 yaş çocuklar; bilgi anneden ya da temel bakım verenden"),
    birim_ve_yas = c("Çift: iki eş de 18+ (FK070, gelir yılı sonundaki yaş, 31.12.2024; görüşme günündeki yaş değil)", "Çift: iki eş de 18+ (YAS)",
                     "Çift: iki eş de 50+ (YAS_YIL); 18+ koşulu çift çıkarmaz",
                     "Kız-erkek kardeş çifti: 2–17 yaş (12 × YAS_YIL + YAS_AY ay), aynı öz anne"),
    yanitlayan = c("Bilinmiyor: veride yanıtlayan ya da vekil değişkeni yok (sözlük, beş ham dosya ve iki yapı belgesi tarandı)",
                   "Sorular ferdin kendisine yöneltilmiş ('Sayın $AD_SOYAD$ ...'); yanıtlayan ya da vekil değişkeni veride yok",
                   paste0("CEVAP_VEREN (F1 'Ferde ait bilgiler kimden alınmaktadır?'): 1 kendisinden, öteki kodlar vekil; analiz çiftlerinde iki eş de kendisi ",
                          typa_kendisi, " çift"),
                   "Anne; anne aynı evde değilse ya da hayatta değilse temel bakım veren hane üyesi (YAKINLIK_BAKIM_VEREN); iki kardeş için aynı kişi"),
    gorusme_bicimi = c("CAPI, tabletle yüz yüze (TÜİK GYKA 2025 mikro veri belgesi); kayıt düzeyinde değişken yok",
                       "Yüz yüze (TÜİK TSA 2022 mikro veri belgesi); kayıt düzeyinde değişken yok",
                       "CAPI; ferde yüz yüze ulaşılamazsa CATI (telefon) (TÜİK TYPA mikro veri belgesi); kayıt düzeyinde değişken yok",
                       ""),
    boy_degiskeni = c("MODUL1_F_5", "BOY", "FERT_BOY", "BOY"),
    boy_soru_metni = c("Ferdin ayakkabıları olmadan boyu (cm)",
                       "72. Sayın $AD_SOYAD$ ayakkabılarınız olmadan boyunuz (cm) ne kadardır?",
                       "F32. Boyunuz kaç santimetredir?", "F33 Çocuğun boyu kaç cm'dir?"),
    kilo_degiskeni = c("MODUL1_F_4", "KILO", "FERT_KILO", "KILO"),
    kilo_soru_metni = c("Ferdin elbise ve ayakkabıları olmadan vücut ağırlığı (kg)",
                        "73. Sayın $AD_SOYAD$ elbise ve ayakkabılarınız olmadan vücut ağırlığınız (kg) ne kadardır?",
                        "F33. Kaç kilosunuz?", "F32 Çocuğun ağırlığı kaç kg'dır?"),
    soru_metni_kaynagi = c("GYK25_MF veri seti yapısı (Sağlık Modülü, Fert 2025). Soru kâğıdının sözlü metni elde yok; yazılan, veri seti yapısındaki açıklamadır",
                           "TÜİK TSA 2022 mikro veri belgesi (soru metinleri) ve kodlama sözlüğü (vlab)",
                           "TÜİK TYPA 2023 mikro veri seti belgesi (soru metinleri)",
                           "TÜİK TÇA 2022 mikro veri seti belgesi ve kodlama sözlüğü (vlab)"),
    gelir_olcusu = c("HG110: hanehalkının yıllık kullanılabilir geliri (TL, 2024 gelir yılı), TÜİK formülüyle bileşenlerden",
                     "HANE_GELIR_GRUP (soru 33): hanenin ortalama aylık net geliri, 20 bant (2022 TL); bant orta noktası, son bantta (14.813+ TL) alt sınırın 1,25 katı",
                     "HANE_GELIR_AYLIK (H22): hanenin aylık ortalama geliri (maaş, ücret, kira, faiz, müteşebbis vb.), TL",
                     "GELIR_HANE (H9): hanehalkının son 12 aydaki aylık ortalama net geliri, TL"),
    esdegerlik = c("Değiştirilmiş OECD (dosyadaki esdeger_gelir; ölçek ve bölüm yeniden hesapla doğrulandı)",
                   "Değiştirilmiş OECD, dosyadaki fertlerin YAS değerinden",
                   "Değiştirilmiş OECD, fert listesindeki yaşlardan", "Değiştirilmiş OECD, fert listesindeki yaşlardan"),
    agirlik_cift = c("HB040 (hane ağırlığı)", "İki eşin FERTFAKTOR ortalaması (dosyada hane ağırlığı yok)", "FAKTOR_HANE",
                     "FAKTOR_HANE / hanedeki analiz kardeş çifti sayısı"),
    agirlik_kisi = c("FB030 (15+ fert ağırlığı)", "FERTFAKTOR", "FAKTOR_FERT", ""),
    bolge_degiskeni = c("HB030 (İBBS-1, 12 bölge), HB031 (İBBS-2, 26 bölge)",
                        "IBBS1_SOZDE (12 bölge, etiketsiz sözde kod), IBBS2_SOZDE (26)", "IBBS_1 (İBBS-1, 12 bölge)",
                        ""),
    bootstrap_katmani = c("HB031", "IBBS1_SOZDE", "IBBS_1", ""),
    analiz_cift_sayisi = c(g[["n"]], t[["n"]], y[["n"]], k[["n"]]),
    analiz_hane_sayisi = c(g[["h"]], t[["h"]], y[["h"]], k[["h"]]),
    notlar = c(paste0("İkisi de 50+ çiftler (A1 karşılaştırması; 50+ gelir yılı sonu yaşına göre): ", nrow(g50), " çift, ",
                      data.table::uniqueN(g50$hane), " hane. İşte bedensel efor (efor3) GYKA'da işe, TSA ve TYPA'da olağan güne aittir"),
               paste0("Gelir bantları eşit büyüklükte değil; 19. ve 20. bant analiz çiftlerinin ağırlıklı %",
                      bicim_sayi(ust_bant, 1), "'ini toplar (talimat Bölüm 13)"),
               "Çiftler her çıktıda 'ikisi de 50+' diye etiketlenir",
               "Görüşme biçimi belgede bulunamadı, boş bırakıldı. Bölge değişkeni mikro veride yok. Birim kardeş çiftidir (keşfedici karşılaştırma, K1)")
  )
}

kapi_oku_turetilmis <- function() {
  sonuc <- lapply(KAPI_DOSYALAR$dosya, function(d) if (turetilmis_var(d)) turetilmis_oku(d) else NULL)
  names(sonuc) <- KAPI_DOSYALAR$dosya
  eksik <- names(sonuc)[vapply(sonuc, is.null, logical(1))]
  if (length(eksik) > 0L) stop("Türetilmiş dosya yok: ", paste(eksik, collapse = ", "))
  sonuc
}

kapi <- function() {
  t0 <- Sys.time()
  ham <- kapi_ham_oku()
  log_yaz("Kapı: ham dosyalar okundu (", round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1), " sn)")
  v <- kapi_oku_turetilmis()

  k <- kapi_tablosu_kur(ham, v)
  kt <- k[, list(sira, anket, buyukluk, birim, kapi_degeri, hesaplanan = hesaplanan_yuvarlak,
                 talimat_18 = talimat_18_yuvarlak, tutuyor,
                 fark_talimat = fark_maskele(fark_talimat, !birim %in% KAPI_SUREKLI_BIRIM), fark_nedeni, kaynak,
                 hesaplanan_ham = signif(hesaplanan, 8), talimat_18_ham = signif(talimat_18, 8))]
  data.table::fwrite(kt, file.path(YOL$onbellek, "kapi_tablosu_tam.csv"))
  fark18 <- abs(k$hesaplanan_yuvarlak - k$talimat_18_yuvarlak)
  gizle18 <- !k$birim %in% KAPI_SUREKLI_BIRIM & !is.na(fark18) & fark18 >= 1 & fark18 < MIN_N
  kt[gizle18, `:=`(talimat_18 = NA_real_, talimat_18_ham = NA_real_)]
  log_yaz("Kapı tablosu: hesaplanan değerle farkı 1–19 olan ", sum(gizle18), " satırda talimat_18 gösterilmez")
  data.table::fwrite(kt, file.path(YOL$denetim, "kapi_tablosu.csv"))

  akis <- kapi_akis(ham, v)
  data.table::fwrite(akis, file.path(YOL$onbellek, "orneklem_akisi.csv"))
  akis_gorunen <- data.table::copy(akis)
  zgizle <- zincir_gizle(akis_gorunen$n, ifelse(is.na(akis_gorunen$zincir), NA_character_,
                                                paste(akis_gorunen$anket, akis_gorunen$zincir)), akis_gorunen$oncelik)
  akis_gorunen[, n := kapi_n_metin(n)]
  akis_gorunen[zgizle, `:=`(n = "", aciklama = paste0(aciklama, ZINCIR_NOTU))]
  akis_gorunen[, c("zincir", "oncelik") := NULL]
  data.table::fwrite(akis_gorunen, file.path(YOL$denetim, "orneklem_akisi.csv"))

  sema <- kapi_sema_denetimi(v, ham)
  sema_gorunen <- data.table::copy(sema)
  sema_gorunen[, sonuc := data.table::fifelse(tur == "bilgi", "bilgi", data.table::fifelse(ihlal == 0, "tutuyor", "TUTMUYOR"))]
  sema_gorunen[, ihlal := data.table::fifelse(tur == "bilgi", sprintf("%.2e", ihlal), kapi_n_metin(ihlal))]

  karsilastirma <- kapi_sema_karsilastirma(v)
  data.table::fwrite(karsilastirma, file.path(YOL$denetim, "sema_karsilastirma.csv"))

  sz <- kapi_sozluk(v)
  data.table::fwrite(sz$sozluk, file.path(YOL$denetim, "turetilmis_degiskenler.csv"))
  kapsam_eksik <- if (is.null(sz$eksik) || nrow(sz$eksik) == 0L) 0L else nrow(sz$eksik)
  sema_gorunen <- rbind(sema_gorunen, data.table::data.table(
    kontrol = "türetilmiş dosyalardaki her sütunun sözlükte satırı var", anket = "hepsi", dosya = "hepsi",
    ihlal = kapi_n_metin(kapsam_eksik), tur = "denetim",
    not = if (kapsam_eksik == 0L) "" else paste(sz$eksik[, paste0(dosya, ":", degisken)], collapse = "; "),
    sonuc = if (kapsam_eksik == 0L) "tutuyor" else "TUTMUYOR"), use.names = TRUE)
  sema_gorunen <- rbind(sema_gorunen, data.table::data.table(
    kontrol = "sözlükte her değişkenin sınıfı (A, B, C, K, Y) var", anket = "hepsi", dosya = "hepsi",
    ihlal = kapi_n_metin(nrow(sz$sinifsiz)), tur = "denetim",
    not = paste(unique(sz$sinifsiz[, paste0(dosya, ":", degisken)]), collapse = "; "),
    sonuc = if (nrow(sz$sinifsiz) == 0L) "tutuyor" else "TUTMUYOR"), use.names = TRUE)
  data.table::fwrite(sema_gorunen[, list(kontrol, anket, dosya, sonuc, ihlal, not)], file.path(YOL$denetim, "sema_denetimi.csv"))

  uy <- kapi_uyumlastirma(v)
  data.table::fwrite(uy, file.path(YOL$denetim, "uyumlastirma.csv"))

  data.table::fwrite(ham$okuma, file.path(YOL$denetim, "okuma_ozeti.csv"))

  log_yaz("Kapı tablosu: ", sum(k$tutuyor), " / ", nrow(k), " satır ön analiz tanımıyla tutuyor; talimat tanımıyla farklı satır ",
          sum(abs(k$fark_talimat) > 1e-9))
  log_yaz("Şema denetimi: ", sum(sema_gorunen$sonuc == "tutuyor"), " tutuyor, ", sum(sema_gorunen$sonuc == "TUTMUYOR"),
          " tutmuyor, ", sum(sema_gorunen$sonuc == "bilgi"), " bilgi")
  if (!all(k$tutuyor)) stop("Kapı tutmuyor: ", paste(k[tutuyor == FALSE, paste(anket, buyukluk)], collapse = "; "))
  if (any(sema_gorunen$sonuc == "TUTMUYOR")) {
    stop("Şema denetimi tutmuyor: ", paste(sema_gorunen[sonuc == "TUTMUYOR", paste(dosya, kontrol)], collapse = "; "))
  }
  invisible(k)
}
