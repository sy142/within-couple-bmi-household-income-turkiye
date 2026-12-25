baslangic <- Sys.time()
source(file.path("Codes", "R", "00_ortak.R"), encoding = "UTF-8")

argumanlar <- commandArgs(trailingOnly = TRUE)
yeniden_oku <- "--yeniden-oku" %in% argumanlar

log_baslat("analiz")
sonuc <- tryCatch({
  md5 <- ham_veri_dogrula()
  print(md5[, list(ad, anket, boyut_mb, tutuyor, sure_sn)])
  log_yaz("Okuma önbelleği: ", if (yeniden_oku) "kapalı (--yeniden-oku)" else "açık")
  if (!dosya_yukle("06_tahmin.R", zorla = TRUE)) stop("Tahmin araçları bulunamadı: Codes/R/06_tahmin.R")
  log_yaz("Tahmin araçları yüklendi: Codes/R/06_tahmin.R")
  for (ad in ADIMLAR$ad) adim_calistir(ad, onbellek = !yeniden_oku)
  oturum_yaz()
  toplam <- as.numeric(difftime(Sys.time(), baslangic, units = "secs"))
  sure_kaydet(if (yeniden_oku) "analiz_toplam_yeniden_oku" else "analiz_toplam", toplam)
  log_yaz("Toplam süre: ", round(toplam, 1), " sn")
  TRUE
}, error = function(e) {
  log_yaz("HATA: ", conditionMessage(e))
  FALSE
}, finally = log_bitir())

if (!isTRUE(sonuc)) quit(save = "no", status = 1)
