if (!file.exists(file.path("Codes", "R", "00_ortak.R"))) {
  stop("Proje kökünden çalıştırın: Rscript Codes/R/kos.R <ad> [<ad> ...]")
}
source(file.path("Codes", "R", "00_ortak.R"), encoding = "UTF-8")

argumanlar <- commandArgs(trailingOnly = TRUE)
gecerli <- c("md5", "oturum", "tahmin", ADIMLAR$ad)

if (length(argumanlar) == 0L) {
  cat("Kullanım: Rscript Codes/R/kos.R <ad> [<ad> ...]\n")
  cat("Adlar:", paste(gecerli, collapse = ", "), "\n")
  quit(save = "no", status = 1)
}

bilinmeyen <- setdiff(argumanlar, gecerli)
if (length(bilinmeyen) > 0L) {
  stop("Bilinmeyen ad: ", paste(bilinmeyen, collapse = ", "), ". Geçerli adlar: ", paste(gecerli, collapse = ", "))
}

log_baslat(paste0("kos_", paste(argumanlar, collapse = "_")))
sonuc <- tryCatch({
  for (ad in argumanlar) {
    if (ad == "md5") {
      md5 <- ham_veri_dogrula()
      print(md5[, list(ad, anket, boyut_mb, tutuyor, sure_sn)])
    } else if (ad == "oturum") {
      oturum_yaz()
      log_yaz("sessionInfo.txt ve paket_atiflari.txt yazıldı.")
    } else if (ad == "tahmin") {
      onceki <- ls(globalenv())
      if (!dosya_yukle("06_tahmin.R", zorla = TRUE)) stop("Tahmin araçları bulunamadı: Codes/R/06_tahmin.R")
      yeni <- setdiff(ls(globalenv()), onceki)
      islevler <- yeni[vapply(yeni, function(n) is.function(get(n, envir = globalenv())), logical(1))]
      log_yaz("Tahmin araçları yüklendi (", length(islevler), " işlev): ", paste(sort(islevler), collapse = ", "))
    } else {
      adim_calistir(ad, zorunlu = TRUE)
    }
  }
  TRUE
}, error = function(e) {
  log_yaz("HATA: ", conditionMessage(e))
  FALSE
}, finally = log_bitir())

if (!isTRUE(sonuc)) quit(save = "no", status = 1)
