dosyalar <- c(list.files(file.path("Codes", "R"), pattern = "\\.R$", full.names = TRUE), file.path("Codes", "analiz.R"))
sonuc <- vapply(dosyalar, function(d) {
  e <- tryCatch({
    parse(d, encoding = "UTF-8")
    "tamam"
  }, error = function(x) conditionMessage(x))
  e
}, character(1))
for (i in seq_along(sonuc)) cat(names(sonuc)[i], ": ", sonuc[i], "\n", sep = "")
if (any(sonuc != "tamam")) quit(save = "no", status = 1)
