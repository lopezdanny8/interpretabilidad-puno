for (f in c("01_datos", "02_exploracion", "03_modelos", "04_importancia", "05_efectos", "06_locales")) {
  cat("\n=====", f, "=====\n")
  source(file.path("R", paste0(f, ".R")), echo = FALSE)
}
