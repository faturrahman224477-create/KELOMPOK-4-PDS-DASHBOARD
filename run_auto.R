# Jalankan Silver Coast dengan auto-reload aktif.
# Browser akan terbuka sendiri dan langsung segar setiap kali app.R disimpan.
options(shiny.autoreload = TRUE)
options(shiny.autoreload.legacy_warning = FALSE)

app_dir <- normalizePath(".", mustWork = TRUE)
shiny::runApp(
  appDir = app_dir,
  port = 3838,
  host = "127.0.0.1",
  launch.browser = TRUE,
  display.mode = "normal"
)
