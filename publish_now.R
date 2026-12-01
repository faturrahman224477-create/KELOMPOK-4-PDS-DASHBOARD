# ============================================================
# SILVER COAST DASHBOARD - PUBLISH SCRIPT
# Jalankan script ini di RStudio Console: source("publish_now.R")
# ============================================================

# Install rsconnect jika belum ada
if (!requireNamespace("rsconnect", quietly = TRUE)) {
  install.packages("rsconnect")
}

library(rsconnect)

# Set working directory ke folder project
setwd("c:/Users/fhatu/.android/Dokumen/KELOMPOK 4 PDS DASHBOARD")

# Supabase key dibaca dari file .Renviron di folder aplikasi.
# File .Renviron ikut ter-bundle ke shinyapps.io dan dibaca saat startup.
# Kunci TIDAK pernah ditulis di source code aplikasi.
# Jika .Renviron kosong, aplikasi otomatis memakai data fallback deterministik.
readRenviron(".Renviron")
if (!nzchar(Sys.getenv("SUPABASE_KEY", unset = ""))) {
  warning("SUPABASE_KEY tidak ditemukan di .Renviron. Aplikasi akan memakai data fallback deterministik.")
}

# Deploy ke shinyapps.io.
# Catatan: shinyapps.io tidak mendukung argumen envVars pada deployApp(),
# sehingga kunci dikirim lewat file .Renviron yang ikut ter-bundle.
rsconnect::deployApp(
  appDir         = ".",
  appName        = "silver-coast-dashboard",
  account        = "fxe6zi-fatur-rahman",
  server         = "shinyapps.io",
  forceUpdate    = TRUE,
  launch.browser = TRUE
)

cat("\n✅ PUBLISHED! Buka: https://fxe6zi-fatur-rahman.shinyapps.io/silver-coast-dashboard/\n")
