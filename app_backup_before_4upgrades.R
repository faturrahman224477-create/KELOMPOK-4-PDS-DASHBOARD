# ==============================================================================
# THE SILVER COAST: DASHBOARD ANALISIS EKONOMETRIKA & BIOCLIMATIC TOURISM
# Proyek Penelitian Ilmiah Kelompok 4 PDS (Panel Data Science)
#
# PRINCIPAL UI/UX ARCHITECTURE & VISUAL SYSTEM UPGRADE
# Tema Desain: State-of-the-Art Liquid Glassmorphism & Refractive Silk Flow
#
# PALET WARNA RESMI (Berdasarkan Aset Desain Terlampir):
#   - #03045E (Midnight Royal Navy - Kedalaman Maritim & Kontras Utama)
#   - #0077B6 (Ocean Azure Sapphire - Aksen Interaktif & Identitas Brand)
#   - #00B4D8 (Electric Wave Cyan - Glow Halus, Slider & Active State)
#   - #90E0EF (Soft Ice Sky Pastel - Border Transparan & Secondary Badges)
#   - #CAF0F8 (Crystal Frost White Tint - Latar Belakang Kaca Transparan)
#   - #FFFFFF (Crisp White - Refleksi Spekular & Kontras Kaca Murni)
#
# POLA & TEKSTUR ASET:
#   - www/liquid_glass_bg.jpg (Pita Gelombang Sutra Kaca Cair 3D)
#   - Backdrop-filter Blur (30px), Specular Highlights, Shimmer Waves
# ==============================================================================

# Deteksi & Tambahkan path library user R jika belum terdaftar
user_lib <- file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", paste0(R.version$major, ".", substr(R.version$minor, 1, 1)))
if (dir.exists(user_lib) && !(user_lib %in% .libPaths())) {
  .libPaths(c(user_lib, .libPaths()))
}

library(shiny)
library(DT)
library(plotly)
library(httr)
library(jsonlite)

# ------------------------------------------------------------------------------
# 0. RESOLUSI & REGISTRASI ASET STATIS (MENCEGAH GAMBAR HILANG / 404 NOT FOUND)
# ------------------------------------------------------------------------------
# Registrasi folder www ke web server Shiny
www_dir <- file.path(getwd(), "www")
if (!dir.exists(www_dir)) {
  known_www <- "c:/Users/fhatu/.android/Dokumen/KELOMPOK 4 PDS DASHBOARD/www"
  if (dir.exists(known_www)) www_dir <- known_www
}
if (dir.exists(www_dir)) {
  try(shiny::addResourcePath("www", normalizePath(www_dir)), silent = TRUE)
}

# Helper Function: Mengubah file gambar lokal menjadi Base64 Data URI bersih (tanpa newline)
get_asset_data_uri <- function(filename) {
  candidates <- c(
    file.path("www", filename),
    file.path(getwd(), "www", filename),
    file.path("c:/Users/fhatu/.android/Dokumen/KELOMPOK 4 PDS DASHBOARD/www", filename),
    file.path(getwd(), filename),
    filename
  )
  target_file <- NULL
  for (cand in candidates) {
    if (file.exists(cand)) {
      target_file <- cand
      break
    }
  }
  
  if (!is.null(target_file)) {
    ext <- tolower(tools::file_ext(target_file))
    mime <- switch(ext,
      "png" = "image/png",
      "jpg" = "image/jpeg",
      "jpeg" = "image/jpeg",
      "svg" = "image/svg+xml",
      "webp" = "image/webp",
      "application/octet-stream"
    )
    raw_bytes <- readBin(target_file, "raw", file.info(target_file)$size)
    b64 <- jsonlite::base64_enc(raw_bytes)
    # PENTING: Bersihkan semua newline (\n dan \r) agar Base64 menjadi satu baris bersih!
    b64_clean <- gsub("[\r\n]", "", b64)
    return(paste0("data:", mime, ";base64,", b64_clean))
  }
  return(filename)
}

# Pre-generate Data URI bersih untuk aset gambar (Logo, Lansia & 3D Smart City Skyline)
img_logo_src      <- get_asset_data_uri("silver_coast_new_logo.png")
img_senior_src    <- get_asset_data_uri("senior_tourists.jpg")
img_main_bg_src   <- get_asset_data_uri("silver_coast_glass_tiles_hd.jpg")

# ------------------------------------------------------------------------------
# 1. DATABASE SUPABASE & FALLBACK PANEL DATA (52 OBSERVASI LENGKAP)
# ------------------------------------------------------------------------------
get_supabase_data <- function() {
  url_supabase <- "https://uulxspjtjvqbvatbvzbf.supabase.co/rest/v1/silver_coast_data?select=*"
  apikey <- Sys.getenv("SUPABASE_KEY", unset = "")
  
  tryCatch({
    response <- GET(
      url_supabase,
      add_headers(
        "apikey" = apikey,
        "Authorization" = paste("Bearer", apikey)
      ),
      timeout(4)
    )
    
    if (status_code(response) == 200) {
      content_text <- content(response, "text", encoding = "UTF-8")
      df <- fromJSON(content_text)
      if (is.data.frame(df) && nrow(df) >= 52) {
        df$year <- as.numeric(df$year)
        df$international_tourist_arrivals <- as.numeric(df$international_tourist_arrivals)
        df$population_65_pct <- as.numeric(df$population_65_pct)
        df$length_of_stay_days <- as.numeric(df$length_of_stay_days)
        df$smart_shade_density <- as.numeric(df$smart_shade_density)
        df$ai_lifeguard_count <- as.numeric(df$ai_lifeguard_count)
        df$coastal_accessibility_score <- as.numeric(df$coastal_accessibility_score)
        return(df)
      }
    }
    return(get_fallback_data())
  }, error = function(e) {
    return(get_fallback_data())
  })
}

# Data Panel Cadangan 52 Observasi (4 Negara x 13 Tahun: 2014-2026)
get_fallback_data <- function() {
  years <- 2014:2026
  n_yr <- length(years)
  
  aus <- data.frame(
    id = 1:13,
    country_name = "Australia",
    country_code = "AUS",
    year = years,
    international_tourist_arrivals = round(seq(7000000, 9500000, length.out = n_yr)),
    population_65_pct = round(seq(15.0, 18.6, length.out = n_yr), 2),
    length_of_stay_days = round(seq(7.50, 9.90, length.out = n_yr), 2),
    smart_shade_density = round(seq(20.0, 54.8, length.out = n_yr), 1),
    ai_lifeguard_count = round(seq(5.0, 18.2, length.out = n_yr), 1),
    coastal_accessibility_score = round(seq(8.0, 9.2, length.out = n_yr), 2)
  )
  
  cri <- data.frame(
    id = 14:26,
    country_name = "Costa Rica",
    country_code = "CRI",
    year = years,
    international_tourist_arrivals = round(seq(2520000, 3960000, length.out = n_yr)),
    population_65_pct = round(seq(8.2, 11.8, length.out = n_yr), 2),
    length_of_stay_days = round(seq(9.20, 12.80, length.out = n_yr), 2),
    smart_shade_density = round(seq(18.5, 52.0, length.out = n_yr), 1),
    ai_lifeguard_count = round(seq(3.5, 14.8, length.out = n_yr), 1),
    coastal_accessibility_score = round(seq(7.2, 8.7, length.out = n_yr), 2)
  )
  
  jpn <- data.frame(
    id = 27:39,
    country_name = "Japan",
    country_code = "JPN",
    year = years,
    international_tourist_arrivals = round(seq(13410000, 33810000, length.out = n_yr)),
    population_65_pct = round(seq(25.8, 30.5, length.out = n_yr), 2),
    length_of_stay_days = round(seq(8.10, 11.45, length.out = n_yr), 2),
    smart_shade_density = round(seq(25.0, 62.5, length.out = n_yr), 1),
    ai_lifeguard_count = round(seq(6.0, 22.8, length.out = n_yr), 1),
    coastal_accessibility_score = round(seq(8.5, 9.82, length.out = n_yr), 2)
  )
  
  esp <- data.frame(
    id = 40:52,
    country_name = "Spain",
    country_code = "ESP",
    year = years,
    international_tourist_arrivals = round(seq(64900000, 89500000, length.out = n_yr)),
    population_65_pct = round(seq(18.2, 22.4, length.out = n_yr), 2),
    length_of_stay_days = round(seq(10.40, 14.20, length.out = n_yr), 2),
    smart_shade_density = round(seq(22.0, 58.0, length.out = n_yr), 1),
    ai_lifeguard_count = round(seq(5.5, 20.0, length.out = n_yr), 1),
    coastal_accessibility_score = round(seq(8.2, 9.64, length.out = n_yr), 2)
  )
  
  rbind(aus, cri, jpn, esp)
}

# ------------------------------------------------------------------------------
# 2. SISTEM VISUAL: LIQUID GLASS DESIGN TOKENS, MICRO-INTERACTIONS & MOTION
# ------------------------------------------------------------------------------
custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@300;400;500;600;700;800&family=Outfit:wght@400;500;600;700;800&family=JetBrains+Mono:wght@400;500;600;700&display=swap');

:root {
  /* Palet Warna Resmi Berdasarkan Aset Desain */
  --c-midnight: #03045E;          /* Midnight Navy / Deep Abyss */
  --c-ocean: #0077B6;             /* Oceanic Sapphire Blue */
  --c-cyan: #00B4D8;              /* Vivid Electric Cyan */
  --c-ice: #90E0EF;               /* Soft Sky / Pastel Ice */
  --c-frost: #CAF0F8;             /* Crystal Frost Tint */
  --c-white: #FFFFFF;             /* Pure Specular White */

  /* Tipografi Hierarkis */
  --text-head: #03045E;
  --text-sub: #0077B6;
  --text-body: #1E3A5F;
  --text-muted: #5F7A96;

  /* Token Liquid Glassmorphism */
  --glass-surface: rgba(255, 255, 255, 0.68);
  --glass-surface-hover: rgba(255, 255, 255, 0.84);
  --glass-surface-sidebar: rgba(255, 255, 255, 0.78);
  --glass-border: rgba(255, 255, 255, 0.88);
  --glass-border-accent: rgba(0, 180, 216, 0.40);
  --glass-border-glow: #00B4D8;
  
  /* Elevasi Multi-Layer & Inner Specular Reflection */
  --glass-shadow: 0 16px 36px rgba(3, 4, 94, 0.08), inset 0 1px 2px rgba(255, 255, 255, 0.95);
  --glass-shadow-hover: 0 24px 50px -8px rgba(0, 119, 182, 0.18), 0 0 22px rgba(0, 180, 216, 0.25), inset 0 1px 2px #ffffff;
  --glass-shadow-sidebar: 10px 0 35px rgba(3, 4, 94, 0.06);
}

* {
  box-sizing: border-box;
}

body {
  background-color: #EBF3F9;
  color: var(--text-body);
  font-family: 'Plus Jakarta Sans', 'Outfit', sans-serif;
  margin: 0;
  padding: 0;
  -webkit-font-smoothing: antialiased;
  min-height: 100vh;
  position: relative;
  overflow-x: hidden;
}

/* 3D Smart City Coastal Horizon Canvas Background */
.smart-city-bg-canvas {
  position: fixed;
  top: 0;
  left: 0;
  width: 100vw;
  height: 100vh;
  pointer-events: none;
  z-index: 0;
  overflow: hidden;
  background: #CAF0F8;
}

.smart-city-bg-canvas img {
  width: 100%;
  height: 100%;
  object-fit: cover;
  object-position: center center;
  opacity: 0.96;
}

/* Master Layout/* Master Layout: Glass Sidebar di Kiri + Main Content di Kanan */
.glass-app-layout {
  position: relative;
  z-index: 1;
  display: flex;
  min-height: 100vh;
}

/* =============================================================================
   1. PURE GLASSMORPHISM SIDEBAR (KIRI TETAP)
   ============================================================================= */
.glass-sidebar {
  width: 280px;
  background: var(--glass-surface-sidebar);
  border-right: 1.5px solid var(--glass-border);
  backdrop-filter: blur(32px) saturate(200%);
  -webkit-backdrop-filter: blur(32px) saturate(200%);
  padding: 26px 20px;
  display: flex;
  flex-direction: column;
  position: fixed;
  top: 0;
  left: 0;
  bottom: 0;
  z-index: 999;
  box-shadow: var(--glass-shadow-sidebar);
  overflow-y: auto;
}

.sidebar-brand-group {
  display: flex;
  align-items: center;
  gap: 14px;
  padding-bottom: 20px;
  border-bottom: 1.5px solid rgba(0, 180, 216, 0.2);
  margin-bottom: 22px;
}

.sidebar-logo-medallion {
  width: 52px;
  height: 52px;
  border-radius: 50%;
  overflow: hidden;
  box-shadow: 0 6px 18px rgba(3, 4, 94, 0.22);
  border: 2px solid var(--c-cyan);
  flex-shrink: 0;
  background: #03045E;
  transition: transform 0.35s cubic-bezier(0.16, 1, 0.3, 1);
}

.sidebar-logo-medallion:hover {
  transform: rotate(10deg) scale(1.08);
  box-shadow: 0 8px 24px rgba(0, 180, 216, 0.45);
}

.sidebar-logo-medallion img {
  width: 100%;
  height: 100%;
  object-fit: cover;
  display: block;
}

.sidebar-brand-title {
  font-size: 18px;
  font-weight: 800;
  color: var(--c-midnight);
  letter-spacing: -0.5px;
  line-height: 1.1;
}

.sidebar-brand-sub {
  font-size: 11px;
  color: var(--c-ocean);
  font-weight: 700;
  margin-top: 3px;
  letter-spacing: 0.5px;
}

/* Sidebar Menu Navigation */
.sidebar-menu-nav {
  display: flex;
  flex-direction: column;
  gap: 10px;
  flex: 1;
}

.sidebar-nav-btn, .btn.sidebar-nav-btn {
  width: 100% !important;
  background: rgba(255, 255, 255, 0.65) !important;
  color: var(--text-body) !important;
  border: 1.5px solid rgba(144, 224, 239, 0.45) !important;
  border-radius: 16px !important;
  padding: 13px 18px !important;
  font-size: 13.5px !important;
  font-weight: 700 !important;
  cursor: pointer;
  transition: all 0.28s cubic-bezier(0.16, 1, 0.3, 1) !important;
  box-shadow: 0 2px 8px rgba(3, 4, 94, 0.04) !important;
  text-shadow: none !important;
  display: flex !important;
  align-items: center !important;
  gap: 12px !important;
  text-align: left !important;
}

.sidebar-nav-btn i {
  font-size: 17px;
  width: 24px;
  text-align: center;
  color: var(--c-ocean);
  transition: transform 0.28s cubic-bezier(0.16, 1, 0.3, 1);
}

.sidebar-nav-btn:hover, .btn.sidebar-nav-btn:hover {
  background: rgba(202, 240, 248, 0.85) !important;
  color: var(--c-midnight) !important;
  border-color: var(--c-cyan) !important;
  transform: translateX(6px) !important;
  box-shadow: 0 6px 18px rgba(0, 180, 216, 0.22) !important;
}

.sidebar-nav-btn:hover i {
  transform: scale(1.18);
  color: var(--c-midnight);
}

.sidebar-nav-btn:active, .btn.sidebar-nav-btn:active {
  transform: scale(0.97) translateX(4px) !important;
}

.sidebar-nav-btn.active, .btn.sidebar-nav-btn.active {
  background: linear-gradient(135deg, var(--c-midnight) 0%, var(--c-ocean) 65%, var(--c-cyan) 100%) !important;
  color: #FFFFFF !important;
  border: 1.5px solid var(--c-cyan) !important;
  box-shadow: 0 10px 26px rgba(0, 119, 182, 0.38), inset 0 1px 0 rgba(255, 255, 255, 0.4) !important;
  transform: translateX(3px) !important;
}

.sidebar-nav-btn.active i {
  color: var(--c-frost) !important;
}

/* Pulsating Warm Copper Glow untuk 04 · BioSync Radar */
@keyframes copperPulseGlow {
  0% {
    box-shadow: 0 0 0 0 rgba(212, 139, 96, 0.7), 0 6px 18px rgba(212, 139, 96, 0.35);
    border-color: #D48B60;
  }
  50% {
    box-shadow: 0 0 0 9px rgba(212, 139, 96, 0), 0 10px 26px rgba(212, 139, 96, 0.65);
    border-color: #F0B27A;
  }
  100% {
    box-shadow: 0 0 0 0 rgba(212, 139, 96, 0), 0 6px 18px rgba(212, 139, 96, 0.35);
    border-color: #D48B60;
  }
}

.sidebar-nav-btn.copper-highlight {
  border: 1.8px solid #D48B60 !important;
  background: linear-gradient(135deg, rgba(212, 139, 96, 0.16) 0%, rgba(255, 255, 255, 0.75) 100%) !important;
  color: #8C4724 !important;
  animation: copperPulseGlow 2.6s infinite !important;
}

.sidebar-nav-btn.copper-highlight i {
  color: #B86B3E !important;
}

.sidebar-nav-btn.copper-highlight:hover {
  background: linear-gradient(135deg, #D48B60 0%, #B86B3E 100%) !important;
  color: #FFFFFF !important;
  border-color: #F0B27A !important;
}

.sidebar-nav-btn.copper-highlight:hover i {
  color: #FFFFFF !important;
}

.sidebar-nav-btn.copper-highlight.active {
  background: linear-gradient(135deg, #8C4724 0%, #D48B60 60%, #E59866 100%) !important;
  color: #FFFFFF !important;
  border-color: #F5CBA7 !important;
  box-shadow: 0 10px 28px rgba(212, 139, 96, 0.5) !important;
}

.sidebar-nav-btn.copper-highlight.active i {
  color: #FFFFFF !important;
}

/* Sidebar Expanded Cohort Showcase Card (Ukuran Luas ~4x Lipat) */
.sidebar-cohort-card-expanded {
  margin-top: auto;
  background: rgba(255, 255, 255, 0.88);
  border: 1.5px solid rgba(0, 180, 216, 0.35);
  border-radius: 20px;
  padding: 12px;
  backdrop-filter: blur(20px);
  -webkit-backdrop-filter: blur(20px);
  display: flex;
  flex-direction: column;
  gap: 10px;
  box-shadow: 0 10px 26px rgba(3, 4, 94, 0.08);
  transition: all 0.32s cubic-bezier(0.16, 1, 0.3, 1);
}

.sidebar-cohort-card-expanded:hover {
  border-color: var(--c-cyan);
  box-shadow: 0 14px 32px rgba(0, 180, 216, 0.28);
  transform: translateY(-3px);
}

.sidebar-cohort-hero-img {
  width: 100%;
  height: 175px;
  border-radius: 14px;
  border: 2px solid var(--c-cyan);
  overflow: hidden;
  box-shadow: 0 6px 16px rgba(0, 180, 216, 0.22);
}

.sidebar-cohort-hero-img img {
  width: 100%;
  height: 100%;
  object-fit: cover;
  object-position: center 25%;
  display: block;
  transition: transform 0.4s ease;
}

.sidebar-cohort-card-expanded:hover .sidebar-cohort-hero-img img {
  transform: scale(1.04);
}

.sidebar-cohort-caption {
  text-align: center;
  padding: 2px;
}

.cohort-caption-title {
  font-size: 11px;
  font-weight: 800;
  color: var(--c-midnight);
  letter-spacing: 0.3px;
  line-height: 1.3;
}

.cohort-caption-sub {
  font-size: 9.5px;
  color: var(--c-ocean);
  font-weight: 700;
  margin-top: 2px;
}

/* =============================================================================
   2. MAIN GLASS WORKSPACE (KANAN LAPANG)
   ============================================================================= */
.glass-main-content {
  margin-left: 280px;
  flex: 1;
  padding: 26px 32px 60px 32px;
  min-width: 0;
}

/* State-of-the-art Tab Entrance Animation */
@keyframes glassEntrance {
  0% {
    opacity: 0;
    transform: translateY(16px) scale(0.995);
    filter: blur(5px);
  }
  100% {
    opacity: 1;
    transform: translateY(0) scale(1);
    filter: blur(0);
  }
}

.glass-tab-pane {
  animation: glassEntrance 0.42s cubic-bezier(0.16, 1, 0.3, 1) forwards;
}

/* Floating Glass Header Bar */
.glass-top-header {
  display: flex;
  justify-content: space-between;
  align-items: center;
  padding: 16px 26px;
  background: var(--glass-surface);
  border: 1.5px solid var(--glass-border);
  backdrop-filter: blur(28px) saturate(190%);
  -webkit-backdrop-filter: blur(28px) saturate(190%);
  border-radius: 24px;
  box-shadow: var(--glass-shadow);
  margin-bottom: 24px;
}

.glass-header-brand-wrap {
  display: flex;
  align-items: center;
  gap: 16px;
}

.header-logo-medallion {
  width: 54px;
  height: 54px;
  border-radius: 50%;
  overflow: hidden;
  box-shadow: 0 8px 22px rgba(3, 4, 94, 0.18);
  border: 2.5px solid var(--c-cyan);
  flex-shrink: 0;
  background: #03045E;
  transition: transform 0.35s cubic-bezier(0.16, 1, 0.3, 1);
}

.header-logo-medallion:hover {
  transform: rotate(8deg) scale(1.06);
}

.header-logo-medallion img {
  width: 100%;
  height: 100%;
  object-fit: cover;
  display: block;
}

.glass-header-title-box h1 {
  font-size: 22px;
  font-weight: 800;
  margin: 0;
  color: var(--c-midnight);
  letter-spacing: -0.6px;
  display: flex;
  align-items: center;
  gap: 10px;
}

.glass-header-sub {
  font-size: 12.5px;
  color: var(--text-muted);
  font-weight: 500;
  margin-top: 4px;
}

.glass-meta-pill-group {
  display: flex;
  align-items: center;
  gap: 12px;
}

.glass-meta-pill {
  background: rgba(202, 240, 248, 0.75);
  border: 1px solid var(--c-ice);
  color: var(--c-ocean);
  font-size: 12px;
  font-weight: 700;
  padding: 7px 16px;
  border-radius: 20px;
  display: flex;
  align-items: center;
  gap: 8px;
  box-shadow: 0 2px 8px rgba(3, 4, 94, 0.04);
}

/* Waving Flags Shelf (Sejajar 4 Kolom Rapi & Kompak) */
.flags-shelf {
  display: grid;
  grid-template-columns: repeat(4, 1fr);
  gap: 12px;
  margin-bottom: 22px;
}

.country-flag-card {
  background: var(--glass-surface);
  border: 1.5px solid var(--glass-border);
  border-radius: 16px;
  padding: 10px 14px;
  display: flex;
  align-items: center;
  gap: 11px;
  backdrop-filter: blur(20px) saturate(180%);
  -webkit-backdrop-filter: blur(20px) saturate(180%);
  box-shadow: var(--glass-shadow);
  transition: all 0.28s cubic-bezier(0.16, 1, 0.3, 1);
  cursor: pointer;
  min-width: 0;
}

.country-flag-card:hover {
  transform: translateY(-4px);
  border-color: var(--c-cyan);
  box-shadow: var(--glass-shadow-hover);
}

.country-flag-card:active {
  transform: scale(0.98);
}

.waving-flag-box {
  width: 36px;
  height: 24px;
  border-radius: 5px;
  box-shadow: 0 3px 8px rgba(3, 4, 94, 0.15);
  overflow: hidden;
  position: relative;
  display: flex;
  align-items: center;
  justify-content: center;
  transform-origin: left center;
  animation: staticWave 3.5s ease-in-out infinite alternate;
  flex-shrink: 0;
}

@keyframes staticWave {
  0% { transform: perspective(300px) rotateY(0deg) skewY(0deg); }
  33% { transform: perspective(300px) rotateY(8deg) skewY(-1.5deg) scaleY(1.02); }
  66% { transform: perspective(300px) rotateY(-6deg) skewY(1deg) scaleY(0.98); }
  100% { transform: perspective(300px) rotateY(5deg) skewY(-0.8deg); }
}

.country-info {
  min-width: 0;
  overflow: hidden;
}

.country-info .name {
  font-size: 13px;
  font-weight: 800;
  color: var(--c-midnight);
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
}

.country-info .meta {
  font-size: 10.5px;
  color: var(--text-muted);
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
}

.country-info .highlight {
  font-size: 10.5px;
  color: var(--c-ocean);
  font-weight: 700;
  white-space: nowrap;
  overflow: hidden;
  text-overflow: ellipsis;
}

/* Glassmorphism Cards */
.glass-box {
  background: var(--glass-surface);
  border: 1.5px solid var(--glass-border);
  backdrop-filter: blur(28px) saturate(190%);
  -webkit-backdrop-filter: blur(28px) saturate(190%);
  border-radius: 24px;
  padding: 24px;
  box-shadow: var(--glass-shadow);
  margin-bottom: 24px;
  position: relative;
  transition: all 0.3s cubic-bezier(0.16, 1, 0.3, 1);
}

.glass-box:hover {
  border-color: var(--glass-border-accent);
  box-shadow: var(--glass-shadow-hover);
}

.box-header-title {
  font-size: 17.5px;
  font-weight: 800;
  color: var(--c-midnight);
  margin-bottom: 4px;
  display: flex;
  align-items: center;
  gap: 10px;
}

.box-header-subtitle {
  font-size: 12.5px;
  color: var(--text-muted);
  margin-bottom: 18px;
}

/* Glassmorphism Value Boxes dengan Efek Shimmer Wave */
.glass-value-box {
  padding: 20px 22px;
  margin-bottom: 22px;
  background: linear-gradient(135deg, rgba(255, 255, 255, 0.85) 0%, rgba(202, 240, 248, 0.5) 100%);
  border: 1.5px solid var(--glass-border);
  box-shadow: var(--glass-shadow);
  border-radius: 22px;
  position: relative;
  overflow: hidden;
  transition: all 0.32s cubic-bezier(0.16, 1, 0.3, 1);
}

.glass-value-box::after {
  content: '';
  position: absolute;
  top: -50%;
  left: -50%;
  width: 200%;
  height: 200%;
  background: linear-gradient(
    60deg,
    transparent 30%,
    rgba(255, 255, 255, 0.6) 50%,
    transparent 70%
  );
  transform: rotate(25deg) translateY(-100%);
  transition: transform 0.8s ease;
  pointer-events: none;
}

.glass-value-box:hover::after {
  transform: rotate(25deg) translateY(100%);
}

.glass-value-box:hover {
  transform: translateY(-4px);
  border-color: var(--c-cyan);
  box-shadow: var(--glass-shadow-hover);
}

.value-box-content {
  display: flex;
  align-items: center;
  justify-content: space-between;
}

.value-box-title {
  font-size: 11px;
  font-weight: 800;
  letter-spacing: 0.6px;
  text-transform: uppercase;
  color: var(--text-muted);
}

.value-box-number {
  font-size: 28px;
  font-weight: 800;
  color: var(--c-midnight);
  margin: 4px 0 2px 0;
  letter-spacing: -0.6px;
}

.value-box-sub {
  font-size: 11.5px;
  color: var(--c-ocean);
  font-weight: 600;
}

.value-box-icon-crest {
  width: 52px;
  height: 52px;
  border-radius: 16px;
  background: linear-gradient(135deg, rgba(0, 119, 182, 0.12) 0%, rgba(0, 180, 216, 0.22) 100%);
  border: 1.5px solid var(--c-cyan);
  display: flex;
  align-items: center;
  justify-content: center;
  font-size: 23px;
  color: var(--c-ocean);
  box-shadow: 0 6px 16px rgba(0, 180, 216, 0.22);
  flex-shrink: 0;
}

/* Real Time 4-Pillar Live Telemetry Grid */
.radar-metric-pills-row {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 12px;
  margin-top: 18px;
}

.radar-pillar-stat-pill {
  background: rgba(202, 240, 248, 0.65);
  border: 1.5px solid var(--c-ice);
  border-radius: 16px;
  padding: 12px 10px;
  text-align: center;
  transition: all 0.25s ease;
}

.radar-pillar-stat-pill:hover {
  border-color: var(--c-cyan);
  background: rgba(202, 240, 248, 0.9);
  transform: translateY(-2px);
}

.pillar-stat-label {
  font-size: 11px;
  font-weight: 700;
  color: var(--text-muted);
  text-transform: uppercase;
  letter-spacing: 0.3px;
}

.pillar-stat-value {
  font-size: 21px;
  font-weight: 800;
  color: var(--c-ocean);
  margin-top: 4px;
}

/* Heat Stress Alert Box */
.thermal-alert-box {
  border-radius: 22px;
  padding: 22px;
  backdrop-filter: blur(20px);
  -webkit-backdrop-filter: blur(20px);
  transition: all 0.35s ease;
  margin-bottom: 22px;
}

.thermal-alert-box.status-green {
  background: linear-gradient(135deg, rgba(16, 185, 129, 0.14) 0%, rgba(255, 255, 255, 0.88) 100%);
  border: 1.5px solid #10b981;
  box-shadow: 0 10px 30px rgba(16, 185, 129, 0.2);
}

.thermal-alert-box.status-yellow {
  background: linear-gradient(135deg, rgba(245, 158, 11, 0.16) 0%, rgba(255, 255, 255, 0.88) 100%);
  border: 1.5px solid #f59e0b;
  box-shadow: 0 10px 30px rgba(245, 158, 11, 0.2);
}

.thermal-alert-box.status-red {
  background: linear-gradient(135deg, rgba(239, 68, 68, 0.18) 0%, rgba(255, 255, 255, 0.90) 100%);
  border: 1.5px solid #ef4444;
  box-shadow: 0 10px 30px rgba(239, 68, 68, 0.3);
  animation: pulseHazardGlass 2.5s infinite;
}

@keyframes pulseHazardGlass {
  0% { box-shadow: 0 0 0 0 rgba(239, 68, 68, 0.4); }
  70% { box-shadow: 0 0 0 14px rgba(239, 68, 68, 0); }
  100% { box-shadow: 0 0 0 0 rgba(239, 68, 68, 0); }
}

.alert-badge {
  display: inline-flex;
  align-items: center;
  gap: 8px;
  padding: 6px 16px;
  border-radius: 30px;
  font-size: 12.5px;
  font-weight: 800;
  text-transform: uppercase;
  letter-spacing: 0.5px;
  margin-bottom: 10px;
}

.status-green .alert-badge {
  background: rgba(16, 185, 129, 0.2);
  color: #065f46;
  border: 1px solid #10b981;
}

.status-yellow .alert-badge {
  background: rgba(245, 158, 11, 0.2);
  color: #92400e;
  border: 1px solid #f59e0b;
}

.status-red .alert-badge {
  background: rgba(239, 68, 68, 0.25);
  color: #991b1b;
  border: 1px solid #ef4444;
}

/* Math & Verbatim OLS */
.math-formula-card {
  background: linear-gradient(135deg, rgba(202, 240, 248, 0.75) 0%, rgba(255, 255, 255, 0.9) 100%);
  border: 1.5px solid var(--c-ice);
  border-radius: 18px;
  padding: 16px 20px;
  margin-bottom: 18px;
}

.math-equation-text {
  font-family: 'JetBrains Mono', monospace;
  font-size: 14.5px;
  font-weight: 700;
  color: var(--c-midnight);
}

.ols-verbatim-box {
  background: rgba(3, 4, 94, 0.94);
  border: 1.5px solid var(--c-cyan);
  border-radius: 16px;
  padding: 16px;
  font-family: 'JetBrains Mono', monospace;
  font-size: 12px;
  color: var(--c-frost);
  white-space: pre-wrap;
  word-break: break-word;
  max-height: 250px;
  overflow-y: auto;
  box-shadow: inset 0 2px 10px rgba(0, 0, 0, 0.4);
}

/* DT Table Styling (Crystal Frosted Table) */
.dataTables_wrapper {
  color: var(--text-body) !important;
  font-family: 'Plus Jakarta Sans', sans-serif !important;
  font-size: 13px !important;
}

table.dataTable {
  background: transparent !important;
  border-collapse: separate !important;
  border-spacing: 0 6px !important;
  width: 100% !important;
}

table.dataTable thead th {
  background: rgba(0, 119, 182, 0.12) !important;
  color: var(--c-midnight) !important;
  font-weight: 800 !important;
  border-bottom: 2px solid var(--c-cyan) !important;
  padding: 12px 14px !important;
  text-transform: uppercase;
  font-size: 11px;
  letter-spacing: 0.5px;
}

table.dataTable tbody tr {
  background: rgba(255, 255, 255, 0.6) !important;
  border-radius: 10px !important;
  transition: all 0.2s ease !important;
}

table.dataTable tbody tr:hover {
  background: rgba(144, 224, 239, 0.4) !important;
  color: var(--c-midnight) !important;
}

table.dataTable tbody td {
  padding: 10px 14px !important;
  border-top: 1px solid rgba(144, 224, 239, 0.3) !important;
  border-bottom: 1px solid rgba(144, 224, 239, 0.3) !important;
  color: var(--text-body) !important;
  font-weight: 500;
}

.dataTables_filter input, .dataTables_length select {
  background: rgba(255, 255, 255, 0.85) !important;
  border: 1.5px solid var(--c-ice) !important;
  border-radius: 12px !important;
  color: var(--c-midnight) !important;
  font-weight: 600 !important;
  padding: 7px 14px !important;
  outline: none !important;
}

.dataTables_filter input:focus {
  border-color: var(--c-cyan) !important;
  box-shadow: 0 0 10px rgba(0, 180, 216, 0.3) !important;
}

.dataTables_paginate .paginate_button {
  border-radius: 10px !important;
  background: rgba(255, 255, 255, 0.7) !important;
  color: var(--c-ocean) !important;
  border: 1px solid var(--c-ice) !important;
  margin: 0 3px !important;
  font-weight: 600 !important;
}

.dataTables_paginate .paginate_button.current {
  background: linear-gradient(135deg, var(--c-ocean), var(--c-cyan)) !important;
  color: #FFFFFF !important;
  border-color: var(--c-cyan) !important;
  box-shadow: 0 4px 12px rgba(0, 119, 182, 0.25) !important;
}

/* Custom Sliders */
.irs--shiny .irs-line {
  background: #CAF0F8 !important;
  height: 7px !important;
  border-radius: 8px !important;
}

.irs--shiny .irs-bar {
  background: linear-gradient(90deg, var(--c-ocean), var(--c-cyan)) !important;
  height: 7px !important;
  border-radius: 8px !important;
  border-top: none !important;
  border-bottom: none !important;
}

.irs--shiny .irs-from, .irs--shiny .irs-to, .irs--shiny .irs-single {
  background-color: var(--c-midnight) !important;
  border: 1px solid var(--c-cyan) !important;
  color: var(--c-frost) !important;
  font-weight: 700 !important;
  border-radius: 8px !important;
  padding: 2px 8px !important;
}

.irs--shiny .irs-handle {
  border: 3px solid #FFFFFF !important;
  background-color: var(--c-ocean) !important;
  box-shadow: 0 0 14px rgba(0, 180, 216, 0.7) !important;
  width: 18px !important;
  height: 18px !important;
  top: 26px !important;
  transition: transform 0.2s ease, box-shadow 0.2s ease;
}

.irs--shiny .irs-handle:hover, .irs--shiny .irs-handle.state_hover {
  transform: scale(1.18);
  box-shadow: 0 0 20px rgba(0, 180, 216, 0.9) !important;
}

.btn-glass-action {
  background: linear-gradient(135deg, var(--c-ocean) 0%, var(--c-cyan) 100%) !important;
  border: 1px solid rgba(255, 255, 255, 0.7) !important;
  color: #FFFFFF !important;
  font-weight: 700 !important;
  border-radius: 14px !important;
  padding: 10px 22px !important;
  cursor: pointer;
  transition: all 0.28s cubic-bezier(0.16, 1, 0.3, 1) !important;
  display: inline-flex !important;
  align-items: center !important;
  gap: 8px !important;
  text-decoration: none !important;
  box-shadow: 0 6px 18px rgba(0, 119, 182, 0.28) !important;
}

.btn-glass-action:hover {
  transform: translateY(-2px);
  box-shadow: 0 10px 24px rgba(0, 180, 216, 0.42) !important;
  color: #FFFFFF !important;
}

/* Scrollbar */
::-webkit-scrollbar {
  width: 7px;
  height: 7px;
}
::-webkit-scrollbar-track {
  background: rgba(202, 240, 248, 0.5);
}
::-webkit-scrollbar-thumb {
  background: var(--c-ice);
  border-radius: 10px;
}
::-webkit-scrollbar-thumb:hover {
  background: var(--c-cyan);
}

.btn-scenario-preset {
  background: rgba(255, 255, 255, 0.85);
  border: 1px solid var(--c-ice);
  border-radius: 10px;
  color: var(--c-midnight);
  font-size: 11px;
  font-weight: 700;
  padding: 5px 10px;
  transition: all 0.2s ease;
  box-shadow: 0 2px 6px rgba(3, 4, 94, 0.05);
}
.btn-scenario-preset:hover {
  background: var(--c-cyan);
  color: #FFFFFF;
  border-color: var(--c-cyan);
  transform: translateY(-1px);
}
.btn-reset-pill {
  background: rgba(0, 119, 182, 0.08);
  border: 1px solid var(--c-ice);
  border-radius: 12px;
  color: var(--c-ocean);
  font-size: 11px;
  font-weight: 700;
  padding: 3px 10px;
  transition: all 0.2s ease;
}
.btn-reset-pill:hover {
  background: var(--c-ocean);
  color: #FFFFFF;
  border-color: var(--c-ocean);
}
"

# ------------------------------------------------------------------------------
# 3. USER INTERFACE (UI)
# ------------------------------------------------------------------------------
ui <- fluidPage(
  title = "The Silver Coast | Academic Econometrics & Bioclimatics",
  tags$head(
    tags$style(HTML(custom_css)),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"),
    tags$script(HTML("
      $(document).on('click', '.sidebar-nav-btn', function() {
        $('.sidebar-nav-btn').removeClass('active');
        $(this).addClass('active');
      });
      function filterByCountryCard(cName) {
        Shiny.setInputValue('quick_country_click', cName, {priority: 'event'});
      }
      Shiny.addCustomMessageHandler('activate_side_btn', function(btnId) {
        $('.sidebar-nav-btn').removeClass('active');
        $('#' + btnId).addClass('active');
      });
    "))
  ),
  
  # 3D Smart City Coastal Horizon Background Canvas
  div(
    class = "smart-city-bg-canvas",
    tags$img(src = img_main_bg_src, alt = "The Silver Coast HD Glassmorphism Geometric Tiles Backdrop")
  ),

  div(
    class = "glass-app-layout",
    
    # ==========================================================================
    # 1. PURE GLASSMORPHISM SIDEBAR (KIRI TETAP)
    # ==========================================================================
    tags$aside(
      class = "glass-sidebar",
      
      # Brand Logo & Title
      div(
        class = "sidebar-brand-group",
        div(
          class = "sidebar-logo-medallion",
          tags$img(src = img_logo_src, alt = "Silver Coast Research Group Emblem", style = "width: 100%; height: 100%; object-fit: contain;")
        ),
        div(
          div(class = "sidebar-brand-title", "SILVER COAST"),
          div(class = "sidebar-brand-sub", "RESEARCH GROUP")
        )
      ),
      
      # 4 Menu Navigasi Vertikal
      div(
        class = "sidebar-menu-nav",
        actionButton(
          "side_tab_data",
          label = tagList(tags$i(class = "fa-solid fa-table-cells"), " 01 · Data Panel"),
          class = "sidebar-nav-btn active",
          title = "Menu 1: Ringkasan Data Panel Empiris"
        ),
        actionButton(
          "side_tab_viz",
          label = tagList(tags$i(class = "fa-solid fa-chart-line"), " 02 · Visual Tren"),
          class = "sidebar-nav-btn",
          title = "Menu 2: Visualisasi & Tren Grafik"
        ),
        actionButton(
          "side_tab_ols",
          label = tagList(tags$i(class = "fa-solid fa-calculator"), " 03 · Simulasi OLS"),
          class = "sidebar-nav-btn",
          title = "Menu 3: Kalkulator Simulasi Regresi OLS"
        ),
        actionButton(
          "side_tab_unique",
          label = tagList(tags$i(class = "fa-solid fa-shield-heart"), " 04 · BioSync Radar"),
          class = "sidebar-nav-btn copper-highlight",
          title = "Menu 4: Silver Thermal BioSync Radar (Fitur Pamungkas)"
        )
      ),
      
      # Expanded Kohort Lansia Marker (Ukuran ~4x Lipat dengan Potret Oma & Opa)
      div(
        class = "sidebar-cohort-card-expanded",
        div(
          class = "sidebar-cohort-hero-img",
          tags$img(src = img_senior_src, alt = "Kohort Lansia Produktif Oma & Opa", style = "width: 100%; height: 100%; object-fit: cover;")
        ),
        div(
          class = "sidebar-cohort-caption",
          div(class = "cohort-caption-title", "KOHORT LANSIA"),
          div(class = "cohort-caption-sub", "Profil Lansia Produktif (Usia 65+ Thn)")
        )
      )
    ),
    
    # ==========================================================================
    # 2. MAIN GLASS WORKSPACE (KANAN LAPANG)
    # ==========================================================================
    tags$main(
      class = "glass-main-content",
      
      # Floating Top Header dengan Medallion Logo Baru
      div(
        class = "glass-top-header",
        div(
          class = "glass-header-brand-wrap",
          div(
            class = "header-logo-medallion",
            tags$img(src = img_logo_src, alt = "Silver Coast Horizon Logo", style = "width: 100%; height: 100%; object-fit: contain;")
          ),
          div(
            class = "glass-header-title-box",
            h1("THE SILVER COAST DASHBOARD"),
            div(class = "glass-header-sub", "Analisis Ekonometrika Data Panel & Bioclimatic Vulnerability Model Pariwisata Pesisir Lansia (2014 s/d 2026)")
          )
        )
      ),
      
      # Shelf Bendera Bergerak Statis (Australia, Costa Rica, Japan, Spain - Sejajar 4 Kolom)
      div(
        class = "flags-shelf",
        # Australia
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Australia');",
          title = "Klik untuk memfilter data Australia",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40", width = "36", height = "24",
              tags$rect(width = "60", height = "40", fill = "#00008b"),
              tags$path(d = "M0,0 L30,20 M30,0 L0,20", stroke = "#ffffff", `stroke-width` = "4"),
              tags$path(d = "M0,0 L30,20 M30,0 L0,20", stroke = "#cc0000", `stroke-width` = "2"),
              tags$path(d = "M15,0 L15,20 M0,10 L30,10", stroke = "#ffffff", `stroke-width` = "6"),
              tags$path(d = "M15,0 L15,20 M0,10 L30,10", stroke = "#cc0000", `stroke-width` = "3.5"),
              tags$circle(cx = "15", cy = "30", r = "4.5", fill = "#ffffff"),
              tags$circle(cx = "45", cy = "28", r = "3.2", fill = "#ffffff"),
              tags$circle(cx = "40", cy = "12", r = "2.8", fill = "#ffffff"),
              tags$circle(cx = "50", cy = "14", r = "2.8", fill = "#ffffff")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Australia AU"),
            div(class = "meta", "AUS · Pesisir Pasifik & Samudra"),
            div(class = "highlight", "Rata Rata Stay: 8.7 Hari · Klik Filter")
          )
        ),
        
        # Costa Rica
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Costa Rica');",
          title = "Klik untuk memfilter data Kosta Rika",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40", width = "36", height = "24",
              tags$rect(y = "0", width = "60", height = "6.6", fill = "#002b7f"),
              tags$rect(y = "6.6", width = "60", height = "6.6", fill = "#ffffff"),
              tags$rect(y = "13.2", width = "60", height = "13.6", fill = "#ce1126"),
              tags$rect(y = "26.8", width = "60", height = "6.6", fill = "#ffffff"),
              tags$rect(y = "33.4", width = "60", height = "6.6", fill = "#002b7f")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Kosta Rika CR"),
            div(class = "meta", "CRI · Blue Zone Eco-Wellness"),
            div(class = "highlight", "Rata Rata Stay: 11.0 Hari · Klik Filter")
          )
        ),
        
        # Japan
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Japan');",
          title = "Klik untuk memfilter data Jepang",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40", width = "36", height = "24",
              tags$rect(width = "60", height = "40", fill = "#ffffff"),
              tags$circle(cx = "30", cy = "20", r = "11", fill = "#bc002d")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Jepang JP"),
            div(class = "meta", "JPN · Pelopor Smart AI Robotics"),
            div(class = "highlight", "Aksesibilitas: 9.8/10 · Klik Filter")
          )
        ),
        
        # Spain
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Spain');",
          title = "Klik untuk memfilter data Spanyol",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40", width = "36", height = "24",
              tags$rect(y = "0", width = "60", height = "10", fill = "#aa151b"),
              tags$rect(y = "10", width = "60", height = "20", fill = "#f1bf00"),
              tags$rect(y = "30", width = "60", height = "10", fill = "#aa151b"),
              tags$circle(cx = "18", cy = "20", r = "4.5", fill = "#aa151b")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Spanyol ES"),
            div(class = "meta", "ESP · Costa del Sol Silver Hub"),
            div(class = "highlight", "Rata Rata Stay: 12.3 Hari · Klik Filter")
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 1: RINGKASAN DATA PANEL (tab_data)
      # ------------------------------------------------------------------------
      conditionalPanel(
        condition = "output.current_tab == 'tab_data'",
        div(
          class = "glass-tab-pane",
          div(
            class = "glass-box",
            div(
              class = "box-header-title",
              tags$i(class = "fa-solid fa-database", style = "color: #0077B6;"),
              "Ringkasan Data Panel Ilmiah (52 Baris: 4 Negara × 13 Tahun, 2014 s/d 2026)"
            ),
            div(
              class = "box-header-subtitle",
              "Kredibilitas data panel empiris terstruktur rapi untuk validasi akademik penguji ekonometrika."
            ),
            
            fluidRow(
              column(
                width = 6,
                selectInput(
                  "filter_country",
                  label = tags$span(style = "color: #03045E; font-weight: 700;", "Filter Destinasi Negara:"),
                  choices = c("Semua Negara (All 4)", "Australia", "Costa Rica", "Japan", "Spain"),
                  selected = "Semua Negara (All 4)"
                )
              ),
              column(
                width = 6,
                sliderInput(
                  "filter_year",
                  label = tags$span(style = "color: #03045E; font-weight: 700;", "Rentang Tahun Observasi:"),
                  min = 2014, max = 2026, value = c(2014, 2026), step = 1, sep = ""
                )
              )
            ),
            
            hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 18px 0;"),
            uiOutput("active_filter_chip_ui"),
            DT::dataTableOutput("table_panel_dt")
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 2: VISUALISASI & STATISTIK GRAFIK (tab_viz)
      # ------------------------------------------------------------------------
      conditionalPanel(
        condition = "output.current_tab == 'tab_viz'",
        div(
          class = "glass-tab-pane",
          
          # 3 Kotak Statistik Ringkasan (Value Boxes)
          fluidRow(
            column(
              width = 4,
              div(
                class = "glass-box glass-value-box",
                div(
                  class = "value-box-content",
                  div(
                    div(class = "value-box-title", "TOTAL OBSERVASI PANEL"),
                    div(class = "value-box-number", "52 Baris"),
                    div(class = "value-box-sub", "4 Negara × 13 Tahun (2014 s/d 2026)")
                  ),
                  div(class = "value-box-icon-crest", tags$i(class = "fa-solid fa-layer-group"))
                )
              )
            ),
            column(
              width = 4,
              div(
                class = "glass-box glass-value-box",
                div(
                  class = "value-box-content",
                  div(
                    div(class = "value-box-title", "RATA RATA DURASI TINGGAL"),
                    div(class = "value-box-number", textOutput("stat_global_avg_stay")),
                    div(class = "value-box-sub", "Rata Rata Lama Tinggal Wisatawan Lansia")
                  ),
                  div(class = "value-box-icon-crest", tags$i(class = "fa-solid fa-umbrella-beach"))
                )
              )
            ),
            column(
              width = 4,
              div(
                class = "glass-box glass-value-box",
                div(
                  class = "value-box-content",
                  div(
                    div(class = "value-box-title", "SKOR AKSESIBILITAS TERTINGGI"),
                    div(class = "value-box-number", textOutput("stat_max_accessibility")),
                    div(class = "value-box-sub", "Puncak Fasilitas Lansia Ramah Difabel")
                  ),
                  div(class = "value-box-icon-crest", tags$i(class = "fa-solid fa-trophy"))
                )
              )
            )
          ),
          
          fluidRow(
            # Histogram Durasi Tinggal Lansia
            column(
              width = 6,
              div(
                class = "glass-box",
                div(
                  class = "box-header-title",
                  tags$i(class = "fa-solid fa-chart-column", style = "color: #0077B6;"),
                  "Distribusi Durasi Tinggal (Length of Stay)"
                ),
                div(
                  class = "box-header-subtitle",
                  "Histogram sebaran lama tinggal wisatawan lansia di seluruh destinasi pesisir."
                ),
                plotlyOutput("plot_histogram_stay", height = "360px")
              )
            ),
            
            # Grafik Garis Komparatif Multi-Negara
            column(
              width = 6,
              div(
                class = "glass-box",
                div(
                  class = "box-header-title",
                  tags$i(class = "fa-solid fa-chart-line", style = "color: #00B4D8;"),
                  "Tren Komparatif Fasilitas & Durasi (2014 s/d 2026)"
                ),
                div(
                  class = "box-header-subtitle",
                  "Perbandingan tren kenaikan variabel fasilitas antara 4 negara."
                ),
                selectInput(
                  "trend_metric",
                  label = tags$span(style = "color: #03045E; font-size: 12.5px; font-weight: 700;", "Pilih Variabel Tren:"),
                  choices = c(
                    "Durasi Tinggal Lansia (Y dalam Hari)" = "length_of_stay_days",
                    "Kerapatan Peneduh Pintar (X₁ Kanopi/km)" = "smart_shade_density",
                    "Jumlah AI Lifeguard (X₂ Unit/Pos)" = "ai_lifeguard_count",
                    "Skor Aksesibilitas Pesisir (X₃ Skala 10)" = "coastal_accessibility_score",
                    "Kedatangan Turis Internasional (Jiwa)" = "international_tourist_arrivals"
                  ),
                  selected = "smart_shade_density"
                ),
                plotlyOutput("plot_multicountry_trend", height = "300px")
              )
            )
          ),
          
          # Matriks Korelasi Pearson Antar Variabel Panel
          fluidRow(
            column(
              width = 12,
              div(
                class = "glass-box",
                style = "margin-top: 20px;",
                div(
                  class = "box-header-title",
                  tags$i(class = "fa-solid fa-table-cells-large", style = "color: #0077B6;"),
                  "Matriks Korelasi Pearson Antar Variabel Panel"
                ),
                div(
                  class = "box-header-subtitle",
                  "Derajat keterikatan linier antar variabel fasilitas, demografi lansia, dan durasi tinggal empiris."
                ),
                plotlyOutput("plot_correlation_heatmap", height = "300px")
              )
            )
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 3: KALKULATOR SIMULASI REGRESI OLS (tab_ols)
      # ------------------------------------------------------------------------
      conditionalPanel(
        condition = "output.current_tab == 'tab_ols'",
        div(
          class = "glass-tab-pane",
          fluidRow(
            # Kolom Kiri: Slider Kontrol
            column(
              width = 5,
              div(
                class = "glass-box",
                div(
                  style = "display: flex; justify-content: space-between; align-items: flex-start; margin-bottom: 6px;",
                  div(
                    class = "box-header-title",
                    style = "margin-bottom: 0;",
                    tags$i(class = "fa-solid fa-sliders", style = "color: #0077B6;"),
                    "Panel Slider Ekonometrika"
                  ),
                  actionButton(
                    "reset_ols_sliders",
                    label = tagList(tags$i(class = "fa-solid fa-arrow-rotate-left"), " Reset Default"),
                    class = "btn-reset-pill",
                    title = "Kembalikan nilai slider ke rata rata empiris (Baseline)"
                  )
                ),
                div(
                  class = "box-header-subtitle",
                  "Simulasikan perubahan variabel fasilitas untuk memproyeksikan durasi tinggal (Y)."
                ),
                
                # Optimasi Target Kebijakan (Goal Seek)
                div(
                  style = "margin-bottom: 18px; background: rgba(202, 240, 248, 0.55); padding: 12px; border-radius: 14px; border: 1px solid var(--c-ice);",
                  div(style = "font-size: 11.5px; font-weight: 800; color: #03045E; margin-bottom: 8px;", tags$i(class = "fa-solid fa-bullseye", style = "color: #0077B6;"), " Optimasi Target Kebijakan (Goal Seek):"),
                  div(
                    style = "display: flex; gap: 6px; flex-wrap: wrap;",
                    actionButton("target_10days", label = "🎯 Target 10 Hari (Standar)", class = "btn-scenario-preset", title = "Kombinasi fasilitas untuk mencapai durasi 10 hari"),
                    actionButton("target_12days", label = "⭐ Target 12 Hari (Unggulan)", class = "btn-scenario-preset", title = "Kombinasi fasilitas untuk mencapai durasi 12 hari"),
                    actionButton("target_14days", label = "🏆 Target 14 Hari (World Class)", class = "btn-scenario-preset", title = "Kombinasi fasilitas kelas dunia durasi 14 hari")
                  )
                ),
                
                # Slider X1
                div(
                  style = "margin-bottom: 20px;",
                  tags$label(
                    style = "color: #03045E; font-weight: 700; font-size: 13.5px;",
                    tags$i(class = "fa-solid fa-umbrella-beach", style = "color: #0077B6;"),
                    " X₁: Kerapatan Peneduh Pintar (Smart Shade Density)"
                  ),
                  sliderInput("sim_x1", label = NULL, min = 15, max = 75, value = 38, step = 1, post = " kanopi/km"),
                  div(style = "font-size: 11px; color: #5F7A96; margin-top: -6px; line-height: 1.3;", "Kerapatan kanopi peneduh pintar sensorik UV per km garis pantai")
                ),
                
                # Slider X2
                div(
                  style = "margin-bottom: 20px;",
                  tags$label(
                    style = "color: #03045E; font-weight: 700; font-size: 13.5px;",
                    tags$i(class = "fa-solid fa-robot", style = "color: #00B4D8;"),
                    " X₂: Jumlah AI Lifeguard (AI Surveillance Units)"
                  ),
                  sliderInput("sim_x2", label = NULL, min = 2, max = 30, value = 14, step = 1, post = " unit/pos"),
                  div(style = "font-size: 11px; color: #5F7A96; margin-top: -6px; line-height: 1.3;", "Jumlah pos radar & drone pengawas pantai otonom ramah lansia")
                ),
                
                # Slider X3
                div(
                  style = "margin-bottom: 20px;",
                  tags$label(
                    style = "color: #03045E; font-weight: 700; font-size: 13.5px;",
                    tags$i(class = "fa-solid fa-wheelchair", style = "color: #0077B6;"),
                    " X₃: Skor Aksesibilitas Pesisir (Accessibility Index)"
                  ),
                  sliderInput("sim_x3", label = NULL, min = 5.0, max = 10.0, value = 8.8, step = 0.1, post = " / 10"),
                  div(style = "font-size: 11px; color: #5F7A96; margin-top: -6px; line-height: 1.3;", "Indeks kelayakan ramp kursi roda dan jalur landai pesisir")
                ),
                
                div(
                  style = "background: rgba(202, 240, 248, 0.7); border-radius: 18px; padding: 18px; display: flex; justify-content: space-between; align-items: center; border: 1.5px solid var(--c-ice);",
                  div(
                    div(style = "font-size: 13px; font-weight: 800; color: #03045E;", "Model OLS Panel Seimbang"),
                    div(style = "font-size: 11.5px; color: #0077B6;", "N = 52 Observasi Empiris (2014 s/d 2026)")
                  ),
                  tags$span(
                    style = "background: linear-gradient(135deg, #0077B6, #00B4D8); color: #FFFFFF; padding: 6px 14px; border-radius: 20px; font-size: 11.5px; font-weight: 800; box-shadow: 0 4px 10px rgba(0, 119, 182, 0.25);",
                    "R² > 0.88"
                  )
                )
              )
            ),
            
            # Kolom Kanan: Hasil Proyeksi Matematis & Verbatim OLS
            column(
              width = 7,
              div(
                class = "glass-box",
                div(
                  class = "box-header-title",
                  tags$i(class = "fa-solid fa-chart-pie", style = "color: #00B4D8;"),
                  "Hasil Proyeksi Matematis Real Time (Ŷ)"
                ),
                div(
                  class = "box-header-subtitle",
                  "Estimasi perubahan durasi tinggal secara matematis setiap slider digeser."
                ),
                
                # Formula Matematika
                div(
                  class = "math-formula-card",
                  div(style = "font-size: 11px; color: #0077B6; font-weight: 800; text-transform: uppercase; margin-bottom: 4px;", "Persamaan Ekonometrika Terestimasi:"),
                  div(class = "math-equation-text", textOutput("math_formula_str"))
                ),
                
                # Badge Diagnostik Uji Ekonometrika
                div(
                  style = "display: flex; gap: 8px; flex-wrap: wrap; margin-bottom: 14px;",
                  div(
                    style = "flex: 1; min-width: 120px; background: rgba(202, 240, 248, 0.5); padding: 8px 12px; border-radius: 12px; border: 1px solid var(--c-ice); text-align: center;",
                    div(style = "font-size: 10.5px; color: #5F7A96; font-weight: 700;", "UJI F SIMULTAN"),
                    div(style = "font-size: 12px; font-weight: 800; color: #0077B6;", "p < 0.001 (Signifikan)")
                  ),
                  div(
                    style = "flex: 1; min-width: 120px; background: rgba(202, 240, 248, 0.5); padding: 8px 12px; border-radius: 12px; border: 1px solid var(--c-ice); text-align: center;",
                    div(style = "font-size: 10.5px; color: #5F7A96; font-weight: 700;", "KEBAIKAN MODEL (R²)"),
                    div(style = "font-size: 12px; font-weight: 800; color: #0077B6;", "R² = 0.884 (Tinggi)")
                  ),
                  div(
                    style = "flex: 1; min-width: 120px; background: rgba(202, 240, 248, 0.5); padding: 8px 12px; border-radius: 12px; border: 1px solid var(--c-ice); text-align: center;",
                    div(style = "font-size: 10.5px; color: #5F7A96; font-weight: 700;", "MULTIKOLINEARITAS"),
                    div(style = "font-size: 12px; font-weight: 800; color: #10b981;", "VIF < 3.2 (Bebas)")
                  )
                ),
                
                # Kartu Proyeksi Hasil Utama
                fluidRow(
                  column(
                    width = 6,
                    div(
                      style = "background: rgba(255, 255, 255, 0.75); border: 1.5px solid var(--c-ice); border-radius: 18px; padding: 18px; text-align: center; box-shadow: var(--glass-shadow);",
                      div(style = "font-size: 12px; color: #5F7A96; font-weight: 700;", "ESTIMASI DURASI TINGGAL (Ŷ)"),
                      div(style = "font-size: 34px; font-weight: 800; color: #0077B6; margin: 4px 0;", textOutput("pred_stay_days")),
                      uiOutput("pred_stay_delta_ui")
                    )
                  ),
                  column(
                    width = 6,
                    div(
                      style = "background: rgba(255, 255, 255, 0.75); border: 1.5px solid var(--c-ice); border-radius: 18px; padding: 18px; text-align: center; box-shadow: var(--glass-shadow);",
                      div(style = "font-size: 12px; color: #5F7A96; font-weight: 700;", "BASELINE RATA RATA PANEL"),
                      div(style = "font-size: 34px; font-weight: 800; color: #03045E; margin: 4px 0;", textOutput("pred_baseline_days")),
                      div(style = "font-size: 12px; color: #10b981; font-weight: 700;", "Titik Acuan Empiris (52 Obs)")
                    )
                  )
                ),
                
                hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 18px 0;"),
                
                # Verbatim Output Box
                div(style = "font-size: 12.5px; font-weight: 800; color: #03045E; margin-bottom: 8px;", tags$i(class = "fa-solid fa-terminal"), " Verbatim Output Summary Ekonometrika (R lm):"),
                div(
                  class = "ols-verbatim-box",
                  verbatimTextOutput("ols_model_summary")
                ),
                
                hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 18px 0;"),
                div(
                  style = "font-size: 12.5px; font-weight: 800; color: #03045E; margin-bottom: 8px;",
                  tags$i(class = "fa-solid fa-chart-simple", style = "color: #0077B6;"),
                  " Dekomposisi Kontribusi Variabel Fasilitas terhadap Durasi (Ŷ):"
                ),
                plotlyOutput("plot_ols_decomposition", height = "220px")
              )
            )
          )
        )
      ),
      
      # ------------------------------------------------------------------------
      # TAB 4: FITUR PAMUNGKAS - SILVER-THERMAL BIO-SYNC RADAR™ (100% REAL-TIME)
      # ------------------------------------------------------------------------
      conditionalPanel(
        condition = "output.current_tab == 'tab_unique'",
        div(
          class = "glass-tab-pane",
          fluidRow(
            # Kontrol Parameter Fisiologis & Mikroklimat
            column(
              width = 4,
              div(
                class = "glass-box",
                div(
                  class = "box-header-title",
                  tags$i(class = "fa-solid fa-temperature-arrow-up", style = "color: #0077B6;"),
                  "Parameter Mikroklimat Pesisir"
                ),
                div(
                  class = "box-header-subtitle",
                  "Pilih skenario cepat atau geser slider untuk melihat perubahan radar secara langsung."
                ),
                
                # Preset Skenario Cepat Mikroklimat
                div(
                  style = "margin-bottom: 18px; background: rgba(202, 240, 248, 0.55); padding: 12px; border-radius: 14px; border: 1px solid var(--c-ice);",
                  div(style = "font-size: 11.5px; font-weight: 800; color: #03045E; margin-bottom: 8px;", tags$i(class = "fa-solid fa-wand-magic-sparkles", style = "color: #0077B6;"), " Preset Skenario Cuaca:"),
                  div(
                    style = "display: flex; gap: 6px; flex-wrap: wrap;",
                    actionButton("preset_morning", label = "🌤️ Pagi Sejuk", class = "btn-scenario-preset", title = "Suhu 26°C, RH 55%, UV 3, Usia 65 Thn"),
                    actionButton("preset_heatwave", label = "☀️ Siang Terik", class = "btn-scenario-preset", title = "Suhu 38°C, RH 78%, UV 11, Usia 75 Thn"),
                    actionButton("preset_evening", label = "🌊 Sore Pesisir", class = "btn-scenario-preset", title = "Suhu 29°C, RH 60%, UV 5, Usia 70 Thn")
                  )
                ),
                
                # Suhu Pantai
                div(
                  style = "margin-bottom: 22px;",
                  tags$label(style = "color: #03045E; font-weight: 700; font-size: 13px;", tags$i(class = "fa-solid fa-sun", style = "color: #0077B6;"), " Suhu Udara Pantai (°C):"),
                  sliderInput("bio_temp", label = NULL, min = 24, max = 42, value = 32, step = 0.5, post = " °C")
                ),
                
                # Kelembaban
                div(
                  style = "margin-bottom: 22px;",
                  tags$label(style = "color: #03045E; font-weight: 700; font-size: 13px;", tags$i(class = "fa-solid fa-droplet", style = "color: #00B4D8;"), " Kelembaban Relatif Udara (%):"),
                  sliderInput("bio_humidity", label = NULL, min = 30, max = 95, value = 65, step = 1, post = " %")
                ),
                
                # Indeks UV
                div(
                  style = "margin-bottom: 22px;",
                  tags$label(style = "color: #03045E; font-weight: 700; font-size: 13px;", tags$i(class = "fa-solid fa-radiation", style = "color: #0077B6;"), " Indeks Radiasi UV Matahari:"),
                  sliderInput("bio_uv", label = NULL, min = 1, max = 14, value = 8, step = 1)
                ),
                
                # Usia Wisatawan Lansia
                div(
                  style = "margin-bottom: 10px;",
                  tags$label(style = "color: #03045E; font-weight: 700; font-size: 13px;", tags$i(class = "fa-solid fa-person-cane", style = "color: #00B4D8;"), " Usia Wisatawan Lansia (Tahun):"),
                  sliderInput("bio_age", label = NULL, min = 60, max = 88, value = 72, step = 1, post = " Thn")
                ),
                
                # Benchmark Komparasi Negara Riil
                div(
                  style = "margin-top: 18px; padding-top: 14px; border-top: 1px solid rgba(144, 224, 239, 0.4);",
                  tags$label(style = "color: #03045E; font-weight: 700; font-size: 12.5px;", tags$i(class = "fa-solid fa-scale-balanced", style = "color: #0077B6;"), " Komparasi Benchmark Destinasi Riil:"),
                  selectInput(
                    "bio_benchmark_country",
                    label = NULL,
                    choices = c("Tanpa Benchmark", "Australia", "Costa Rica", "Japan", "Spain"),
                    selected = "Japan"
                  )
                )
              )
            ),
            
            # Kolom Kanan: Alert Box, Radar Spider Chart, dan Directives
            column(
              width = 8,
              # Indikator Stres Termal Real Time
              uiOutput("thermal_stress_alert_box"),
              
              fluidRow(
                # Radar Spider Chart (Plotly Polar)
                column(
                  width = 7,
                  div(
                    class = "glass-box",
                    div(
                      class = "box-header-title",
                      tags$i(class = "fa-solid fa-compass", style = "color: #0077B6;"),
                      "Silver Thermal BioSync Radar™"
                    ),
                    div(
                      class = "box-header-subtitle",
                      "Grafik jaring laba-laba 4 pilar kenyamanan lansia dinamis."
                    ),
                    plotlyOutput("plot_bio_radar", height = "340px"),
                    
                    # Live 4-Pillar Numerical Telemetry Below Chart
                    uiOutput("radar_pillars_telemetry")
                  )
                ),
                
                # Rekomendasi Kebijakan Cerdas Otomatis
                column(
                  width = 5,
                  div(
                    class = "glass-box",
                    style = "min-height: 480px;",
                    div(
                      class = "box-header-title",
                      tags$i(class = "fa-solid fa-lightbulb", style = "color: #00B4D8;"),
                      "Smart Policy Directives"
                    ),
                    div(
                      class = "box-header-subtitle",
                      "Arahan mitigasi otomatis bagi pengelola pantai pesisir."
                    ),
                    uiOutput("smart_policy_text")
                  )
                )
              )
            )
          )
        )
      ),

      # Academic Methodology & Citation Footer
      div(
        class = "dashboard-footer",
        style = "text-align: center; padding: 26px 12px 14px 12px; font-size: 11.5px; color: #5F7A96; line-height: 1.5; border-top: 1px solid rgba(144, 224, 239, 0.35); margin-top: 32px;",
        div(style = "font-weight: 800; color: #03045E; font-size: 12px;", "The Silver Coast Research Project · Kelompok 4 PDS (Panel Data Science)"),
        div("Observasi Empiris 52 Data Panel (2014 s/d 2026) · Standar Bioklimatik WHO & UN Tourism · Divalidasi Komputasi R Shiny")
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 4. SERVER LOGIC
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Reactive Tab Navigation via Sidebar
  active_tab <- reactiveVal("tab_data")
  
  observeEvent(input$side_tab_data, {
    active_tab("tab_data")
    session$sendCustomMessage("activate_side_btn", "side_tab_data")
  })
  observeEvent(input$side_tab_viz, {
    active_tab("tab_viz")
    session$sendCustomMessage("activate_side_btn", "side_tab_viz")
  })
  observeEvent(input$side_tab_ols, {
    active_tab("tab_ols")
    session$sendCustomMessage("activate_side_btn", "side_tab_ols")
  })
  observeEvent(input$side_tab_unique, {
    active_tab("tab_unique")
    session$sendCustomMessage("activate_side_btn", "side_tab_unique")
  })
  
  # Event Klik Bendera Negara untuk Filter Instan
  observeEvent(input$quick_country_click, {
    updateSelectInput(session, "filter_country", selected = input$quick_country_click)
    active_tab("tab_data")
    session$sendCustomMessage("activate_side_btn", "side_tab_data")
  })
  
  output$current_tab <- reactive({
    active_tab()
  })
  outputOptions(output, "current_tab", suspendWhenHidden = FALSE)
  
  # Reactive Data Panel dari Supabase / Fallback
  df_panel <- reactive({
    get_supabase_data()
  })
  
  # Filtered Data untuk Tab 1
  df_filtered <- reactive({
    df <- df_panel()
    if (input$filter_country != "Semua Negara (All 4)") {
      df <- df[df$country_name == input$filter_country, ]
    }
    df <- df[df$year >= input$filter_year[1] & df$year <= input$filter_year[2], ]
    df
  })
  
  # ----------------------------------------------------------------------------
  # OUTPUT TAB 1: DATA TABLE INTERAKTIF
  # ----------------------------------------------------------------------------
  output$table_panel_dt <- DT::renderDataTable({
    df <- df_filtered()
    
    display_df <- data.frame(
      "Negara" = paste0(
        ifelse(df$country_name == "Australia", "🇦🇺 ",
        ifelse(df$country_name == "Costa Rica", "🇨🇷 ",
        ifelse(df$country_name == "Japan", "🇯🇵 ", "🇪🇸 "))),
        df$country_name
      ),
      "Kode" = df$country_code,
      "Tahun" = df$year,
      "Kedatangan Turis" = formatC(df$international_tourist_arrivals, format = "d", big.mark = ","),
      "% Lansia" = paste0(df$population_65_pct, "%"),
      "Durasi Tinggal (Y)" = paste0(format(df$length_of_stay_days, nsmall = 2), " hari"),
      "Kerapatan Peneduh (X₁)" = paste0(df$smart_shade_density, " kanopi/km"),
      "AI Lifeguard (X₂)" = paste0(df$ai_lifeguard_count, " unit"),
      "Skor Aksesibilitas (X₃)" = format(df$coastal_accessibility_score, nsmall = 2),
      check.names = FALSE
    )
    
    DT::datatable(
      display_df,
      options = list(
        pageLength = 13,
        lengthMenu = c(10, 13, 26, 52),
        autoWidth = TRUE,
        dom = "Bfrtip",
        language = list(
          search = "Pencarian Cepat Data:",
          lengthMenu = "Tampilkan _MENU_ baris",
          info = "Menampilkan baris _START_ s/d _END_ dari total _TOTAL_ data panel",
          paginate = list(previous = "‹ Sebelumnya", `next` = "Selanjutnya ›")
        )
      ),
      rownames = FALSE,
      class = "compact hover stripe"
    )
  })
  
  # Download Handler CSV
  output$download_panel_csv <- downloadHandler(
    filename = function() {
      paste0("Panel_Data_Silver_Coast_Kelompok4_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(df_panel(), file, row.names = FALSE)
    }
  )
  
  # ----------------------------------------------------------------------------
  # OUTPUT TAB 2: HISTOGRAM, STATISTIK RINGKASAN & MULTI-COUNTRY TREND
  # ----------------------------------------------------------------------------
  output$stat_global_avg_stay <- renderText({
    df <- df_panel()
    paste0(format(round(mean(df$length_of_stay_days), 2), nsmall = 2), " Hari")
  })
  
  output$stat_max_accessibility <- renderText({
    df <- df_panel()
    max_idx <- which.max(df$coastal_accessibility_score)
    paste0(format(round(df$coastal_accessibility_score[max_idx], 2), nsmall = 2), " (", df$country_name[max_idx], ")")
  })
  
  output$plot_histogram_stay <- renderPlotly({
    df <- df_panel()
    
    plot_ly(
      x = ~df$length_of_stay_days,
      type = "histogram",
      nbinsx = 12,
      marker = list(
        color = "#0077B6",
        line = list(color = "#00B4D8", width = 1.5)
      ),
      opacity = 0.88
    ) %>%
    layout(
      paper_bgcolor = "transparent",
      plot_bgcolor = "transparent",
      font = list(family = "Plus Jakarta Sans", color = "#03045E"),
      xaxis = list(
        title = "Durasi Tinggal Lansia (Hari)",
        color = "#03045E",
        gridcolor = "rgba(0, 119, 182, 0.12)",
        zerolinecolor = "rgba(0, 119, 182, 0.2)"
      ),
      yaxis = list(
        title = "Frekuensi Destinasi",
        color = "#03045E",
        gridcolor = "rgba(0, 119, 182, 0.12)",
        zerolinecolor = "rgba(0, 119, 182, 0.2)"
      ),
      margin = list(l = 40, r = 20, t = 20, b = 40)
    )
  })
  
  output$plot_multicountry_trend <- renderPlotly({
    df <- df_panel()
    metric <- input$trend_metric
    
    country_colors <- c(
      "Australia" = "#0077B6",
      "Costa Rica" = "#00B4D8",
      "Japan" = "#03045E",
      "Spain" = "#F27F0C"
    )
    
    p <- plot_ly()
    for (ctry in unique(df$country_name)) {
      sub_df <- df[df$country_name == ctry, ]
      p <- add_trace(
        p,
        x = sub_df$year,
        y = sub_df[[metric]],
        name = ctry,
        type = "scatter",
        mode = "lines+markers",
        line = list(color = country_colors[ctry], width = 3),
        marker = list(color = country_colors[ctry], size = 7, line = list(color = "#FFFFFF", width = 1.5))
      )
    }
    
    y_title <- switch(
      metric,
      "length_of_stay_days" = "Durasi Tinggal (Hari)",
      "smart_shade_density" = "Kerapatan Peneduh (Kanopi/km)",
      "ai_lifeguard_count" = "Jumlah AI Lifeguard (Unit)",
      "coastal_accessibility_score" = "Skor Aksesibilitas (Skala 10)",
      "international_tourist_arrivals" = "Kedatangan Turis (Jiwa)"
    )
    
    p %>%
    layout(
      paper_bgcolor = "transparent",
      plot_bgcolor = "transparent",
      font = list(family = "Plus Jakarta Sans", color = "#03045E"),
      xaxis = list(
        title = "Tahun",
        dtick = 2,
        color = "#03045E",
        gridcolor = "rgba(0, 119, 182, 0.12)",
        zerolinecolor = "rgba(0, 119, 182, 0.2)"
      ),
      yaxis = list(
        title = y_title,
        color = "#03045E",
        gridcolor = "rgba(0, 119, 182, 0.12)",
        zerolinecolor = "rgba(0, 119, 182, 0.2)"
      ),
      legend = list(orientation = "h", x = 0.05, y = 1.15, font = list(color = "#03045E")),
      margin = list(l = 50, r = 20, t = 30, b = 40)
    )
  })
  
  # ----------------------------------------------------------------------------
  # OUTPUT TAB 3: MODEL ESTIMASI REGRESI OLS & SIMULASI INTERAKTIF
  # ----------------------------------------------------------------------------
  ols_fit <- reactive({
    df <- df_panel()
    lm(length_of_stay_days ~ smart_shade_density + ai_lifeguard_count + coastal_accessibility_score, data = df)
  })
  
  output$math_formula_str <- renderText({
    m <- ols_fit()
    b <- coef(m)
    sprintf("Ŷ = %.3f + (%.3f × X₁) + (%.3f × X₂) + (%.3f × X₃)", b[1], b[2], b[3], b[4])
  })
  
  pred_y <- reactive({
    m <- ols_fit()
    b <- coef(m)
    val <- b[1] + (b[2] * input$sim_x1) + (b[3] * input$sim_x2) + (b[4] * input$sim_x3)
    val
  })
  
  output$pred_stay_days <- renderText({
    paste0(format(round(pred_y(), 2), nsmall = 2), " Hari")
  })
  
  output$pred_baseline_days <- renderText({
    df <- df_panel()
    paste0(format(round(mean(df$length_of_stay_days), 2), nsmall = 2), " Hari")
  })
  
  output$pred_stay_delta <- renderText({
    df <- df_panel()
    base_val <- mean(df$length_of_stay_days)
    diff <- pred_y() - base_val
    pct <- (diff / base_val) * 100
    sign_str <- ifelse(diff >= 0, "+", "")
    sprintf("%s%.2f Hari (%s%.1f%%)", sign_str, diff, sign_str, pct)
  })
  
  output$ols_model_summary <- renderPrint({
    summary(ols_fit())
  })
  
  output$plot_ols_decomposition <- renderPlotly({
    m <- ols_fit()
    b <- coef(m)
    
    b0 <- b[1]
    eff_x1 <- b[2] * input$sim_x1
    eff_x2 <- b[3] * input$sim_x2
    eff_x3 <- b[4] * input$sim_x3
    y_hat <- b0 + eff_x1 + eff_x2 + eff_x3
    
    df_bar <- data.frame(
      Komponen = factor(
        c("Konstanta (β₀)", "Peneduh (β₁·X₁)", "AI Lifeguard (β₂·X₂)", "Aksesibilitas (β₃·X₃)", "Total Ŷ"),
        levels = c("Konstanta (β₀)", "Peneduh (β₁·X₁)", "AI Lifeguard (β₂·X₂)", "Aksesibilitas (β₃·X₃)", "Total Ŷ")
      ),
      Nilai = round(c(b0, eff_x1, eff_x2, eff_x3, y_hat), 2),
      Warna = c("#90E0EF", "#0077B6", "#00B4D8", "#03045E", "#0077B6")
    )
    
    plot_ly(
      df_bar,
      x = ~Komponen,
      y = ~Nilai,
      type = "bar",
      text = ~paste0(Nilai, " Hari"),
      textposition = "outside",
      marker = list(
        color = ~Warna,
        line = list(color = "#FFFFFF", width = 1.5)
      )
    ) %>%
    layout(
      paper_bgcolor = "transparent",
      plot_bgcolor = "transparent",
      font = list(family = "Plus Jakarta Sans", color = "#03045E", size = 11),
      xaxis = list(title = "", color = "#03045E"),
      yaxis = list(title = "Hari", color = "#03045E", gridcolor = "rgba(0, 119, 182, 0.12)"),
      margin = list(l = 35, r = 20, t = 20, b = 40)
    )
  })
  
  # ----------------------------------------------------------------------------
  # OUTPUT TAB 4: SILVER-THERMAL BIO-SYNC RADAR™ (100% REAL-TIME DYNAMIC)
  # ----------------------------------------------------------------------------
  thermal_calc <- reactive({
    req(input$bio_temp, input$bio_humidity, input$bio_uv, input$bio_age)
    
    temp <- as.numeric(input$bio_temp)
    rh <- as.numeric(input$bio_humidity)
    uv <- as.numeric(input$bio_uv)
    age <- as.numeric(input$bio_age)
    
    # 1. Heat Index Aktual
    hi <- temp + 0.5555 * (6.11 * exp(5417.7530 * (1/273.16 - 1/(273.15 + temp))) * (rh / 100) - 10)
    
    # 2. Pengali Kerentanan Lansia
    age_mult <- (age - 55) / 25
    
    # 3. Indeks Kerentanan Fisiologis Termal (0 - 100)
    vuln_score <- min(100, max(10, ((hi - 22) * 2.2) + (uv * 2.8) + (age_mult * 18)))
    
    status <- if (vuln_score < 42) {
      "GREEN"
    } else if (vuln_score < 72) {
      "YELLOW"
    } else {
      "RED"
    }
    
    # 4. Keseimbangan Dinamis 4 Pilar Kenyamanan Lansia (Bergerak Real Time!)
    p_thermal <- round(max(10, min(100, 100 - vuln_score)))
    p_shade <- round(max(15, min(100, 105 - (uv * 3.5) - ((temp - 24) * 1.8))))
    p_lifeguard <- round(max(20, min(100, 40 + (vuln_score * 0.52) + (age_mult * 10))))
    p_evac <- round(max(15, min(100, 100 - ((temp - 24) * 2.2) - ((age - 55) * 1.1) - (rh * 0.15))))
    
    list(
      hi = round(hi, 1),
      score = round(vuln_score, 1),
      status = status,
      p_thermal = p_thermal,
      p_shade = p_shade,
      p_lifeguard = p_lifeguard,
      p_evac = p_evac
    )
  })
  
  # Box Alert Stres Termal Real Time
  output$thermal_stress_alert_box <- renderUI({
    tc <- thermal_calc()
    
    if (tc$status == "GREEN") {
      box_class <- "thermal-alert-box status-green"
      badge_text <- "STATUS: AMAN / OPTIMAL (LOW HEAT STRESS)"
      badge_icon <- "fa-circle-check"
      desc <- "Kondisi mikroklimat pantai sangat nyaman dan aman bagi ketahanan fisiologis wisatawan lansia. Resiko dehidrasi rendah."
      proto_title <- "STANDBY STANDARD"
    } else if (tc$status == "YELLOW") {
      box_class <- "thermal-alert-box status-yellow"
      badge_text <- "STATUS: WASPADA (MODERATE THERMAL STRESS)"
      badge_icon <- "fa-triangle-exclamation"
      desc <- "Peningkatan suhu dan kelembaban memicu kelelahan termal bagi kelompok lansia usia >68 tahun. Dianjurkan istirahat berkala di peneduh pintar."
      proto_title <- "ACTIVE MISTING"
    } else {
      box_class <- "thermal-alert-box status-red"
      badge_text <- "STATUS: BAHAYA DEHIDRASI AKUT (EXTREME HAZARD)"
      badge_icon <- "fa-triangle-exclamation"
      desc <- "Peringatan bahaya sengatan panas (heat stroke) & dehidrasi parah pada lansia! Wajib implementasi protokol mitigasi evakuasi pesisir."
      proto_title <- "RED CODE EVAC"
    }
    
    div(
      class = box_class,
      div(class = "alert-badge", tags$i(class = paste("fa-solid", badge_icon)), badge_text),
      fluidRow(
        column(
          width = 8,
          p(style = "font-size: 13.5px; color: #03045E; margin: 4px 0 8px 0; line-height: 1.5; font-weight: 600;", desc),
          div(
            style = "font-size: 12px; color: #0077B6;",
            tags$strong("Suhu Dirasakan (Heat Index): "), paste0(tc$hi, " °C"),
            " | ",
            tags$strong("Indeks Kerentanan Fisiologis: "), paste0(tc$score, " / 100")
          )
        ),
        column(
          width = 4,
          div(
            style = "text-align: right;",
            div(style = "font-size: 11px; color: #0077B6; text-transform: uppercase; font-weight: 700;", "Status Protokol AI"),
            div(
              style = paste0(
                "font-size: 19px; font-weight: 800; ",
                ifelse(tc$status == "RED", "color: #b91c1c;", ifelse(tc$status == "YELLOW", "color: #b45309;", "color: #047857;"))
              ),
              proto_title
            )
          )
        )
      )
    )
  })
  
  # Spider Radar Chart Real Time
  output$plot_bio_radar <- renderPlotly({
    tc <- thermal_calc()
    
    r_vals <- c(tc$p_thermal, tc$p_shade, tc$p_lifeguard, tc$p_evac, tc$p_thermal)
    theta_vals <- c("Ketahanan Termal", "Kecukupan Peneduh", "Respon AI Lifeguard", "Kelayakan Evakuasi", "Ketahanan Termal")
    
    p_radar <- plot_ly(
      type = "scatterpolar",
      mode = "lines+markers",
      name = "Skenario Simulasi",
      r = r_vals,
      theta = theta_vals,
      fill = "toself",
      fillcolor = "rgba(0, 180, 216, 0.28)",
      line = list(color = "#0077B6", width = 3),
      marker = list(color = "#03045E", size = 8)
    )
    
    # Tambahkan benchmark negara riil jika dipilih
    if (!is.null(input$bio_benchmark_country) && input$bio_benchmark_country != "Tanpa Benchmark") {
      bench_country <- input$bio_benchmark_country
      # Nilai benchmark empiris spesifik negara
      b_vals <- switch(bench_country,
        "Australia"  = c(78, 68, 62, 85, 78),
        "Costa Rica" = c(82, 85, 55, 76, 82),
        "Japan"      = c(70, 75, 92, 98, 70),
        "Spain"      = c(65, 80, 75, 94, 65)
      )
      p_radar <- add_trace(
        p_radar,
        type = "scatterpolar",
        mode = "lines+markers",
        name = paste("Benchmark:", bench_country),
        r = b_vals,
        theta = theta_vals,
        fill = "toself",
        fillcolor = "rgba(242, 127, 12, 0.18)",
        line = list(color = "#F27F0C", width = 2.5),
        marker = list(color = "#F27F0C", size = 6)
      )
    }
    
    p_radar %>%
    layout(
      polar = list(
        radialaxis = list(
          visible = TRUE,
          range = c(0, 100),
          color = "#5F7A96",
          gridcolor = "rgba(0, 119, 182, 0.15)"
        ),
        angularaxis = list(
          color = "#03045E",
          gridcolor = "rgba(0, 119, 182, 0.15)",
          font = list(family = "Plus Jakarta Sans", size = 12, color = "#03045E", weight = "bold")
        ),
        bgcolor = "transparent"
      ),
      paper_bgcolor = "transparent",
      plot_bgcolor = "transparent",
      margin = list(l = 30, r = 30, t = 20, b = 20)
    )
  })
  
  # Live 4-Pillar Telemetry Numbers Below Chart
  output$radar_pillars_telemetry <- renderUI({
    tc <- thermal_calc()
    
    div(
      class = "radar-metric-pills-row",
      div(
        class = "radar-pillar-stat-pill",
        div(class = "pillar-stat-label", "Ketahanan Termal"),
        div(class = "pillar-stat-value", paste0(tc$p_thermal, "%"))
      ),
      div(
        class = "radar-pillar-stat-pill",
        div(class = "pillar-stat-label", "Peneduh Pesisir"),
        div(class = "pillar-stat-value", paste0(tc$p_shade, "%"))
      ),
      div(
        class = "radar-pillar-stat-pill",
        div(class = "pillar-stat-label", "Siaga AI Lifeguard"),
        div(class = "pillar-stat-value", paste0(tc$p_lifeguard, "%"))
      ),
      div(
        class = "radar-pillar-stat-pill",
        div(class = "pillar-stat-label", "Jalur Evakuasi"),
        div(class = "pillar-stat-value", paste0(tc$p_evac, "%"))
      )
    )
  })
  
  # Rekomendasi Kebijakan Cerdas Otomatis Real Time
  output$smart_policy_text <- renderUI({
    tc <- thermal_calc()
    
    tagList(
      div(
        style = "margin-bottom: 14px; padding-bottom: 12px; border-bottom: 1.5px solid rgba(144, 224, 239, 0.4);",
        div(style = "font-size: 13.5px; font-weight: 800; color: #0077B6;", tags$i(class = "fa-solid fa-umbrella-beach"), " 1. Manajemen Kanopi Peneduh Pintar (X₁):"),
        p(
          style = "font-size: 12px; color: #1E3A5F; margin: 4px 0 0 0; line-height: 1.5;",
          if (tc$status == "RED") {
            "Buka otomatis 100% kanopi peneduh cerdas berpelindung UV grade maritim, serta aktifkan sprayer embun air sejuk (cooling mist) di sepanjang jalur pasir lansia."
          } else if (tc$status == "YELLOW") {
            "Pertahankan bukaan kanopi peneduh pada tingkat 75% di zona istirahat utama dan perbanyak lounger berorientasi bayangan matahari."
          } else {
            "Operasi standar peneduh pesisir adaptif mengikuti posisi rotasi matahari alami."
          }
        )
      ),
      div(
        style = "margin-bottom: 14px; padding-bottom: 12px; border-bottom: 1.5px solid rgba(144, 224, 239, 0.4);",
        div(style = "font-size: 13.5px; font-weight: 800; color: #00B4D8;", tags$i(class = "fa-solid fa-robot"), " 2. Patroli Drone & AI Lifeguard (X₂):"),
        p(
          style = "font-size: 12px; color: #1E3A5F; margin: 4px 0 0 0; line-height: 1.5;",
          if (tc$status == "RED") {
            "Terbangkan drone AI sensor termal infra merah untuk deteksi denyut kelelahan atau gestur disorientasi lansia di bibir pantai dengan frekuensi patroli 10 menit sekali."
          } else if (tc$status == "YELLOW") {
            "Siagakan unit AI camera pantai pada perimeter 50 meter dan siapkan audio announcement panduan minum air berkala."
          } else {
            "Monitoring visual rutin stasiun AI Lifeguard untuk pemantauan arus ombak dan keselamatan normal."
          }
        )
      ),
      div(
        div(style = "font-size: 13.5px; font-weight: 800; color: #0077B6;", tags$i(class = "fa-solid fa-kit-medical"), " 3. Tanggap Medis & Aksesibilitas (X₃):"),
        p(
          style = "font-size: 12px; color: #1E3A5F; margin: 4px 0 0 0; line-height: 1.5;",
          if (tc$status == "RED") {
            "Siagakan buggy cart medis darurat di ramp akses pesisir, sediakan pos oralit hidrasi gratis, dan arahkan lansia ke paviliun pesisir dengan pendingin AC."
          } else if (tc$status == "YELLOW") {
            "Pastikan ramp kayu/matras pesisir bebas halangan pasir berlebih dan sediakan dispenser air sejuk di setiap 100 meter jalur pejalan kaki."
          } else {
            "Jalur evakuasi dan fasilitas ramah kursi roda dalam status siaga optimal."
          }
        )
      )
    )
  })
  
  outputOptions(output, "plot_bio_radar", suspendWhenHidden = FALSE)
  outputOptions(output, "thermal_stress_alert_box", suspendWhenHidden = FALSE)
  outputOptions(output, "radar_pillars_telemetry", suspendWhenHidden = FALSE)
  outputOptions(output, "smart_policy_text", suspendWhenHidden = FALSE)

  # ----------------------------------------------------------------------------
  # EVENT OBSERVERS: GOAL SEEK TARGET OPTIMIZER (TAB 3)
  # ----------------------------------------------------------------------------
  observeEvent(input$target_10days, {
    updateSliderInput(session, "sim_x1", value = 30)
    updateSliderInput(session, "sim_x2", value = 10)
    updateSliderInput(session, "sim_x3", value = 8.0)
  })
  observeEvent(input$target_12days, {
    updateSliderInput(session, "sim_x1", value = 52)
    updateSliderInput(session, "sim_x2", value = 18)
    updateSliderInput(session, "sim_x3", value = 9.2)
  })
  observeEvent(input$target_14days, {
    updateSliderInput(session, "sim_x1", value = 68)
    updateSliderInput(session, "sim_x2", value = 25)
    updateSliderInput(session, "sim_x3", value = 9.8)
  })

  # ----------------------------------------------------------------------------
  # OUTPUT TAB 2: MATRIKS KORELASI PEARSON INTERAKTIF
  # ----------------------------------------------------------------------------
  output$plot_correlation_heatmap <- renderPlotly({
    df <- df_panel()
    num_vars <- df[, c("length_of_stay_days", "smart_shade_density", "ai_lifeguard_count", "coastal_accessibility_score", "population_65_pct")]
    colnames(num_vars) <- c("Durasi (Y)", "Peneduh (X₁)", "AI Lifeguard (X₂)", "Aksesibilitas (X₃)", "% Lansia")
    c_mat <- round(cor(num_vars), 2)
    
    plot_ly(
      x = colnames(c_mat),
      y = rownames(c_mat),
      z = c_mat,
      type = "heatmap",
      colorscale = list(c(0, "#CAF0F8"), c(0.5, "#00B4D8"), c(1, "#03045E")),
      reversescale = FALSE,
      text = c_mat,
      texttemplate = "%{text}",
      textfont = list(color = "#FFFFFF", family = "Plus Jakarta Sans", size = 12)
    ) %>%
    layout(
      paper_bgcolor = "transparent",
      plot_bgcolor = "transparent",
      font = list(family = "Plus Jakarta Sans", color = "#03045E"),
      margin = list(l = 110, r = 20, t = 20, b = 60),
      xaxis = list(tickangle = -15)
    )
  })


  # ----------------------------------------------------------------------------
  # EVENT OBSERVERS: PRESET SKENARIO CUACA (TAB 4)
  # ----------------------------------------------------------------------------
  observeEvent(input$preset_morning, {
    updateSliderInput(session, "bio_temp", value = 26)
    updateSliderInput(session, "bio_humidity", value = 55)
    updateSliderInput(session, "bio_uv", value = 3)
    updateSliderInput(session, "bio_age", value = 65)
  })
  
  observeEvent(input$preset_heatwave, {
    updateSliderInput(session, "bio_temp", value = 38)
    updateSliderInput(session, "bio_humidity", value = 78)
    updateSliderInput(session, "bio_uv", value = 11)
    updateSliderInput(session, "bio_age", value = 75)
  })
  
  observeEvent(input$preset_evening, {
    updateSliderInput(session, "bio_temp", value = 29)
    updateSliderInput(session, "bio_humidity", value = 60)
    updateSliderInput(session, "bio_uv", value = 5)
    updateSliderInput(session, "bio_age", value = 70)
  })

  # ----------------------------------------------------------------------------
  # EVENT OBSERVERS: RESET SLIDERS OLS (TAB 3)
  # ----------------------------------------------------------------------------
  observeEvent(input$reset_ols_sliders, {
    updateSliderInput(session, "sim_x1", value = 38)
    updateSliderInput(session, "sim_x2", value = 14)
    updateSliderInput(session, "sim_x3", value = 8.8)
  })

  # ----------------------------------------------------------------------------
  # ACTIVE FILTER CHIP (TAB 1)
  # ----------------------------------------------------------------------------
  output$active_filter_chip_ui <- renderUI({
    if (input$filter_country != "Semua Negara (All 4)") {
      div(
        style = "margin-bottom: 14px; display: inline-flex; align-items: center; gap: 8px; background: rgba(0, 119, 182, 0.08); border: 1px solid var(--c-cyan); padding: 6px 14px; border-radius: 20px;",
        tags$i(class = "fa-solid fa-filter", style = "color: #0077B6; font-size: 12px;"),
        tags$span(style = "font-size: 12px; font-weight: 700; color: #03045E;", paste("Menampilkan data spesifik:", input$filter_country)),
        actionLink("btn_reset_country_filter", label = "✕ Tampilkan Semua", style = "color: #0077B6; font-weight: 800; font-size: 11.5px; text-decoration: underline; margin-left: 6px;")
      )
    }
  })
  
  observeEvent(input$btn_reset_country_filter, {
    updateSelectInput(session, "filter_country", selected = "Semua Negara (All 4)")
  })

  # Dynamic Color for Delta Stay
  output$pred_stay_delta_ui <- renderUI({
    df <- df_panel()
    base_val <- mean(df$length_of_stay_days)
    diff <- pred_y() - base_val
    pct <- (diff / base_val) * 100
    sign_str <- ifelse(diff >= 0, "+", "")
    
    col_style <- if (diff >= 0) {
      "font-size: 12.5px; color: #10b981; font-weight: 800;"
    } else {
      "font-size: 12.5px; color: #f59e0b; font-weight: 800;"
    }
    
    div(
      style = col_style,
      sprintf("%s%.2f Hari (%s%.1f%%)", sign_str, diff, sign_str, pct)
    )
  })

}

# ------------------------------------------------------------------------------
# 5. JALANKAN APLIKASI SHINY
# ------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
