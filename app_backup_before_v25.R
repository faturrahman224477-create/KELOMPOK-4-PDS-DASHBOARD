library(shiny)

# ==============================================================================
# THE SILVER COAST: DASHBOARD ANALISIS EKONOMETRIKA & BIOCLIMATIC TOURISM
# Proyek Penelitian Ilmiah Kelompok 4 PDS (Panel Data Science)
#
# FULL UPGRADE:
# 1. Structured Business Ideas Module below BioSync Radar
# 2. Default English UI + Research-Country Language Switcher (EN, ES, JA, ID)
# 3. Econometric OLS Regression Panel with Robust Standard Errors (sandwich/lmtest)
# 4. Beach Recommendations & Live-Trackable Location Points (TOPSIS Model + Leaflet)
# ==============================================================================

# Deteksi & Tambahkan path library user R jika belum terdaftar
user_lib <- file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", paste0(R.version$major, ".", substr(R.version$minor, 1, 1)))
if (dir.exists(user_lib) && !(user_lib %in% .libPaths())) {
  .libPaths(c(user_lib, .libPaths()))
}

library(DT)
library(plotly)
library(httr)
library(jsonlite)
library(leaflet)

# Safe optional loading for sandwich and lmtest
has_sandwich <- requireNamespace("sandwich", quietly = TRUE)
has_lmtest <- requireNamespace("lmtest", quietly = TRUE)
if (has_sandwich && has_lmtest) {
  library(sandwich)
  library(lmtest)
}

# ------------------------------------------------------------------------------
# 0. RESOLUSI & REGISTRASI ASET STATIS
# ------------------------------------------------------------------------------
# Portability: no machine-specific absolute path. Override with the
# SILVER_COAST_WWW_DIR environment variable when deploying from a custom layout.
www_dir <- Sys.getenv("SILVER_COAST_WWW_DIR", unset = "")
if (!nzchar(www_dir) || !dir.exists(www_dir)) {
  www_candidates <- unique(c(
    file.path(getwd(), "www"),
    file.path(getwd(), "..", "www"),
    "www"
  ))
  www_dir <- ""
  for (cand in www_candidates) {
    if (dir.exists(cand)) {
      www_dir <- normalizePath(cand, mustWork = FALSE)
      break
    }
  }
}
if (nzchar(www_dir) && dir.exists(www_dir)) {
  try(shiny::addResourcePath("www", normalizePath(www_dir)), silent = TRUE)
}

get_asset_data_uri <- function(filename) {
  candidates <- c(
    file.path("www", filename),
    file.path(getwd(), "www", filename)
  )
  if (nzchar(www_dir)) candidates <- c(candidates, file.path(www_dir, filename))
  candidates <- c(candidates, file.path(getwd(), filename), filename)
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
    b64_clean <- gsub("[\r\n]", "", b64)
    return(paste0("data:", mime, ";base64,", b64_clean))
  }
  return(filename)
}

img_logo_src      <- get_asset_data_uri("silver_coast_new_logo.png")
img_senior_src    <- get_asset_data_uri("senior_tourists.jpg")
img_main_bg_src   <- get_asset_data_uri("silver_coast_glass_tiles_hd.jpg")

# ------------------------------------------------------------------------------
# 1. MULTILINGUAL TRANSLATION DICTIONARY (EN, ES, JA, ID)
# ------------------------------------------------------------------------------
i18n_dict <- list(
  en = list(
    app_title = "THE SILVER COAST DASHBOARD",
    app_subtitle = "Econometric Panel Analysis & Bioclimatic Vulnerability Model for Senior Coastal Tourism (2014–2026)",
    tab_data = "01 · Data Panel",
    tab_viz = "02 · Visual Trends",
    tab_ols = "03 · OLS Regression",
    tab_bio = "04 · BioSync Radar & Ideas",
    tab_beaches = "05 · Beach Recs & Live Tracking",
    tab_aurawave = "06 · AuraWave Haptic Band",
    country_filter = "Destination Country Filter:",
    all_countries = "All Countries (All 4)",
    year_range = "Observation Year Range:",
    active_filter = "Active Filter:",
    reset_filter = "Reset Filter",
    search_placeholder = "Search country, year, or values...",
    export_csv = "Export CSV",
    copy_data = "Copy Data",
    access_data = "Access Source Spreadsheet",
    total_obs = "TOTAL PANEL OBSERVATIONS",
    avg_stay = "GLOBAL AVERAGE STAY",
    max_access = "PEAK ACCESSIBILITY SCORE",
    obs_unit = "Rows",
    days_unit = "Days",
    dist_stay = "Distribution of Length of Stay",
    dist_stay_sub = "Empirical histogram of senior tourist stay duration across coastal destinations.",
    trend_comp = "Comparative Trends (2014–2026)",
    trend_comp_sub = "Multi-country longitudinal comparison of coastal infrastructure and tourism.",
    select_metric = "Select Trend Variable:",
    corr_matrix = "Pearson Correlation Matrix Across Panel Variables",
    corr_matrix_sub = "Bivariate linear correlation strength among facilities, demographics, and stay length.",
    ols_title = "Econometric Panel OLS Regression Analysis",
    ols_sub = "Empirical estimation of coastal amenities on senior tourism outcomes with optional robust standard errors.",
    dep_var = "Select Dependent Variable (Y):",
    indep_var = "Select Independent Predictors (X):",
    apply_robust = "Apply White-Huber Heteroskedasticity-Consistent (HC1) Robust SE",
    robust_active = "HC1 Robust Standard Errors Active",
    standard_ols = "Standard OLS Covariance Active",
    reg_table_title = "Estimated Coefficients Table",
    fit_plot_title = "Model Fit: Predicted vs. Actual Values",
    diag_r2 = "COEFFICIENT OF DETERMINATION (R²)",
    diag_adj_r2 = "ADJUSTED R²",
    diag_f = "F-STATISTIC & P-VALUE",
    diag_rse = "RESIDUAL STD. ERROR",
    diag_n = "SAMPLE SIZE (N)",
    interpretation_title = "Econometric Interpretation & Diagnostic Notes",
    goal_seek_title = "Policy Simulation & Goal-Seek Optimizer",
    goal_seek_sub = "Explore scenario forecasts or optimize amenities for target stay duration.",
    target_10 = "🎯 Target 10 Days (Standard)",
    target_12 = "⭐ Target 12 Days (Premium)",
    target_14 = "🏆 Target 14 Days (World Class)",
    est_stay = "ESTIMATED STAY (Ŷ)",
    baseline_stay = "PANEL BASELINE MEAN",
    goal_predict_label = "PREDICTED STAY (Ŷ)",
    goal_delta_label = "GAIN VS BASELINE",
    goal_target_label = "TARGET STATUS",
    goal_forecast_sub = "Live forecast from the panel OLS coefficients",
    reset_defaults = "Reset Defaults",
    bio_params = "Coastal Microclimate & Senior Biometrics",
    bio_params_sub = "Adjust environmental exposure or choose 1-click climate presets.",
    temp_label = "Ambient Beach Temperature (°C):",
    humidity_label = "Relative Humidity (%):",
    uv_label = "Solar UV Radiation Index:",
    age_label = "Senior Tourist Age (Years):",
    benchmark_label = "Real Destination Benchmark:",
    preset_morning = "🌤️ Cool Morning",
    preset_heatwave = "☀️ Peak Heatwave",
    preset_evening = "🌊 Coastal Evening",
    radar_title = "Silver Thermal BioSync Radar™",
    radar_sub = "Multi-dimensional bioclimatic senior comfort index (0–100 scale).",
    directives_title = "Smart Policy & Safety Directives",
    directives_sub = "Automated municipal action directives based on live biothermal thresholds.",
    business_title = "Senior Coastal Business Ideas & Commercial Opportunities",
    business_sub = "Actionable commercial concepts addressing elderly vulnerability, microclimate gaps, and wellness demand.",
    filter_cat = "Filter by Opportunity Focus:",
    all_cat = "All Opportunity Sectors",
    cat_thermal = "Thermal & Microclimate Comfort",
    cat_mobility = "Mobility & Universal Access",
    cat_digital = "Digital Health & Biometric Safety",
    cat_wellness = "Coastal Wellness & Thalassotherapy",
    target_seg = "Target Segment:",
    val_prop = "Value Proposition:",
    op_tech = "Operational & Tech Angle:",
    rev_model = "Monetization Model:",
    feasibility = "Feasibility / Stage:",
    topsis_title = "Multi-Criteria TOPSIS Beach Ranking & Live Telemetry",
    topsis_sub = "Senior-friendly coastal destinations evaluated via normalized TOPSIS across 5 biophysical criteria.",
    live_stream = "Live Sensor Telemetry Simulation",
    poll_rate = "Polling Rate:",
    refresh_now = "Refresh Feed Now",
    last_sync = "Telemetry Last Sync:",
    track_beach = "Focus / Track Beach Point:",
    beach_status = "Real-Time Senior Safety Status:",
    air_temp = "Air Temp",
    heat_index = "Heat Index",
    wind_speed = "Wind Speed",
    wave_height = "Wave Height",
    uv_index = "UV Index",
    drones_active = "AI Drones in Flight",
    shade_occ = "Shade Occupancy",
    rank_badge = "TOPSIS Rank",
    overall_score = "TOPSIS Score",
    amenities = "Key Senior Amenities",
    cohort_title = "SENIOR COHORT",
    cohort_sub = "Active Elderly Cohort (Aged 65+)",
    aurawave_eyebrow = "PRODUCT SPOTLIGHT \u00b7 SMART HAPTIC BAND",
    aurawave_title = "Meet AuraWave Tecnology",
    aurawave_desc = "A smart haptic band that keeps senior travellers safe on the coast without needing to look at a screen. Body conditions and environmental hazards are translated into vibration patterns you can feel through the skin.",
    aurawave_f1 = "Hydration reminder driven by sweat sensors",
    aurawave_f2 = "Intense haptic alert when a rip current is detected",
    aurawave_f3 = "Biometric and UV monitoring synced over BLE",
    aurawave_specs = "BLE 5.3 \u00b7 24\u201328 h battery \u00b7 haptic response under 10 ms \u00b7 splash resistant",
    aurawave_steps_title = "How AuraWave works",
    aurawave_s1 = "Wear the band: close the Easy Latch clasp in one touch.",
    aurawave_s2 = "Let the sensors work locally on the skin; no screen needed.",
    aurawave_s3 = "Read the pattern: soft tap = hydration, double pulse = high UV, intense pulse = rip current.",
    aurawave_s4 = "Pair via BLE 5.3 to the dashboard and charge on the magnetic contacts.",
    aurawave_specs_title = "Key specifications",
    aurawave_gallery_title = "AuraWave Product Gallery",
    aurawave_gallery_hint = "A closer look at the design, details and real coastal use.",
    aw_cap_lifestyle = "COASTAL LIFESTYLE",
    aw_cap_design = "DESIGN & DETAIL",
    aw_cap_safety = "SAFETY IN MOTION",
    aurawave_cta = "Open AuraWave website",
    footer_text = "Kelompok 4 PDS. (2026). The Silver Coast: Econometric Panel Data Analysis & Bioclimatic Model of Senior Beach Tourism. Research Group."
  ),
  es = list(
    app_title = "THE SILVER COAST DASHBOARD",
    app_subtitle = "Análisis Econométrico de Datos de Panel y Modelo de Vulnerabilidad Bioclimática del Turismo Costero Sénior (2014–2026)",
    tab_data = "01 · Panel de Datos",
    tab_viz = "02 · Tendencias Visuales",
    tab_ols = "03 · Regresión MCO",
    tab_bio = "04 · Radar BioSync e Ideas",
    tab_beaches = "05 · Playas y Monitoreo en Vivo",
    tab_aurawave = "06 · AuraWave Banda Háptica",
    country_filter = "Filtrar País de Destino:",
    all_countries = "Todos los Países (4)",
    year_range = "Rango de Años de Observación:",
    active_filter = "Filtro Activo:",
    reset_filter = "Restablecer Filtro",
    search_placeholder = "Buscar país, año o valores...",
    export_csv = "Exportar CSV",
    copy_data = "Copiar Datos",
    access_data = "Acceder a la Hoja de Cálculo",
    total_obs = "OBSERVACIONES TOTALES DEL PANEL",
    avg_stay = "ESTANCIA MEDIA GLOBAL",
    max_access = "PUNTUACIÓN MÁXIMA DE ACCESIBILIDAD",
    obs_unit = "Filas",
    days_unit = "Días",
    dist_stay = "Distribución de la Duración de Estancia",
    dist_stay_sub = "Histograma empírico de la duración de estancia de turistas mayores en destinos costeros.",
    trend_comp = "Tendencias Comparativas (2014–2026)",
    trend_comp_sub = "Comparación longitudinal de infraestructura costera y turismo entre países.",
    select_metric = "Seleccionar Variable de Tendencia:",
    corr_matrix = "Matriz de Correlación de Pearson entre Variables de Panel",
    corr_matrix_sub = "Fuerza de correlación lineal bivariada entre servicios, demografía y duración de estancia.",
    ols_title = "Análisis Econométrico de Regresión MCO de Panel",
    ols_sub = "Estimación empírica de servicios costeros sobre turismo sénior con errores estándar robustos opcionales.",
    dep_var = "Seleccionar Variable Dependiente (Y):",
    indep_var = "Seleccionar Predictores Independientes (X):",
    apply_robust = "Aplicar Errores Estándar Robustos HC1 de White-Huber",
    robust_active = "Errores Estándar Robustos HC1 Activos",
    standard_ols = "Covarianza Estándar MCO Activa",
    reg_table_title = "Tabla de Coeficientes Estimados",
    fit_plot_title = "Ajuste del Modelo: Valores Predichos vs. Reales",
    diag_r2 = "COEFICIENTE DE DETERMINACIÓN (R²)",
    diag_adj_r2 = "R² AJUSTADO",
    diag_f = "ESTADÍSTICO F Y VALOR P",
    diag_rse = "ERROR ESTÁNDAR RESIDUAL",
    diag_n = "TAMAÑO DE LA MUESTRA (N)",
    interpretation_title = "Interpretación Econométrica y Notas de Diagnóstico",
    goal_seek_title = "Simulación de Políticas y Optimizador Goal-Seek",
    goal_seek_sub = "Explore pronósticos de escenarios u optimice instalaciones para alcanzar la duración deseada.",
    target_10 = "🎯 Objetivo 10 Días (Estándar)",
    target_12 = "⭐ Objetivo 12 Días (Destacado)",
    target_14 = "🏆 Objetivo 14 Días (Clase Mundial)",
    est_stay = "ESTANCIA ESTIMADA (Ŷ)",
    baseline_stay = "LÍNEA BASE DEL PANEL",
    goal_predict_label = "ESTANCIA PREDICHA (Ŷ)",
    goal_delta_label = "MEJORA VS LÍNEA BASE",
    goal_target_label = "ESTADO DEL OBJETIVO",
    goal_forecast_sub = "Pronóstico en vivo con los coeficientes MCO del panel",
    reset_defaults = "Valores por Defecto",
    bio_params = "Microclima Costero y Biometría Sénior",
    bio_params_sub = "Ajuste la exposición ambiental o elija preajustes climáticos rápidos.",
    temp_label = "Temperatura del Aire en Playa (°C):",
    humidity_label = "Humedad Relativa (%):",
    uv_label = "Índice de Radiación UV:",
    age_label = "Edad del Turista Sénior (Años):",
    benchmark_label = "Referencia de País Real:",
    preset_morning = "🌤️ Mañana Fresca",
    preset_heatwave = "☀️ Ola de Calor",
    preset_evening = "🌊 Tarde Costera",
    radar_title = "Silver Thermal BioSync Radar™",
    radar_sub = "Índice de confort bioclimático sénior multidimensional (escala 0–100).",
    directives_title = "Directivas Inteligentes de Política y Seguridad",
    directives_sub = "Directivas automatizadas de mitigación municipal según umbrales biotérmicos.",
    business_title = "Ideas de Negocio Costeras para el Segmento Sénior",
    business_sub = "Oportunidades comerciales viables para resolver brechas microclimáticas y bienestar de personas mayores.",
    filter_cat = "Filtrar por Enfoque de Oportunidad:",
    all_cat = "Todas las Oportunidades",
    cat_thermal = "Confort Térmico y Microclima",
    cat_mobility = "Movilidad y Acceso Universal",
    cat_digital = "Salud Digital y Seguridad Biométrica",
    cat_wellness = "Bienestar Costero y Talasoterapia",
    target_seg = "Segmento Objetivo:",
    val_prop = "Propuesta de Valor:",
    op_tech = "Ángulo Operativo y Tecnológico:",
    rev_model = "Modelo de Monetización:",
    feasibility = "Viabilidad / Estado:",
    topsis_title = "Clasificación de Playas TOPSIS y Telemetría en Vivo",
    topsis_sub = "Destinos costeros amigables con adultos mayores evaluados con el modelo multicriterio TOPSIS.",
    live_stream = "Simulación de Telemetría de Sensores en Vivo",
    poll_rate = "Intervalo de Actualización:",
    refresh_now = "Actualizar Telemetría",
    last_sync = "Última Sincronización:",
    track_beach = "Enfocar / Rastrear Playa:",
    beach_status = "Estado de Seguridad Sénior en Tiempo Real:",
    air_temp = "Temp Aire",
    heat_index = "Sensación Térmica",
    wind_speed = "Viento",
    wave_height = "Oleaje",
    uv_index = "Índice UV",
    drones_active = "Drones IA en Vuelo",
    shade_occ = "Ocupación de Sombras",
    rank_badge = "Rango TOPSIS",
    overall_score = "Puntuación TOPSIS",
    amenities = "Servicios Sénior Destacados",
    cohort_title = "COHORTE SÉNIOR",
    cohort_sub = "Adultos Mayores Activos (65+ Años)",
    aurawave_eyebrow = "PRODUCTO DESTACADO · BANDA HÁPTICA INTELIGENTE",
    aurawave_title = "Conoce AuraWave Tecnology",
    aurawave_desc = "Una banda háptica inteligente que protege a los viajeros mayores en la costa sin mirar la pantalla. Convierte el estado del cuerpo y los peligros del entorno en patrones de vibración que se sienten en la piel.",
    aurawave_f1 = "Recordatorio de hidratación mediante sensores de sudor",
    aurawave_f2 = "Alerta intensa ante corrientes de resaca",
    aurawave_f3 = "Monitorización biométrica y UV vía BLE",
    aurawave_specs = "BLE 5.3 · batería de 24–28 h · respuesta háptica inferior a 10 ms · resistente a salpicaduras",
    aurawave_steps_title = "Cómo se usa AuraWave",
    aurawave_s1 = "Coloque la banda: cierre el broche Easy Latch con un solo toque.",
    aurawave_s2 = "Deje que los sensores trabajen localmente sobre la piel; no mire la pantalla.",
    aurawave_s3 = "Lea el patrón: toque suave = hidratación, doble pulso = UV alto, pulso intenso = corriente de resaca.",
    aurawave_s4 = "Vincule por BLE 5.3 con el panel y cargue en los contactos magnéticos.",
    aurawave_specs_title = "Especificaciones clave",
    aurawave_gallery_title = "Galería del producto AuraWave",
    aurawave_gallery_hint = "Un vistazo más de cerca al diseño, los detalles y el uso costero real.",
    aw_cap_lifestyle = "ESTILO DE VIDA COSTERO",
    aw_cap_design = "DISEÑO Y DETALLE",
    aw_cap_safety = "SEGURIDAD EN MOVIMIENTO",
    aurawave_cta = "Abrir sitio web de AuraWave",
    footer_text = "Kelompok 4 PDS. (2026). The Silver Coast: Análisis de Datos de Panel y Modelo Bioclimático del Turismo de Playa Sénior."
  ),
  ja = list(
    app_title = "THE SILVER COAST DASHBOARD",
    app_subtitle = "シニア沿岸観光の計量経済パネル分析および生気候脆弱性モデル（2014年〜2026年）",
    tab_data = "01 · データパネル",
    tab_viz = "02 · トレンド可視化",
    tab_ols = "03 · OLS回帰分析",
    tab_bio = "04 · BioSyncレーダー & 事業構想",
    tab_beaches = "05 · ビーチ推薦 & リアルタイム追跡",
    tab_aurawave = "06 · AuraWave 触覚バンド",
    country_filter = "目的地国の選択:",
    all_countries = "全対象国（4カ国）",
    year_range = "観測年範囲:",
    active_filter = "適用中のフィルター:",
    reset_filter = "リセット",
    search_placeholder = "国名、年、数値を検索...",
    export_csv = "CSV出力",
    copy_data = "データコピー",
    access_data = "元データのスプレッドシートを開く",
    total_obs = "パネル総観測数",
    avg_stay = "世界平均滞在日数",
    max_access = "最高アクセシビリティ評価",
    obs_unit = "件",
    days_unit = "日",
    dist_stay = "滞在日数の分布（ヒストグラム）",
    dist_stay_sub = "沿岸リゾートにおける高齢観光客の滞在日数に関する実証的ヒストグラム。",
    trend_comp = "比較長期トレンド（2014年〜2026年）",
    trend_comp_sub = "4カ国間の沿岸インフラおよび観光動向の時系列比較分析。",
    select_metric = "表示指標の選択:",
    corr_matrix = "パネル変数間のピアソン相関行列",
    corr_matrix_sub = "施設設備、高齢者人口構成比、滞在日数間の線形相関の強さ。",
    ols_title = "計量経済パネルOLS回帰分析",
    ols_sub = "ロバスト標準誤差（sandwich/lmtest）に対応した沿岸観光施設効果の推計。",
    dep_var = "従属変数（Y）の選択:",
    indep_var = "独立変数・説明変数（X）の選択:",
    apply_robust = "White-Huber不均一分散頑健標準誤差（HC1）を適用",
    robust_active = "HC1ロバスト標準誤差 適用中",
    standard_ols = "通常最小二乗法 共分散 適用中",
    reg_table_title = "推計回帰係数一覧表",
    fit_plot_title = "モデル適合度: 予測値 vs 実績値",
    diag_r2 = "決定係数（R²）",
    diag_adj_r2 = "自由度調整済 R²",
    diag_f = "F統計量およびp値",
    diag_rse = "残差標準誤差",
    diag_n = "標本サイズ（N）",
    interpretation_title = "計量経済学的解釈および診断ノート",
    goal_seek_title = "政策シミュレーション & ゴールシーク最適化",
    goal_seek_sub = "目標滞在日数を達成するための設備投資最適配分を自動逆算。",
    target_10 = "🎯 目標10日（標準プラン）",
    target_12 = "⭐ 目標12日（プレミアム）",
    target_14 = "🏆 目標14日（ワールドクラス）",
    est_stay = "予測滞在日数（Ŷ）",
    baseline_stay = "パネル基準平均値",
    goal_predict_label = "予測滞在日数（Ŷ）",
    goal_delta_label = "基準値からの改善",
    goal_target_label = "目標到達状況",
    goal_forecast_sub = "パネルOLS係数によるリアルタイム予測",
    reset_defaults = "デフォルト復帰",
    bio_params = "沿岸微気候およびシニア生体指標",
    bio_params_sub = "気象環境スライダーの調整または即時シナリオプリセットの選択。",
    temp_label = "海浜気温（°C）:",
    humidity_label = "相対湿度（%）:",
    uv_label = "紫外線（UV）インデックス:",
    age_label = "観光客の年齢（歳）:",
    benchmark_label = "現実国ベンチマーク比較:",
    preset_morning = "🌤️ 涼しい朝",
    preset_heatwave = "☀️ 猛暑ピーク",
    preset_evening = "🌊 夕暮れ海岸",
    radar_title = "Silver Thermal BioSync Radar™",
    radar_sub = "シニア生気候快適度4領域の動的レーダー分析（0〜100点）。",
    directives_title = "スマート政策および安全指令",
    directives_sub = "生体熱ストレス閾値に基づく自動自治体対応ガイドライン。",
    business_title = "シニア向け沿岸・気候ビジネス創出構想",
    business_sub = "微気候課題、高齢者ニーズ、アクセシビリティ格差を解決する商業化モデル。",
    filter_cat = "事業分野で絞り込み:",
    all_cat = "全事業分野",
    cat_thermal = "温熱・微気候快適性",
    cat_mobility = "モビリティ＆ユニバーサルアクセス",
    cat_digital = "デジタルヘルス＆生体安全管理",
    cat_wellness = "海洋ウェルネス＆タラソテラピー",
    target_seg = "ターゲット層:",
    val_prop = "提供価値（Value Proposition）:",
    op_tech = "運用および技術要素:",
    rev_model = "収益化モデル:",
    feasibility = "実現可能性 / 開発段階:",
    topsis_title = "多基準TOPSIS法によるビーチ推薦およびリアルタイム追跡",
    topsis_sub = "5つの生物気候・施設基準に基づく正規化TOPSISによるシニア適合度ランキング。",
    live_stream = "IoTセンサー追跡シミュレーション",
    poll_rate = "更新間隔:",
    refresh_now = "データ即時更新",
    last_sync = "最終同期時刻:",
    track_beach = "追跡対象ビーチを選択:",
    beach_status = "リアルタイムシニア安全ステータス:",
    air_temp = "気温",
    heat_index = "体感温度",
    wind_speed = "風速",
    wave_height = "波高",
    uv_index = "UV指数",
    drones_active = "巡回中AIドローン",
    shade_occ = "日除け利用率",
    rank_badge = "TOPSIS順位",
    overall_score = "TOPSISスコア",
    amenities = "シニア向け主要設備",
    cohort_title = "シニアコホート",
    cohort_sub = "活動的シニア層（65歳以上）",
    aurawave_eyebrow = "製品スポットライト · スマート触覚バンド",
    aurawave_title = "AuraWave Tecnology をご紹介",
    aurawave_desc = "画面を見ずに高齢の海岸利用者を守るスマート触覚バンド。体内状態や環境の危険を、肌で感じられる振動パターンに変換します。",
    aurawave_f1 = "汗センサーによる水分補給リマインダー",
    aurawave_f2 = "離岸流を検知した際の強い警告",
    aurawave_f3 = "BLE経由の生体情報・UVモニタリング",
    aurawave_specs = "BLE 5.3 · 24〜28時間駆動 · 10 ms未満の触覚応答 · 水しぶき耐性",
    aurawave_steps_title = "AuraWave の使い方",
    aurawave_s1 = "バンドを装着：Easy Latch 留め金をワンタッチで閉じます。",
    aurawave_s2 = "センサーは肌に密着してローカル処理するため、画面を見る必要はありません。",
    aurawave_s3 = "振動パターンを読み取る：弱い1回=水分補給、2回=UV高、連続強振動=離岸流。",
    aurawave_s4 = "BLE 5.3 でダッシュボードとペアリングし、マグネット接点で充電します。",
    aurawave_specs_title = "主な仕様",
    aurawave_gallery_title = "AuraWave 製品ギャラリー",
    aurawave_gallery_hint = "デザイン、細部、実際の沿岸での使用を間近にご覧ください。",
    aw_cap_lifestyle = "沿岸ライフスタイル",
    aw_cap_design = "デザインと詳細",
    aw_cap_safety = "動き続ける安全",
    aurawave_cta = "AuraWave ウェブサイトを開く",
    footer_text = "Kelompok 4 PDS. (2026). The Silver Coast: シニア海浜観光のパネルデータ分析および生気候モデル。"
  ),
  id = list(
    app_title = "THE SILVER COAST DASHBOARD",
    app_subtitle = "Analisis Panel Ekonometrika & Model Kerentanan Bioklimatik untuk Pariwisata Pantai Lansia (2014–2026)",
    tab_data = "01 · Panel Data",
    tab_viz = "02 · Tren Visual",
    tab_ols = "03 · Regresi OLS",
    tab_bio = "04 · Radar BioSync & Ide",
    tab_beaches = "05 · Rekomendasi & Lacak Pantai",
    tab_aurawave = "06 · Gelang Haptik AuraWave",
    country_filter = "Filter Negara Tujuan:",
    all_countries = "Semua Negara (Ke-4)",
    year_range = "Rentang Tahun Pengamatan:",
    active_filter = "Filter Aktif:",
    reset_filter = "Atur Ulang Filter",
    search_placeholder = "Cari negara, tahun, atau nilai...",
    export_csv = "Ekspor CSV",
    copy_data = "Salin Data",
    access_data = "Akses Data Spreadsheet",
    total_obs = "TOTAL OBSERVASI PANEL",
    avg_stay = "RATA-RATA MASA MENGINAP GLOBAL",
    max_access = "SKOR AKSESIBILITAS TERTINGGI",
    obs_unit = "Baris",
    days_unit = "Hari",
    dist_stay = "Distribusi Lama Masa Menginap",
    dist_stay_sub = "Histogram empiris durasi menginap wisatawan lansia di berbagai destinasi pantai.",
    trend_comp = "Tren Perbandingan (2014–2026)",
    trend_comp_sub = "Perbandingan longitudinal antarnegara mengenai infrastruktur pantai dan pariwisata.",
    select_metric = "Pilih Variabel Tren:",
    corr_matrix = "Matriks Korelasi Pearson Antar Variabel Panel",
    corr_matrix_sub = "Kekuatan korelasi linier bivariat antara fasilitas, demografi, dan lama menginap.",
    ols_title = "Analisis Regresi OLS Panel Ekonometrika",
    ols_sub = "Estimasi empiris pengaruh fasilitas pantai terhadap hasil pariwisata lansia dengan opsi eror standar robust.",
    dep_var = "Pilih Variabel Dependen (Y):",
    indep_var = "Pilih Prediktor Independen (X):",
    apply_robust = "Terapkan Eror Standar Robust HC1 White-Huber (Konsisten Heteroskedastisitas)",
    robust_active = "Eror Standar Robust HC1 Aktif",
    standard_ols = "Kovarians OLS Standar Aktif",
    reg_table_title = "Tabel Koefisien Estimasi",
    fit_plot_title = "Kecocokan Model: Nilai Prediksi vs. Aktual",
    diag_r2 = "KOEFISIEN DETERMINASI (R²)",
    diag_adj_r2 = "R² TERSESUAIKAN",
    diag_f = "STATISTIK F & NILAI-P",
    diag_rse = "EROR STANDAR RESIDUAL",
    diag_n = "UKURAN SAMPEL (N)",
    interpretation_title = "Interpretasi Ekonometrika & Catatan Diagnostik",
    goal_seek_title = "Simulasi Kebijakan & Optimasi Goal-Seek",
    goal_seek_sub = "Jelajahi proyeksi skenario atau optimasi fasilitas untuk mencapai target lama menginap.",
    target_10 = "🎯 Target 10 Hari (Standar)",
    target_12 = "⭐ Target 12 Hari (Premium)",
    target_14 = "🏆 Target 14 Hari (Kelas Dunia)",
    est_stay = "ESTIMASI MASA MENGINAP (Ŷ)",
    baseline_stay = "RATA-RATA DASAR PANEL",
    goal_predict_label = "PERKIRAAN MASA MENGINAP (Ŷ)",
    goal_delta_label = "KENAIKAN VS DASAR",
    goal_target_label = "STATUS TARGET",
    goal_forecast_sub = "Prediksi langsung dari koefisien OLS panel",
    reset_defaults = "Atur Ulang ke Awal",
    bio_params = "Mikro Iklim Pantai & Biometrik Lansia",
    bio_params_sub = "Sesuaikan paparan lingkungan atau pilih preset iklim sekali klik.",
    temp_label = "Suhu Udara Pantai (°C):",
    humidity_label = "Kelembapan Relatif (%):",
    uv_label = "Indeks Radiasi UV Matahari:",
    age_label = "Usia Wisatawan Lansia (Tahun):",
    benchmark_label = "Patokan Destinasi Nyata:",
    preset_morning = "🌤️ Pagi Sejuk",
    preset_heatwave = "☀️ Puncak Gelombang Panas",
    preset_evening = "🌊 Sore di Pantai",
    radar_title = "Silver Thermal BioSync Radar™",
    radar_sub = "Indeks kenyamanan bioklimatik lansia multidimensi (skala 0–100).",
    directives_title = "Arahan Kebijakan & Keselamatan Cerdas",
    directives_sub = "Arahan tindakan kotamadya otomatis berdasarkan ambang batas biothermal langsung.",
    business_title = "Ide Bisnis Pantai Lansia & Peluang Komersial",
    business_sub = "Konsep komersial yang dapat ditindaklanjuti untuk mengatasi kerentanan lansia, kesenjangan mikro iklim, dan permintaan kesehatan.",
    filter_cat = "Filter berdasarkan Fokus Peluang:",
    all_cat = "Semua Sektor Peluang",
    cat_thermal = "Kenyamanan Termal & Mikro Iklim",
    cat_mobility = "Mobilitas & Akses Universal",
    cat_digital = "Kesehatan Digital & Keselamatan Biometrik",
    cat_wellness = "Kesehatan Pantai & Talasoterapi",
    target_seg = "Segmen Sasaran:",
    val_prop = "Proposisi Nilai:",
    op_tech = "Sudut Operasional & Teknologi:",
    rev_model = "Model Monetisasi:",
    feasibility = "Kelayakan / Tahap:",
    topsis_title = "Peringkat Pantai TOPSIS Multikriteria & Telemetri Langsung",
    topsis_sub = "Destinasi pantai ramah lansia dievaluasi menggunakan TOPSIS ternormalisasi atas 5 kriteria biofisik.",
    live_stream = "Simulasi Telemetri Sensor Langsung",
    poll_rate = "Laju Polling:",
    refresh_now = "Segarkan Data Sekarang",
    last_sync = "Sinkronisasi Telemetri Terakhir:",
    track_beach = "Fokus / Lacak Titik Pantai:",
    beach_status = "Status Keselamatan Lansia Waktu Nyata:",
    air_temp = "Suhu Udara",
    heat_index = "Indeks Panas",
    wind_speed = "Kecepatan Angin",
    wave_height = "Tinggi Gelombang",
    uv_index = "Indeks UV",
    drones_active = "Drone AI Terbang",
    shade_occ = "Okupansi Tempat Teduh",
    rank_badge = "Peringkat TOPSIS",
    overall_score = "Skor TOPSIS",
    amenities = "Fasilitas Utama Lansia",
    cohort_title = "KOHORT LANSIA",
    cohort_sub = "Kelompok Lansia Aktif (Usia 65+)",
    aurawave_eyebrow = "SOROTAN PRODUK · GELANG HAPTIK CERDAS",
    aurawave_title = "Kenalan dengan Teknologi AuraWave",
    aurawave_desc = "Gelang haptic cerdas yang menjaga keselamatan wisatawan lansia di pantai tanpa perlu menatap layar. Kondisi tubuh dan bahaya lingkungan diterjemahkan menjadi pola getaran yang dapat dirasakan melalui kulit.",
    aurawave_f1 = "Pengingat hidrasi berbasis sensor keringat",
    aurawave_f2 = "Peringatan haptic intensif saat arus rip terdeteksi",
    aurawave_f3 = "Pemantauan biometrik dan UV tersinkron via BLE",
    aurawave_specs = "BLE 5.3 \u00b7 baterai 24\u201328 jam \u00b7 respons haptic di bawah 10 ms \u00b7 tahan percikan air",
    aurawave_steps_title = "Cara kerja AuraWave",
    aurawave_s1 = "Kenakan gelang: tutup kancing Easy Latch dengan satu sentuhan.",
    aurawave_s2 = "Biarkan sensor bekerja langsung di kulit; tidak perlu melihat layar.",
    aurawave_s3 = "Baca polanya: ketukan lembut = hidrasi, denyut ganda = UV tinggi, denyut kuat = arus rip.",
    aurawave_s4 = "Pasangkan lewat BLE 5.3 ke dasbor dan isi daya pada kontak magnetik.",
    aurawave_specs_title = "Spesifikasi utama",
    aurawave_gallery_title = "Galeri Produk AuraWave",
    aurawave_gallery_hint = "Lihat lebih dekat desain, detail, dan penggunaan nyata di pantai.",
    aw_cap_lifestyle = "GAYA HIDUP PANTAI",
    aw_cap_design = "DESAIN & DETAIL",
    aw_cap_safety = "KEAMANAN DALAM GERAK",
    aurawave_cta = "Buka situs web AuraWave",
    footer_text = "Kelompok 4 PDS. (2026). The Silver Coast: Analisis Data Panel Ekonometrika & Model Bioklimatik Pariwisata Pantai Lansia. Kelompok Penelitian."
  )
)

# Additional keys introduced by the data-status / dynamic-analysis upgrade.
# Kept in one place so all four languages stay in sync.
extra_i18n <- list(
  en = list(
    data_source_live = "Supabase Live",
    data_source_fallback = "Offline Fallback",
    observation_count = "N = %s Obs",
    panel_title_fmt = "%s Panel Observations (%s Countries × %s Years, %s–%s)",
    ols_fit_fmt = "The specified econometric regression model explains %s%% of the variance in %s across %s observations.",
    ols_sig_pos = "Positive and statistically significant association with %s.",
    ols_sig_neg = "Negative and statistically significant association with %s.",
    ols_no_sig = "No regressor reaches the 5% significance threshold in the current specification.",
    ols_robust_note = "Robust HC1 standard errors are active.",
    ols_classic_note = "Classical standard errors are in use.",
    ols_gof_label = "Model Goodness of Fit: ",
    ols_sig_label = "Significance: ",
    ols_inf_label = "Inference Mode: ",
    goal_solved_fmt = "Goal-Seek solved for %s days: shade %s, lifeguards %s, accessibility %s.",
    goal_unreachable_fmt = "Target %s days is outside the feasible slider range; closest feasible scenario shown.",
    goal_scenario_note = "Manual scenario forecast. Press a target button to solve inversely."
  ),
  es = list(
    data_source_live = "Supabase en vivo",
    data_source_fallback = "Respaldo sin conexión",
    observation_count = "N = %s Obs",
    panel_title_fmt = "%s observaciones de panel (%s países × %s años, %s–%s)",
    ols_fit_fmt = "El modelo econométrico especificado explica el %s%% de la varianza de %s en %s observaciones.",
    ols_sig_pos = "Asociación positiva y estadísticamente significativa con %s.",
    ols_sig_neg = "Asociación negativa y estadísticamente significativa con %s.",
    ols_no_sig = "Ningún regresor alcanza el umbral de significancia del 5% en la especificación actual.",
    ols_robust_note = "Se aplican errores estándar robustos HC1.",
    ols_classic_note = "Se utilizan errores estándar clásicos.",
    ols_gof_label = "Bondad de ajuste del modelo: ",
    ols_sig_label = "Significancia: ",
    ols_inf_label = "Modo de inferencia: ",
    goal_solved_fmt = "Goal-Seek resolvió %s días: sombra %s, salvavidas %s, accesibilidad %s.",
    goal_unreachable_fmt = "La meta de %s días está fuera del rango posible; se muestra el escenario más cercano.",
    goal_scenario_note = "Pronóstico de escenario manual. Pulse un botón de objetivo para resolver inversamente."
  ),
  ja = list(
    data_source_live = "Supabase ライブ",
    data_source_fallback = "オフライン代替データ",
    observation_count = "N = %s 件",
    panel_title_fmt = "%s 件のパネル観測（%sカ国 × %s年、%s–%s）",
    ols_fit_fmt = "推定モデルは %s 件の観測における %s の分散の %s%% を説明しています。",
    ols_sig_pos = "%s との正の有意な関連が示されました。",
    ols_sig_neg = "%s との負の有意な関連が示されました。",
    ols_no_sig = "現在の指定では 5% 有意水準に達する説明変数はありません。",
    ols_robust_note = "ロバスト標準誤差（HC1）を適用中です。",
    ols_classic_note = "通常の標準誤差を使用しています。",
    ols_gof_label = "モデルの適合度: ",
    ols_sig_label = "有意性: ",
    ols_inf_label = "推論モード: ",
    goal_solved_fmt = "目標 %s 日を逆算：日よけ %s、ライフガード %s、アクセシビリティ %s。",
    goal_unreachable_fmt = "目標 %s 日は調整範囲外のため、最も近い実現可能シナリオを表示しています。",
    goal_scenario_note = "手動シナリオ予測です。目標ボタンで逆算できます。"
  ),
  id = list(
    data_source_live = "Supabase Langsung",
    data_source_fallback = "Cadangan Offline",
    observation_count = "N = %s Obs",
    panel_title_fmt = "%s Observasi Panel (%s Negara × %s Tahun, %s–%s)",
    ols_fit_fmt = "Model ekonometrika menjelaskan %s%% varians %s dari %s observasi.",
    ols_sig_pos = "Hubungan positif dan signifikan secara statistik dengan %s.",
    ols_sig_neg = "Hubungan negatif dan signifikan secara statistik dengan %s.",
    ols_no_sig = "Tidak ada peubah bebas yang mencapai ambang signifikansi 5% pada spesifikasi saat ini.",
    ols_robust_note = "Eror standar robust HC1 sedang digunakan.",
    ols_classic_note = "Eror standar klasik sedang digunakan.",
    ols_gof_label = "Kebaikan Model: ",
    ols_sig_label = "Signifikansi: ",
    ols_inf_label = "Mode Inferensi: ",
    goal_solved_fmt = "Goal-Seek menyelesaikan target %s hari: naungan %s, penjaga pantai %s, aksesibilitas %s.",
    goal_unreachable_fmt = "Target %s hari di luar rentang slider; skenario terdekat yang memungkinkan ditampilkan.",
    goal_scenario_note = "Proyeksi skenario manual. Tekan tombol target untuk menghitung secara invers."
  )
)
for (extra_lang in names(extra_i18n)) {
  i18n_dict[[extra_lang]] <- c(i18n_dict[[extra_lang]], extra_i18n[[extra_lang]])
}

tr <- function(key, lang = "en") {
  if (is.null(lang) || !(lang %in% names(i18n_dict))) lang <- "en"
  val <- i18n_dict[[lang]][[key]]
  if (is.null(val)) {
    val <- i18n_dict[["en"]][[key]]
    if (is.null(val)) val <- key
  }
  return(val)
}

# ------------------------------------------------------------------------------
# 2. DATABASE SUPABASE & FALLBACK PANEL DATA (52 OBS, 4 COUNTRIES x 13 YEARS)
# ------------------------------------------------------------------------------
fallback_with_status <- function() {
  df <- get_fallback_data()
  attr(df, "data_source") <- "fallback"
  df
}

get_supabase_data <- function() {
  url_supabase <- "https://uulxspjtjvqbvatbvzbf.supabase.co/rest/v1/silver_coast_data?select=*"
  # Credentials are injected at runtime via the SUPABASE_KEY environment variable.
  # On shinyapps.io this is supplied by the bundled .Renviron file.
  # Never embed a service-role key in source code.
  apikey <- Sys.getenv("SUPABASE_KEY", unset = "")
  if (!nzchar(apikey)) {
    return(fallback_with_status())
  }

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
      required_cols <- c(
        "year", "country_name", "country_code",
        "international_tourist_arrivals", "population_65_pct",
        "length_of_stay_days", "smart_shade_density",
        "ai_lifeguard_count", "coastal_accessibility_score"
      )
      if (is.data.frame(df) && nrow(df) > 0 && all(required_cols %in% names(df))) {
        df$year <- as.numeric(df$year)
        df$international_tourist_arrivals <- as.numeric(df$international_tourist_arrivals)
        df$population_65_pct <- as.numeric(df$population_65_pct)
        df$length_of_stay_days <- as.numeric(df$length_of_stay_days)
        df$smart_shade_density <- as.numeric(df$smart_shade_density)
        df$ai_lifeguard_count <- as.numeric(df$ai_lifeguard_count)
        df$coastal_accessibility_score <- as.numeric(df$coastal_accessibility_score)
        if (!("senior_arrivals" %in% names(df))) {
          df$senior_arrivals <- round(df$international_tourist_arrivals * (df$population_65_pct / 100))
        } else {
          df$senior_arrivals <- as.numeric(df$senior_arrivals)
        }
        attr(df, "data_source") <- "supabase"
        return(df)
      }
    }
    fallback_with_status()
  }, error = function(e) {
    fallback_with_status()
  })
}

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
  aus$senior_arrivals <- round(aus$international_tourist_arrivals * (aus$population_65_pct / 100))
  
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
  cri$senior_arrivals <- round(cri$international_tourist_arrivals * (cri$population_65_pct / 100))
  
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
  jpn$senior_arrivals <- round(jpn$international_tourist_arrivals * (jpn$population_65_pct / 100))
  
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
  esp$senior_arrivals <- round(esp$international_tourist_arrivals * (esp$population_65_pct / 100))
  
  rbind(aus, cri, jpn, esp)
}

# ------------------------------------------------------------------------------
# 3. BEACH DATABASE & MULTI-CRITERIA TOPSIS PREDICTIVE SCORING MODEL
# ------------------------------------------------------------------------------
beaches_db <- data.frame(
  id = 1:20,
  beach_name = c(
    "Bondi Beach", "Manly Beach", "Burleigh Heads", "Cottesloe Beach", "Noosa Main Beach",
    "Playa Manuel Antonio", "Playa Conchal", "Playa Hermosa", "Playa Tamarindo", "Playa Samara",
    "Shirahama Beach", "Yuigahama Beach", "Yonaha Maehama Beach", "Zushi Beach", "Kaike Onsen Beach",
    "Playa de la Malvarrosa", "Playa de San Juan", "Playa de Las Canteras", "Playa de La Concha", "Playa de Palma"
  ),
  country_name = c(
    rep("Australia", 5),
    rep("Costa Rica", 5),
    rep("Japan", 5),
    rep("Spain", 5)
  ),
  country_code = c(
    rep("AUS", 5),
    rep("CRI", 5),
    rep("JPN", 5),
    rep("ESP", 5)
  ),
  region = c(
    "Sydney, NSW", "Sydney, NSW", "Gold Coast, QLD", "Perth, WA", "Sunshine Coast, QLD",
    "Puntarenas", "Guanacaste", "Guanacaste", "Guanacaste", "Guanacaste",
    "Wakayama", "Kamakura, Kanagawa", "Miyakojima, Okinawa", "Kanagawa", "Tottori",
    "Valencia", "Alicante", "Gran Canaria", "San Sebastián", "Mallorca"
  ),
  lat = c(
    -33.8915, -33.7990, -28.0898, -31.9944, -26.3860,
    9.3900, 10.3990, 10.5820, 10.2990, 9.8800,
    33.6820, 35.3090, 24.7330, 35.2950, 35.4570,
    39.4790, 38.3680, 28.1380, 43.3180, 39.5250
  ),
  lng = c(
    151.2767, 151.2882, 153.4560, 115.7511, 153.0880,
    -84.1400, -85.8150, -85.6790, -85.8410, -85.5280,
    135.3440, 139.5440, 125.2630, 139.5750, 133.3600,
    -0.3230, -0.4190, -15.4380, -1.9890, 2.7380
  ),
  accessibility_score = c(9.4, 9.1, 8.8, 8.9, 9.2, 7.8, 7.4, 8.2, 7.9, 8.1, 9.7, 9.5, 8.9, 9.6, 9.4, 9.6, 9.3, 9.8, 9.5, 9.2),
  thermal_comfort_pet = c(86, 88, 84, 82, 90, 80, 85, 88, 79, 83, 89, 87, 92, 88, 91, 94, 95, 96, 90, 93),
  ai_lifeguard_density = c(92, 90, 85, 80, 88, 65, 60, 72, 68, 70, 98, 96, 91, 95, 94, 91, 89, 94, 92, 90),
  smart_shade_coverage = c(88, 85, 80, 84, 89, 70, 75, 78, 72, 76, 95, 94, 88, 93, 92, 93, 91, 96, 90, 92),
  wave_tranquility = c(72, 76, 78, 80, 88, 86, 90, 84, 75, 88, 88, 85, 95, 89, 87, 90, 92, 94, 91, 93),
  amenities_summary = c(
    "Flat paved promenade, Mobi-Mat wheelchair ocean access, continuous AI radar.",
    "Ferry-accessible, shaded pine grove boardwalk, automated vital check kiosks.",
    "Gentle ocean inlet, shaded pavilion clusters, accessible boardwalk.",
    "Tiered grass terraces, wheelchair beach ramps, shaded pavilion seats.",
    "Calm north-facing bay, extensive boardwalk, zero-barrier surf lifesaving.",
    "National park canopy shade, wildlife trail, assisted amphibious buggy.",
    "Crushed shell gentle shore, low current bay, private shaded cabanas.",
    "Calm volcanic sand cove, beachfront medical response post, palm shade.",
    "Estuary protected zone, senior surf-therapy school, shaded cafes.",
    "Horseshoe coral reef barrier, gentle swash, shaded eco-resort access.",
    "Pure quartz sand, extensive misting boardwalk, AI drone marine rescue.",
    "Historical flat shore, continuous tactile paving, cooling rest zones.",
    "Ultra-calm turquoise waters, zero-drop sand entry, shaded luxury pods.",
    "Sheltered windward bay, elderly sailing therapy, beachfront clinic.",
    "Hot spring coastal wellness, mineral footbaths on sand, universal ramps.",
    "Wide flat promenade, tactile boardwalk, tactile access, shaded gazebos.",
    "7 km flat coast, accessible tram terminal, shaded senior fitness stations.",
    "Natural offshore reef barrier, barrier-free urban beach, 24/7 AI coverage.",
    "Enclosed shell-shaped bay, extremely calm water, heated public footbaths.",
    "Pine shaded promenade, dedicated senior swimming lanes, accessible showers."
  ),
  stringsAsFactors = FALSE
)

# TOPSIS Multi-Criteria Decision Engine
calc_topsis_rankings <- function(df, weights = c(0.25, 0.25, 0.20, 0.15, 0.15)) {
  crit_mat <- as.matrix(df[, c("accessibility_score", "thermal_comfort_pet", "ai_lifeguard_density", "smart_shade_coverage", "wave_tranquility")])
  # 1. Normalization
  norm_denom <- sqrt(colSums(crit_mat^2))
  norm_mat <- sweep(crit_mat, 2, norm_denom, "/")
  # 2. Weighted Matrix
  w_mat <- sweep(norm_mat, 2, weights, "*")
  # 3. Ideal Best & Worst Solutions
  ideal_best <- apply(w_mat, 2, max)
  ideal_worst <- apply(w_mat, 2, min)
  # 4. Euclidean Separations
  d_best <- sqrt(rowSums(sweep(w_mat, 2, ideal_best, "-")^2))
  d_worst <- sqrt(rowSums(sweep(w_mat, 2, ideal_worst, "-")^2))
  # 5. Relative Closeness Score (0 - 100)
  closeness <- round(100 * d_worst / (d_best + d_worst), 1)
  df$topsis_score <- closeness
  df$rank <- rank(-closeness, ties.method = "min")
  df[order(df$rank), ]
}

beaches_ranked <- calc_topsis_rankings(beaches_db)

# Robust resolver for selected beach input (handles ID, rank, beach name, or string label)
get_selected_beach <- function(sel) {
  if (is.null(sel) || length(sel) == 0 || is.na(sel) || sel == "") {
    return(beaches_ranked[1, ])
  }
  num_id <- suppressWarnings(as.numeric(sel))
  if (!is.na(num_id)) {
    match_row <- beaches_ranked[beaches_ranked$id == num_id, ]
    if (nrow(match_row) > 0) return(match_row[1, ])
    match_rank <- beaches_ranked[beaches_ranked$rank == num_id, ]
    if (nrow(match_rank) > 0) return(match_rank[1, ])
  }
  rank_num <- suppressWarnings(as.numeric(sub("^#([0-9]+).*", "\\1", sel)))
  if (!is.na(rank_num)) {
    match_rank <- beaches_ranked[beaches_ranked$rank == rank_num, ]
    if (nrow(match_rank) > 0) return(match_rank[1, ])
  }
  for (i in seq_len(nrow(beaches_ranked))) {
    if (grepl(beaches_ranked$beach_name[i], sel, fixed = TRUE)) {
      return(beaches_ranked[i, ])
    }
  }
  beaches_ranked[1, ]
}

# ------------------------------------------------------------------------------
# 4. STRUCTURED BUSINESS IDEAS REPOSITORY
# ------------------------------------------------------------------------------
business_ideas_repo <- list(
  list(
    id = "BI-01",
    title = "AquaCool™ Solar-Powered Smart Shading & Micro-Mist Cabana Network",
    category = "Thermal & Microclimate Comfort",
    country_focus = "All",
    target_segment = "Active seniors aged 65+, long-stay winter retirees, heat-sensitive tourists.",
    value_prop = "Maintains a microclimate 5–8°C cooler than ambient air with UV 50+ photoprotective canopies and integrated vitals monitoring, preventing heat exhaustion.",
    operational_tech = "Solar PV roof, ultrasonic low-water mist atomizers, automated sun-angle tracking, telemetry links to beach AI lifeguard towers via MQTT.",
    revenue_model = "App-based flexible rental ($12/hr or $35/day), luxury resort revenue-share (60/40), and seasonal retiree wellness passes.",
    feasibility = "High Feasibility · 6-Month MVP"
  ),
  list(
    id = "BI-02",
    title = "SilverWave™ Amphibious Electric Beach Shuttles & Roll-Out Matting",
    category = "Mobility & Universal Access",
    country_focus = "Costa Rica & Australia",
    target_segment = "Seniors with reduced mobility, wheelchair users, and post-surgery convalescents.",
    value_prop = "Seamless barrier-free transition from promenade to surf line using balloon-tire electric buggies and non-slip recycled polymer rollout mats.",
    operational_tech = "Low-ground-pressure electric chassis, IoT geofencing, quick-deployment interlocking beach tracks, emergency brake overrides.",
    revenue_model = "Pay-per-ride ($6/trip), all-inclusive resort packaging, and municipal accessibility concession contracts (B2G).",
    feasibility = "High Scalability · Operational Fleet"
  ),
  list(
    id = "BI-03",
    title = "BioSense VitalBand™ Coastal Heat-Stress & Hydration Wearable Service",
    category = "Digital Health & Biometric Safety",
    country_focus = "Spain & Australia",
    target_segment = "Seniors aged 70+, travelers with cardiovascular conditions or hypertension.",
    value_prop = "Continuous non-invasive monitoring of galvanic skin response, pulse rate, and hydration deficits with haptic warnings before heat stress strikes.",
    operational_tech = "Waterproof wearable band, LoRaWAN coastal antenna gateways, real-time heat-strain index calculations, automated SOS alert to nearest paramedic.",
    revenue_model = "Daily kiosk rental ($8/day with deposit), travel insurance subsidy integration, and family companion remote monitoring subscription ($19/mo).",
    feasibility = "Proven IoT Architecture"
  ),
  list(
    id = "BI-04",
    title = "ThalassoStep™ Low-Impact Marine Hydro-Walks & Coastal Kinesiology",
    category = "Coastal Wellness & Thalassotherapy",
    country_focus = "Japan & Spain",
    target_segment = "Silver wellness travelers, seniors managing arthritis, joint stiffness, or mild cognitive decline.",
    value_prop = "Certified physiotherapist-guided shallow-water resistance walks and maritime breathing therapy, reducing joint impact by 70%.",
    operational_tech = "Buoyant ergonomic hydro-boots, waterproof heart-rate monitors, portable coastal acoustic biofeedback systems.",
    revenue_model = "Group session tickets ($25/session), 5-day holiday wellness passes ($110), and corporate retirement retreat partnerships.",
    feasibility = "Fast-to-Market · Low Capex"
  ),
  list(
    id = "BI-05",
    title = "RoboEscort™ AI Companion Drone & Maritime Lifeguard Sentinel",
    category = "Digital Health & Biometric Safety",
    country_focus = "Japan & Australia",
    target_segment = "Solo elderly beachgoers, visually or hearing-impaired senior swimmers.",
    value_prop = "Autonomous micro-drone pairing that watches over individual swimmers, detecting rip currents and sudden distress with instant flotation pod deployment.",
    operational_tech = "Edge computer vision for stroke anomaly detection, automated return-to-pad charging, sub-meter RTK GPS positioning.",
    revenue_model = "Premium safety add-on service ($15/day), VIP resort beach club tier, municipal lifesaving contractor fees.",
    feasibility = "Advanced Tech Platform"
  ),
  list(
    id = "BI-06",
    title = "BlueZone Nutrition & Micro-Hydration Shaded Beach Pantries",
    category = "Thermal & Microclimate Comfort",
    country_focus = "Costa Rica & Spain",
    target_segment = "Senior beachgoers needing continuous electrolyte replacement without heavy sugars.",
    value_prop = "Chilled electrolyte infusions, botanical cooling elixirs, and senior-formulated hydration bowls placed directly adjacent to beach rest zones.",
    operational_tech = "Off-grid solar refrigeration carts, cashless RFID wristband tap-and-go, compostable kelp-based packaging.",
    revenue_model = "High-margin retail sales (55% gross margin), branded hospitality tie-ins, hotel guest voucher redemptions.",
    feasibility = "Immediate Launch Readiness"
  ),
  list(
    id = "BI-07",
    title = "SilverHaven™ Modular Bioclimatic Beach Lounge Louvers",
    category = "Mobility & Universal Access",
    country_focus = "Australia & Japan",
    target_segment = "Multi-generational family groups vacationing with grandparents, silver travel clubs.",
    value_prop = "Architectural modular pergolas with adjustable cedar louvers, orthopedic recliner loungers, step-free access, and private shaded restrooms.",
    operational_tech = "Pre-fabricated sustainable timber structures, sensory mist cooling, zero-discharge closed-loop graywater recycling.",
    revenue_model = "Day-cabana rental ($75–$150/day), private corporate sponsorship, annual silver club memberships.",
    feasibility = "Strategic B2G Concession"
  ),
  list(
    id = "BI-08",
    title = "EchoShore™ Accessible Audio-Navigated Coastal Wayfinding Grid",
    category = "Mobility & Universal Access",
    country_focus = "All",
    target_segment = "Seniors with mild visual impairment, dementia, or navigation anxiety.",
    value_prop = "Real-time multilingual voice guidance indicating ramp slopes, resting bench distances, UV hazard alerts, and nearest first-aid points.",
    operational_tech = "Ultra-low-power Bluetooth Low Energy (BLE) beacons along coastal promenades, binaural 3D audio smartphone app (EN, ES, JA, ID).",
    revenue_model = "Municipal Smart City accessibility SaaS subscription ($18,000/year/beach), local silver-friendly business directory listings.",
    feasibility = "Software-Centric Scale"
  )
)

# ------------------------------------------------------------------------------
# 5. LIQUID GLASS DESIGN SYSTEM & CSS TOKENS
# ------------------------------------------------------------------------------
custom_css <- "
@import url('https://fonts.googleapis.com/css2?family=Plus+Jakarta+Sans:wght@300;400;500;600;700;800&family=Outfit:wght@400;500;600;700;800&family=JetBrains+Mono:wght@400;500;600;700&display=swap');

:root {
  --c-midnight: #03045E;
  --c-ocean: #0077B6;
  --c-cyan: #00B4D8;
  --c-ice: #90E0EF;
  --c-frost: #CAF0F8;
  --c-white: #FFFFFF;
  --text-head: #03045E;
  --text-sub: #0077B6;
  --text-body: #1E3A5F;
  --text-muted: #5F7A96;
  --glass-surface: rgba(255, 255, 255, 0.72);
  --glass-surface-hover: rgba(255, 255, 255, 0.88);
  --glass-surface-sidebar: rgba(255, 255, 255, 0.82);
  --glass-border: rgba(255, 255, 255, 0.90);
  --glass-border-accent: rgba(0, 180, 216, 0.40);
  --glass-border-glow: #00B4D8;
  --glass-shadow: 0 16px 36px rgba(3, 4, 94, 0.08), inset 0 1px 2px rgba(255, 255, 255, 0.95);
  --glass-shadow-hover: 0 24px 50px -8px rgba(0, 119, 182, 0.18), 0 0 22px rgba(0, 180, 216, 0.25), inset 0 1px 2px #ffffff;
  --glass-shadow-sidebar: 10px 0 35px rgba(3, 4, 94, 0.06);
}

* { box-sizing: border-box; }
body {
  background: url('glass_pattern_bg.png') center center / cover fixed no-repeat,
              linear-gradient(135deg, #F0F5FA 0%, #E6EFF8 100%) !important;
  color: var(--text-body);
  font-family: 'Plus Jakarta Sans', 'Outfit', sans-serif;
  margin: 0; padding: 0;
  -webkit-font-smoothing: antialiased;
  min-height: 100vh;
  position: relative;
  overflow-x: hidden;
}

.smart-city-bg-canvas {
  display: none !important;
}

.smart-city-bg-canvas img {
  width: 100%; height: 100%;
  object-fit: cover;
  object-position: center center;
  opacity: 0.06;
}

.glass-app-layout {
  position: relative;
  z-index: 1;
  display: flex;
  min-height: 100vh;
}

.glass-sidebar {
  width: 290px;
  background: var(--glass-surface-sidebar);
  border-right: 1.5px solid var(--glass-border);
  backdrop-filter: blur(32px) saturate(200%);
  -webkit-backdrop-filter: blur(32px) saturate(200%);
  padding: 24px 18px;
  display: flex;
  flex-direction: column;
  position: fixed;
  top: 0; left: 0; bottom: 0;
  z-index: 999;
  box-shadow: var(--glass-shadow-sidebar);
  overflow-y: auto;
  transition: transform 0.32s cubic-bezier(0.16, 1, 0.3, 1);
}

/* Collapsible sidebar ------------------------------------------------------ */
.sidebar-toggle-btn {
  position: fixed;
  top: 18px;
  /* Keep the button fully INSIDE the sidebar. At the old left:258px it
     straddled the 290px sidebar edge and rendered a double-tone artifact. */
  left: 238px;
  z-index: 1200;
  width: 34px;
  height: 34px;
  border-radius: 10px;
  border: 1.5px solid rgba(144, 224, 239, 0.85) !important;
  background: linear-gradient(135deg, var(--c-ocean), var(--c-cyan)) !important;
  color: #FFFFFF !important;
  font-size: 13px !important;
  display: flex !important;
  align-items: center !important;
  justify-content: center !important;
  box-shadow: 0 3px 10px rgba(3, 4, 94, 0.16) !important;
  cursor: pointer;
  transition: left 0.32s cubic-bezier(0.16, 1, 0.3, 1), transform 0.2s ease !important;
}
.sidebar-toggle-btn:hover { transform: scale(1.06) !important; }

body.sidebar-collapsed .glass-sidebar { transform: translateX(-100%); }
body.sidebar-collapsed .glass-toggle-hint { display: none; }
body.sidebar-collapsed .sidebar-toggle-btn { left: 12px; }
@media (max-width: 991px) {
  .glass-sidebar { box-shadow: 14px 0 40px rgba(3, 4, 94, 0.28) !important; }
}

.sidebar-brand-group {
  display: flex;
  align-items: center;
  gap: 14px;
  padding-bottom: 18px;
  border-bottom: 1.5px solid rgba(0, 180, 216, 0.2);
  margin-bottom: 18px;
}

.sidebar-logo-medallion {
  width: 52px; height: 52px;
  border-radius: 50%;
  overflow: hidden;
  box-shadow: 0 6px 18px rgba(3, 4, 94, 0.22);
  border: 2px solid var(--c-cyan);
  flex-shrink: 0;
  background: #03045E;
}

.sidebar-brand-title {
  font-size: 17px;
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

.lang-selector-box {
  background: rgba(202, 240, 248, 0.65);
  border: 1.5px solid var(--c-ice);
  border-radius: 14px;
  padding: 8px 12px;
  margin-bottom: 18px;
}

.lang-selector-box label {
  font-size: 11px;
  font-weight: 800;
  color: var(--c-midnight);
  margin-bottom: 4px;
  display: flex;
  align-items: center;
  gap: 6px;
}

.sidebar-menu-nav {
  display: flex;
  flex-direction: column;
  gap: 8px;
  flex: 1;
}

.sidebar-nav-btn {
  width: 100% !important;
  background: rgba(255, 255, 255, 0.65) !important;
  color: var(--text-body) !important;
  border: 1.5px solid rgba(144, 224, 239, 0.45) !important;
  border-radius: 14px !important;
  padding: 11px 14px !important;
  font-size: 13px !important;
  font-weight: 700 !important;
  cursor: pointer;
  transition: all 0.25s cubic-bezier(0.16, 1, 0.3, 1) !important;
  box-shadow: 0 2px 8px rgba(3, 4, 94, 0.04) !important;
  display: flex !important;
  align-items: center !important;
  gap: 10px !important;
  text-align: left !important;
}

.sidebar-nav-btn i {
  font-size: 15px;
  width: 22px;
  text-align: center;
  color: var(--c-ocean);
  transition: transform 0.25s ease;
}

.sidebar-nav-btn:hover {
  background: rgba(202, 240, 248, 0.85) !important;
  color: var(--c-midnight) !important;
  border-color: var(--c-cyan) !important;
  transform: translateX(4px) !important;
  box-shadow: 0 6px 16px rgba(0, 180, 216, 0.2) !important;
}

.sidebar-nav-btn.active {
  background: linear-gradient(135deg, var(--c-midnight) 0%, var(--c-ocean) 65%, var(--c-cyan) 100%) !important;
  color: #FFFFFF !important;
  border: 1.5px solid var(--c-cyan) !important;
  box-shadow: 0 8px 22px rgba(0, 119, 182, 0.35) !important;
  transform: translateX(3px) !important;
}

.sidebar-nav-btn.active i {
  color: var(--c-frost) !important;
}

@keyframes copperPulseGlow {
  0% { box-shadow: 0 0 0 0 rgba(212, 139, 96, 0.7); border-color: #D48B60; }
  50% { box-shadow: 0 0 0 8px rgba(212, 139, 96, 0); border-color: #F0B27A; }
  100% { box-shadow: 0 0 0 0 rgba(212, 139, 96, 0); border-color: #D48B60; }
}

.sidebar-nav-btn.copper-highlight {
  border: 1.8px solid #D48B60 !important;
  background: linear-gradient(135deg, rgba(212, 139, 96, 0.16) 0%, rgba(255, 255, 255, 0.75) 100%) !important;
  color: #8C4724 !important;
  animation: copperPulseGlow 2.6s infinite !important;
}

.sidebar-nav-btn.copper-highlight.active {
  background: linear-gradient(135deg, #8C4724 0%, #D48B60 60%, #E59866 100%) !important;
  color: #FFFFFF !important;
  border-color: #F5CBA7 !important;
}

.sidebar-nav-btn.emerald-highlight {
  border: 1.8px solid #059669 !important;
  background: linear-gradient(135deg, rgba(16, 185, 129, 0.14) 0%, rgba(255, 255, 255, 0.75) 100%) !important;
  color: #047857 !important;
}

.sidebar-nav-btn.emerald-highlight.active {
  background: linear-gradient(135deg, #065f46 0%, #059669 65%, #10b981 100%) !important;
  color: #FFFFFF !important;
  border-color: #6ee7b7 !important;
}

.sidebar-nav-btn.aurawave-highlight {
  border: 1.8px solid #2FB8C6 !important;
  background: linear-gradient(135deg, rgba(168, 226, 236, 0.28) 0%, rgba(255, 255, 255, 0.82) 100%) !important;
  color: #1E83BC !important;
}
.sidebar-nav-btn.aurawave-highlight.active {
  background: linear-gradient(135deg, #1E83BC 0%, #2FB8C6 100%) !important;
  color: #FFFFFF !important;
  border-color: #A8E2EC !important;
}

#focus_beach_select {
  width: 100% !important;
  font-size: 13.5px !important;
  font-weight: 700 !important;
  color: #03045E !important;
  border: 2px solid #00B4D8 !important;
  border-radius: 10px !important;
  padding: 8px 12px !important;
  background: #F0F9FF !important;
  cursor: pointer !important;
}

.sidebar-cohort-card-expanded {
  margin-top: 14px;
  background: rgba(255, 255, 255, 0.88);
  border: 1.5px solid rgba(0, 180, 216, 0.35);
  border-radius: 18px;
  padding: 10px;
  backdrop-filter: blur(20px);
  display: flex;
  flex-direction: column;
  gap: 8px;
  box-shadow: 0 8px 22px rgba(3, 4, 94, 0.08);
}

.sidebar-cohort-hero-img {
  width: 100%; height: 140px;
  border-radius: 12px;
  border: 1.8px solid var(--c-cyan);
  overflow: hidden;
}

.sidebar-cohort-hero-img img {
  width: 100%; height: 100%;
  object-fit: cover;
  object-position: center 25%;
}

.glass-main-content {
  margin-left: 290px;
  flex: 1;
  padding: 24px 28px 60px 28px;
  min-width: 0;
  max-width: calc(100vw - 290px);
  overflow-x: clip;
  transition: margin-left 0.32s cubic-bezier(0.16, 1, 0.3, 1), max-width 0.32s cubic-bezier(0.16, 1, 0.3, 1) !important;
}
body.sidebar-collapsed .glass-main-content {
  margin-left: 0 !important;
  max-width: 100vw !important;
}

/* Fix all inner content overflow */
.glass-main-content .shiny-bound-output,
.glass-main-content .dataTables_wrapper,
.glass-main-content .plotly {
  max-width: 100%;
}

.glass-main-content .dataTables_wrapper {
  overflow-x: auto;
}

/* Leaflet map must NOT have overflow clipped by parent */
.leaflet-container {
  border-radius: 16px !important;
  z-index: 1 !important;
}
.leaflet-tile-pane, .leaflet-map-pane {
  z-index: 2 !important;
}
.leaflet-control-container {
  z-index: 3 !important;
}

/* Lang pill buttons */
.lang-pill-group {
  display: flex;
  gap: 6px;
  margin-bottom: 16px;
  background: rgba(202, 240, 248, 0.5);
  border: 1.5px solid var(--c-ice);
  border-radius: 14px;
  padding: 6px 8px;
}

.lang-pill-btn {
  flex: 1;
  background: transparent !important;
  border: 1.5px solid transparent !important;
  border-radius: 10px !important;
  color: var(--text-muted) !important;
  font-size: 12px !important;
  font-weight: 700 !important;
  padding: 5px 2px !important;
  cursor: pointer;
  transition: all 0.2s ease !important;
  text-align: center !important;
  box-shadow: none !important;
}

.lang-pill-btn:hover {
  background: rgba(255,255,255,0.7) !important;
  color: var(--c-ocean) !important;
}

.lang-pill-btn.lang-active {
  background: linear-gradient(135deg, var(--c-midnight), var(--c-ocean)) !important;
  color: #ffffff !important;
  border-color: var(--c-cyan) !important;
  box-shadow: 0 4px 12px rgba(0,119,182,0.3) !important;
}

/* Prevent Shiny from fading outputs to 0.3 opacity during recalculation (causes milky fog) */
.recalculating {
  opacity: 1 !important;
  transition: none !important;
}

/* Ensure completely opaque, crisp white cards with zero fog or haze */
.glass-box {
  background: #FFFFFF !important;
  opacity: 1 !important;
  position: relative;
  overflow: hidden;
  backdrop-filter: none !important;
  -webkit-backdrop-filter: none !important;
}
.glass-box::before, .glass-box::after {
  display: none !important;
}

.gmaps-card-wrapper {
  background: #ffffff !important;
  opacity: 1 !important;
  position: relative;
  z-index: 5;
  box-shadow: 0 10px 30px rgba(3, 4, 94, 0.12) !important;
  backdrop-filter: none !important;
  -webkit-backdrop-filter: none !important;
}

.topsis-rank-card {
  background: #ffffff !important;
  opacity: 1 !important;
  position: relative;
  z-index: 5;
  box-shadow: 0 10px 30px rgba(3, 4, 94, 0.12) !important;
  backdrop-filter: none !important;
  -webkit-backdrop-filter: none !important;
}

/* Glass value boxes with extra depth */
.glass-value-box {
  background: linear-gradient(135deg, rgba(255,255,255,0.82) 0%, rgba(202,240,248,0.55) 100%) !important;
  border: 1.5px solid rgba(255,255,255,0.95) !important;
  box-shadow: 0 8px 32px rgba(3,4,94,0.08), 0 1.5px 0 rgba(255,255,255,0.9) inset, 0 -1px 0 rgba(0,180,216,0.12) inset !important;
}

/* Sidebar glass depth */
.glass-sidebar {
  background: linear-gradient(180deg, rgba(255,255,255,0.88) 0%, rgba(202,240,248,0.75) 100%) !important;
  box-shadow: 12px 0 40px rgba(3,4,94,0.09), 2px 0 0 rgba(255,255,255,0.6) inset !important;
}

/* Top header glass depth */
.glass-top-header {
  background: linear-gradient(135deg, rgba(255,255,255,0.85) 0%, rgba(202,240,248,0.60) 100%) !important;
  border: 1.5px solid rgba(255,255,255,0.95) !important;
  box-shadow: 0 8px 32px rgba(3,4,94,0.07), 0 1.5px 0 rgba(255,255,255,0.9) inset !important;
}

/* Country flag cards glass */
.country-flag-card {
  background: linear-gradient(135deg, rgba(255,255,255,0.88) 0%, rgba(202,240,248,0.50) 100%) !important;
  border: 1.5px solid rgba(255,255,255,0.95) !important;
  box-shadow: 0 6px 20px rgba(3,4,94,0.06), 0 1px 0 rgba(255,255,255,0.9) inset !important;
}

/* Plotly chart containers */
.plotly.html-widget {
  border-radius: 14px;
  overflow: hidden;
}

/* DT table glass wrapper */
.dataTables_wrapper {
  background: rgba(255,255,255,0.45);
  border-radius: 14px;
  padding: 8px;
  backdrop-filter: blur(8px);
}

.glass-top-header {
  display: flex;
  justify-content: space-between;
  align-items: center;
  padding: 16px 24px;
  background: var(--glass-surface);
  border: 1.5px solid var(--glass-border);
  backdrop-filter: blur(28px) saturate(190%);
  -webkit-backdrop-filter: blur(28px) saturate(190%);
  border-radius: 22px;
  box-shadow: var(--glass-shadow);
  margin-bottom: 22px;
}

.glass-header-brand-wrap {
  display: flex;
  align-items: center;
  gap: 16px;
}

.header-logo-medallion {
  width: 52px; height: 52px;
  border-radius: 50%;
  overflow: hidden;
  box-shadow: 0 8px 22px rgba(3, 4, 94, 0.18);
  border: 2.5px solid var(--c-cyan);
  flex-shrink: 0;
  background: #03045E;
}

.glass-header-title-box h1 {
  font-size: 21px;
  font-weight: 800;
  margin: 0;
  color: var(--c-midnight);
  letter-spacing: -0.5px;
}

.glass-header-sub {
  font-size: 12px;
  color: var(--text-muted);
  font-weight: 500;
  margin-top: 3px;
}

.flags-shelf {
  display: grid;
  grid-template-columns: repeat(4, 1fr);
  gap: 14px;
  margin-bottom: 22px;
}

.country-flag-card {
  background: var(--glass-surface);
  border: 1.5px solid var(--glass-border);
  border-radius: 16px;
  padding: 12px 14px;
  display: flex;
  align-items: center;
  gap: 12px;
  box-shadow: var(--glass-shadow);
  cursor: pointer;
  transition: all 0.25s ease;
}

.country-flag-card:hover {
  border-color: var(--c-cyan);
  transform: translateY(-2px);
  box-shadow: var(--glass-shadow-hover);
}

.waving-flag-box {
  width: 40px; height: 26px;
  border-radius: 5px;
  overflow: hidden;
  box-shadow: 0 3px 8px rgba(0, 0, 0, 0.15);
  flex-shrink: 0;
}

.waving-flag-box svg {
  width: 100%; height: 100%;
}

.country-info .name {
  font-size: 13px;
  font-weight: 800;
  color: var(--c-midnight);
}

.country-info .meta {
  font-size: 10.5px;
  color: var(--text-muted);
}

.country-info .highlight {
  font-size: 10.5px;
  font-weight: 700;
  color: var(--c-ocean);
  margin-top: 2px;
}

.glass-box {
  background: #FFFFFF !important;
  border: 1.5px solid #D6E8F5 !important;
  border-radius: 22px;
  padding: 22px;
  box-shadow: 0 4px 20px rgba(3, 4, 94, 0.07);
  margin-bottom: 22px;
  backdrop-filter: none !important;
  -webkit-backdrop-filter: none !important;
}

.box-header-title {
  font-size: 16.5px;
  font-weight: 800;
  color: var(--c-midnight);
  display: flex;
  align-items: center;
  gap: 10px;
  margin-bottom: 4px;
}

.box-header-subtitle {
  font-size: 12px;
  color: var(--text-muted);
  margin-bottom: 16px;
}

.glass-value-box {
  padding: 18px 22px;
  display: flex;
  justify-content: space-between;
  align-items: center;
}

.value-box-title {
  font-size: 10.5px;
  font-weight: 800;
  color: var(--c-ocean);
  letter-spacing: 0.5px;
  text-transform: uppercase;
}

.value-box-number {
  font-size: 26px;
  font-weight: 800;
  color: var(--c-midnight);
  margin: 3px 0;
}

.value-box-sub {
  font-size: 11px;
  color: var(--text-muted);
}

.value-box-icon-crest {
  width: 48px; height: 48px;
  border-radius: 14px;
  background: linear-gradient(135deg, rgba(202, 240, 248, 0.8), rgba(144, 224, 239, 0.4));
  border: 1.5px solid var(--c-cyan);
  display: flex;
  align-items: center;
  justify-content: center;
  font-size: 20px;
  color: var(--c-ocean);
}

.btn-scenario-preset {
  background: rgba(255, 255, 255, 0.9) !important;
  border: 1.5px solid var(--c-cyan) !important;
  color: var(--c-midnight) !important;
  padding: 6px 12px !important;
  border-radius: 14px !important;
  font-size: 11.5px !important;
  font-weight: 700 !important;
  cursor: pointer;
  transition: all 0.2s ease !important;
}

.btn-scenario-preset:hover {
  background: var(--c-cyan) !important;
  color: #FFFFFF !important;
}

.btn-aurawave-cta {
  background: linear-gradient(135deg, #1E83BC 0%, #2FB8C6 100%) !important;
  border: none !important;
  color: #FFFFFF !important;
  padding: 13px 22px !important;
  border-radius: 12px !important;
  font-size: 14px !important;
  font-weight: 800 !important;
  text-decoration: none !important;
  box-shadow: 0 6px 18px rgba(30, 131, 188, 0.35) !important;
  white-space: nowrap !important;
}
.btn-aurawave-cta:hover {
  filter: brightness(1.06) !important;
  color: #FFFFFF !important;
}

/* Static editorial mosaic - images are display-only, no click/lightbox */
.aw-showcase-grid {
  display: grid;
  grid-template-columns: repeat(12, 1fr);
  grid-auto-rows: 10px;
  gap: 14px;
}
.aw-shot {
  position: relative;
  overflow: hidden;
  border-radius: 16px;
  border: 1.5px solid rgba(168, 226, 236, 0.9);
  background: linear-gradient(135deg, #FFFFFF 0%, #EAF7FB 100%);
  box-shadow: 0 8px 22px rgba(3, 4, 94, 0.09);
}
.aw-shot img {
  display: block;
  width: 100%;
  height: 100%;
  object-fit: cover;
  object-position: center;
}
.aw-shot--hero { grid-column: span 7; grid-row: span 26; }
.aw-shot--portrait { grid-column: span 5; grid-row: span 26; }
.aw-shot--wide { grid-column: span 6; grid-row: span 20; }
.aw-shot--half { grid-column: span 3; grid-row: span 20; }
.aw-shot--small { grid-column: span 4; grid-row: span 16; }
.aw-shot-caption {
  position: absolute;
  left: 0; right: 0; bottom: 0;
  padding: 18px 14px 10px 14px;
  color: #FFFFFF;
  font-size: 11px;
  font-weight: 800;
  letter-spacing: 0.4px;
  background: linear-gradient(transparent, rgba(3, 4, 94, 0.82));
  text-shadow: 0 1px 4px rgba(0, 0, 0, 0.45);
}
.aw-shot-badge {
  position: absolute;
  top: 10px; left: 10px;
  background: rgba(255, 255, 255, 0.94);
  color: #1E83BC;
  border-radius: 999px;
  padding: 3px 9px;
  font-size: 9.5px;
  font-weight: 800;
  box-shadow: 0 2px 8px rgba(3, 4, 94, 0.15);
}

.btn-reset-pill {
  background: rgba(255, 255, 255, 0.8);
  border: 1px solid #5F7A96;
  color: #5F7A96;
  padding: 4px 12px;
  border-radius: 14px;
  font-size: 11.5px;
  font-weight: 700;
  cursor: pointer;
}

.btn-reset-pill:hover {
  background: #5F7A96;
  color: #FFFFFF;
}

/* Source-data access link at the bottom of the data panel */
.btn-data-access {
  background: linear-gradient(135deg, var(--c-midnight), var(--c-ocean)) !important;
  border: none !important;
  color: #FFFFFF !important;
  padding: 9px 18px !important;
  border-radius: 14px !important;
  font-size: 12px !important;
  font-weight: 700 !important;
  text-decoration: none !important;
  display: inline-flex !important;
  align-items: center !important;
  white-space: nowrap !important;
  box-shadow: 0 4px 12px rgba(0, 119, 182, 0.30) !important;
  transition: filter 0.2s ease !important;
}
.btn-data-access:hover, .btn-data-access:focus {
  filter: brightness(1.10) !important;
  color: #FFFFFF !important;
  text-decoration: none !important;
}

.business-card-grid {
  display: grid;
  grid-template-columns: repeat(2, 1fr);
  gap: 16px;
}

.business-idea-card {
  background: rgba(255, 255, 255, 0.82);
  border: 1.5px solid rgba(144, 224, 239, 0.6);
  border-radius: 18px;
  padding: 18px;
  display: flex;
  flex-direction: column;
  gap: 10px;
  transition: all 0.25s ease;
  box-shadow: 0 4px 16px rgba(3, 4, 94, 0.05);
}

.business-idea-card:hover {
  border-color: var(--c-cyan);
  transform: translateY(-3px);
  box-shadow: 0 10px 24px rgba(0, 180, 216, 0.18);
}

.business-idea-badge-bar {
  display: flex;
  justify-content: space-between;
  align-items: center;
  flex-wrap: wrap;
  gap: 6px;
}

.badge-biz-cat {
  background: rgba(0, 119, 182, 0.12);
  color: #0077B6;
  border: 1px solid rgba(0, 119, 182, 0.3);
  padding: 3px 10px;
  border-radius: 12px;
  font-size: 10.5px;
  font-weight: 800;
}

.badge-biz-stage {
  background: rgba(16, 185, 129, 0.12);
  color: #059669;
  border: 1px solid rgba(16, 185, 129, 0.3);
  padding: 3px 10px;
  border-radius: 12px;
  font-size: 10.5px;
  font-weight: 800;
}

.biz-card-title {
  font-size: 14.5px;
  font-weight: 800;
  color: var(--c-midnight);
  line-height: 1.3;
}

.biz-detail-row {
  font-size: 11.5px;
  line-height: 1.45;
  color: var(--text-body);
}

.biz-detail-row strong {
  color: var(--c-midnight);
}

.telemetry-live-badge {
  display: inline-flex;
  align-items: center;
  gap: 6px;
  padding: 4px 12px;
  border-radius: 20px;
  font-size: 11px;
  font-weight: 800;
  background: rgba(16, 185, 129, 0.15);
  color: #047857;
  border: 1px solid #10b981;
}

.telemetry-live-dot {
  width: 7px; height: 7px;
  border-radius: 50%;
  background: #10b981;
  box-shadow: 0 0 8px #10b981;
  animation: livePulse 1.8s infinite;
}

@keyframes livePulse {
  0% { transform: scale(0.9); opacity: 0.7; }
  50% { transform: scale(1.3); opacity: 1; }
  100% { transform: scale(0.9); opacity: 0.7; }
}

.diag-kpi-grid {
  display: grid;
  grid-template-columns: repeat(5, 1fr);
  gap: 10px;
  margin-bottom: 16px;
}

.diag-kpi-cell {
  background: rgba(202, 240, 248, 0.55);
  border: 1px solid var(--c-ice);
  border-radius: 14px;
  padding: 10px;
  text-align: center;
}

.diag-kpi-cell .lbl {
  font-size: 9.5px;
  font-weight: 800;
  color: var(--text-muted);
}

.diag-kpi-cell .val {
  font-size: 16px;
  font-weight: 800;
  color: var(--c-midnight);
  margin-top: 3px;
}

.goal-prediction-card {
  background: linear-gradient(135deg, #03045E 0%, #0077B6 100%);
  border: 1.5px solid var(--c-cyan);
  border-radius: 14px;
  padding: 12px 14px;
  margin: 10px 0 12px 0;
  color: #FFFFFF;
  box-shadow: 0 8px 22px rgba(3, 4, 94, 0.24);
}
.goal-prediction-card .goal-sub {
  font-size: 10px;
  font-weight: 700;
  color: #A8E2EC;
  margin-bottom: 6px;
}
.goal-prediction-card .goal-value {
  font-size: 26px;
  font-weight: 800;
  line-height: 1;
  letter-spacing: -0.5px;
}
.goal-prediction-card .goal-value small { font-size: 12px; font-weight: 700; }
.goal-prediction-card .goal-meta {
  display: flex; justify-content: space-between; gap: 8px;
  margin-top: 8px; font-size: 10px; font-weight: 700;
}
.goal-prediction-card .goal-meta b { color: #CAF0F8; }
.goal-track {
  height: 7px; border-radius: 99px;
  background: rgba(255, 255, 255, 0.22);
  overflow: hidden; margin-top: 9px;
}
.goal-track > div {
  height: 100%; border-radius: 99px;
  background: linear-gradient(90deg, #00B4D8, #90E0EF);
  transition: width 0.3s ease;
}

.topsis-rank-card {
  background: #FFFFFF !important;
  border: 2px solid #00B4D8 !important;
  border-radius: 18px !important;
  padding: 18px !important;
  box-shadow: 0 8px 24px rgba(3, 4, 94, 0.12) !important;
  margin-bottom: 14px;
}

/* ------------------------------------------------------------------ */
/* RESPONSIVE / MOBILE LAYOUT                                          */
/* ------------------------------------------------------------------ */
@media (max-width: 991px) {
  body { background-attachment: scroll !important; }
  .glass-sidebar { width: 280px; }
  /* On phones the sidebar is an overlay drawer, never a column that squeezes
     the content (the old margin-left:290px left only ~70px when expanded). */
  .glass-main-content,
  body:not(.sidebar-collapsed) .glass-main-content {
    margin-left: 0 !important;
    max-width: 100vw !important;
  }
  .glass-main-content { padding: 18px 16px 48px 16px; }
  .sidebar-toggle-btn { left: 8px; top: 12px; }
  body:not(.sidebar-collapsed) .sidebar-toggle-btn { left: auto !important; right: 12px; }
  .flags-shelf { grid-template-columns: repeat(2, 1fr) !important; gap: 10px !important; }
  .diag-kpi-grid { grid-template-columns: repeat(3, 1fr) !important; }
  .glass-top-header { flex-wrap: wrap; gap: 12px; padding: 14px 16px; }
  .glass-header-title-box h1 { font-size: 18px !important; }
  .glass-header-sub { font-size: 11px !important; }
  .aw-showcase-grid { gap: 10px !important; }
  .aw-shot--hero, .aw-shot--portrait { grid-column: span 12 !important; grid-row: span 22 !important; }
  .aw-shot--wide { grid-column: span 12 !important; grid-row: span 20 !important; }
  .aw-shot--half { grid-column: span 6 !important; grid-row: span 18 !important; }
  .aw-shot--small { grid-column: span 4 !important; grid-row: span 16 !important; }
}

@media (max-width: 640px) {
  .glass-main-content { padding: 14px 10px 40px 10px !important; }
  .glass-sidebar { width: min(86vw, 300px); padding: 18px 14px; }
  .sidebar-brand-title { font-size: 15px !important; }
  .sidebar-nav-btn { font-size: 12px !important; padding: 10px 12px !important; }
  .lang-pill-btn { font-size: 11px !important; padding: 5px 0 !important; }
  .glass-top-header { margin-bottom: 14px !important; }
  .glass-header-brand-wrap { gap: 10px; }
  .header-logo-medallion, .sidebar-logo-medallion { width: 42px !important; height: 42px !important; }
  .glass-header-title-box h1 { font-size: 15.5px !important; }
  .glass-header-sub { font-size: 9.5px !important; line-height: 1.35; }
  .telemetry-live-badge { font-size: 9px !important; }
  .flags-shelf { grid-template-columns: 1fr !important; gap: 8px !important; }
  .country-flag-card { padding: 9px 12px !important; }
  .diag-kpi-grid { grid-template-columns: repeat(2, 1fr) !important; gap: 7px !important; }
  .diag-kpi-cell { padding: 8px !important; }
  .diag-kpi-cell .val { font-size: 14px !important; }
  .box-header-title { font-size: 14px !important; }
  .box-header-subtitle { font-size: 10.5px !important; }
  .aw-showcase-grid { grid-template-columns: repeat(2, 1fr) !important; grid-auto-rows: 8px !important; }
  .aw-shot--hero, .aw-shot--portrait, .aw-shot--wide { grid-column: span 2 !important; grid-row: span 24 !important; }
  .aw-shot--half, .aw-shot--small { grid-column: span 1 !important; grid-row: span 20 !important; }
  .aw-shot-caption { font-size: 9.5px !important; padding: 14px 9px 7px 9px !important; }
  .dataTables_wrapper { font-size: 11px !important; }
  .btn-aurawave-cta { padding: 10px 14px !important; font-size: 12px !important; white-space: normal !important; }
}
"

# ------------------------------------------------------------------------------
# 6. USER INTERFACE (UI) SPECIFICATION
# ------------------------------------------------------------------------------
ui <- fluidPage(
  title = "The Silver Coast Dashboard",
  tags$head(
    tags$style(HTML(custom_css)),
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.4.0/css/all.min.css"),
    tags$script(HTML(paste0("
      Shiny.addCustomMessageHandler('activate_side_btn', function(btnId) {
        $('.sidebar-nav-btn').removeClass('active');
        $('#' + btnId).addClass('active');
      });
      Shiny.addCustomMessageHandler('set_lang_active', function(btnId) {
        $('.lang-pill-btn').removeClass('lang-active');
        $('#' + btnId).addClass('lang-active');
      });
      function filterByCountryCard(cName) {
        Shiny.setInputValue('quick_country_click', cName, {priority: 'event'});
      }
      // Collapsible sidebar. State lives in the DOM class only (no server
      // round-trip), so toggling can never be blocked by Shiny message floods.
      $(document).off('click.awSidebarToggle', '#sidebar_toggle_btn').on('click.awSidebarToggle', '#sidebar_toggle_btn', function() {
        var collapsed = document.body.classList.toggle('sidebar-collapsed');
        try { localStorage.setItem('aw_sidebar_collapsed', collapsed ? '1' : '0'); } catch (e) {}
        if (window.Shiny) Shiny.setInputValue('sidebar_collapsed', collapsed, {priority: 'event'});
      });
      $(function() {
        var saved = null;
        try { saved = localStorage.getItem('aw_sidebar_collapsed'); } catch (e) {}
        // On phones the sidebar starts tucked away so content gets full width.
        var startCollapsed = (saved === null) ? (window.innerWidth < 992) : (saved === '1');
        document.body.classList.toggle('sidebar-collapsed', startCollapsed);
      });
      // Instant visual feedback for sidebar tabs. The authoritative tab state still
      // lives in Shiny (active_tab), but highlighting must never wait for a server
      // round-trip that can be delayed by the map iframe or telemetry polling.
      $(document).off('click.awSidebar', '.sidebar-nav-btn').on('click.awSidebar', '.sidebar-nav-btn', function() {
        $('.sidebar-nav-btn').removeClass('active');
        $(this).addClass('active');
        // On small screens, tuck the sidebar away after a nav choice.
        if (window.innerWidth < 992) {
          document.body.classList.add('sidebar-collapsed');
          if (window.Shiny) Shiny.setInputValue('sidebar_collapsed', true, {priority: 'event'});
        }
      });
    ")))
  ),
  
  # Hidden output binding for current_tab (required for conditionalPanel JS condition)
  tags$div(style = "display: none;", textOutput("current_tab")),

  # Sidebar open/close toggle (pure CSS/JS, always responsive)
  tags$button(
    id = "sidebar_toggle_btn",
    type = "button",
    class = "sidebar-toggle-btn",
    title = "Open / close navigation",
    `aria-label` = "Open or close sidebar",
    tags$i(class = "fa-solid fa-bars")
  ),

  div(
    class = "glass-app-layout",
    
    # --------------------------------------------------------------------------
    # SIDEBAR (LEFT)
    # --------------------------------------------------------------------------
    tags$aside(
      class = "glass-sidebar",
      
      div(
        class = "sidebar-brand-group",
        div(
          class = "sidebar-logo-medallion",
          tags$img(src = img_logo_src, alt = "Emblem", style = "width: 100%; height: 100%; object-fit: contain;")
        ),
        div(
          div(class = "sidebar-brand-title", "SILVER COAST"),
          div(class = "sidebar-brand-sub", "RESEARCH GROUP")
        )
      ),

      # Language Switcher - 4 Pill Buttons (EN, ES, JA, ID)
      div(
        class = "lang-pill-group",
        actionButton("lang_en", label = HTML("🇦🇺 EN"), class = "lang-pill-btn lang-active"),
        actionButton("lang_es", label = HTML("🇪🇸 ES"), class = "lang-pill-btn"),
        actionButton("lang_ja", label = HTML("🇯🇵 JA"), class = "lang-pill-btn"),
        actionButton("lang_id", label = HTML("🇮🇩 ID"), class = "lang-pill-btn")
      ),
      
      # Navigation Menu (5 Tabs)
      div(
        class = "sidebar-menu-nav",
        actionButton(
          "side_tab_data",
          label = uiOutput("lbl_tab_data_btn"),
          class = "sidebar-nav-btn active"
        ),
        actionButton(
          "side_tab_viz",
          label = uiOutput("lbl_tab_viz_btn"),
          class = "sidebar-nav-btn"
        ),
        actionButton(
          "side_tab_ols",
          label = uiOutput("lbl_tab_ols_btn"),
          class = "sidebar-nav-btn"
        ),
        actionButton(
          "side_tab_unique",
          label = uiOutput("lbl_tab_bio_btn"),
          class = "sidebar-nav-btn copper-highlight"
        ),
        actionButton(
          "side_tab_beaches",
          label = uiOutput("lbl_tab_beaches_btn"),
          class = "sidebar-nav-btn emerald-highlight"
        ),
        actionButton(
          "side_tab_aurawave",
          label = uiOutput("lbl_tab_aurawave_btn"),
          class = "sidebar-nav-btn aurawave-highlight"
        )
      ),
      
      # Cohort Card
      div(
        class = "sidebar-cohort-card-expanded",
        div(
          class = "sidebar-cohort-hero-img",
          tags$img(src = img_senior_src, alt = "Senior Cohort")
        ),
        div(
          style = "text-align: center; padding: 2px;",
          div(class = "cohort-caption-title", style = "font-size: 11px; font-weight: 800; color: #03045E;", uiOutput("lbl_cohort_title")),
          div(class = "cohort-caption-sub", style = "font-size: 9.5px; color: #0077B6; font-weight: 700;", uiOutput("lbl_cohort_sub"))
        )
      )
    ),

    # --------------------------------------------------------------------------
    # MAIN WORKSPACE (RIGHT)
    # --------------------------------------------------------------------------
    tags$main(
      class = "glass-main-content",
      
      # Header Bar
      div(
        class = "glass-top-header",
        div(
          class = "glass-header-brand-wrap",
          div(
            class = "header-logo-medallion",
            tags$img(src = img_logo_src, alt = "Horizon Logo", style = "width: 100%; height: 100%; object-fit: contain;")
          ),
          div(
            class = "glass-header-title-box",
            h1(uiOutput("header_app_title_ui")),
            div(class = "glass-header-sub", uiOutput("header_app_sub_ui"))
          )
        ),
        div(
          style = "display: flex; gap: 8px;",
          uiOutput("header_data_source_ui"),
          uiOutput("header_n_obs_ui")
        )
      ),

      # Country Flag Shelf (4 Columns)
      div(
        class = "flags-shelf",
        # Australia
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Australia');",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40",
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
            div(class = "meta", "AUS · Pacific & Southern Ocean"),
            div(class = "highlight", "Mean Stay: 8.7 Days")
          )
        ),
        # Costa Rica
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Costa Rica');",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40",
              tags$rect(y = "0", width = "60", height = "6.6", fill = "#002b7f"),
              tags$rect(y = "6.6", width = "60", height = "6.6", fill = "#ffffff"),
              tags$rect(y = "13.2", width = "60", height = "13.6", fill = "#ce1126"),
              tags$rect(y = "26.8", width = "60", height = "6.6", fill = "#ffffff"),
              tags$rect(y = "33.4", width = "60", height = "6.6", fill = "#002b7f")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Costa Rica CR"),
            div(class = "meta", "CRI · Blue Zone Eco-Wellness"),
            div(class = "highlight", "Mean Stay: 11.0 Days")
          )
        ),
        # Japan
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Japan');",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40",
              tags$rect(width = "60", height = "40", fill = "#ffffff"),
              tags$circle(cx = "30", cy = "20", r = "11", fill = "#bc002d")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Japan JP"),
            div(class = "meta", "JPN · Smart AI Robotics & Wellness"),
            div(class = "highlight", "Accessibility: 9.8 / 10")
          )
        ),
        # Spain
        div(
          class = "country-flag-card",
          onclick = "filterByCountryCard('Spain');",
          div(
            class = "waving-flag-box",
            tags$svg(viewBox = "0 0 60 40",
              tags$rect(y = "0", width = "60", height = "10", fill = "#aa151b"),
              tags$rect(y = "10", width = "60", height = "20", fill = "#f1bf00"),
              tags$rect(y = "30", width = "60", height = "10", fill = "#aa151b"),
              tags$circle(cx = "18", cy = "20", r = "4.5", fill = "#aa151b")
            )
          ),
          div(
            class = "country-info",
            div(class = "name", "Spain ES"),
            div(class = "meta", "ESP · Mediterranean Silver Hub"),
            div(class = "highlight", "Mean Stay: 12.3 Days")
          )
        )
      ),

      # ========================================================================
      # MAIN TAB CONTENT - rendered server-side based on active_tab
      # ========================================================================
      uiOutput("main_tab_content"),

      # Academic Methodology & Citation Footer
      div(
        style = "text-align: center; padding: 24px 12px 10px 12px; font-size: 11.5px; color: #5F7A96; border-top: 1px solid rgba(144, 224, 239, 0.35); margin-top: 30px;",
        uiOutput("academic_footer_ui")
      )
    )
  )
)

# ------------------------------------------------------------------------------
# 7. SERVER LOGIC & REACTIVE ESTIMATION
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Reactive current active tab
  active_tab <- reactiveVal("tab_data")
  
  # Reactive store for selected beach ID
  current_selected_beach_id <- reactiveVal(beaches_ranked$id[1])
  output$current_tab <- renderText({ active_tab() })
  outputOptions(output, "current_tab", suspendWhenHidden = FALSE)

  # Main Tab Content - server-side rendering (most reliable approach)
  output$main_tab_content <- renderUI({
    tab <- active_tab()
    lang <- current_lang()

    if (tab == "tab_data") {
      # ======== TAB 1: DATA PANEL ========
      div(
        class = "glass-box",
        div(class = "box-header-title", tags$i(class = "fa-solid fa-database", style = "color: #0077B6;"),
            uiOutput("t1_title_ui")),
        div(class = "box-header-subtitle", "Empirical panel dataset structured for econometric and bioclimatic modeling."),
        fluidRow(
          column(6,
            selectInput("filter_country",
              label = tags$span(style = "color: #03045E; font-weight: 700;", tr("country_filter", lang)),
              choices = c("All Countries (All 4)", "Australia", "Costa Rica", "Japan", "Spain"),
              selected = "All Countries (All 4)"
            )
          ),
          column(6,
            sliderInput("filter_year",
              label = tags$span(style = "color: #03045E; font-weight: 700;", tr("year_range", lang)),
              min = 2014, max = 2026, value = c(2014, 2026), step = 1, sep = ""
            )
          )
        ),
        hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 14px 0;"),
        div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 12px;",
          uiOutput("active_filter_chip_ui"),
          actionButton("reset_filter_btn",
            label = tagList(tags$i(class = "fa-solid fa-rotate-left"), paste0(" ", tr("reset_filter", lang))),
            class = "btn-reset-pill")
        ),
        DT::dataTableOutput("table_panel_dt"),
        div(
          style = "display: flex; justify-content: flex-end; margin-top: 14px;",
          tags$a(
            href = "https://docs.google.com/spreadsheets/d/1nrIoCM1h1jDva2mSPv7FOwnugX3R8G8gXgvldhgUj44/edit?usp=sharing",
            target = "_blank",
            rel = "noopener noreferrer",
            class = "btn-data-access",
            tags$i(class = "fa-solid fa-table-cells", style = "margin-right: 8px;"),
            tr("access_data", lang),
            tags$i(class = "fa-solid fa-arrow-up-right-from-square", style = "margin-left: 8px;")
          )
        )
      )

    } else if (tab == "tab_viz") {
      # ======== TAB 2: VISUAL TRENDS ========
      tagList(
        fluidRow(
          column(4,
            div(class = "glass-box glass-value-box",
              div(
                div(class = "value-box-title", tr("total_obs", lang)),
                div(class = "value-box-number", uiOutput("t2_total_obs_ui")),
                div(class = "value-box-sub", "4 Countries \u00d7 13 Years")
              ),
              div(class = "value-box-icon-crest", tags$i(class = "fa-solid fa-layer-group"))
            )
          ),
          column(4,
            div(class = "glass-box glass-value-box",
              div(
                div(class = "value-box-title", tr("avg_stay", lang)),
                div(class = "value-box-number", textOutput("stat_global_avg_stay")),
                div(class = "value-box-sub", "Mean Senior Length of Stay (Days)")
              ),
              div(class = "value-box-icon-crest", tags$i(class = "fa-solid fa-umbrella-beach"))
            )
          ),
          column(4,
            div(class = "glass-box glass-value-box",
              div(
                div(class = "value-box-title", tr("max_access", lang)),
                div(class = "value-box-number", textOutput("stat_max_accessibility")),
                div(class = "value-box-sub", "Peak Universal Barrier-Free Index")
              ),
              div(class = "value-box-icon-crest", tags$i(class = "fa-solid fa-trophy"))
            )
          )
        ),
        fluidRow(
          column(6,
            div(class = "glass-box",
              div(class = "box-header-title", tags$i(class = "fa-solid fa-chart-column", style = "color: #0077B6;"), tr("dist_stay", lang)),
              div(class = "box-header-subtitle", tr("dist_stay_sub", lang)),
              plotlyOutput("plot_histogram_stay", height = "320px")
            )
          ),
          column(6,
            div(class = "glass-box",
              div(class = "box-header-title", tags$i(class = "fa-solid fa-chart-line", style = "color: #00B4D8;"), tr("trend_comp", lang)),
              div(class = "box-header-subtitle", tr("trend_comp_sub", lang)),
              selectInput("trend_metric",
                label = tags$span(style = "color: #03045E; font-weight: 700;", tr("select_metric", lang)),
                choices = c(
                  "Length of Stay (Days)" = "length_of_stay_days",
                  "Senior Tourist Arrivals (Persons)" = "senior_arrivals",
                  "Smart Shade Density (Canopies/km)" = "smart_shade_density",
                  "AI Lifeguard Count (Units/Station)" = "ai_lifeguard_count",
                  "Coastal Accessibility Score (0\u201310)" = "coastal_accessibility_score",
                  "Total International Arrivals" = "international_tourist_arrivals"
                ),
                selected = "smart_shade_density"
              ),
              plotlyOutput("plot_multicountry_trend", height = "260px")
            )
          )
        ),
        div(class = "glass-box",
          div(class = "box-header-title", tags$i(class = "fa-solid fa-table-cells-large", style = "color: #0077B6;"), tr("corr_matrix", lang)),
          div(class = "box-header-subtitle", tr("corr_matrix_sub", lang)),
          plotlyOutput("plot_correlation_heatmap", height = "280px")
        )
      )

    } else if (tab == "tab_ols") {
      # ======== TAB 3: OLS REGRESSION ========
      div(class = "glass-box",
        div(class = "box-header-title", tags$i(class = "fa-solid fa-calculator", style = "color: #0077B6;"), tr("ols_title", lang)),
        div(class = "box-header-subtitle", tr("ols_sub", lang)),
        fluidRow(
          column(4,
            div(style = "background: rgba(202, 240, 248, 0.45); border: 1.5px solid var(--c-ice); border-radius: 16px; padding: 16px; margin-bottom: 16px;",
              selectInput("ols_dep_var",
                label = tags$strong(tr("dep_var", lang)),
                choices = c("Length of Stay (Days)" = "length_of_stay_days",
                  "Senior Arrivals (Persons)" = "senior_arrivals",
                  "Total Arrivals (Persons)" = "international_tourist_arrivals",
                  "Coastal Accessibility Score" = "coastal_accessibility_score"),
                selected = "length_of_stay_days"
              ),
              checkboxGroupInput("ols_indep_vars",
                label = tags$strong(tr("indep_var", lang)),
                choices = c("Smart Shade Density (X\u2081)" = "smart_shade_density",
                  "AI Lifeguard Count (X\u2082)" = "ai_lifeguard_count",
                  "Coastal Accessibility Score (X\u2083)" = "coastal_accessibility_score",
                  "Senior Population Share %" = "population_65_pct",
                  "Time Trend (Year)" = "year",
                  "Country Fixed Effects" = "country_name"),
                selected = c("smart_shade_density", "ai_lifeguard_count", "coastal_accessibility_score")
              ),
              checkboxInput("ols_robust_se", label = tr("apply_robust", lang), value = TRUE),
              div(style = "margin-top: 10px;", uiOutput("ols_se_status_badge_ui"))
            ),
            div(style = "background: rgba(255, 255, 255, 0.85); border: 1.5px solid var(--c-cyan); border-radius: 16px; padding: 16px;",
              div(style = "font-size: 13px; font-weight: 800; color: #03045E; margin-bottom: 4px;",
                tags$i(class = "fa-solid fa-bullseye"), " ", tr("goal_seek_title", lang)),
              div(style = "font-size: 11px; color: #5F7A96; margin-bottom: 10px;", tr("goal_seek_sub", lang)),
              div(style = "display: flex; gap: 6px; flex-wrap: wrap; margin-bottom: 12px;",
                actionButton("target_10days", tr("target_10", lang), class = "btn-scenario-preset"),
                actionButton("target_12days", tr("target_12", lang), class = "btn-scenario-preset"),
                actionButton("target_14days", tr("target_14", lang), class = "btn-scenario-preset")
              ),
              sliderInput("sim_x1", "X\u2081: Smart Shade Density", min = 15, max = 75, value = 38, step = 1, post = " /km"),
              sliderInput("sim_x2", "X\u2082: AI Lifeguard Units", min = 2, max = 30, value = 14, step = 1, post = " units"),
              sliderInput("sim_x3", "X\u2083: Coastal Accessibility Score", min = 5.0, max = 10.0, value = 8.8, step = 0.1),
              uiOutput("goal_seek_prediction_ui"),
              uiOutput("goal_seek_note_ui"),
              actionButton("reset_ols_sliders", tr("reset_defaults", lang), class = "btn-reset-pill", style = "width: 100%;")
            )
          ),
          column(8,
            uiOutput("ols_diagnostics_kpi_ui"),
            div(style = "margin-bottom: 16px;",
              div(style = "font-size: 13.5px; font-weight: 800; color: #03045E; margin-bottom: 6px;",
                tags$i(class = "fa-solid fa-table"), " ", tr("reg_table_title", lang)),
              DT::dataTableOutput("table_ols_coefficients")
            ),
            div(style = "margin-bottom: 16px;",
              div(style = "font-size: 13.5px; font-weight: 800; color: #03045E; margin-bottom: 6px;",
                tags$i(class = "fa-solid fa-chart-line"), " ", tr("fit_plot_title", lang)),
              plotlyOutput("plot_ols_fit", height = "280px")
            ),
            div(style = "background: rgba(202, 240, 248, 0.45); border: 1px solid var(--c-ice); border-radius: 14px; padding: 14px;",
              div(style = "font-size: 12.5px; font-weight: 800; color: #03045E; margin-bottom: 6px;",
                tags$i(class = "fa-solid fa-lightbulb"), " ", tr("interpretation_title", lang)),
              uiOutput("ols_interpretation_text_ui")
            )
          )
        )
      )

    } else if (tab == "tab_unique") {
      # ======== TAB 4: BIOSYNC RADAR & BUSINESS IDEAS ========
      div(class = "glass-box",
        div(class = "box-header-title", tags$i(class = "fa-solid fa-shield-heart", style = "color: #D48B60;"), tr("radar_title", lang)),
        div(class = "box-header-subtitle", tr("radar_sub", lang)),
        fluidRow(
          column(4,
            div(style = "background: rgba(202, 240, 248, 0.45); border: 1px solid var(--c-ice); border-radius: 16px; padding: 16px; margin-bottom: 16px;",
              div(style = "font-size: 12px; font-weight: 800; color: #03045E; margin-bottom: 8px;",
                tags$i(class = "fa-solid fa-wand-magic-sparkles"), " 1-Click Microclimate Presets:"),
              div(style = "display: flex; gap: 6px; flex-wrap: wrap; margin-bottom: 14px;",
                actionButton("preset_morning", tr("preset_morning", lang), class = "btn-scenario-preset"),
                actionButton("preset_heatwave", tr("preset_heatwave", lang), class = "btn-scenario-preset"),
                actionButton("preset_evening", tr("preset_evening", lang), class = "btn-scenario-preset")
              ),
              sliderInput("bio_temp", tags$span(style = "color: #03045E; font-weight: 700;", tr("temp_label", lang)), min = 24, max = 42, value = 32, step = 0.5, post = " \u00b0C"),
              sliderInput("bio_humidity", tags$span(style = "color: #03045E; font-weight: 700;", tr("humidity_label", lang)), min = 30, max = 95, value = 65, step = 1, post = " %"),
              sliderInput("bio_uv", tags$span(style = "color: #03045E; font-weight: 700;", tr("uv_label", lang)), min = 1, max = 14, value = 8, step = 1),
              sliderInput("bio_age", tags$span(style = "color: #03045E; font-weight: 700;", tr("age_label", lang)), min = 60, max = 88, value = 72, step = 1, post = " Yrs"),
              selectInput("bio_benchmark_country",
                label = tags$span(style = "color: #03045E; font-weight: 700;", tr("benchmark_label", lang)),
                choices = c("None (Pure Simulation)" = "NONE", "Australia", "Costa Rica", "Japan", "Spain"),
                selected = "Japan"
              )
            )
          ),
          column(8,
            uiOutput("thermal_stress_alert_box"),
            fluidRow(
              column(7, plotlyOutput("plot_bio_radar", height = "320px"), uiOutput("radar_pillars_telemetry")),
              column(5,
                div(style = "background: rgba(255, 255, 255, 0.75); border: 1px solid var(--c-ice); border-radius: 16px; padding: 14px; min-height: 360px;",
                  div(style = "font-size: 13px; font-weight: 800; color: #03045E; margin-bottom: 4px;",
                    tags$i(class = "fa-solid fa-lightbulb"), " ", tr("directives_title", lang)),
                  div(style = "font-size: 11px; color: #5F7A96; margin-bottom: 12px;", tr("directives_sub", lang)),
                  uiOutput("smart_policy_text")
                )
              )
            )
          )
        ),
        hr(style = "border-color: rgba(144, 224, 239, 0.5); margin: 26px 0;"),
        div(
          div(style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 6px; flex-wrap: wrap; gap: 10px;",
            div(class = "box-header-title", style = "margin-bottom: 0;",
              tags$i(class = "fa-solid fa-briefcase", style = "color: #0077B6;"),
              " ", tr("business_title", lang)),
            uiOutput("radar_gap_telemetry_badge_ui")
          ),
          div(class = "box-header-subtitle", tr("business_sub", lang)),
          fluidRow(
            column(6,
              selectInput("biz_country_filter", "Filter Opportunities by Country Focus:",
                choices = c("All Countries & Global" = "All", "Australia", "Costa Rica", "Japan", "Spain"),
                selected = "All")
            ),
            column(6,
              selectInput("biz_category_filter",
                label = tr("filter_cat", lang),
                choices = c("All Opportunity Sectors" = "All",
                  "Thermal & Microclimate Comfort" = "Thermal & Microclimate Comfort",
                  "Mobility & Universal Access" = "Mobility & Universal Access",
                  "Digital Health & Biometric Safety" = "Digital Health & Biometric Safety",
                  "Coastal Wellness & Thalassotherapy" = "Coastal Wellness & Thalassotherapy"),
                selected = "All")
            )
          ),
          uiOutput("business_ideas_grid_ui")
        )
      )

    } else if (tab == "tab_beaches") {
      # ======== TAB 5: BEACH RECS & LIVE TRACKING ========
      div(class = "glass-box",
        div(class = "box-header-title", tags$i(class = "fa-solid fa-map-location-dot", style = "color: #059669;"), tr("topsis_title", lang)),
        div(class = "box-header-subtitle", tr("topsis_sub", lang)),
        div(style = "background: rgba(202, 240, 248, 0.7); border: 1.5px solid var(--c-ice); border-radius: 16px; padding: 12px 18px; margin-bottom: 18px; display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 12px;",
          div(style = "display: flex; align-items: center; gap: 14px; flex-wrap: wrap;",
            checkboxInput("live_tracking_enabled", tags$strong("Enable Live Telemetry Polling (Simulated IoT Sensors)"), value = TRUE),
            selectInput("tracking_interval_sec", "Polling Interval:", choices = c("3 Seconds" = 3, "5 Seconds" = 5, "10 Seconds" = 10, "30 Seconds" = 30), selected = 5, width = "130px")
          ),
          div(style = "display: flex; align-items: center; gap: 10px;",
            actionButton("manual_refresh_telemetry", tr("refresh_now", lang), class = "btn-scenario-preset", icon = icon("rotate")),
            div(class = "telemetry-live-badge",
              uiOutput("live_sync_timestamp_ui")
            )
          )
        ),
        fluidRow(
          column(7,
            uiOutput("live_beach_google_map_ui")
          ),
          column(5,
            div(class = "topsis-rank-card",
              div(style = "font-size: 14px; font-weight: 800; color: #03045E; margin-bottom: 8px; display: flex; align-items: center; gap: 8px;",
                tags$i(class = "fa-solid fa-bullseye", style = "color: #0077B6; font-size: 16px;"),
                tr("track_beach", lang)),
              div(style = "display: flex; gap: 6px; flex-wrap: wrap; margin-bottom: 10px;",
                actionButton("btn_pick_1", label = "#1 Las Canteras", class = "btn-scenario-preset", style = "font-size: 11px; padding: 4px 8px;"),
                actionButton("btn_pick_2", label = "#2 Malvarrosa", class = "btn-scenario-preset", style = "font-size: 11px; padding: 4px 8px;"),
                actionButton("btn_pick_3", label = "#3 Shirahama", class = "btn-scenario-preset", style = "font-size: 11px; padding: 4px 8px;"),
                actionButton("btn_pick_8", label = "#8 Palma", class = "btn-scenario-preset", style = "font-size: 11px; padding: 4px 8px;"),
                actionButton("btn_pick_12", label = "#12 Bondi", class = "btn-scenario-preset", style = "font-size: 11px; padding: 4px 8px;")
              ),
              div(style = "margin-bottom: 12px;",
                selectInput(
                  "focus_beach_select",
                  label = NULL,
                  choices = setNames(
                    as.character(beaches_ranked$id),
                    paste0("#", beaches_ranked$rank, " ", beaches_ranked$beach_name, " (", beaches_ranked$country_code, ") \u2014 TOPSIS: ", beaches_ranked$topsis_score)
                  ),
                  selected = as.character(isolate(current_selected_beach_id())),
                  selectize = FALSE,
                  width = "100%"
                )
              ),
              hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 12px 0;"),
              uiOutput("selected_beach_telemetry_ui")
            )
          )
        ),
        hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 20px 0;"),
        div(style = "margin-top: 14px;",
          div(style = "font-size: 14px; font-weight: 800; color: #03045E; margin-bottom: 6px;",
            tags$i(class = "fa-solid fa-ranking-star"),
            " TOPSIS Senior Beach Preference Ranking & Biophysical Breakdown:"),
          DT::dataTableOutput("table_beaches_topsis")
        )
      )
    } else if (tab == "tab_aurawave") {
      # ======== TAB 6: AURAWAVE PRODUCT SPOTLIGHT ========
      div(class = "glass-box",
        div(class = "box-header-title",
          tags$i(class = "fa-solid fa-wave-square", style = "color: #2FB8C6;"),
          tr("aurawave_title", lang)),
        div(class = "box-header-subtitle", tr("aurawave_eyebrow", lang)),

        div(style = "background: linear-gradient(135deg, #E7F4F9 0%, #F3FAFD 100%); border: 2px solid #2FB8C6; border-radius: 18px; padding: 22px; display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 18px;",
          div(style = "flex: 1 1 420px;",
            div(style = "font-size: 13.5px; line-height: 1.7; color: #163A4D; font-weight: 600;",
              tr("aurawave_desc", lang)),
            tags$a(
              href = "https://wbapp-inw70oshyw18wwvfk6kzq7.apps.workbuddy.host/?sharecode=BJSIMEFDZO",
              target = "_blank",
              rel = "noopener noreferrer",
              class = "btn btn-aurawave-cta",
              style = "display: inline-flex; align-items: center; margin-top: 16px;",
              tags$i(class = "fa-solid fa-arrow-up-right-from-square", style = "margin-right: 8px;"),
              tr("aurawave_cta", lang)
            )
          ),
          tags$img(
            src = "www/aw3.jpg",
            alt = "AuraWave haptic band worn at the beach",
            style = "width: 100%; max-width: 330px; height: 230px; object-fit: cover; border-radius: 14px; border: 2px solid #A8E2EC; box-shadow: 0 8px 20px rgba(3, 4, 94, 0.15); display: block;"
          )
        ),

        div(style = "display: grid; grid-template-columns: repeat(3, 1fr); gap: 12px; margin-top: 18px;",
          div(style = "background: rgba(255, 255, 255, 0.95); border: 1.5px solid #A8E2EC; border-radius: 14px; padding: 16px; font-size: 12.5px; font-weight: 700; line-height: 1.5; color: #163A4D;",
            div(style = "font-size: 22px; color: #2FB8C6; margin-bottom: 8px;", tags$i(class = "fa-solid fa-droplet")),
            tr("aurawave_f1", lang)),
          div(style = "background: rgba(255, 255, 255, 0.95); border: 1.5px solid #A8E2EC; border-radius: 14px; padding: 16px; font-size: 12.5px; font-weight: 700; line-height: 1.5; color: #163A4D;",
            div(style = "font-size: 22px; color: #D92D20; margin-bottom: 8px;", tags$i(class = "fa-solid fa-triangle-exclamation")),
            tr("aurawave_f2", lang)),
          div(style = "background: rgba(255, 255, 255, 0.95); border: 1.5px solid #A8E2EC; border-radius: 14px; padding: 16px; font-size: 12.5px; font-weight: 700; line-height: 1.5; color: #163A4D;",
            div(style = "font-size: 22px; color: #1E83BC; margin-bottom: 8px;", tags$i(class = "fa-solid fa-heart-pulse")),
            tr("aurawave_f3", lang))
        ),

        hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 22px 0;"),
        div(style = "font-size: 15px; font-weight: 800; color: #03045E; margin-bottom: 12px;",
          tags$i(class = "fa-solid fa-list-check", style = "color: #2FB8C6; margin-right: 6px;"),
          tr("aurawave_steps_title", lang)),
        div(style = "display: grid; grid-template-columns: repeat(2, 1fr); gap: 10px;",
          div(style = "background: rgba(202, 240, 248, 0.5); border-radius: 12px; padding: 13px; font-size: 12px; font-weight: 700; color: #163A4D;",
            tags$span(style = "display: inline-flex; align-items: center; justify-content: center; width: 24px; height: 24px; border-radius: 50%; background: #2FB8C6; color: #fff; margin-right: 8px;", "1"),
            tr("aurawave_s1", lang)),
          div(style = "background: rgba(202, 240, 248, 0.5); border-radius: 12px; padding: 13px; font-size: 12px; font-weight: 700; color: #163A4D;",
            tags$span(style = "display: inline-flex; align-items: center; justify-content: center; width: 24px; height: 24px; border-radius: 50%; background: #2FB8C6; color: #fff; margin-right: 8px;", "2"),
            tr("aurawave_s2", lang)),
          div(style = "background: rgba(202, 240, 248, 0.5); border-radius: 12px; padding: 13px; font-size: 12px; font-weight: 700; color: #163A4D;",
            tags$span(style = "display: inline-flex; align-items: center; justify-content: center; width: 24px; height: 24px; border-radius: 50%; background: #2FB8C6; color: #fff; margin-right: 8px;", "3"),
            tr("aurawave_s3", lang)),
          div(style = "background: rgba(202, 240, 248, 0.5); border-radius: 12px; padding: 13px; font-size: 12px; font-weight: 700; color: #163A4D;",
            tags$span(style = "display: inline-flex; align-items: center; justify-content: center; width: 24px; height: 24px; border-radius: 50%; background: #2FB8C6; color: #fff; margin-right: 8px;", "4"),
            tr("aurawave_s4", lang))
        ),

        hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 22px 0;"),
        div(style = "font-size: 15px; font-weight: 800; color: #03045E; margin-bottom: 10px;",
          tags$i(class = "fa-solid fa-microchip", style = "color: #2FB8C6; margin-right: 6px;"),
          tr("aurawave_specs_title", lang)),
        div(style = "font-size: 12.5px; font-weight: 800; color: #1E83BC; background: rgba(255, 255, 255, 0.9); border: 1.5px solid #A8E2EC; border-radius: 12px; padding: 14px;",
          tags$i(class = "fa-solid fa-bolt", style = "margin-right: 6px;"),
          tr("aurawave_specs", lang)),

        hr(style = "border-color: rgba(144, 224, 239, 0.4); margin: 22px 0;"),
        div(style = "font-size: 15px; font-weight: 800; color: #03045E; margin-bottom: 4px;",
          tags$i(class = "fa-solid fa-images", style = "color: #2FB8C6; margin-right: 6px;"),
          tr("aurawave_gallery_title", lang)),
        div(style = "font-size: 11.5px; color: #5F7A96; font-weight: 700; margin-bottom: 14px;",
          tr("aurawave_gallery_hint", lang)),
        div(
          class = "aw-showcase-grid",
          # Hero shot - band worn at the coast (wide landscape source)
          div(class = "aw-shot aw-shot--hero",
            tags$img(src = "www/aw7.jpg", alt = "AuraWave worn at sunset by the sea"),
            div(class = "aw-shot-badge", "01 / AuraWave"),
            div(class = "aw-shot-caption", tr("aw_cap_lifestyle", lang))
          ),
          # Tall editorial shot - band on wrist
          div(class = "aw-shot aw-shot--portrait",
            tags$img(src = "www/aw3.jpg", alt = "AuraWave haptic band on wrist"),
            div(class = "aw-shot-badge", "02 / AuraWave"),
            div(class = "aw-shot-caption", tr("aw_cap_safety", lang))
          ),
          # Two wide lifestyle frames
          div(class = "aw-shot aw-shot--wide",
            tags$img(src = "www/aw8.jpg", alt = "AuraWave showing a haptic alert at sunset"),
            div(class = "aw-shot-badge", "03 / AuraWave"),
            div(class = "aw-shot-caption", tr("aw_cap_safety", lang))
          ),
          div(class = "aw-shot aw-shot--half",
            tags$img(src = "www/aw5.jpg", alt = "AuraWave band detail view"),
            div(class = "aw-shot-badge", "04")
          ),
          div(class = "aw-shot aw-shot--half",
            tags$img(src = "www/aw4.jpg", alt = "AuraWave clasp detail"),
            div(class = "aw-shot-badge", "05")
          ),
          # Three product/design shots in a row
          div(class = "aw-shot aw-shot--small",
            tags$img(src = "www/aw1.jpg", alt = "AuraWave teal band product view"),
            div(class = "aw-shot-badge", "06"),
            div(class = "aw-shot-caption", tr("aw_cap_design", lang))
          ),
          div(class = "aw-shot aw-shot--small",
            tags$img(src = "www/aw2.jpg", alt = "AuraWave band side profile"),
            div(class = "aw-shot-badge", "07"),
            div(class = "aw-shot-caption", tr("aw_cap_design", lang))
          ),
          div(class = "aw-shot aw-shot--small",
            tags$img(src = "www/aw6.jpg", alt = "AuraWave charging case"),
            div(class = "aw-shot-badge", "08"),
            div(class = "aw-shot-caption", tr("aw_cap_design", lang))
          )
        )
      )
    }
  })
  # Reactive Language - driven by pill buttons
  app_lang <- reactiveVal("en")

  current_lang <- reactive({ app_lang() })

  # Language pill button handlers
  observeEvent(input$lang_en, {
    app_lang("en")
    session$sendCustomMessage("set_lang_active", "lang_en")
  })
  observeEvent(input$lang_es, {
    app_lang("es")
    session$sendCustomMessage("set_lang_active", "lang_es")
  })
  observeEvent(input$lang_ja, {
    app_lang("ja")
    session$sendCustomMessage("set_lang_active", "lang_ja")
  })
  observeEvent(input$lang_id, {
    app_lang("id")
    session$sendCustomMessage("set_lang_active", "lang_id")
  })
  
  # Master Panel Data
  panel_data <- reactive({
    get_supabase_data()
  })

  # One reactive state drives both header badges, so they can never disagree
  # with the dataset actually used by the analysis tabs.
  data_source_status <- reactive({
    df <- panel_data()
    src <- attr(df, "data_source", exact = TRUE)
    if (is.null(src) || !(src %in% c("supabase", "fallback"))) src <- "fallback"
    list(source = src, n = nrow(df))
  })

  # Tab Navigation Event Listeners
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
  observeEvent(input$side_tab_beaches, {
    active_tab("tab_beaches")
    session$sendCustomMessage("activate_side_btn", "side_tab_beaches")
  })
  observeEvent(input$side_tab_aurawave, {
    active_tab("tab_aurawave")
    session$sendCustomMessage("activate_side_btn", "side_tab_aurawave")
  })
  
  # Quick Country Click from Header Shelf
  observeEvent(input$quick_country_click, {
    c_name <- input$quick_country_click
    updateSelectInput(session, "filter_country", selected = c_name)
    updateSelectInput(session, "biz_country_filter", selected = c_name)
    active_tab("tab_data")
    session$sendCustomMessage("activate_side_btn", "side_tab_data")
  })

  # Reset Data Filters
  observeEvent(input$reset_filter_btn, {
    updateSelectInput(session, "filter_country", selected = "All Countries (All 4)")
    updateSliderInput(session, "filter_year", value = c(2014, 2026))
  })

  # ----------------------------------------------------------------------------
  # MULTILINGUAL UI OUTPUT BINDINGS
  # ----------------------------------------------------------------------------
  output$lbl_tab_data_btn <- renderUI({ tagList(tags$i(class = "fa-solid fa-table-cells"), paste0(" ", tr("tab_data", current_lang()))) })
  output$lbl_tab_viz_btn <- renderUI({ tagList(tags$i(class = "fa-solid fa-chart-line"), paste0(" ", tr("tab_viz", current_lang()))) })
  output$lbl_tab_ols_btn <- renderUI({ tagList(tags$i(class = "fa-solid fa-calculator"), paste0(" ", tr("tab_ols", current_lang()))) })
  output$lbl_tab_bio_btn <- renderUI({ tagList(tags$i(class = "fa-solid fa-shield-heart"), paste0(" ", tr("tab_bio", current_lang()))) })
  output$lbl_tab_beaches_btn <- renderUI({ tagList(tags$i(class = "fa-solid fa-map-location-dot"), paste0(" ", tr("tab_beaches", current_lang()))) })
  output$lbl_tab_aurawave_btn <- renderUI({ tagList(tags$i(class = "fa-solid fa-wave-square"), paste0(" ", tr("tab_aurawave", current_lang()))) })
  output$lbl_cohort_title <- renderUI({ tr("cohort_title", current_lang()) })
  output$lbl_cohort_sub <- renderUI({ tr("cohort_sub", current_lang()) })
  output$header_app_title_ui <- renderUI({ tr("app_title", current_lang()) })
  output$header_app_sub_ui <- renderUI({ tr("app_subtitle", current_lang()) })
  output$academic_footer_ui <- renderUI({ tr("footer_text", current_lang()) })

  output$header_data_source_ui <- renderUI({
    status <- data_source_status()
    is_live <- identical(status$source, "supabase")
    badge_style <- if (is_live) {
      "background: rgba(16, 185, 129, 0.15); color: #047857; border: 1px solid #10b981;"
    } else {
      "background: rgba(245, 158, 11, 0.15); color: #92400e; border: 1px solid #f59e0b;"
    }
    dot_style <- if (is_live) "background: #10b981; box-shadow: 0 0 8px #10b981;" else
      "background: #f59e0b; box-shadow: 0 0 8px #f59e0b;"
    div(
      class = "telemetry-live-badge",
      style = badge_style,
      title = if (is_live) "Supabase REST API" else "Bundled fallback dataset",
      span(class = "telemetry-live-dot", style = dot_style),
      span(tr(if (is_live) "data_source_live" else "data_source_fallback", current_lang()))
    )
  })

  output$header_n_obs_ui <- renderUI({
    status <- data_source_status()
    div(
      style = "background: rgba(202, 240, 248, 0.7); border: 1px solid var(--c-cyan); color: #03045E; padding: 4px 12px; border-radius: 20px; font-size: 11px; font-weight: 700;",
      sprintf(tr("observation_count", current_lang()), format(status$n, big.mark = ","))
    )
  })

  # Tab 1 Translations
  output$t1_title_ui <- renderUI({
    df <- panel_data()
    n_countries <- if ("country_name" %in% names(df)) length(unique(df$country_name)) else 0
    n_years <- if ("year" %in% names(df)) length(unique(df$year)) else 0
    yr_min <- if (n_years > 0) min(df$year, na.rm = TRUE) else ""
    yr_max <- if (n_years > 0) max(df$year, na.rm = TRUE) else ""
    sprintf(
      tr("panel_title_fmt", current_lang()),
      format(nrow(df), big.mark = ","), n_countries, n_years, yr_min, yr_max
    )
  })

  output$t2_total_obs_ui <- renderUI({
    status <- data_source_status()
    format(status$n, big.mark = ",")
  })
  output$active_filter_chip_ui <- renderUI({
    c_val <- input$filter_country
    y_val <- input$filter_year
    tagList(
      tags$span(
        style = "background: rgba(202, 240, 248, 0.6); padding: 4px 12px; border-radius: 12px; font-size: 12px; font-weight: 700; color: #03045E;",
        tags$i(class = "fa-solid fa-filter", style = "color: #0077B6;"),
        paste0(" ", tr("active_filter", current_lang()), " ", c_val, " · (", y_val[1], " - ", y_val[2], ")")
      )
    )
  })


  # Filtered Data Reactive. Used by EVERY analytical view (table, KPIs,
  # histogram, trends, correlation and OLS) so the filters mean the same thing
  # everywhere. Defaults keep it safe when Tab 1 inputs are not in the DOM.
  filtered_panel_data <- reactive({
    df <- panel_data()
    country_filter <- input$filter_country
    if (is.null(country_filter) || !nzchar(as.character(country_filter))) {
      country_filter <- "All Countries (All 4)"
    }
    if (country_filter != "All Countries (All 4)" && "country_name" %in% names(df)) {
      df <- df[df$country_name == country_filter, ]
    }
    year_filter <- input$filter_year
    if (is.null(year_filter) || length(year_filter) != 2 || any(is.na(year_filter))) {
      year_filter <- if (nrow(df) > 0) range(df$year, na.rm = TRUE) else c(NA, NA)
    }
    if (all(!is.na(year_filter)) && "year" %in% names(df)) {
      df <- df[df$year >= year_filter[1] & df$year <= year_filter[2], ]
    }
    df
  })

  # KPI Outputs
  output$stat_global_avg_stay <- renderText({
    df <- filtered_panel_data()
    if (nrow(df) == 0) return("N/A")
    paste0(round(mean(df$length_of_stay_days, na.rm = TRUE), 2), " Days")
  })
  
  output$stat_max_accessibility <- renderText({
    df <- filtered_panel_data()
    if (nrow(df) == 0) return("N/A")
    paste0(round(max(df$coastal_accessibility_score, na.rm = TRUE), 2), " / 10")
  })

  # Data Table Tab 1
  output$table_panel_dt <- DT::renderDataTable({
    df <- filtered_panel_data()
    display_df <- data.frame(
      Country = df$country_name,
      Code = df$country_code,
      Year = df$year,
      Total_Arrivals = format(df$international_tourist_arrivals, big.mark = ","),
      Senior_Arrivals = format(df$senior_arrivals, big.mark = ","),
      Pop65_Pct = paste0(df$population_65_pct, "%"),
      Length_of_Stay = paste0(df$length_of_stay_days, " Days"),
      Smart_Shade = df$smart_shade_density,
      AI_Lifeguard = df$ai_lifeguard_count,
      Accessibility = df$coastal_accessibility_score
    )
    DT::datatable(
      display_df,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        dom = "frtip"
      ),
      rownames = FALSE,
      class = "cell-border stripe"
    )
  })

  # Histogram Plot
  output$plot_histogram_stay <- renderPlotly({
    df <- filtered_panel_data()
    if (nrow(df) == 0) return(NULL)
    p <- plot_ly(
      x = df$length_of_stay_days,
      type = "histogram",
      marker = list(
        color = "#0077B6",
        line = list(color = "#00B4D8", width = 1.5)
      )
    ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(title = "Length of Stay (Days)", gridcolor = "rgba(144, 224, 239, 0.3)"),
        yaxis = list(title = "Frequency Count", gridcolor = "rgba(144, 224, 239, 0.3)"),
        margin = list(l = 40, r = 20, t = 20, b = 40)
      )
    p
  })

  # Multi-Country Trend Line Plot
  output$plot_multicountry_trend <- renderPlotly({
    df <- filtered_panel_data()
    if (nrow(df) == 0) return(NULL)
    metric <- input$trend_metric
    if (is.null(metric) || !(metric %in% names(df))) metric <- "length_of_stay_days"

    p <- plot_ly(
      data = df,
      x = ~year,
      y = as.formula(paste0("~", metric)),
      color = ~country_name,
      colors = c("Australia" = "#0077B6", "Costa Rica" = "#CE1126", "Japan" = "#BC002D", "Spain" = "#F59E0B"),
      type = "scatter",
      mode = "lines+markers",
      line = list(width = 2.5),
      marker = list(size = 6)
    ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(title = "Year", gridcolor = "rgba(144, 224, 239, 0.3)"),
        yaxis = list(title = "Value", gridcolor = "rgba(144, 224, 239, 0.3)"),
        margin = list(l = 50, r = 20, t = 20, b = 40)
      )
    p
  })

  # Pearson Correlation Heatmap
  output$plot_correlation_heatmap <- renderPlotly({
    df <- filtered_panel_data()
    vars <- c("length_of_stay_days", "smart_shade_density", "ai_lifeguard_count", "coastal_accessibility_score", "population_65_pct", "senior_arrivals")
    clean_names <- c("Stay Days", "Shade Density", "AI Lifeguard", "Accessibility", "Pop 65%", "Senior Arrivals")
    vars <- vars[vars %in% names(df)]
    clean_names <- clean_names[seq_along(vars)]
    if (nrow(df) < 2 || length(vars) < 2) return(NULL)
    sub_df <- df[, vars, drop = FALSE]
    c_mat <- round(cor(sub_df, use = "complete.obs"), 2)
    if (anyNA(c_mat)) return(NULL)
    
    plot_ly(
      x = clean_names,
      y = clean_names,
      z = c_mat,
      type = "heatmap",
      colorscale = list(c(0, "#CAF0F8"), c(0.5, "#00B4D8"), c(1, "#03045E")),
      colorbar = list(title = "r")
    ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        margin = list(l = 80, r = 20, t = 20, b = 60)
      )
  })

  # ----------------------------------------------------------------------------
  # TAB 3: DYNAMIC ECONOMETRIC OLS REGRESSION
  # ----------------------------------------------------------------------------
  ols_model_reactive <- reactive({
    # Regression honours the same country/year filters as the rest of the
    # dashboard. Building the model from the unfiltered table made the KPI
    # chips and the regression sample disagree.
    df <- filtered_panel_data()
    dep_var <- input$ols_dep_var
    indep_vars <- input$ols_indep_vars
    if (length(indep_vars) == 0 || is.null(dep_var)) return(NULL)
    needed <- c(dep_var, indep_vars)
    if (!all(needed %in% names(df))) return(NULL)
    if (nrow(df) <= length(indep_vars) + 1) return(NULL)

    form_str <- paste(dep_var, "~", paste(indep_vars, collapse = " + "))
    fit <- tryCatch(lm(as.formula(form_str), data = df), error = function(e) NULL)
    if (is.null(fit)) return(NULL)

    # Robust standard errors calculation. All assignments are local to this
    # reactive: the previous <<- writes leaked into the global environment.
    coef_mat <- summary(fit)$coefficients
    has_robust <- FALSE
    if (isTRUE(input$ols_robust_se) && has_sandwich && has_lmtest) {
      robust_result <- tryCatch({
        vcov_hc <- sandwich::vcovHC(fit, type = "HC1")
        list(mat = as.matrix(lmtest::coeftest(fit, vcov. = vcov_hc)), ok = TRUE)
      }, error = function(e) NULL)
      if (!is.null(robust_result) && isTRUE(robust_result$ok)) {
        coef_mat <- robust_result$mat
        has_robust <- TRUE
      }
    }

    list(
      fit = fit,
      coef_mat = coef_mat,
      has_robust = has_robust,
      dep_var = dep_var,
      indep_vars = indep_vars,
      df = df
    )
  })

  output$ols_se_status_badge_ui <- renderUI({
    res <- ols_model_reactive()
    if (is.null(res)) return(NULL)
    if (res$has_robust) {
      tags$div(
        class = "telemetry-live-badge",
        style = "background: rgba(16, 185, 129, 0.15); color: #047857; border: 1px solid #10b981;",
        tags$i(class = "fa-solid fa-shield-halved"),
        tr("robust_active", current_lang())
      )
    } else {
      tags$div(
        class = "telemetry-live-badge",
        style = "background: rgba(0, 119, 182, 0.12); color: #0077B6; border: 1px solid var(--c-cyan);",
        tags$i(class = "fa-solid fa-scale-balanced"),
        tr("standard_ols", current_lang())
      )
    }
  })

  # Diagnostics KPI Badges
  output$ols_diagnostics_kpi_ui <- renderUI({
    res <- ols_model_reactive()
    if (is.null(res)) return(NULL)
    fit <- res$fit
    s <- summary(fit)
    r2_val <- round(s$r.squared, 4)
    adj_r2_val <- round(s$adj.r.squared, 4)
    rse_val <- round(s$sigma, 3)
    f_stat <- round(s$fstatistic[1], 2)
    n_obs <- nrow(res$df)

    div(
      class = "diag-kpi-grid",
      div(class = "diag-kpi-cell", div(class = "lbl", "R² DETERMINATION"), div(class = "val", r2_val)),
      div(class = "diag-kpi-cell", div(class = "lbl", "ADJUSTED R²"), div(class = "val", adj_r2_val)),
      div(class = "diag-kpi-cell", div(class = "lbl", "F-STATISTIC"), div(class = "val", f_stat)),
      div(class = "diag-kpi-cell", div(class = "lbl", "RESIDUAL SE"), div(class = "val", rse_val)),
      div(class = "diag-kpi-cell", div(class = "lbl", "SAMPLE SIZE (N)"), div(class = "val", n_obs))
    )
  })

  # Regression Coefficients Table
  output$table_ols_coefficients <- DT::renderDataTable({
    res <- ols_model_reactive()
    if (is.null(res)) return(NULL)
    c_mat <- res$coef_mat
    
    terms <- rownames(c_mat)
    estimates <- round(c_mat[, 1], 4)
    se <- round(c_mat[, 2], 4)
    t_val <- round(c_mat[, 3], 3)
    p_val <- c_mat[, 4]
    
    # 95% Confidence Intervals
    ci_lower <- round(estimates - 1.96 * se, 4)
    ci_upper <- round(estimates + 1.96 * se, 4)
    
    stars <- ifelse(p_val < 0.001, "***", ifelse(p_val < 0.01, "**", ifelse(p_val < 0.05, "*", ifelse(p_val < 0.1, ".", ""))))
    p_formatted <- ifelse(p_val < 0.0001, "< 0.0001", sprintf("%.4f", p_val))
    
    out_df <- data.frame(
      Regressor = terms,
      Estimate_Beta = estimates,
      Std_Error = se,
      t_Statistic = t_val,
      p_Value = paste(p_formatted, stars),
      CI_95_Lower = ci_lower,
      CI_95_Upper = ci_upper
    )
    
    DT::datatable(
      out_df,
      options = list(dom = "t", paging = FALSE),
      rownames = FALSE,
      class = "cell-border stripe"
    )
  })

  # Model Fit Scatter Plot (Fitted vs Actual)
  output$plot_ols_fit <- renderPlotly({
    res <- ols_model_reactive()
    if (is.null(res)) return(NULL)
    fit <- res$fit
    df <- res$df
    actual <- df[[res$dep_var]]
    fitted <- fitted(fit)
    
    plot_df <- data.frame(
      Country = df$country_name,
      Year = df$year,
      Actual = actual,
      Fitted = fitted,
      Residual = residuals(fit)
    )
    
    min_v <- min(c(actual, fitted))
    max_v <- max(c(actual, fitted))
    
    p <- plot_ly(
      data = plot_df,
      x = ~Fitted,
      y = ~Actual,
      color = ~Country,
      colors = c("Australia" = "#0077B6", "Costa Rica" = "#CE1126", "Japan" = "#BC002D", "Spain" = "#F59E0B"),
      type = "scatter",
      mode = "markers",
      marker = list(size = 8, opacity = 0.85)
    ) %>%
      add_lines(
        x = c(min_v, max_v),
        y = c(min_v, max_v),
        line = list(dash = "dash", color = "#5F7A96", width = 1.5),
        inherit = FALSE,
        name = "45° Perfect Fit"
      ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor = "rgba(0,0,0,0)",
        xaxis = list(title = "Model Fitted Values (Ŷ)", gridcolor = "rgba(144, 224, 239, 0.3)"),
        yaxis = list(title = "Actual Empirical Observations (Y)", gridcolor = "rgba(144, 224, 239, 0.3)"),
        margin = list(l = 50, r = 20, t = 20, b = 40)
      )
    p
  })

  # Interpretation Text - now derived from the fitted model instead of a
  # hard-coded "everything is positive and significant" narrative.
  output$ols_interpretation_text_ui <- renderUI({
    res <- ols_model_reactive()
    if (is.null(res)) return(NULL)
    s <- summary(res$fit)
    r2 <- round(s$r.squared * 100, 1)

    c_mat <- res$coef_mat
    term_mat <- c_mat[rownames(c_mat) != "(Intercept)", , drop = FALSE]
    est_values <- numeric(0)
    p_values <- numeric(0)
    if (nrow(term_mat) > 0 && ncol(term_mat) >= 4) {
      est_values <- suppressWarnings(as.numeric(term_mat[, 1]))
      p_values <- suppressWarnings(as.numeric(term_mat[, 4]))
    }
    sig_idx <- which(!is.na(p_values) & p_values < 0.05)

    sig_blocks <- if (length(sig_idx) == 0) {
      list(tags$p(
        style = "font-size: 12px; line-height: 1.5; color: #1E3A5F;",
        tags$strong(tr("ols_sig_label", current_lang())), tr("ols_no_sig", current_lang())
      ))
    } else {
      lapply(sig_idx, function(i) {
        var_name <- rownames(term_mat)[i]
        key <- if (!is.na(est_values[i]) && est_values[i] >= 0) "ols_sig_pos" else "ols_sig_neg"
        tags$p(
          style = "font-size: 12px; line-height: 1.5; color: #1E3A5F;",
          tags$strong(tr("ols_sig_label", current_lang())), sprintf(tr(key, current_lang()), var_name)
        )
      })
    }

    tagList(
      tags$p(
        style = "font-size: 12px; line-height: 1.5; color: #1E3A5F;",
        tags$strong(tr("ols_gof_label", current_lang())),
        sprintf(tr("ols_fit_fmt", current_lang()), r2, res$dep_var, nrow(res$df))
      ),
      sig_blocks,
      tags$p(
        style = "font-size: 12px; line-height: 1.5; color: #1E3A5F;",
        tags$strong(tr("ols_inf_label", current_lang())),
        tr(if (res$has_robust) "ols_robust_note" else "ols_classic_note", current_lang())
      )
    )
  })

  # Goal Seek: live OLS forecast driven by the three simulation sliders.
  # The forecast uses the same filtered sample as the regression panel.
  goal_seek_prediction <- reactive({
    df <- filtered_panel_data()
    needed <- c("length_of_stay_days", "smart_shade_density",
                "ai_lifeguard_count", "coastal_accessibility_score")
    if (!all(needed %in% names(df)) || nrow(df) < 5) return(NULL)

    x1 <- input$sim_x1; if (is.null(x1)) x1 <- 38
    x2 <- input$sim_x2; if (is.null(x2)) x2 <- 14
    x3 <- input$sim_x3; if (is.null(x3)) x3 <- 8.8

    fit <- tryCatch(
      lm(length_of_stay_days ~ smart_shade_density + ai_lifeguard_count + coastal_accessibility_score, data = df),
      error = function(e) NULL
    )
    if (is.null(fit)) return(NULL)

    pred <- tryCatch(
      as.numeric(predict(fit, newdata = data.frame(
        smart_shade_density = as.numeric(x1),
        ai_lifeguard_count = as.numeric(x2),
        coastal_accessibility_score = as.numeric(x3)
      ))),
      error = function(e) NA_real_
    )
    if (is.na(pred)) return(NULL)

    baseline <- mean(df$length_of_stay_days, na.rm = TRUE)
    scale_max <- max(c(df$length_of_stay_days, pred), na.rm = TRUE)
    list(pred = pred, baseline = baseline, delta = pred - baseline, scale_max = scale_max)
  })

  output$goal_seek_prediction_ui <- renderUI({
    p <- goal_seek_prediction()
    if (is.null(p)) return(NULL)
    pct <- max(0, min(100, round(100 * p$pred / p$scale_max)))
    delta_sign <- if (p$delta >= 0) "+" else ""
    div(
      class = "goal-prediction-card",
      div(class = "goal-sub", tr("goal_forecast_sub", current_lang())),
      div(class = "goal-value", sprintf("%.2f", p$pred), tags$small(" days")),
      div(class = "goal-track", div(style = paste0("width: ", pct, "%;"))),
      div(class = "goal-meta",
        span(span(style = "color:#CAF0F8;", tr("goal_predict_label", current_lang())), " ", tags$b(sprintf("%.2f", p$pred))),
        span(span(style = "color:#CAF0F8;", tr("goal_delta_label", current_lang())), " ",
             tags$b(paste0(delta_sign, sprintf("%.2f", p$delta))))
      )
    )
  })

  # Goal-Seek target buttons now solve the fitted equation INVERSELY instead
  # of applying arbitrary slider values. The solver walks the three sliders
  # from their defaults toward the target and respects their real bounds.
  goal_target_solution <- reactiveVal(NULL)

  solve_goal_target <- function(target) {
    df <- filtered_panel_data()
    needed <- c("length_of_stay_days", "smart_shade_density",
                "ai_lifeguard_count", "coastal_accessibility_score")
    if (!all(needed %in% names(df)) || nrow(df) < 5) return(NULL)
    fit <- tryCatch(
      lm(length_of_stay_days ~ smart_shade_density + ai_lifeguard_count + coastal_accessibility_score, data = df),
      error = function(e) NULL
    )
    if (is.null(fit)) return(NULL)

    b <- coef(fit)
    ic <- if ("(Intercept)" %in% names(b)) as.numeric(b[["(Intercept)"]]) else 0
    b1 <- if ("smart_shade_density" %in% names(b)) as.numeric(b[["smart_shade_density"]]) else 0
    b2 <- if ("ai_lifeguard_count" %in% names(b)) as.numeric(b[["ai_lifeguard_count"]]) else 0
    b3 <- if ("coastal_accessibility_score" %in% names(b)) as.numeric(b[["coastal_accessibility_score"]]) else 0

    # Small filtered samples can produce aliased (NA) coefficients. Treat them
    # as zero so the solver degrades gracefully instead of throwing on if().
    if (length(ic) != 1 || is.na(ic)) ic <- 0
    if (length(b1) != 1 || is.na(b1)) b1 <- 0
    if (length(b2) != 1 || is.na(b2)) b2 <- 0
    if (length(b3) != 1 || is.na(b3)) b3 <- 0

    vals <- c(x1 = 38, x2 = 14, x3 = 8.8)
    rem <- target - (ic + b1 * vals[["x1"]] + b2 * vals[["x2"]] + b3 * vals[["x3"]])

    if (abs(b1) > 1e-8) {
      orig <- vals[["x1"]]
      candidate <- orig + rem / b1
      vals[["x1"]] <- min(75, max(15, candidate))
      rem <- rem - b1 * (vals[["x1"]] - orig)
    }
    if (abs(b2) > 1e-8) {
      orig <- vals[["x2"]]
      candidate <- orig + rem / b2
      vals[["x2"]] <- min(30, max(2, candidate))
      rem <- rem - b2 * (vals[["x2"]] - orig)
    }
    if (abs(b3) > 1e-8) {
      orig <- vals[["x3"]]
      candidate <- orig + rem / b3
      vals[["x3"]] <- min(10, max(5, candidate))
      rem <- rem - b3 * (vals[["x3"]] - orig)
    }

    vals[["x1"]] <- round(vals[["x1"]])
    vals[["x2"]] <- round(vals[["x2"]])
    vals[["x3"]] <- round(vals[["x3"]], 1)
    achieved <- ic + b1 * vals[["x1"]] + b2 * vals[["x2"]] + b3 * vals[["x3"]]

    list(
      target = target, x1 = vals[["x1"]], x2 = vals[["x2"]], x3 = vals[["x3"]],
      achieved = achieved, reachable = abs(achieved - target) < 0.15
    )
  }

  apply_goal_target <- function(target) {
    sol <- solve_goal_target(target)
    if (is.null(sol)) return(invisible(NULL))
    updateSliderInput(session, "sim_x1", value = sol$x1)
    updateSliderInput(session, "sim_x2", value = sol$x2)
    updateSliderInput(session, "sim_x3", value = sol$x3)
    goal_target_solution(sol)
    invisible(NULL)
  }

  output$goal_seek_note_ui <- renderUI({
    sol <- goal_target_solution()
    note <- if (is.null(sol)) {
      tr("goal_scenario_note", current_lang())
    } else if (isTRUE(sol$reachable)) {
      sprintf(
        tr("goal_solved_fmt", current_lang()),
        sol$target,
        sprintf("%.0f", sol$x1), sprintf("%.0f", sol$x2), sprintf("%.1f", sol$x3)
      )
    } else {
      sprintf(tr("goal_unreachable_fmt", current_lang()), sol$target)
    }
    div(style = "font-size: 10.5px; color: #5F7A96; margin-top: 6px; line-height: 1.45;", note)
  })

  # Goal Seek Button Event Handlers
  observeEvent(input$target_10days, apply_goal_target(10))
  observeEvent(input$target_12days, apply_goal_target(12))
  observeEvent(input$target_14days, apply_goal_target(14))
  observeEvent(input$reset_ols_sliders, {
    updateSliderInput(session, "sim_x1", value = 38)
    updateSliderInput(session, "sim_x2", value = 14)
    updateSliderInput(session, "sim_x3", value = 8.8)
    goal_target_solution(NULL)
  })

  # ----------------------------------------------------------------------------
  # TAB 4: BIOSYNC RADAR & BUSINESS IDEAS MODULE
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

  # BioSync Radar Scores Reactive
  bio_scores <- reactive({
    temp <- input$bio_temp
    hum <- input$bio_humidity
    uv <- input$bio_uv
    age <- input$bio_age
    
    thermal <- max(10, min(100, round(100 - (temp - 24) * 4.2 - (hum - 50) * 0.4)))
    hydration <- max(15, min(100, round(100 - (hum * 0.35) - (temp * 0.7))))
    mobility <- max(20, min(100, round(96 - (age - 60) * 1.1 - (if (temp > 33) 12 else 0))))
    recovery <- max(15, min(100, round(94 - (uv * 3.5) - (if (temp > 35) 15 else 0))))
    
    list(thermal = thermal, hydration = hydration, mobility = mobility, recovery = recovery)
  })

  output$thermal_stress_alert_box <- renderUI({
    sc <- bio_scores()
    avg_sc <- mean(c(sc$thermal, sc$hydration, sc$mobility, sc$recovery))
    
    if (avg_sc >= 75) {
      div(
        style = "background: rgba(220, 252, 231, 0.85); border: 1.5px solid #86efac; color: #14532d; border-radius: 16px; padding: 14px 18px; margin-bottom: 16px; display: flex; align-items: center; gap: 14px;",
        tags$i(class = "fa-solid fa-circle-check", style = "font-size: 24px;"),
        div(
          div(style = "font-weight: 800; font-size: 13.5px;", "STATUS: OPTIMAL BIOCLIMATIC COMFORT ZONE"),
          div(style = "font-size: 11.5px;", "Microclimatic conditions are safe for elderly visitors. Minimal physiological thermal strain.")
        )
      )
    } else if (avg_sc >= 50) {
      div(
        style = "background: rgba(254, 249, 195, 0.85); border: 1.5px solid #fde047; color: #713f12; border-radius: 16px; padding: 14px 18px; margin-bottom: 16px; display: flex; align-items: center; gap: 14px;",
        tags$i(class = "fa-solid fa-triangle-exclamation", style = "font-size: 24px;"),
        div(
          div(style = "font-weight: 800; font-size: 13.5px;", "STATUS: MODERATE THERMAL STRAIN ADVISORY"),
          div(style = "font-size: 11.5px;", "Elevated temperatures require automated shade canopy deployment and electrolyte rehydration checkpoints.")
        )
      )
    } else {
      div(
        style = "background: rgba(254, 226, 226, 0.85); border: 1.5px solid #fca5a5; color: #7f1d1d; border-radius: 16px; padding: 14px 18px; margin-bottom: 16px; display: flex; align-items: center; gap: 14px;",
        tags$i(class = "fa-solid fa-skull-crossbones", style = "font-size: 24px;"),
        div(
          div(style = "font-weight: 800; font-size: 13.5px;", "STATUS: CRITICAL HEATWAVE & UV WARNING"),
          div(style = "font-size: 11.5px;", "High danger of heat exhaustion for seniors aged 65+. Immediate cooling mist and indoor retreat protocols advised.")
        )
      )
    }
  })

  # BioSync Radar Plot
  output$plot_bio_radar <- renderPlotly({
    sc <- bio_scores()
    categories <- c("Thermal Comfort", "Hydration Balance", "Mobility Ease", "Physical Recovery")
    values <- c(sc$thermal, sc$hydration, sc$mobility, sc$recovery)
    
    p <- plot_ly(
      type = "scatterpolar",
      r = c(values, values[1]),
      theta = c(categories, categories[1]),
      fill = "toself",
      fillcolor = "rgba(0, 180, 216, 0.35)",
      line = list(color = "#0077B6", width = 2.5),
      name = "Simulated Senior"
    )
    
    # Optional benchmark
    bm <- input$bio_benchmark_country
    if (bm != "NONE") {
      bm_vals <- switch(bm,
        "Australia" = c(82, 85, 88, 84),
        "Costa Rica" = c(78, 80, 82, 86),
        "Japan" = c(92, 90, 95, 94),
        "Spain" = c(88, 84, 91, 89)
      )
      p <- p %>% add_trace(
        r = c(bm_vals, bm_vals[1]),
        theta = c(categories, categories[1]),
        fill = "none",
        line = list(dash = "dot", color = "#D48B60", width = 2),
        name = paste(bm, "Benchmark")
      )
    }
    
    p %>% layout(
      polar = list(
        radialaxis = list(visible = TRUE, range = c(0, 100), gridcolor = "rgba(144, 224, 239, 0.4)"),
        angularaxis = list(gridcolor = "rgba(144, 224, 239, 0.4)")
      ),
      paper_bgcolor = "rgba(0,0,0,0)",
      margin = list(l = 30, r = 30, t = 20, b = 20)
    )
  })

  output$radar_pillars_telemetry <- renderUI({
    sc <- bio_scores()
    div(
      style = "display: grid; grid-template-columns: repeat(4, 1fr); gap: 8px; margin-top: 10px;",
      div(style = "background: rgba(202, 240, 248, 0.5); padding: 8px; border-radius: 12px; text-align: center;", div(style = "font-size: 10px; color: #5F7A96; font-weight: 700;", "THERMAL"), div(style = "font-size: 15px; font-weight: 800; color: #03045E;", sc$thermal)),
      div(style = "background: rgba(202, 240, 248, 0.5); padding: 8px; border-radius: 12px; text-align: center;", div(style = "font-size: 10px; color: #5F7A96; font-weight: 700;", "HYDRATION"), div(style = "font-size: 15px; font-weight: 800; color: #03045E;", sc$hydration)),
      div(style = "background: rgba(202, 240, 248, 0.5); padding: 8px; border-radius: 12px; text-align: center;", div(style = "font-size: 10px; color: #5F7A96; font-weight: 700;", "MOBILITY"), div(style = "font-size: 15px; font-weight: 800; color: #03045E;", sc$mobility)),
      div(style = "background: rgba(202, 240, 248, 0.5); padding: 8px; border-radius: 12px; text-align: center;", div(style = "font-size: 10px; color: #5F7A96; font-weight: 700;", "RECOVERY"), div(style = "font-size: 15px; font-weight: 800; color: #03045E;", sc$recovery))
    )
  })

  output$smart_policy_text <- renderUI({
    sc <- bio_scores()
    temp <- input$bio_temp
    uv <- input$bio_uv
    
    tagList(
      if (temp >= 33) tags$div(style = "margin-bottom: 8px; font-size: 11.5px; color: #7f1d1d;", tags$strong("🚨 Mist Cooling Activation: "), "Trigger automated beach mist atomizers along access ramps."),
      if (uv >= 8) tags$div(style = "margin-bottom: 8px; font-size: 11.5px; color: #713f12;", tags$strong("☀️ High UV Shielding: "), "Broadcast push notifications to smart shade kiosks and loan out UV umbrellas."),
      tags$div(style = "font-size: 11.5px; color: #03045E;", tags$strong("🤖 AI Lifeguard Vigilance: "), "Autonomous drones maintain surveillance on vulnerable senior swimmers.")
    )
  })

  # Dynamic Telemetry Badge for Business Ideas
  output$radar_gap_telemetry_badge_ui <- renderUI({
    sc <- bio_scores()
    lowest_pillar <- names(which.min(unlist(sc)))
    p_name <- switch(lowest_pillar, "thermal" = "Thermal Comfort", "hydration" = "Hydration Stress", "mobility" = "Mobility Strain", "recovery" = "UV Exposure")
    
    tags$div(
      style = "background: rgba(212, 139, 96, 0.15); border: 1px solid #D48B60; padding: 4px 14px; border-radius: 20px; font-size: 11.5px; font-weight: 800; color: #8C4724;",
      tags$i(class = "fa-solid fa-bell"),
      paste0(" Live Gap Detected: ", p_name, " (Score: ", sc[[lowest_pillar]], ")")
    )
  })

  # Render Business Ideas Grid
  output$business_ideas_grid_ui <- renderUI({
    c_filter <- input$biz_country_filter
    cat_filter <- input$biz_category_filter
    
    ideas <- business_ideas_repo
    
    # Filter by Country
    if (!is.null(c_filter) && c_filter != "All") {
      ideas <- Filter(function(x) {
        grepl(c_filter, x$country_focus, ignore.case = TRUE) || x$country_focus == "All"
      }, ideas)
    }
    
    # Filter by Category
    if (!is.null(cat_filter) && cat_filter != "All") {
      ideas <- Filter(function(x) x$category == cat_filter, ideas)
    }
    
    if (length(ideas) == 0) {
      return(div(style = "padding: 30px; text-align: center; color: #5F7A96;", "No business ideas matching selected filter criteria."))
    }
    
    cards <- lapply(ideas, function(idea) {
      div(
        class = "business-idea-card",
        div(
          class = "business-idea-badge-bar",
          span(class = "badge-biz-cat", idea$category),
          span(class = "badge-biz-stage", idea$feasibility)
        ),
        div(class = "biz-card-title", idea$title),
        div(class = "biz-detail-row", tags$strong("Target Segment: "), idea$target_segment),
        div(class = "biz-detail-row", tags$strong("Value Proposition: "), idea$value_prop),
        div(class = "biz-detail-row", tags$strong("Tech & Operations: "), idea$operational_tech),
        div(class = "biz-detail-row", tags$strong("Monetization: "), idea$revenue_model),
        div(
          style = "display: flex; justify-content: space-between; align-items: center; margin-top: 6px; font-size: 10.5px; color: #5F7A96;",
          span(paste0("Aligned Markets: ", idea$country_focus)),
          span(style = "color: #0077B6; font-weight: 700;", idea$id)
        )
      )
    })
    
    div(class = "business-card-grid", cards)
  })

  # ----------------------------------------------------------------------------
  # TAB 5: BEACH RECOMMENDATIONS & LIVE TELEMETRY SIMULATION
  # ----------------------------------------------------------------------------
  live_telemetry_trigger <- reactiveVal(0)
  last_poll_time <- reactiveVal(Sys.time())
  poll_tick <- reactiveVal(0)

  # Periodic timer for live tracking - ONLY while the beach tab is active.
  # IMPORTANT: a plain observe() tracks EVERY reactive value it reads. Reading
  # live_telemetry_trigger() here would make the observer invalidate itself on
  # every tick, creating a tight infinite loop that starves the whole Shiny
  # session (tabs and dropdowns stop responding). The tick is therefore read
  # and written inside isolate(), so this observer only depends on active_tab()
  # and the two user controls below.
  observe({
    req(active_tab() == "tab_beaches")
    req(input$live_tracking_enabled)
    sec <- suppressWarnings(as.numeric(input$tracking_interval_sec))
    if (is.na(sec) || sec < 2) sec <- 5
    invalidateLater(sec * 1000, session)
    isolate(poll_tick(poll_tick() + 1))
  })

  # Apply each timer tick to telemetry state. observeEvent() isolates its
  # handler body, so reading live_telemetry_trigger() here cannot loop back.
  observeEvent(poll_tick(), {
    live_telemetry_trigger(isolate(live_telemetry_trigger()) + 1)
    last_poll_time(Sys.time())
  })

  # Manual Refresh button
  observeEvent(input$manual_refresh_telemetry, {
    live_telemetry_trigger(isolate(live_telemetry_trigger()) + 1)
    last_poll_time(Sys.time())
  })

  output$live_sync_timestamp_ui <- renderUI({
    live_telemetry_trigger() # dependency
    # Stored value is local time; format() converts the instant to UTC so the
    # label is truthful regardless of the server's time zone.
    t_str <- format(last_poll_time(), "%H:%M:%S", tz = "UTC")
    tagList(
      tags$i(class = "fa-solid fa-satellite-dish"),
      paste0(" Live Telemetry: Active (", t_str, ")")
    )
  })

  # Quick beach buttons: one helper keeps the select input and the reactive
  # beach state in lockstep, so the map/telemetry never read a stale input.
  select_beach_by_rank <- function(rank) {
    target_id <- as.character(beaches_ranked$id[beaches_ranked$rank == rank])
    if (!length(target_id) || is.na(target_id)) return(invisible(NULL))
    current_selected_beach_id(target_id)
    updateSelectInput(session, "focus_beach_select", selected = target_id)
  }
  observeEvent(input$btn_pick_1, select_beach_by_rank(1))
  observeEvent(input$btn_pick_2, select_beach_by_rank(2))
  observeEvent(input$btn_pick_3, select_beach_by_rank(3))
  observeEvent(input$btn_pick_8, select_beach_by_rank(8))
  observeEvent(input$btn_pick_12, select_beach_by_rank(12))

  # Single source of truth: the dropdown writes to this reactiveVal, and ALL
  # downstream outputs (map + telemetry) read from it. The selectInput itself is
  # recreated whenever the tab is re-rendered, so reading input$ directly here
  # was the old race condition that made the map/dropdown drift apart.
  observeEvent(input$focus_beach_select, {
    req(input$focus_beach_select)
    current_selected_beach_id(as.character(input$focus_beach_select))
  }, ignoreInit = TRUE)

  active_selected_beach <- reactive({
    get_selected_beach(current_selected_beach_id())
  })

  # Dedicated Reactive Google Maps Output (Auto-updates immediately on dropdown change)
  output$live_beach_google_map_ui <- renderUI({
    beach <- active_selected_beach()

    gmaps_embed_url <- paste0(
      "https://maps.google.com/maps?q=", beach$lat, ",", beach$lng,
      "&hl=en&z=15&output=embed"
    )
    gmaps_direct_url <- paste0(
      "https://www.google.com/maps/search/?api=1&query=", beach$lat, ",", beach$lng
    )

    tagList(
      div(
        class = "gmaps-card-wrapper",
        style = "border-radius: 18px; border: 2.5px solid var(--c-cyan); overflow: hidden; margin-bottom: 14px; background: #ffffff !important;",
        div(
          style = "background: linear-gradient(135deg, #03045E 0%, #0077B6 100%); color: #ffffff; padding: 12px 18px; display: flex; justify-content: space-between; align-items: center; flex-wrap: wrap; gap: 10px;",
          div(
            style = "display: flex; align-items: center; gap: 12px;",
            tags$i(class = "fa-solid fa-map-location-dot", style = "font-size: 22px; color: #48CAE4;"),
            div(
              div(id = "live_map_beach_title", style = "font-weight: 800; font-size: 16px; letter-spacing: -0.3px;", paste0(beach$beach_name, " (", beach$country_code, ")")),
              div(id = "live_map_beach_meta", style = "font-size: 11.5px; color: #90E0EF;", paste0(beach$region, ", ", beach$country_name, " \u2014 Lat: ", beach$lat, " | Lng: ", beach$lng))
            )
          ),
          tags$a(
            id = "live_map_gmaps_btn",
            href = gmaps_direct_url,
            target = "_blank",
            rel = "noopener noreferrer",
            class = "btn-gmaps-link",
            style = "background: #2563EB; color: #ffffff !important; padding: 9px 18px; border-radius: 10px; font-size: 13px; font-weight: 800; text-decoration: none !important; display: inline-flex; align-items: center; gap: 8px; box-shadow: 0 4px 14px rgba(37, 99, 235, 0.45); cursor: pointer;",
            tags$i(class = "fa-solid fa-arrow-up-right-from-square"),
            "Buka di Google Maps"
          )
        ),
        tags$iframe(
          id = "live_beach_iframe",
          src = paste0(gmaps_embed_url, "&cb=", beach$id, "_", as.integer(Sys.time())),
          width = "100%",
          height = "490px",
          style = "border: 0; display: block; width: 100%;",
          allowfullscreen = "",
          loading = "lazy",
          referrerpolicy = "no-referrer-when-downgrade"
        )
      )
    )
  })

  # Dedicated Reactive Telemetry Output (Auto-updates immediately on dropdown change)
  output$selected_beach_telemetry_ui <- renderUI({
    live_telemetry_trigger() # reactive dependency with timer
    beach <- active_selected_beach()

    sim_temp <- round(24.0 + (beach$thermal_comfort_pet / 100) * 8.0, 1)
    sim_heat_idx <- round(sim_temp + 1.6, 1)
    sim_wave <- round(0.35 + (100 - beach$wave_tranquility) * 0.011, 2)
    sim_uv <- max(1, min(11, round(beach$thermal_comfort_pet / 11)))
    sim_drones <- max(1, round(beach$ai_lifeguard_density / 22))
    sim_occ <- max(25, min(95, round(beach$smart_shade_coverage * 0.88)))

    advisory_div <- if (sim_temp <= 29 && sim_wave <= 0.8 && sim_uv <= 7) {
      div(style = "background: rgba(220, 252, 231, 0.95); border: 1.5px solid #86efac; color: #14532d; padding: 7px 12px; border-radius: 10px; font-size: 11.5px; font-weight: 800; display: flex; align-items: center; gap: 6px;",
        tags$i(class = "fa-solid fa-circle-check", style = "color: #16a34a; font-size: 14px;"),
        "Optimal Senior Swimming & Boardwalk Dwell Conditions"
      )
    } else if (sim_uv >= 8) {
      div(style = "background: rgba(254, 249, 195, 0.95); border: 1.5px solid #fde047; color: #713f12; padding: 7px 12px; border-radius: 10px; font-size: 11.5px; font-weight: 800; display: flex; align-items: center; gap: 6px;",
        tags$i(class = "fa-solid fa-triangle-exclamation", style = "color: #d97706; font-size: 14px;"),
        "High UV Index Advisory: Use Smart Photoprotective Canopies"
      )
    } else {
      div(style = "background: rgba(254, 226, 226, 0.95); border: 1.5px solid #fca5a5; color: #7f1d1d; padding: 7px 12px; border-radius: 10px; font-size: 11.5px; font-weight: 800; display: flex; align-items: center; gap: 6px;",
        tags$i(class = "fa-solid fa-water", style = "color: #dc2626; font-size: 14px;"),
        "Heavy Swell Alert: AI Lifeguard Drones on Autonomous Guard"
      )
    }

    tagList(
      div(
        style = "display: flex; justify-content: space-between; align-items: flex-start;",
        div(
          div(style = "font-size: 18px; font-weight: 800; color: #03045E;", beach$beach_name),
          div(style = "font-size: 12px; color: #0077B6; font-weight: 700; margin-top: 2px;", paste0(beach$region, ", ", beach$country_name))
        ),
        div(
          style = "text-align: right;",
          div(style = "font-size: 10px; color: #5F7A96; font-weight: 700; text-transform: uppercase;", "Global Rank"),
          div(style = "font-size: 20px; font-weight: 800; color: #D97706;", paste0("#", beach$rank, " (", beach$topsis_score, ")"))
        )
      ),

      div(style = "margin: 12px 0;", advisory_div),

      div(
        style = "display: grid; grid-template-columns: repeat(3, 1fr); gap: 8px; margin-bottom: 12px;",
        div(style = "background: rgba(202, 240, 248, 0.6); padding: 9px; border-radius: 10px; text-align: center;",
          div(style = "font-size: 9.5px; color: #5F7A96; font-weight: 700;", "AIR TEMP"),
          div(style = "font-size: 15px; font-weight: 800; color: #03045E;", paste0(sim_temp, "\u00b0C"))
        ),
        div(style = "background: rgba(202, 240, 248, 0.6); padding: 9px; border-radius: 10px; text-align: center;",
          div(style = "font-size: 9.5px; color: #5F7A96; font-weight: 700;", "HEAT INDEX"),
          div(style = "font-size: 15px; font-weight: 800; color: #0077B6;", paste0(sim_heat_idx, "\u00b0C"))
        ),
        div(style = "background: rgba(202, 240, 248, 0.6); padding: 9px; border-radius: 10px; text-align: center;",
          div(style = "font-size: 9.5px; color: #5F7A96; font-weight: 700;", "WAVE HEIGHT"),
          div(style = "font-size: 15px; font-weight: 800; color: #03045E;", paste0(sim_wave, "m"))
        ),
        div(style = "background: rgba(202, 240, 248, 0.6); padding: 9px; border-radius: 10px; text-align: center;",
          div(style = "font-size: 9.5px; color: #5F7A96; font-weight: 700;", "UV INDEX"),
          div(style = "font-size: 15px; font-weight: 800; color: #D97706;", sim_uv)
        ),
        div(style = "background: rgba(202, 240, 248, 0.6); padding: 9px; border-radius: 10px; text-align: center;",
          div(style = "font-size: 9.5px; color: #5F7A96; font-weight: 700;", "AI DRONES"),
          div(style = "font-size: 15px; font-weight: 800; color: #047857;", paste0(sim_drones, " Units"))
        ),
        div(style = "background: rgba(202, 240, 248, 0.6); padding: 9px; border-radius: 10px; text-align: center;",
          div(style = "font-size: 9.5px; color: #5F7A96; font-weight: 700;", "SHADE OCC"),
          div(style = "font-size: 15px; font-weight: 800; color: #03045E;", paste0(sim_occ, "%"))
        )
      ),

      div(
        style = "font-size: 12px; line-height: 1.5; color: #1E3A5F; background: rgba(255, 255, 255, 0.95); border: 1px solid var(--c-ice); border-radius: 12px; padding: 12px;",
        div(style = "font-weight: 800; color: #03045E; margin-bottom: 4px;",
          tags$i(class = "fa-solid fa-umbrella-beach", style = "color: #00B4D8; margin-right: 4px;"),
          "Senior Infrastructure & Amenities:"
        ),
        beach$amenities_summary
      )
    )
  })

  # Beaches TOPSIS DT Table
  output$table_beaches_topsis <- DT::renderDataTable({
    df <- beaches_ranked
    out_table <- data.frame(
      Rank = paste0("#", df$rank),
      Beach = df$beach_name,
      Country = df$country_name,
      TOPSIS_Score = df$topsis_score,
      Accessibility = paste0(df$accessibility_score, "/10"),
      Thermal_PET = df$thermal_comfort_pet,
      AI_Lifeguard = paste0(df$ai_lifeguard_density, "%"),
      Smart_Shade = paste0(df$smart_shade_coverage, "%"),
      Wave_Calmness = paste0(df$wave_tranquility, "%")
    )
    DT::datatable(
      out_table,
      options = list(pageLength = 8, scrollX = TRUE),
      rownames = FALSE,
      class = "cell-border stripe"
    )
  })
}

# Launch Shiny Application
shinyApp(ui = ui, server = server)
