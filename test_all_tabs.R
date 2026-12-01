.libPaths(c("C:/Users/fhatu/AppData/Local/R/win-library/4.5", .libPaths()))
library(shiny)

lines <- readLines("app.R", encoding = "UTF-8")
source_lines <- paste(lines, collapse = "\n")
lines <- lines[!grepl("^shinyApp\\(", trimws(lines))]
eval(parse(text = paste(lines, collapse = "\n")), envir = .GlobalEnv)

# Static guard against the reactive self-invalidation bug that used to starve
# the Shiny session (tabs and dropdowns stopped responding after Tab 5).
stopifnot(grepl("isolate\\(poll_tick\\(poll_tick\\(\\) \\+ 1\\)\\)", source_lines))
stopifnot(!grepl("live_telemetry_trigger\\(live_telemetry_trigger\\(\\) \\+ 1\\)", source_lines))

cat("Checking multilingual dictionary (EN, ES, JA, ID)...\n")
stopifnot(all(c("en", "es", "ja", "id") %in% names(i18n_dict)))
stopifnot(all(names(i18n_dict$en) %in% names(i18n_dict$id)))
stopifnot(all(nzchar(unlist(i18n_dict$id))))
stopifnot(grepl("lang_id", source_lines, fixed = TRUE))

testServer(server, {
  cat("Checking default tab...\n")
  session$flushReact()
  stopifnot(output$current_tab == "tab_data")

  cat("Checking source-data access button on data panel...\n")
  h <- as.character(output$main_tab_content)[1]
  stopifnot(grepl("1nrIoCM1h1jDva2mSPv7FOwnugX3R8G8gXgvldhgUj44", h, fixed = TRUE))
  stopifnot(grepl("btn-data-access", h, fixed = TRUE))
  stopifnot(grepl("Access Source Spreadsheet", h, fixed = TRUE))
  stopifnot(grepl('target="_blank"', h, fixed = TRUE))

  cat("Checking tab 2...\n")
  session$setInputs(side_tab_viz = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_viz")

  cat("Checking tab 3...\n")
  session$setInputs(side_tab_ols = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_ols")

  cat("Checking Goal-Seek sliders drive a live OLS forecast...\n")
  session$setInputs(side_tab_ols = 1, sim_x1 = 38, sim_x2 = 14, sim_x3 = 8.8); session$flushReact()
  base_pred <- as.character(output$goal_seek_prediction_ui)[1]
  stopifnot(grepl("goal-prediction-card", base_pred, fixed = TRUE))
  stopifnot(grepl("days", base_pred, fixed = TRUE))
  session$setInputs(sim_x1 = 70, sim_x2 = 28, sim_x3 = 9.8); session$flushReact()
  high_pred <- as.character(output$goal_seek_prediction_ui)[1]
  stopifnot(!identical(base_pred, high_pred))
  # Preset buttons move the sliders, which must move the forecast too.
  session$setInputs(target_14days = 1); session$flushReact()
  preset_pred <- as.character(output$goal_seek_prediction_ui)[1]
  stopifnot(grepl("goal-prediction-card", preset_pred, fixed = TRUE))
  session$setInputs(reset_ols_sliders = 1); session$flushReact()

  cat("Checking tab 4...\n")
  session$setInputs(side_tab_unique = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_unique")

  cat("Checking tab 5...\n")
  session$setInputs(side_tab_beaches = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_beaches")

  cat("Checking dropdown -> map + telemetry reactivity...\n")
  session$setInputs(focus_beach_select = "7") # Playa Conchal (rank 18)
  session$flushReact()
  map_html <- as.character(output$live_beach_google_map_ui$html)
  tel_html <- as.character(output$selected_beach_telemetry_ui$html)
  stopifnot(grepl("Playa Conchal", map_html, fixed = TRUE))
  stopifnot(grepl("Playa Conchal", tel_html, fixed = TRUE))

  cat("Checking quick-pick button -> map + telemetry reactivity...\n")
  session$setInputs(btn_pick_8 = 1); session$flushReact()
  map_html <- as.character(output$live_beach_google_map_ui$html)
  tel_html <- as.character(output$selected_beach_telemetry_ui$html)
  stopifnot(grepl("Playa de Palma", map_html, fixed = TRUE))
  stopifnot(grepl("Playa de Palma", tel_html, fixed = TRUE))

  cat("Checking telemetry timer advances once per tick (no self-loop)...\n")
  session$setInputs(live_tracking_enabled = TRUE, tracking_interval_sec = 5)
  session$flushReact()
  before <- as.character(output$live_sync_timestamp_ui$html)
  # The badge uses Sys.time() at second precision; wait just over one second so
  # a legitimate timer tick is observable even if the mocked clock jumps.
  Sys.sleep(1.1)
  session$elapse(6000)
  session$flushReact()
  after <- as.character(output$live_sync_timestamp_ui$html)
  stopifnot(!identical(before, after))

  cat("Checking tab switch away and back keeps beach selection...\n")
  session$setInputs(side_tab_data = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_data")
  session$setInputs(side_tab_beaches = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_beaches")
  map_html <- as.character(output$live_beach_google_map_ui$html)
  stopifnot(grepl("Playa de Palma", map_html, fixed = TRUE))

  cat("Checking tab 6 AuraWave...\n")
  session$setInputs(side_tab_aurawave = 1); session$flushReact()
  stopifnot(output$current_tab == "tab_aurawave")
  h <- as.character(output$main_tab_content$html)
  stopifnot(grepl("aw1.jpg", h, fixed = TRUE))
  stopifnot(grepl("aw8.jpg", h, fixed = TRUE))
  stopifnot(grepl("btn-aurawave-cta", h, fixed = TRUE))
  stopifnot(grepl("aw-showcase-grid", h, fixed = TRUE))
  # Gallery is now static: eight display-only shots, no click-through links.
  stopifnot(grepl("aw-shot--hero", h, fixed = TRUE))
  stopifnot(!grepl('href="www/aw', h, fixed = TRUE))
  for (i in 1:8) stopifnot(grepl(paste0("aw", i, ".jpg"), h, fixed = TRUE))

  cat("Checking Indonesian language switch...\n")
  # Outputs are suspended while hidden, so return to a visible tab first.
  session$setInputs(side_tab_data = 1); session$flushReact()
  session$setInputs(lang_id = 1); session$flushReact()
  session$flushReact()
  html <- function(x) as.character(x)[1]
  stopifnot(grepl("Analisis Panel Ekonometrika", html(output$header_app_sub_ui), fixed = TRUE))
  stopifnot(grepl("Panel Data", html(output$lbl_tab_data_btn), fixed = TRUE))
  stopifnot(grepl("Lacak Pantai", html(output$lbl_tab_beaches_btn), fixed = TRUE))
  # Content tab itself should be translated too, not just sidebar labels.
  stopifnot(grepl("Filter Negara Tujuan", html(output$main_tab_content), fixed = TRUE))

  cat("Checking switch back to English...\n")
  session$setInputs(lang_en = 1); session$flushReact()
  stopifnot(grepl("Econometric Panel Analysis", html(output$header_app_sub_ui), fixed = TRUE))

  cat("ALL REGRESSION TESTS PASSED!\n")
})
