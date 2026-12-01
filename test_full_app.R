.libPaths(c('C:/Users/fhatu/AppData/Local/R/win-library/4.5', .libPaths()))
library(shiny)

lines <- readLines("app.R", encoding = "UTF-8")
lines <- lines[!grepl("^shinyApp\\(", trimws(lines))]
# Replace reactive with renderText
lines <- gsub("output\\$current_tab <- reactive\\(\\{", "output$current_tab <- renderText({", lines)

eval(parse(text = paste(lines, collapse = "\n")))

cat("app.R parsed with fix!\n")

testServer(server, {
  cat("Session started...\n")
  tryCatch({
    session$flushReact()
    cat("Success flushReact!\n")
    cat("current_tab:", output$current_tab, "\n")
    cat("header_app_title_ui:", as.character(output$header_app_title_ui$html), "\n")
    cat("lbl_tab_data_btn:", as.character(output$lbl_tab_data_btn$html), "\n")
  }, error = function(e) {
    cat("ERROR inside session:", conditionMessage(e), "\n")
  })
})
cat("testServer completed!\n")
