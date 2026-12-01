.libPaths(c('C:/Users/fhatu/AppData/Local/R/win-library/4.5', .libPaths()))
library(shiny)

server <- function(input, output, session) {
  active_tab <- reactiveVal('tab_data')
  output$current_tab <- renderText({ active_tab() })
  outputOptions(output, 'current_tab', suspendWhenHidden = FALSE)
}

tryCatch({
  testServer(server, {
    cat('Testing server with renderText...\n')
    session$flushReact()
    cat('output current_tab:', output$current_tab, '\n')
  })
}, error = function(e) {
  cat('ERROR:', conditionMessage(e), '\n')
})
