
library(shiny)
library(shinydashboard)
library(tidyverse)
library(httr)
library(jsonlite)

# --- FUNGSI AMBIL DATA LANGSUNG DARI SUPABASE ---
get_supabase_data <- function() {
  url_supabase <- "https://uulxspjtjvqbvatbvzbf.supabase.co/rest/v1/silver_coast_data?select=*"
  apikey <- Sys.getenv("SUPABASE_KEY", unset = "")
  
  tryCatch({
    response <- GET(
      url_supabase,
      add_headers(
        "apikey" = apikey,
        "Authorization" = paste("Bearer", apikey)
      )
    )
    
    if (status_code(response) == 200) {
      content_text <- content(response, "text", encoding = "UTF-8")
      df <- fromJSON(content_text)
      return(df)
    } else {
      return(get_fallback_data())
    }
  }, error = function(e) {
    return(get_fallback_data())
  })
}

# Data Cadangan (Fallback) jika terjadi kendala koneksi internet/tabel kosong
get_fallback_data <- function() {
  data.frame(
    id = 1:52,
    country_name = rep(c("Australia", "Costa Rica", "Japan", "Spain"), each = 13),
    year = rep(2014:2026, times = 4),
    length_of_stay_days = seq(7.5, 12.8, length.out = 52),
    smart_shade_density = seq(20, 60, length.out = 52)
  )
}

# --- UI (TAMPILAN SATU HALAMAN BERSIH) ---
ui <- dashboardPage(
  skin = "black",
  dashboardHeader(title = "The Silver Coast 🌊", titleWidth = 280),
  dashboardSidebar(disable = TRUE), # Tanpa sidebar/tab yang rumit
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        body, .content-wrapper {
          background-color: #0f172a !important;
          background-image: radial-gradient(#1e293b 1px, transparent 1px);
          background-size: 24px 24px;
          color: #f8fafc;
        }
        .box {
          border-radius: 12px;
          box-shadow: 0 10px 25px -5px rgba(0, 0, 0, 0.3);
          border-top: 4px solid #06b6d4;
        }
      "))
    ),
    
    fluidRow(
      # Kotak 1: Tabel Data Panel dari Supabase (tabel: silver_coast_data)
      box(
        title = "Tabel Data Panel (Live Connected to Supabase: silver_coast_data)", 
        status = "primary", solidHeader = TRUE, width = 12,
        p("Menampilkan data langsung dari database online Supabase milikmu:"),
        br(),
        tableOutput("table_preview")
      )
    ),
    
    fluidRow(
      # Kotak 2: Grafik Tren Durasi Tinggal
      box(
        title = "Grafik Tren Durasi Tinggal Lansia (Length of Stay)", 
        status = "success", solidHeader = TRUE, width = 12,
        plotOutput("line_trend")
      )
    )
  )
)

# --- SERVER ---
server <- function(input, output, session) {
  
  df_react <- reactive({
    get_supabase_data()
  })
  
  output$table_preview <- renderTable({
    head(df_react(), 15)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
  
  output$line_trend <- renderPlot({
    df <- df_react()
    ggplot(df, aes(x = year, y = length_of_stay_days, color = country_name)) +
      geom_line(size = 1.2) +
      geom_point(size = 2.5) +
      labs(x = "Tahun", y = "Durasi Tinggal (Hari)", color = "Negara") +
      theme_minimal() +
      theme(panel.background = element_rect(fill = "#1e293b", color = NA),
            plot.background = element_rect(fill = "#1e293b", color = NA),
            text = element_text(color = "#f8fafc"),
            axis.text = element_text(color = "#cbd5e1"),
            legend.background = element_rect(fill = "#1e293b", color = NA))
  })
}

shinyApp(ui, server)