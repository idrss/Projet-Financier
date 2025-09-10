# ---- LIBRAIRIES ----
library(shiny)
library(bs4Dash)
library(tidyverse)
library(DT)
library(plotly)
library(openxlsx)
library(shinyWidgets)

# ---- DONNÉES SIMULÉES ----
set.seed(123)
assets <- c("Actions", "Obligations", "Immobilier", "Crypto")
portfolio <- tibble(
  Date = rep(seq.Date(as.Date("2023-01-01"), as.Date("2023-12-31"), by = "month"), each = 4),
  Asset = rep(assets, times = 12),
  Value = round(runif(48, 1000, 10000), 0),
  Return = round(runif(48, -0.1, 0.15), 3)
)

# ---- UI ----
ui <- bs4DashPage(
  title = "Portefeuille Financier",
  dark = TRUE,
  header = bs4DashNavbar(title = "Dashboard Finance"),
  
  sidebar = bs4DashSidebar(
    bs4SidebarMenu(
      bs4SidebarMenuItem("Tableau de bord", tabName = "dashboard", icon = icon("chart-line")),
      bs4SidebarMenuItem("Données", tabName = "data", icon = icon("table"))
    )
  ),
  
  body = bs4DashBody(
    bs4TabItems(
      bs4TabItem(tabName = "dashboard",
                 bs4Card(title = "Sélection", width = 12,
                         pickerInput("asset_filter", "Sélectionner actifs :", 
                                     choices = assets, multiple = TRUE, selected = assets,
                                     options = list(`live-search` = TRUE)),
                         sliderInput("date_range", "Période :", 
                                     min = min(portfolio$Date), max = max(portfolio$Date),
                                     value = c(min(portfolio$Date), max(portfolio$Date)))
                 ),
                 bs4Card(title = "Performance du portefeuille", width = 12,
                         plotlyOutput("plot_portfolio", height = "500px"))
      ),
      
      bs4TabItem(tabName = "data",
                 bs4Card(title = "Données du portefeuille", width = 12,
                         DTOutput("table_portfolio"),
                         downloadButton("download_data", "Exporter Excel"))
      )
    )
  ),
  
  footer = bs4DashFooter(left = "© 2025 FinanceDash", right = "Version 1.0")
)

# ---- SERVER ----
server <- function(input, output, session) {
  
  data_filtered <- reactive({
    portfolio %>%
      filter(Asset %in% input$asset_filter,
             Date >= input$date_range[1],
             Date <= input$date_range[2])
  })
  
  # ---- Graphique ----
  output$plot_portfolio <- renderPlotly({
    df <- data_filtered()
    req(nrow(df) > 0)
    
    p <- ggplot(df, aes(x = Date, y = Value, color = Asset)) +
      geom_line(size = 1.2) +
      geom_point() +
      theme_minimal() +
      labs(title = "Évolution de la valeur du portefeuille",
           y = "Valeur (€)")
    
    ggplotly(p)
  })
  
  # ---- Tableau de données ----
  output$table_portfolio <- renderDT({
    datatable(data_filtered(), options = list(pageLength = 10))
  })
  
  # ---- Export Excel ----
  output$download_data <- downloadHandler(
    filename = function() paste0("portfolio_", Sys.Date(), ".xlsx"),
    content = function(file) write.xlsx(data_filtered(), file)
  )
}

# ---- LANCER APP ----
shinyApp(ui, server)
