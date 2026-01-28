library(shiny)
library(shinydashboard)
library(dplyr)
library(readxl)
library(shinyWidgets)
library(leaflet)
library(RColorBrewer)
library(DT)
library(tibble)

data <- read_excel("AMR_data.xlsx") %>%
  mutate(
    Country    = as.factor(Country),
    Pathogen   = as.factor(Pathogen),
    Antibiotic = as.factor(Antibiotic),
    Year       = as.factor(Year),
    Combo      = as.factor(paste(Pathogen, "—", Antibiotic))
  )

country_coords <- tibble(
  Country = c("Egypt", "USA", "Germany", "India", "China", "Italy", "Pakistan", "Vietnam"),
  lat     = c(26, 38, 51, 20, 35, 42, 30, 14),
  lng     = c(30, -97, 10, 77, 104, 12, 70, 108)
)

ui <- dashboardPage(
  dashboardHeader(title = "🌍 Global AMR Map (Pathogen—Antibiotic)"),
  dashboardSidebar(
    sidebarMenu(menuItem("Map", tabName = "map", icon = icon("map"))),
    
    pickerInput("combo", "Select Pathogen — Antibiotic:",
                choices = levels(data$Combo),
                selected = if (length(levels(data$Combo)) > 0) levels(data$Combo)[1] else NULL,
                multiple = FALSE,
                options = list(`live-search` = TRUE)),
    
    pickerInput("year", "Select Year:",
                choices = levels(data$Year),
                selected = if (length(levels(data$Year)) > 0) tail(levels(data$Year), 1) else NULL,
                multiple = FALSE,
                options = list(`live-search` = TRUE)),
    
    pickerInput("country", "Optional: Filter Countries:",
                choices = levels(data$Country),
                multiple = TRUE,
                options = list(`live-search` = TRUE, `actions-box` = TRUE))
  ),
  dashboardBody(
    tabItems(
      tabItem(
        tabName = "map",
        fluidRow(
          box(width = 12, background = "light-blue", solidHeader = TRUE,
              "This view focuses on locality of antibiotic resistance.
               Choose a valid Pathogen—Antibiotic combination and a year.
               The map shows mean resistance (%) by country for the selected year.")
        ),
        fluidRow(
          box(width = 12, title = "Global Resistance Map", status = "warning", solidHeader = TRUE,
              leafletOutput("mapPlot", height = 600))
        ),
        fluidRow(
          box(width = 12, title = "Country Ranking (Mean Resistance)", status = "info", solidHeader = TRUE,
              DTOutput("rankTable"),
              downloadButton("downloadRank", "Download Ranking (CSV)"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  
  filtered <- reactive({
    req(input$combo, input$year)
    df <- data %>% filter(Combo == input$combo, Year == input$year)
    if (!is.null(input$country) && length(input$country) > 0) {
      df <- df %>% filter(Country %in% input$country)
    }
    df
  })
  
  country_summary <- reactive({
    filtered() %>%
      group_by(Country, Combo, Year) %>%
      summarise(
        MeanRes = mean(PercentResistant, na.rm = TRUE),
        Records = n(),
        .groups = "drop"
      ) %>%
      left_join(country_coords, by = "Country")
  })
  
  output$mapPlot <- renderLeaflet({
    df <- country_summary() %>% filter(!is.na(lat) & !is.na(lng))
    validate(need(nrow(df) > 0, "No mappable data for the selected filters."))
    
    pal <- colorNumeric(palette = "YlOrRd", domain = df$MeanRes)
    
    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addCircleMarkers(
        lng = ~lng, lat = ~lat,
        radius = ~pmax(5, MeanRes / 2 + 5),
        color = ~pal(MeanRes),
        fillOpacity = 0.8,
        stroke = TRUE,
        weight = 1,
        label = ~paste0(
          "<b>", Country, "</b><br>",
          "<b>Year:</b> ", Year, "<br>",
          "<b>Combination:</b> ", Combo, "<br>",
          "<b>Mean Resistance:</b> ", round(MeanRes, 1), "%<br>",
          "<b>Records:</b> ", Records
        ),
        labelOptions = labelOptions(direction = "auto")
      ) %>%
      addLegend("bottomright", pal = pal, values = ~MeanRes,
                title = "Mean Resistance (%)", opacity = 1)
  })
  
  output$rankTable <- renderDT({
    df <- country_summary() %>%
      select(Country, Year, Combo, MeanRes, Records) %>%
      arrange(desc(MeanRes))
    
    datatable(df, rownames = FALSE, options = list(pageLength = 10))
  })
  
  output$downloadRank <- downloadHandler(
    filename = function() {
      safe_combo <- gsub("[^A-Za-z0-9]+", "_", as.character(input$combo))
      paste0("AMR_country_ranking_", safe_combo, "_", input$year, ".csv")
    },
    content = function(file) {
      df <- country_summary() %>%
        select(Country, Year, Combo, MeanRes, Records) %>%
        arrange(desc(MeanRes))
      write.csv(df, file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)
