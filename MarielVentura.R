# =========================================================
# LATAM INFLATION DASHBOARD - SHINY APP
# =========================================================
# INSTALAR PAQUETES (solo una vez)
# =========================================================

install.packages(c(
  "shiny",
  "shinydashboard",
  "bs4Dash",
  "shinyWidgets",
  "plotly",
  "DT",
  "dplyr",
  "leaflet",
  "echarts4r",
  "htmltools",
  "htmlwidgets",
  "shinycssloaders",
  "bslib",
  "thematic",
  "shinyjs",
  "rsconnect"
))

# =========================================================
# LIBRERIAS
# =========================================================

library(shiny)
library(bs4Dash)
library(shinyWidgets)
library(plotly)
library(DT)
library(dplyr)
library(leaflet)
library(echarts4r)
library(htmltools)
library(htmlwidgets)
library(shinycssloaders)
library(bslib)
library(thematic)
library(shinyjs)

# =========================================================
# DATOS
# =========================================================

inflation_data <- data.frame(
  country = c(
    "Argentina",
    "Venezuela",
    "Colombia",
    "Uruguay",
    "Brazil",
    "Peru",
    "Chile",
    "Mexico",
    "Paraguay",
    "Bolivia",
    "Panama"
  ),
  
  inflation = c(
    211.4,
    189.8,
    9.28,
    5.11,
    4.62,
    2.4,
    4.1,
    4.8,
    3.9,
    2.8,
    1.5
  ),
  
  status = c(
    "Hyperinflationary",
    "Structural Shift",
    "Moderating",
    "Target Range",
    "Policy Anchored",
    "Stable",
    "Controlled",
    "Controlled",
    "Stable",
    "Stable",
    "Very Stable"
  )
)

avg_inflation <- round(mean(inflation_data$inflation), 1)

# =========================================================
# UI
# =========================================================

ui <- bs4DashPage(
  
  dark = TRUE,
  fullscreen = TRUE,
  title = "LatAm Inflation",
  
  header = bs4DashNavbar(
    title = tags$span(
      style = "font-weight:bold;",
      "LatAm Inflation"
    ),
    
    skin = "dark",
    status = "primary"
  ),
  
  sidebar = bs4DashSidebar(
    skin = "dark",
    status = "primary",
    title = "Economic Intelligence",
    
    sidebarMenu(
      
      menuItem(
        "Overview",
        tabName = "overview",
        icon = icon("globe-americas")
      ),
      
      menuItem(
        "Statistics",
        tabName = "stats",
        icon = icon("chart-line")
      ),
      
      menuItem(
        "Data Table",
        tabName = "table",
        icon = icon("table")
      )
    )
  ),
  
  body = bs4DashBody(
    
    useShinyjs(),
    
    tags$head(
      tags$style(HTML("
      
      body {
        background-color: #031427 !important;
        font-family: 'Inter', sans-serif;
      }
      
      .small-box {
        border-radius: 18px !important;
      }
      
      .box-glass {
        background: rgba(15, 23, 42, 0.85);
        border-radius: 18px;
        padding: 20px;
      }
      
      "))
    ),
    
    tabItems(
      
      # =====================================================
      # OVERVIEW TAB
      # =====================================================
      
      tabItem(
        tabName = "overview",
        
        fluidRow(
          
          valueBox(
            value = paste0(avg_inflation, "%"),
            subtitle = "AVG LATAM INFLATION",
            icon = icon("chart-line"),
            color = "purple",
            width = 4
          ),
          
          valueBox(
            value = "Argentina",
            subtitle = "HIGHEST COUNTRY",
            icon = icon("triangle-exclamation"),
            color = "danger",
            width = 4
          ),
          
          valueBox(
            value = "Panama",
            subtitle = "MOST STABLE",
            icon = icon("shield"),
            color = "success",
            width = 4
          )
        ),
        
        fluidRow(
          
          box(
            width = 8,
            title = "Inflation Heatmap",
            status = "primary",
            solidHeader = TRUE,
            
            echarts4rOutput("inflationChart", height = "500px")
          ),
          
          box(
            width = 4,
            title = "Top Countries",
            status = "danger",
            solidHeader = TRUE,
            
            div(
              style = "padding:10px;",
              
              lapply(1:nrow(inflation_data), function(i) {
                
                tags$div(
                  style = "
                  background:#111827;
                  padding:15px;
                  margin-bottom:10px;
                  border-radius:12px;
                  ",
                  
                  tags$h4(
                    inflation_data$country[i],
                    style = "color:white;"
                  ),
                  
                  tags$p(
                    inflation_data$status[i],
                    style = "color:#9CA3AF;"
                  ),
                  
                  tags$h3(
                    paste0(inflation_data$inflation[i], "%"),
                    style = "color:#c084fc;"
                  )
                )
              })
            )
          )
        )
      ),
      
      # =====================================================
      # STATS TAB
      # =====================================================
      
      tabItem(
        tabName = "stats",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Inflation Comparison",
            status = "info",
            solidHeader = TRUE,
            
            plotlyOutput("barChart", height = "600px")
          )
        )
      ),
      
      # =====================================================
      # TABLE TAB
      # =====================================================
      
      tabItem(
        tabName = "table",
        
        fluidRow(
          
          box(
            width = 12,
            title = "Inflation Dataset",
            status = "warning",
            solidHeader = TRUE,
            
            DTOutput("tableData")
          )
        )
      )
    )
  )
)

# =========================================================
# SERVER
# =========================================================

server <- function(input, output, session) {
  
  # =======================================================
  # ECHARTS
  # =======================================================
  
  output$inflationChart <- renderEcharts4r({
    
    inflation_data %>%
      arrange(desc(inflation)) %>%
      e_charts(country) %>%
      e_bar(
        inflation,
        itemStyle = list(
          color = "#c084fc"
        )
      ) %>%
      e_title("LatAm Inflation Overview") %>%
      e_tooltip(trigger = "axis") %>%
      e_theme("dark") %>%
      e_y_axis(name = "% Inflation") %>%
      e_x_axis(
        axisLabel = list(
          rotate = 25
        )
      )
  })
  
  # =======================================================
  # PLOTLY
  # =======================================================
  
  output$barChart <- renderPlotly({
    
    plot_ly(
      data = inflation_data,
      x = ~country,
      y = ~inflation,
      type = "bar",
      marker = list(
        color = "#a855f7"
      )
    ) %>%
      layout(
        paper_bgcolor = "#031427",
        plot_bgcolor = "#031427",
        font = list(color = "white"),
        title = "Inflation Rate by Country",
        xaxis = list(title = ""),
        yaxis = list(title = "Inflation %")
      )
  })
  
  # =======================================================
  # DATATABLE
  # =======================================================
  
  output$tableData <- renderDT({
    
    datatable(
      inflation_data,
      options = list(
        pageLength = 10,
        autoWidth = TRUE
      ),
      rownames = FALSE
    )
  })
}

# =========================================================
# RUN APP
# =========================================================

shinyApp(ui, server)

# =========================================================
# SUBIR A SHINYAPPS.IO
# =========================================================

# 1. Crear cuenta en:
# https://www.shinyapps.io/

# 2. Ejecutar esto en RStudio:

library(rsconnect)

rsconnect::setAccountInfo(
  name='TU_USUARIO',
  token='TU_TOKEN',
  secret='TU_SECRET'
)

# 3. Subir App:

rsconnect::deployApp()

# =========================================================
# ARCHIVOS NECESARIOS
# =========================================================

# Guarda el archivo como:
# app.R

# Luego abre app.R en RStudio y ejecuta:
# Run App