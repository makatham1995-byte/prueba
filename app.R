library(shiny)
library(shinydashboard)
library(fresh)
library(leaflet)
library(rnaturalearth)
library(rnaturalearthdata)


formato_dashboard <- create_theme(
  adminlte_color(
    light_blue = "#B58A8A"
  ),
  adminlte_sidebar(
    dark_bg = "#705353",               
    dark_hover_bg = "#9C6B6B",         
    dark_color = "#F9F6F0",            
    dark_hover_color = "#ffffff",      
    dark_submenu_bg = "#5E4343"        
  ),
  adminlte_global(
    content_bg = "#F9F6F0"
  )
)

ui <- dashboardPage( 
  title = "Cancelación de Reservas Hoteleras", 
  
  dashboardHeader(
    title = tagList(
      icon("home"), 
      "Reservas Hoteleras"
    ),
    titleWidth = 300 
  ), 
  
  dashboardSidebar(
    width = 300, 
    sidebarMenu(
      menuItem("Resumen", tabName = "inicio", icon = icon("home")),
      menuItem("Datos", tabName = "datos", icon = icon("chart-bar"))
    )
  ),
  
  dashboardBody(
    use_theme(formato_dashboard),
    
    tags$head(
      tags$style(HTML("
        .main-header .logo { 
          width: 230px !important;
          white-space: nowrap !important; 
          overflow: visible !important;
          text-overflow: clip !important;
          display: flex !important;
          align-items: center;
          justify-content: flex-start;
          gap: 10px;
          padding-left: 15px;
          font-family: 'Segoe UI', sans-serif; 
          font-weight: bold;
        }
        
        
        .main-header .navbar { 
          margin-left: 230px !important; 
        }
        
        body { color: #3A3030; font-family: 'Segoe UI', sans-serif; }
        .sidebar-menu a { font-family: 'Segoe UI', sans-serif; }
      "))
    ),
    
    tabItems(
      tabItem(tabName = "inicio")
    )
  )
)

server <- function(input, output) {}

shinyApp(ui = ui, server = server)

