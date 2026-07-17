library(shiny)
library(shinydashboard)
library(fresh)
library(leaflet)
library(rnaturalearth)
library(rnaturalearthdata)

# Configuración del tema basado en la paleta Azul / Celeste
formato_dashboard <- create_theme(
  adminlte_color(
    light_blue = "#003366"              # Azul marino para el header principal
  ),
  adminlte_sidebar(
    dark_bg = "#001F3F",                # Azul noche muy oscuro para el fondo del menú
    dark_hover_bg = "#4A76A8",          # Celeste acero para el hover de los ítems
    dark_color = "#F4F7FA",             # Texto del menú en off-white frío
    dark_hover_color = "#ffffff",       # Texto blanco al pasar el mouse
    dark_submenu_bg = "#00152B"         # Un azul todavía más oscuro para submenús si los hay
  ),
  adminlte_global(
    content_bg = "#F4F7FA"              # Fondo general de la app (Gris/Azul muy claro)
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
        
        /* Ajuste de tipografía y color de texto para combinar con el CSS */
        body { color: #001F3F; font-family: 'Segoe UI', sans-serif; }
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

