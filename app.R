library(shiny)
library(shinydashboard)
library(fresh)
library(leaflet)
library(rnaturalearth)
library(rnaturalearthdata)

mundo <- ne_countries(scale = "medium", returnclass = "sf")
hotel_bookings <- read_csv("hotel_bookings.csv")
booking <- hotel_bookings %>% select(
  is_canceled, hotel, lead_time, arrival_date_month, arrival_date_year, country, adr, total_of_special_requests, adults, children, babies ,stays_in_week_nights, meal, stays_in_weekend_nights, market_segment, deposit_type, customer_type) %>% mutate(is_canceled = as.factor(is_canceled))

booking <- na.omit(booking)

# Procesamiento de datos por país
datos_pais <- booking %>%
  group_by(country) %>%
  summarise(
    Total_Reservas = n(),                                      # Popularidad
    Tasa_Cancelacion = round(mean(is_canceled) * 100, 2)       # % Cancelación
  )

# Unir datos del hotel con las geometrías del mundo (iso_a3_eh es el código de 3 letras del mapa)
mapa_datos <- mundo %>%
  left_join(datos_pais, by = c("iso_a3_eh" = "country"))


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
      menuItem("Datos", tabName = "datos", icon = icon("chart-bar")),
      menuItem("Mapa Global", tabName = "mapa_tab", icon = icon("map"))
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
      tabItem(tabName = "inicio"),
      tabItem(tabName = "mapa_tab",
                                          
              fluidRow(
                                            
                box(
                                              
                  title = "Configuración del Mapa", width = 12, status = "primary", solidHeader = TRUE,
                                              
                  selectInput("metrica", "Selecciona la métrica a visualizar:",
                                                          
                              choices = c("Popularidad (Total Reservas)" = "Total_Reservas",
                                                                      "Porcentaje de Cancelación (%)" = "Tasa_Cancelacion"))
                                            )
                                          ),
                                          
              fluidRow(
                                            
                box(
                                             
                   title = "Distribución Geográfica", width = 12, solidHeader = TRUE,
                                              
                   leafletOutput("mapamundi", height = 500) # Contenedor del mapa
                                            )
                                          )
      )
    )
  )
)

      
  





server <- function(input, output) {
  

  output$mapamundi <- renderLeaflet({
    
    # CORRECCIÓN: Volvemos a input$metrica para que sea dinámico
    variable_seleccionada <- mapa_datos[[input$metrica]]
    
    # Paleta secuencial
    paleta <- colorNumeric(
      palette = c("#F4EFF2", "#B58A8A", "#705353"), 
      domain = variable_seleccionada, 
      na.color = "#E0E0E0" # Gris para países sin datos
    )
    
    # Textos interactivos al pasar el mouse (Popups / Tooltips)
    labels <- sprintf(
      "<strong>%s</strong><br/>Total Reservas: %s<br/>Tasa Cancelación: %s%%",
      mapa_datos$name, 
      coalesce(as.character(mapa_datos$Total_Reservas), "Sin datos"),
      coalesce(as.character(mapa_datos$Tasa_Cancelacion), "0")
    ) %>% lapply(htmltools::HTML)
    
    # Construcción del mapa interactivo
    leaflet(mapa_datos) %>%
      addTiles() %>% 
      setView(lng = 0, lat = 20, zoom = 2) %>% 
      addPolygons(
        fillColor = ~paleta(variable_seleccionada),
        weight = 1,
        opacity = 1,
        color = "white", 
        dashArray = "3",
        fillOpacity = 0.8,
        highlightOptions = highlightOptions( 
          weight = 3,
          color = "#ffffff",
          dashArray = "",
          fillOpacity = 1,
          bringToFront = TRUE
        ),
        label = labels,
        labelOptions = labelOptions(
          style = list("font-weight" = "normal", padding = "3px 8px"),
          textsize = "13px",
          direction = "auto"
        )
      ) %>%
      addLegend(
        pal = paleta, 
        values = ~variable_seleccionada, 
        opacity = 0.7, 
        title = ifelse(input$metrica == "Total_Reservas", "N° de Reservas", "% Cancelación"),
        position = "bottomleft"
      )
  })
}

shinyApp(ui = ui, server = server)

#corregir que no funciona la segunda opción. #ver 

