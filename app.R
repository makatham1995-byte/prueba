library(shiny)
library(shinydashboard)
library(fresh)
library(leaflet)
library(rnaturalearth)
library(rnaturalearthdata)
library(tidyverse)
library(plotly)

mundo <- ne_countries(scale = "medium", returnclass = "sf")
na.omit(mundo)
hotel_bookings <- read_csv("hotel_bookings.csv")
booking <- hotel_bookings  |> select(
  is_canceled, hotel, lead_time, arrival_date_month, arrival_date_year, country, adr, total_of_special_requests, 
  adults, children, babies ,stays_in_week_nights, meal, stays_in_weekend_nights, market_segment, deposit_type, customer_type) 
#No convierto "is_canceled" a factor, para poder hacer cálculos después 

booking <- na.omit(booking)

#

# Configuración del tema basado en la paleta Azul / Celeste
formato_dashboard <- create_theme(
  adminlte_color(
    light_blue = "#003366"              # Header principal
  ),
  adminlte_sidebar(
    dark_bg = "#001F3F",                # Fondo del menú
    dark_hover_bg = "#4A76A8",          # Hover de los ítems (al pasar el mouse)
    dark_color = "#F4F7FA",             # Texto del menú 
    dark_hover_color = "#ffffff",       # Texto blanco al pasar el mouse
    dark_submenu_bg = "#00152B"         # Para submenús (si los hay)
  ),
  adminlte_global(
    content_bg = "#F4F7FA"              # Fondo general de la app
  )
)

ui <- dashboardPage( 
  title = "Cancelación de Reservas Hoteleras", 
  
  dashboardHeader(
    title = tagList(
      icon("hotel"), 
      "Reservas Hoteleras"
    ),
    titleWidth = 280 
  ), 
  
  dashboardSidebar(
    width = 300, 
    sidebarMenu(
      menuItem("Resumen inicial", tabName = "inicio", icon = icon("home")),
      menuItem("Tablas y datos", tabName = "datos", icon = icon("chart-bar")),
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
      # PESTAÑA: RESUMEN (INICIO) 
      tabItem(tabName = "inicio",
              fluidRow(
                # Box de Texto Explicativo 
                box(
                  title = "Análisis del Comportamiento y Demanda de Reservas Hoteleras", 
                  width = 12, 
                  status = "primary", 
                  solidHeader = TRUE,
                  
                  p("Esta plataforma está diseñada para explorar en detalle el comportamiento de las reservas a nivel global, identificar patrones estacionales y evaluar los factores que determinan las cancelaciones."),
                  
                  tags$hr(), # Línea de separación
                  
                  tags$h4(tags$strong("En este panel encontrarás:")),
                  tags$ul(
                    tags$li(tags$strong("Popularidad Global:"), " Análisis geográfico de los principales países de origen de los huéspedes y su volumen de reservas."),
                    tags$li(tags$strong("Análisis Temporal:"), " Identificación de los meses preferidos y las tendencias de alta ocupación a lo largo del año."),
                    tags$li(tags$strong("Métricas de Cancelación:"), " Distribución y proporción de la variable ", tags$code("is_canceled"), " para entender el impacto de las reservas perdidas."),
                    tags$li(tags$strong("Modelo Predictivo:"), " Herramienta avanzada para estimar la probabilidad de que una nueva reserva sea cancelada en función de sus características.")
                  )
                )),
              fluidRow(
                # Recuadros con información (Value Boxes dinámicos)
                valueBoxOutput("box_total_obs", width = 4),
                valueBoxOutput("box_fecha_min", width = 4),
                valueBoxOutput("box_fecha_max", width = 4)
              )
      ),
      
      # PESTAÑA: Tablas y datos
      tabItem(tabName = "datos",
              fluidRow(
                # Box de texto corto
                box(
                  title = "Análisis de Datos", width = 12, status = "info",
                  "Visualización de los datos mediante gráficos interactivos y tablas resumidas sobre el comportamiento de los huéspedes y las cancelaciones."
                )
              ),
              fluidRow(
                
                valueBoxOutput("box_tasa_global_cancelacion", width = 6),
                valueBoxOutput("box_total_reservas_ok", width = 6)
              ),
              fluidRow(
                box(title = "Análisis Temporal", width = 12, status = "primary", solidHeader = TRUE,
                    column(width = 6,
                           selectInput("filtro_anio", "Seleccionar Año:", 
                                       choices = c( "2015", "2016", "2017"), selected = "2016")),
                    column(width = 6,
                           selectInput("tipo_metrica", "Métrica a visualizar:", 
                                       choices = c("Tasa de Cancelación (%)" = "Tasa_Cancelacion", 
                                                   "Precio Promedio (ADR)" = "adr")))
                )
              ),
              fluidRow(
                box(title = "Evolución Temporal", width = 12, status = "info",
                    plotlyOutput("grafico_temporal", height = 400))
              ),
              
              fluidRow(
                box(title = "Analisis estacionalidad", width = 12, status = "info",
                    plotlyOutput("grafico_estacionalidad", height = 400))
              )
              # SEGUIR AGREGANDO PLOTS, TABLAS, ETC
      ),
      
      # PESTAÑA: MAPA GLOBAL 
      tabItem(tabName = "mapa_tab",
                                          
              fluidRow(
                                            
                box(
                                              
                  title = "Configuración del Mapa", width = 12, status = "primary", solidHeader = TRUE,
                  column(width = 6,
                         selectInput("metrica", "Selecciona la métrica a visualizar:",
                                     choices = c("Popularidad" = "Total_Reservas",
                                                 "Porcentaje de Cancelación (%)" = "Tasa_Cancelacion"))
                  ),
                  column(width = 6,
                         selectInput("mes_filtro", "Filtrar por Mes de Arribo:",
                                     choices = c("Todos los meses" = "Todos",
                                                 "Enero" = "January", "Febrero" = "February", 
                                                 "Marzo" = "March", "Abril" = "April", 
                                                 "Mayo" = "May", "Junio" = "June", 
                                                 "Julio" = "July", "Agosto" = "August", 
                                                 "Septiembre" = "September", "Octubre" = "October", 
                                                 "Noviembre" = "November", "Diciembre" = "December"))
                  )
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
  
  # RECUADROS DINÁMICOS PARA LA PESTAÑA "RESUMEN"
  
  # Cantidad de observaciones
  
  output$box_total_obs <- renderValueBox({
    total <- nrow(booking) #
    valueBox(
      format(total, big.mark = "."), "Total de Reservas Registradas", 
      icon = icon("list"), color = "blue"
    )
  })
  
  # Rango de Fechas: Fecha Inicio
  
  output$box_fecha_min <- renderValueBox({
    fecha_min <- min(booking$arrival_date_year, na.rm = TRUE)
    valueBox(
      as.character(fecha_min), "Fecha inicial", 
      icon = icon("calendar-alt"), color = "olive"
    )
  })
  
  # Rango de Fechas: Fecha Fin
  output$box_fecha_max <- renderValueBox({
    fecha_max <- max(booking$arrival_date_year, na.rm = TRUE)
    valueBox(
      as.character(fecha_max), "Fecha final", 
      icon = icon("calendar-check"), color = "teal"
    )
  })
  
  
  # RECUADROS DINÁMICOS PARA LA PESTAÑA "Tablas y Datos"
  
  # Tasa global de cancelación
  
  output$box_tasa_global_cancelacion <- renderValueBox({
    
    tasa_global <- mean(booking$is_canceled == 1, na.rm = TRUE) * 100
    valueBox(
      paste0(round(tasa_global, 2), "%"), "Tasa Global de Cancelación", 
      icon = icon("percentage"), color = "red"
    )
  })
  
  # Total de reservas efectivas (no canceladas)
  
  output$box_total_reservas_ok <- renderValueBox({
    total_ok <- sum(booking$is_canceled == 0, na.rm = TRUE)
    valueBox(
      format(total_ok, big.mark = "."), "Reservas Completadas con Éxito", 
      icon = icon("check-circle"), color = "green"
    )
  })

  orden_meses <- c("January", "February", "March", "April", "May", "June", 
                   "July", "August", "September", "October", "November", "December")
  
  #agregar un rename para nombre en español
  
  output$grafico_temporal <- renderPlotly({
    
    # Filtro pot año seleccionado
    data_temporal <- booking %>%
      filter(arrival_date_year == as.numeric(input$filtro_anio)) %>%
      group_by(arrival_date_month) %>%
      summarise(
        val_cancelacion = mean(is_canceled) * 100,
        val_adr = mean(adr, na.rm = TRUE)
      )
    
    #grafico estacionalidad
    # Convertimos a factor para ordenar cronológicamente
    
    data_temporal$arrival_date_month <- factor(data_temporal$arrival_date_month, levels = orden_meses)
    data_temporal <- data_temporal[order(data_temporal$arrival_date_month), ]
    
    # Métricas a graficar
    
    if(input$tipo_metrica == "Tasa_Cancelacion") {
      y_val <- data_temporal$val_cancelacion
      titulo <- paste("Tasa de Cancelación - Año", input$filtro_anio)
      color_linea <- "#d9534f" 
    } else {
      y_val <- data_temporal$val_adr
      titulo <- paste("Precio Promedio (ADR) - Año", input$filtro_anio)
      color_linea <- "#5bc0de" 
    }
    
    # Gráfico interactivo
    plot_ly(data_temporal, x = ~arrival_date_month, y = y_val, type = 'scatter', mode = 'lines+markers',
            line = list(color = color_linea, width = 3),
            marker = list(color = color_linea)) %>%
      layout(title = titulo,
             xaxis = list(title = "Mes"),
             yaxis = list(title = "Valor"))
  })
  
  
  output$grafico_estacionalidad <- renderPlotly({
    
    datos_estacionalidad <- booking %>%
      group_by(arrival_date_month) %>%
      summarise(
        Tasa_Cancelacion = mean(is_canceled) * 100,
        reservas = n(),
        .groups = "drop"
      )
    
    datos_estacionalidad$arrival_date_month <- factor(datos_estacionalidad$arrival_date_month, levels = orden_meses)
    datos_estacionalidad <- datos_estacionalidad[order(datos_estacionalidad$arrival_date_month), ]
    
    plot_ly(
      data = datos_estacionalidad,
      x = ~arrival_date_month,
      y = ~Tasa_Cancelacion,
      type = "scatter",
      mode = "lines+markers",
      line = list(color = "steelblue", width = 3),
      marker = list(color = "steelblue")
    ) %>%
      layout(
        title = "Tasa de cancelación por mes",
        xaxis = list(title = "Mes"),
        yaxis = list(title = "Tasa de cancelación (%)")
      )
  })
  
  output$mapamundi <- renderLeaflet({
    
    # Filtro por mes
    datos_filtrados <- booking
    if (input$mes_filtro != "Todos") {
      datos_filtrados <- booking %>% filter(arrival_date_month == input$mes_filtro)
    }
    
   
    datos_paises <- datos_filtrados %>%  
      group_by(country) |>  
      summarise(
        Total_Reservas = n(), #Popularidad
        Tasa_Cancelacion = round(mean(is_canceled, na.rm=TRUE) * 100, 2), #% cancelación
        .groups = "drop"
      )
    
    # Se une las bases de datos_pais con la de mundo para obtener las coordenadas correctas en el mapa

    mapa_dinamico <- mundo %>%
      left_join(datos_paises, by = c("iso_a3_eh" = "country"))
    
    # Métrica seleccionada para visualización
    variable_seleccionada <- mapa_dinamico[[input$metrica]]
    
    # Paleta para el mapa
    paleta <- colorNumeric(
      palette = c("#F4EFF2", "#65AD98", "#04443E"), 
      domain = variable_seleccionada, 
      na.color = "#E0E0E0" # Gris para países sin datos
    )
    
    # Textos interactivos al pasar el mouse:
    labels <- sprintf(
      "<strong>%s</strong><br/>Total Reservas: %s<br/>Tasa Cancelación: %s%%",
      mapa_dinamico$name, 
      coalesce(as.character(mapa_dinamico$Total_Reservas), "Sin datos"),
      coalesce(as.character(mapa_dinamico$Tasa_Cancelacion), "0")
    ) %>% lapply(htmltools::HTML)
    
    # Construcción del mapa interactivo
    leaflet(mapa_dinamico) %>%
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



