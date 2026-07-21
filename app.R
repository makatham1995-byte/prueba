library(shiny)
library(shinydashboard)
library(fresh)
library(leaflet)
library(rnaturalearth)
library(rnaturalearthdata)
library(tidyverse)
library(plotly)
library(tidymodels)
library(ranger)
library(DT)
library(vip)

mundo <- ne_countries(scale = "medium", returnclass = "sf")
na.omit(mundo)
hotel_bookings <- read_csv("hotel_bookings.csv")

meses_orden <- c("January", "February", "March", "April", "May", "June",
                 "July", "August", "September", "October", "November", "December")

meses_es <- c("Enero" = "January", "Febrero" = "February", "Marzo" = "March", 
              "Abril" = "April", "Mayo" = "May", "Junio" = "June", 
              "Julio" = "July", "Agosto" = "August", "Septiembre" = "September", 
              "Octubre" = "October", "Noviembre" = "November", "Diciembre" = "December")

# Mismo subconjunto de variables y mismas transformaciones que en el .qmd (sección "Limpieza base"),
# para que la app trabaje exactamente sobre las variables consideradas en el análisis
# (no se agregan variables adicionales, como children/babies por separado).
booking <- hotel_bookings %>% transmute(
  is_canceled = is_canceled, hotel = hotel, lead_time = lead_time, adr = adr,
  arrival_date_month = arrival_date_month, arrival_date_year = arrival_date_year, 
  country = country, total_of_special_requests = total_of_special_requests, 
  adults = adults, no_adults = children + babies, stays_in_week_nights = stays_in_week_nights, 
  meal = meal, stays_in_weekend_nights = stays_in_weekend_nights, market_segment = market_segment, 
  deposit_type = deposit_type, customer_type = customer_type) %>% 
  filter(country != "NULL") %>% 
  mutate(is_canceled = as.factor(is_canceled), 
         arrival_date_month = factor(arrival_date_month, levels = meses_orden))

booking <- na.omit(booking)

# Cargamos el modelo de Random Forest entrenado en el .qmd (ver sección "Modelo predictivo").
# El archivo modelo_rf.rds debe estar en la misma carpeta que este app.R.
modelo_rf <- readRDS("modelo_rf.rds")

# Función auxiliar para calcular la moda de una variable categórica
moda <- function(x) names(sort(table(x), decreasing = TRUE))[1]

# Países ordenados de más a menos frecuente, para el selectInput del modelo predictivo
paises_ordenados <- names(sort(table(booking$country), decreasing = TRUE))

# Valores "típicos" (mediana/moda) para las variables que no se exponen como
# input en el formulario de predicción, calculados sobre el mismo `booking`
# que se usa en el resto de la app (y que ya está alineado con el .qmd)
defaults_modelo <- list(
  arrival_date_year = round(median(booking$arrival_date_year)),
  total_of_special_requests = round(median(booking$total_of_special_requests)),
  adults = round(median(booking$adults)),
  no_adults = round(median(booking$no_adults)),
  stays_in_week_nights = round(median(booking$stays_in_week_nights)),
  meal = moda(booking$meal),
  stays_in_weekend_nights = round(median(booking$stays_in_weekend_nights)),
  customer_type = moda(booking$customer_type),
  market_segment = moda(booking$market_segment)
)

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
      menuItem("Mapa Global", tabName = "mapa_tab", icon = icon("map")),
      menuItem("Modelo predictivo", tabName = "modelo_tab", icon = icon("brain")),
      menuItem("Resultados", tabName = "resultados_tab", icon = icon("flag-checkered"))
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
        
        /* Value boxes: centrar texto y ajustar tamaño */
        .small-box .inner { text-align: center; }
        .small-box .inner h3 { font-size: 28px; }
        .small-box.bg-teal .inner h3 { font-size: 22px; }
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
                  
                  p("Este panel explora el comportamiento de las reservas de dos hoteles portugueses (2015-2017) e identifica los factores asociados a la cancelación. A partir del análisis, alrededor del 37% de las reservas se cancelan, y factores como la anticipación con que se reserva y el tipo de depósito resultan clave para anticiparlo."),
                  
                  tags$hr(),
                  
                  tags$h4(tags$strong("¿Cómo navegar el panel?")),
                  tags$ul(
                    tags$li(tags$strong("Tablas y datos: "), "evolución mensual de la tasa de cancelación y del precio promedio, el patrón estacional del período completo, y una tabla para explorar las reservas filtrando por las variables más relevantes del análisis."),
                    tags$li(tags$strong("Mapa global: "), "distribución de reservas y tasa de cancelación según el país de origen del huésped, con filtro por mes de llegada."),
                    tags$li(tags$strong("Modelo predictivo: "), "estimá la probabilidad de que una reserva se cancele con un modelo de aprendizaje automático (Random Forest) entrenado sobre las reservas históricas."),
                    tags$li(tags$strong("Resultados: "), "síntesis de los principales hallazgos y las variables más determinantes según el modelo.")
                  )
                )),
              fluidRow(
                # Recuadros con información (Value Boxes dinámicos)
                valueBoxOutput("box_total_obs", width = 4),
                valueBoxOutput("box_tasa_cancelacion_inicio", width = 4),
                valueBoxOutput("box_periodo", width = 4)
              )
      ),
      
      # PESTAÑA: TABLAS Y DATOS
      tabItem(tabName = "datos",

              fluidRow(
                box(title = "Evolución por año", width = 12, status = "primary", solidHeader = TRUE,
                    p("Seleccioná el año y la métrica para explorar cómo evoluciona mes a mes."),
                    column(width = 6,
                           selectInput("filtro_anio", "Año:",
                                       choices = c("2015", "2016", "2017"), selected = "2016")),
                    column(width = 6,
                           selectInput("tipo_metrica", "Métrica:",
                                       choices = c("Tasa de Cancelación (%)" = "Tasa_Cancelacion",
                                                   "Precio Promedio (ADR)" = "adr"))),
                    br(), br(), br(), br(), # salto de linea para que no quede superpuesto el filtro con el grafico. 
                    plotlyOutput("grafico_temporal", height = 400))
              ),
              
              fluidRow(
                box(title = "Estacionalidad (todo el período)", width = 12, status = "info", solidHeader = TRUE,
                    p(tags$em("Este gráfico muestra el promedio de todos los años (2015-2017) para reflejar el patrón estacional general, por lo que no se ve afectado por el filtro de año de arriba.")),
                    br(),
                    plotlyOutput("grafico_estacionalidad", height = 400))
              ),
              
              fluidRow(
                box(title = "Explorador de reservas", width = 12, status = "info", solidHeader = TRUE,
                    p("Tabla con las variables que resultaron más relevantes en el análisis exploratorio (depósito, anticipación, estacionalidad y presencia de menores). Usá los filtros de cada columna para explorar subconjuntos, por ejemplo: solo reservas canceladas con depósito No reembolsable, o reservas con menores en un mes determinado."),
                    DTOutput("tabla_reservas"))
              )
      ),
      
      # PESTAÑA: MAPA GLOBAL 
      tabItem(tabName = "mapa_tab",
              
              fluidRow(
                
                box(
                  
                  title = "Configuración del Mapa", width = 12, status = "primary", solidHeader = TRUE,
                  column(width = 6,
                         selectInput("metrica", "Selecciona la métrica a visualizar:",
                                     choices = c("Demanda por pais del huesped" = "Total_Reservas",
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
      ),
      
      # PESTAÑA: MODELO PREDICTIVO
      tabItem(tabName = "modelo_tab",
              fluidRow(
                box(
                  title = "¿Se cancelará esta reserva?", width = 12, status = "primary", solidHeader = TRUE,
                  p("Ingresá las características principales de una reserva hipotética y el modelo de Random Forest (entrenado en el análisis) estimará la probabilidad de que se cancele."),
                )
              ),
              fluidRow(
                box(
                  title = "Características de la reserva", width = 6, status = "info", solidHeader = TRUE,
                  selectInput("modelo_hotel", "Tipo de hotel:", 
                              choices = c("Resort Hotel", "City Hotel")),
                  sliderInput("modelo_lead_time", "Anticipación de la reserva (días):",
                              min = 0, max = 500, value = 60, step = 5),
                  sliderInput("modelo_adr", "Tarifa diaria promedio (ADR):",
                              min = 0, max = 400, value = 100, step = 5),
                  selectInput("modelo_mes", "Mes de llegada:",
                              choices = meses_es, selected = "July"),
                  selectInput("modelo_deposito", "Tipo de depósito:",
                              choices = c("Sin depósito" = "No Deposit", 
                                          "No reembolsable" = "Non Refund", 
                                          "Reembolsable" = "Refundable")),
                  selectInput("modelo_country", "País de origen del huésped:",
                              choices = paises_ordenados, selected = paises_ordenados[1]),
                  actionButton("modelo_predecir", "Calcular predicción", 
                               icon = icon("calculator"), class = "btn-primary")
                ),
                box(
                  title = "Resultado", width = 6, status = "success", solidHeader = TRUE,
                  uiOutput("resultado_prediccion")
                )
              )
      ),
      
      # PESTAÑA: RESULTADOS
      tabItem(tabName = "resultados_tab",
              fluidRow(
                box(
                  title = "Principales hallazgos", width = 12, status = "primary", solidHeader = TRUE,
                  tags$ul(
                    tags$li(tags$strong("Anticipación de la reserva: "), 
                            "las reservas canceladas se realizan con mucha mayor anticipación (mediana de 113 días) que las que se concretan (mediana de 46 días)."),
                    tags$li(tags$strong("Estacionalidad: "), 
                            "existe estacionalidad en la tasa de cancelación y acompaña el ciclo de demanda; los valores más bajos se dan en enero y noviembre y el máximo en junio."),
                    tags$li(tags$strong("Tipo de depósito: "), 
                            "es la variable más relevante del análisis, con un comportamiento contraintuitivo: las reservas No reembolsables se cancelan en un 99,4% de los casos frente a un 28,4% de las reservas sin depósito. Este patrón se explica en parte porque las No reembolsables se realizan con mucha mayor anticipación."),
                    tags$li(tags$strong("País de los huéspedes: "), 
                            "casi la mitad de las reservas provienen de Portugal, país donde se ubican ambos hoteles, lo que refleja un fuerte peso del turismo interno (ver mapa)."),
                    tags$li(tags$strong("Modelo predictivo: "), 
                            "un Random Forest estima la probabilidad de cancelación con una exactitud del 85,71% y detectando el 73,23% de las cancelaciones reales; las variables de mayor aporte son el tipo de depósito, el país de origen y la anticipación.")
                  )
                )
              ),
              fluidRow(
                box(
                  title = "Importancia de variables en el modelo", width = 12, status = "info", solidHeader = TRUE,
                  p("Variables que más aportan a la predicción de cancelación, según el modelo de Random Forest entrenado."),
                  plotOutput("grafico_importancia", height = 400)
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
  
  # Tasa de cancelación (indicador de la pantalla de inicio)
  output$box_tasa_cancelacion_inicio <- renderValueBox({
    tasa <- mean(booking$is_canceled == 1) * 100
    valueBox(
      paste0(round(tasa, 1), "%"), "Reservas canceladas", 
      icon = icon("ban"), color = "red"
    )
  })
  
  # Período real analizado
  output$box_periodo <- renderValueBox({
    valueBox(
      "Jul 2015 - Ago 2017", "Período analizado", 
      icon = icon("calendar"), color = "teal"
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
  
  # Tabla filtrable con las variables clave del análisis exploratorio
  output$tabla_reservas <- renderDT({
    
    booking %>%
      mutate(
        `¿Cancelada?` = if_else(is_canceled == "1", "Cancelada", "No cancelada"),
        `¿Con menores?` = if_else(no_adults > 0, "Con menores", "Sin menores")
      ) %>%
      select(
        Hotel = hotel,
        `Mes de llegada` = arrival_date_month,
        `Año` = arrival_date_year,
        `País` = country,
        `Anticipación (días)` = lead_time,
        `Tarifa (ADR)` = adr,
        `Tipo de depósito` = deposit_type,
        `¿Con menores?`,
        `¿Cancelada?`
      ) %>%
      datatable(
        filter = "top",
        rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE)
      )
  })
  
  #agregar un rename para nombre en español
  
  output$grafico_temporal <- renderPlotly({
    
    # Filtro pot año seleccionado
    data_temporal <- booking %>%
      filter(arrival_date_year == as.numeric(input$filtro_anio)) %>%
      group_by(arrival_date_month) %>%
      summarise(
        val_cancelacion = mean(is_canceled == 1) * 100,
        val_adr = mean(adr, na.rm = TRUE)
      )
    
    #grafico estacionalidad
    # Convertimos a factor para ordenar cronológicamente
    
    data_temporal$arrival_date_month <- factor(data_temporal$arrival_date_month, levels = meses_orden)
    data_temporal <- data_temporal[order(data_temporal$arrival_date_month), ]
    
    # Métricas a graficar
    
    if(input$tipo_metrica == "Tasa_Cancelacion") {
      y_val <- data_temporal$val_cancelacion
      titulo <- paste("Tasa de Cancelación - Año", input$filtro_anio)
      color_linea <- "#d9534f" 
      titulo_y <- "Valor (%)"
    } else {
      y_val <- data_temporal$val_adr
      titulo <- paste("Precio Promedio (ADR) - Año", input$filtro_anio)
      color_linea <- "#5bc0de" 
      titulo_y <- "Valor ($)"  
    }
    
    # Gráfico interactivo
    plot_ly(data_temporal, x = ~arrival_date_month, y = ~y_val, type = 'scatter', mode = 'lines+markers',
            line = list(color = color_linea, width = 3),
            marker = list(color = color_linea)) %>%
      layout(title = titulo,
             xaxis = list(title = "Mes"),
             yaxis = list(title = titulo_y))
  })
  
  
  #grafico estacionalidad
  output$grafico_estacionalidad <- renderPlotly({
    
    datos_estacionalidad <- booking %>%
      group_by(arrival_date_month) %>%
      summarise(Tasa_Cancelacion = mean(is_canceled == 1) * 100,
                reservas= n())
    
    datos_estacionalidad$arrival_date_month <- factor(datos_estacionalidad$arrival_date_month, levels = meses_orden)
    datos_estacionalidad <- datos_estacionalidad[order(datos_estacionalidad$arrival_date_month), ]
    
    plot_ly(datos_estacionalidad, x = ~arrival_date_month, y = ~Tasa_Cancelacion, type = 'scatter', mode = 'lines+markers',
            line = list(color = "#AA72E6", width = 3),
            marker = list(color = "#AA72E6")) %>%
      layout(title = "Tasa de cancelación por mes (todo el período)",
             xaxis = list(title = "Mes"),
             yaxis = list(title = "% de cancelación"))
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
        Tasa_Cancelacion = round(mean(is_canceled == 1, na.rm=TRUE) * 100, 2), #% cancelación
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
    metrica_activa <- input$metrica
    labels <- sprintf(
      "<strong>%s</strong><br/>%sReservas: %s%s<br/>%sCancelación: %s%s",
      mapa_dinamico$name,
      ifelse(metrica_activa == "Total_Reservas", "<strong>", ""),
      coalesce(as.character(mapa_dinamico$Total_Reservas), "Sin datos"),
      ifelse(metrica_activa == "Total_Reservas", "</strong>", ""),
      ifelse(metrica_activa == "Tasa_Cancelacion", "<strong>", ""),
      coalesce(paste0(as.character(mapa_dinamico$Tasa_Cancelacion), "%"), "Sin datos"),
      ifelse(metrica_activa == "Tasa_Cancelacion", "</strong>", "")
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
        position = "bottomleft",
        na.label = "Sin datos"
      )
  })
  # PREDICCIÓN DEL MODELO
  
  prediccion_reserva <- eventReactive(input$modelo_predecir, {
    
    nueva_reserva <- tibble(
      hotel = input$modelo_hotel,
      lead_time = input$modelo_lead_time,
      adr = input$modelo_adr,
      arrival_date_month = factor(input$modelo_mes, levels = meses_orden),
      arrival_date_year = defaults_modelo$arrival_date_year,
      country = input$modelo_country,
      total_of_special_requests = defaults_modelo$total_of_special_requests,
      adults = defaults_modelo$adults,
      no_adults = defaults_modelo$no_adults,
      stays_in_week_nights = defaults_modelo$stays_in_week_nights,
      meal = defaults_modelo$meal,
      stays_in_weekend_nights = defaults_modelo$stays_in_weekend_nights,
      market_segment = defaults_modelo$market_segment,
      deposit_type = input$modelo_deposito,
      customer_type = defaults_modelo$customer_type
    )
    
    predict(modelo_rf, nueva_reserva, type = "prob")
  })
  
  output$resultado_prediccion <- renderUI({
    
    req(prediccion_reserva())
    
    prob_cancela <- prediccion_reserva()$.pred_1 * 100
    color <- if (prob_cancela >= 60) "#E74C3C" else if (prob_cancela >= 30) "#F0AD4E" else "#2E86AB"
    
    tagList(
      tags$h2(paste0(round(prob_cancela, 1), "%"), style = paste0("color:", color, "; font-weight:bold;")),
      tags$p("de probabilidad estimada de que esta reserva se cancele."),
      tags$p(style = "font-size:12px; color:#777;", 
             "El resto de las variables no incluidas en el formulario se fijaron en su valor típico (mediana o categoría más frecuente) del conjunto de entrenamiento.")
    )
  })
  
  # PESTAÑA RESULTADOS: importancia de variables extraída directamente del modelo cargado
  output$grafico_importancia <- renderPlot({
    modelo_rf %>%
      vip(mapping = aes(fill = Importance)) +
      scale_fill_viridis_c(
        option = "inferno",
        name = "Importancia de\nla Variable"
      ) +
      theme_minimal() +
      theme(
        panel.grid = element_blank(), legend.position = "none" 
      )
  })
  
}

shinyApp(ui = ui, server = server)

