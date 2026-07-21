# Demanda y cancelación de reservas de hoteles

Trabajo final - CDR

**Autoras:** Florencia Diverio, Magela Tarela, Natalia Villafan

## Descripción

Este proyecto analiza el dataset [Hotel Booking Demand](https://www.kaggle.com/datasets/jessemostipak/hotel-booking-demand), con información de reservas realizadas en dos hoteles portugueses entre 2015 y 2017. El objetivo es identificar qué factores se asocian con la cancelación de una reserva (anticipación, estacionalidad, tipo de depósito, presencia de menores, entre otros) y ajustar un modelo predictivo que estime la probabilidad de que una reserva se cancele.

Los resultados se comunican mediante:

- Un **documento de análisis** (Quarto) con el análisis exploratorio, el ajuste del modelo y las conclusiones.
- Una **aplicación Shiny** interactiva, organizada en 5 pestañas (Resumen inicial, Tablas y datos, Mapa global, Modelo predictivo y Resultados).

## Estructura del proyecto

```
├── Trabajo_final_-_booking.qmd   # Documento de análisis (Quarto)
├── app.R                          # Aplicación Shiny
├── hotel_bookings.csv             # Dataset (no incluido, ver sección Datos)
├── modelo_rf.rds                  # Modelo Random Forest entrenado (se genera al renderizar el .qmd)
└── README.md
```

## Datos

El archivo `hotel_bookings.csv` no se incluye en el repositorio por su tamaño. Debe descargarse desde Kaggle ([Hotel Booking Demand](https://www.kaggle.com/datasets/jessemostipak/hotel-booking-demand)) y ubicarse en la raíz del proyecto, junto al `.qmd` y al `app.R`.

## Requisitos

R (≥ 4.2 recomendado) y los siguientes paquetes:

```r
install.packages(c(
  "tidyverse", "readr", "dplyr", "ggplot2", "knitr", "viridis",
  "plotly", "haven", "srvyr", "tidymodels", "ranger", "rpart.plot",
  "vip", "RColorBrewer",
  "shiny", "shinydashboard", "fresh", "leaflet",
  "rnaturalearth", "rnaturalearthdata", "DT"
))
```

También se necesita Quarto instalado para renderizar el `.qmd` ([quarto.org](https://quarto.org/docs/get-started/)).

## Cómo ejecutar

### 1. Documento de análisis

Renderizar el archivo `.qmd` con Quarto:

```r
quarto::quarto_render("Trabajo_final_-_booking.qmd")
```

o desde la terminal:

```bash
quarto render "Trabajo_final_-_booking.qmd"
```

Al renderizarlo se entrena el modelo de Random Forest y se guarda como `modelo_rf.rds` en la misma carpeta. **Este paso debe ejecutarse al menos una vez antes de correr la app**, ya que `app.R` carga ese modelo en lugar de reentrenarlo.

### 2. Aplicación Shiny

Con `hotel_bookings.csv` y `modelo_rf.rds` presentes en la carpeta:

```r
shiny::runApp("app.R")
```

## Contenido de la app

- **Resumen inicial:** objetivo de la plataforma e indicadores generales del dataset.
- **Tablas y datos:** evolución temporal de la tasa de cancelación y del precio promedio (ADR), estacionalidad agregada y explorador de reservas con filtros.
- **Mapa global:** distribución geográfica de reservas y tasa de cancelación por país de origen, filtrable por mes de llegada.
- **Modelo predictivo:** formulario para estimar la probabilidad de cancelación de una reserva hipotética a partir del modelo entrenado.
- **Resultados:** principales hallazgos del análisis exploratorio y gráfico de importancia de variables del modelo.

## Recursos y referencias

- Fuente de datos: <https://www.kaggle.com/datasets/jessemostipak/hotel-booking-demand>
- Ideas para el mapa: <https://github.com/eparker12/nCoV_tracker/blob/master/app.R>
- Iconos: <https://icons.getbootstrap.com/>
- Idea formato app: <https://github.com/rstudio/shiny-gallery/tree/master/nz-trade-dash>
- Base armado documento html: <https://quarto-dev.github.io/quarto-gallery/articles/html/html.html#introduction> / <https://github.com/quarto-dev/quarto-gallery/blob/main/articles/html/html.qmd>
- Iconos shiny: <https://fontawesome.com/search?c=travel-hotel&ic=free-collection>
