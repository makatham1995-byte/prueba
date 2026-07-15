#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(shinydashboard)
library(fresh) #Para create_theme

formato_dashboard <- create_theme(
  adminlte_color(
    light_blue = "#f0c2d1" # Color principal del Header
  ),
  # Barra lateral:
  adminlte_sidebar(
    dark_bg = "#f0c2d1",               # Fondo de la barra lateral
    dark_hover_bg = "#e5b3c2",         # Fondo cuando pasas el mouse por un menú
    dark_color = "#333333",            # Color del texto e iconos
    dark_hover_color = "#000000",      # Color del texto al pasar el mouse
    dark_submenu_bg = "#f5d2de"        # Fondo de los submenús
  )
)


ui <- dashboardPage( title = "Impacto de Redes Sociales en la Salud mental", # Título de la página
                     dashboardHeader(title = "Salud Mental y Redes Sociales"), # Título del encabezado 
                     dashboardSidebar(
                       sidebarMenu(
                         menuItem("Inicio", tabName = "inicio", icon = icon("home")),
                         menuItem("Datos", tabName = "datos", icon = icon("chart-bar"))
                       )
                     ),
                     dashboardBody(
                       use_theme(formato_dashboard),
                       
                       tabItems(
                         tabItem(tabName = "inicio",
                                 h2("Contenido Principal")
                         )
                       )
                     )
)

server <- function(input, output) {
}

shinyApp(ui, server)

# Run the application 
shinyApp(ui = ui, server = server)
