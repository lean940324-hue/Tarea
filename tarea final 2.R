getwd()

rm(list = ls())

library(DBI)
library(tidyverse)
library(dbplyr)
library(shiny)
library(shinydashboard)
library(RPostgres)
library(DT)


# Connect to a specific postgres database i.e. Heroku
con <- dbConnect(RPostgres::Postgres(),
                 dbname = 'northwind_db', 
                 host = 'localhost', 
                 port = 5432, 
                 user = 'leandro',
                 password = '123456')



# --- SIMULACIÓN DE DATOS ---
set.seed(42)
df_reporte_ventas <- data.frame(
  order_id = sample(1000:2000, 500, replace = TRUE),
  order_date = seq(as.Date("1996/01/01"), by = "day", length.out = 500),
  anio = factor(format(seq(as.Date("1996/01/01"), by = "day", length.out = 500), "%Y")), 
  country = sample(c("USA", "Brazil", "Germany", "France", "UK", "Canada", "Mexico", "Spain"), 500, replace = TRUE),
  category_name = sample(paste("Cat", 1:8), 500, replace = TRUE),
  product_name = sample(paste("Prod", 1:50), 500, replace = TRUE),
  venta_total = runif(500, 100, 5000)
)
opciones_anio <- sort(unique(df_reporte_ventas$anio))
anio_seleccionado <- max(as.character(opciones_anio))
# ---------------------------

# --- Parte 2: Diseño de la interfaz Shiny (UI) ---

ui <- dashboardPage(
  skin = "purple",
  
  dashboardHeader(
    title = span(tagList(icon("chart-line"), "Análisis de Ventas Northwind")),
    dropdownMenu(type = "messages",
                 messageItem(
                   from = "Sistema",
                   message = "Dashboard listo para el análisis.",
                   icon = icon("check"),
                   time = Sys.Date()
                 )
    )
  ),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Resumen General", tabName = "panel_principal", icon = icon("search"), selected = TRUE),
      menuItem("Datos Detallados", tabName = "datos_crudos", icon = icon("table"))
    ),
    
    hr(), 
    
    selectInput(inputId = "filtro_periodo", 
                label = "Año de Análisis:",
                choices = opciones_anio, 
                selected = anio_seleccionado) 
  ),
  
  dashboardBody(
    tabItems(
      tabItem(tabName = "panel_principal",
              fluidRow(
                infoBoxOutput("kpi_ventas_total", width = 6),
                infoBoxOutput("kpi_ordenes_cantidad", width = 6)
              ),
              fluidRow(
                box(title = "Top 10 Países por Total de Ventas", 
                    status = "primary", 
                    solidHeader = FALSE, 
                    collapsible = TRUE, 
                    plotOutput("grafico_paises_top"), 
                    width = 6),
                box(title = "Top 10 Categorías en Ventas", 
                    status = "warning", 
                    solidHeader = TRUE, 
                    plotOutput("grafico_categorias_top"), 
                    width = 6)
              ),
              fluidRow(
                box(title = "Evolución de Ventas Mensuales", 
                    status = "info", 
                    solidHeader = TRUE,
                    plotOutput("grafico_tendencia_mes"), # El box de evolución
                    width = 12)
              )
      ),
      tabItem(tabName = "datos_crudos",
              h3("Detalle Completo de Transacciones Filtradas"),
              box(
                title = "Tabla de Transacciones", 
                status = "primary", 
                width = 12,
                dataTableOutput("tabla_transacciones_detalles")
              )
      )
    )
  )
)

# --- Parte 3: Lógica del Servidor (Server) ---

server <- function(input, output) {
  
  datos_filtrados <- reactive({
    df_reporte_ventas %>%
      filter(anio == input$filtro_periodo)
  })
  
  output$kpi_ventas_total <- renderInfoBox({
    total <- sum(datos_filtrados()$venta_total, na.rm = TRUE)
    infoBox(
      "Ingresos Totales", 
      paste("$", format(round(total, 0), big.mark = ",")), 
      icon = icon("dollar-sign"), 
      color = "orange" 
    )
  })
  
  output$kpi_ordenes_cantidad <- renderInfoBox({
    num_ordenes <- n_distinct(datos_filtrados()$order_id)
    infoBox(
      "Pedidos Atendidos", 
      num_ordenes, 
      icon = icon("shopping-cart"), 
      color = "maroon"
    )
  })
  
  output$grafico_paises_top <- renderPlot({
    data_plot <- datos_filtrados() %>%
      group_by(country) %>%
      summarise(total = sum(venta_total)) %>%
      arrange(desc(total)) %>% 
      head(10)
    
    ggplot(data_plot, aes(x = reorder(country, total), y = total)) +
      geom_bar(stat = "identity", fill = "purple") +
      labs(x = "País", y = "Ventas ($)", title = "Ventas por País") +
      coord_flip() +
      theme_classic()
  })
  
  output$grafico_categorias_top <- renderPlot({
    data_plot <- datos_filtrados() %>%
      group_by(category_name) %>%
      summarise(total = sum(venta_total)) %>%
      arrange(desc(total)) %>%
      head(10)
    
    ggplot(data_plot, aes(x = reorder(category_name, -total), y = total, fill = category_name)) +
      geom_bar(stat = "identity") +
      scale_fill_brewer(palette = "Set2") +
      labs(x = "Categoría", y = "Ventas ($)", title = "Ventas por Categoría") +
      theme_bw() + 
      theme(axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none")
  })
  
  # GRÁFICO DE TIEMPO CORREGIDO
  output$grafico_tendencia_mes <- renderPlot({
    data_plot <- datos_filtrados() %>%
      mutate(
        # Aseguramos que order_date sea Date y extraemos el número de mes
        mes_num = format(as.Date(order_date), "%m"),
        # Creamos el mes como factor usando las abreviaturas y forzando el orden
        mes_factor = factor(month.abb[as.numeric(mes_num)], levels = month.abb[1:12]) 
      ) %>% 
      group_by(mes_factor) %>%
      summarise(total = sum(venta_total), .groups = 'drop')
    
    # Verificación de que haya datos para plotear
    if (nrow(data_plot) == 0) {
      return(ggplot() + 
               annotate("text", x = 0.5, y = 0.5, label = "No hay datos de ventas en el año seleccionado.", size = 6) + 
               theme_void())
    }
    
    ggplot(data_plot, aes(x = mes_factor, y = total, group = 1)) +
      geom_line(color = "darkorange", size = 1.5) +
      geom_point(color = "red", size = 4, alpha = 0.8) +
      labs(x = "Mes", y = "Ventas ($)", title = "Evolución Mensual de Ventas") +
      theme_minimal()
  })
  
  # Tabla Dinámica
  output$tabla_transacciones_detalles <- renderDataTable({
    datos_filtrados() %>%
      select(order_id, order_date, country, product_name, venta_total)
  }, options = list(pageLength = 10, scrollX = TRUE))
  
}

shinyApp(ui = ui, server = server)
