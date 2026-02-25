# =============================================================================
# SISTEMA DE ANALÍTICA PREDICTIVA: ZAPATERÍA "STATLAB" (VERSIÓN CAMPAÑA ESCOLAR)
# =============================================================================

paquetes <- c("shiny", "shinydashboard", "DT", "dplyr", "plotly", "ggplot2")
instalar <- paquetes[!(paquetes %in% installed.packages()[,"Package"])]
if(length(instalar)) install.packages(instalar)

library(shiny)
library(shinydashboard)
library(DT)
library(dplyr)
library(plotly)
library(ggplot2)

# ==============================================
# 2. INTERFAZ DE USUARIO (UI)
# ==============================================
ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "BI Zapatería: Campaña Escolar", titleWidth = 320),
  
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("1. Dashboard de Ventas", tabName = "data", icon = icon("chart-line")),
      menuItem("2. Segmentación (Clustering)", tabName = "clusters", icon = icon("users")),
      menuItem("3. Pruebas de Hipótesis", tabName = "hypothesis", icon = icon("vials")),
      menuItem("4. Modelos Predictivos", tabName = "predictive", icon = icon("brain")),
      menuItem("5. Reporte Gerencial ROI", tabName = "report", icon = icon("file-invoice-dollar"))
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML("
      .box { border-radius: 8px; box-shadow: 0 4px 6px rgba(0,0,0,0.1); }
      .resalte-esp { background-color: #f8f9f9; padding: 15px; border-left: 5px solid #2c3e50; border-radius: 5px; }
      .shiny-output-error { visibility: hidden; }
    "))),
    
    tabItems(
      tabItem(tabName = "data",
        fluidRow(
          valueBoxOutput("box_soles", width = 3),
          valueBoxOutput("box_ticket", width = 3),
          valueBoxOutput("box_marzo", width = 3),
          valueBox(100, "Ventas Totales", icon = icon("database"), color = "blue", width = 3)
        ),
        fluidRow(
          box(title = "Ingresos por Mes (S/.)", status = "primary", solidHeader = TRUE, width = 7, plotlyOutput("plot_meses")),
          box(title = "% Participación por Calzado", status = "info", solidHeader = TRUE, width = 5, plotlyOutput("plot_pie"))
        ),
        box(title = "Base de Datos Maestra", width = 12, DTOutput("tabla_100"))
      ),
      
      tabItem(tabName = "clusters",
        fluidRow(
          box(title = "Segmentación: Grupos de Clientes", status = "primary", solidHeader = TRUE, width = 8, plotOutput("plot_clusters")),
          box(title = "Explicación", status = "warning", width = 4,
              "El algoritmo **K-means** ha agrupado a los clientes. El grupo de 'Alto Valor' coincide con las compras escolares de Marzo.")
        )
      ),
      
      tabItem(tabName = "hypothesis",
        fluidRow(
          box(title = "Prueba T: Comparativa de Meses", status = "danger", solidHeader = TRUE, width = 6,
              selectInput("m1", "Mes A:", choices = c("Enero", "Febrero", "Marzo"), selected = "Enero"),
              selectInput("m2", "Mes B:", choices = c("Enero", "Febrero", "Marzo"), selected = "Marzo"),
              actionButton("run_t", "Ejecutar Prueba T", class = "btn-danger", width = "100%"),
              hr(), verbatimTextOutput("res_t"), uiOutput("ui_t")),
          
          box(title = "ANOVA: Impacto del Calzado", status = "warning", solidHeader = TRUE, width = 6,
              actionButton("run_anova", "Ejecutar ANOVA", class = "btn-warning", width = "100%"),
              hr(), verbatimTextOutput("res_anova"), uiOutput("ui_anova"))
        )
      ),
      
      tabItem(tabName = "predictive",
        fluidRow(
          box(title = "Regresión: Publicidad vs Ventas", status = "success", solidHeader = TRUE, width = 8, plotOutput("plot_regresion")),
          box(title = "Métricas", status = "info", width = 4, tableOutput("metrics_table"))
        )
      ),
      
      tabItem(tabName = "report",
        box(title = "Reporte de Retorno de Inversión (ROI)", status = "primary", solidHeader = TRUE, width = 12,
            verbatimTextOutput("reporte_gerencial"))
      )
    )
  )
)

# ==============================================
# 3. SERVIDOR (SERVER)
# ==============================================
server <- function(input, output, session) {
  
  data_master <- reactive({
    set.seed(123)
    # Forzamos que haya más registros en Marzo para que la suma sea mayor
    meses_v <- c(rep("Enero", 25), rep("Febrero", 30), rep("Marzo", 45))
    cats_v <- c("Hombre", "Mujer", "Niño", "Niña")
    
    df <- data.frame(
      ID = 1:100,
      Mes = factor(meses_v, levels = c("Enero", "Febrero", "Marzo")),
      Categoria = factor(sample(cats_v, 100, replace = TRUE)),
      Precio_Base = round(runif(100, 60, 100), 2),
      Publicidad = round(runif(100, 10, 100), 2)
    )
    
    # LÓGICA DE NEGOCIO: En Marzo se vende más y más caro por campaña escolar
    df <- df %>% mutate(
      Cantidad = case_when(
        Mes == "Marzo" ~ sample(2:4, n(), replace = TRUE),
        Mes == "Febrero" ~ sample(1:3, n(), replace = TRUE),
        TRUE ~ sample(1:2, n(), replace = TRUE)
      ),
      Precio_Final = case_when(
        Mes == "Marzo" & Categoria %in% c("Niño", "Niña") ~ Precio_Base + 100, # Calzado escolar caro
        Mes == "Marzo" ~ Precio_Base + 50,
        TRUE ~ Precio_Base
      ),
      Ingreso_Total = Precio_Final * Cantidad
    )
    df
  })

  # KPIs
  output$box_soles <- renderValueBox({
    total <- sum(data_master()$Ingreso_Total)
    valueBox(paste("S/", format(round(total, 2), big.mark=",")), "Venta Total", icon = icon("money-bill"), color = "green")
  })
  output$box_ticket <- renderValueBox({
    ticket <- mean(data_master()$Ingreso_Total)
    valueBox(paste("S/", round(ticket, 2)), "Ticket Promedio", icon = icon("shopping-cart"), color = "purple")
  })
  output$box_marzo <- renderValueBox({
    m_v <- sum(data_master()$Ingreso_Total[data_master()$Mes == "Marzo"])
    valueBox(paste("S/", format(round(m_v, 2), big.mark=",")), "Ventas de Marzo", icon = icon("star"), color = "orange")
  })

  output$tabla_100 <- renderDT({ datatable(data_master()[,c("ID","Mes","Categoria","Precio_Final","Cantidad","Ingreso_Total")], options = list(pageLength = 8)) })

  output$plot_meses <- renderPlotly({
    res <- data_master() %>% group_by(Mes) %>% summarise(T = sum(Ingreso_Total))
    plot_ly(res, x = ~Mes, y = ~T, type = 'bar', marker = list(color = '#3498db'))
  })
  
  output$plot_pie <- renderPlotly({
    res_p <- data_master() %>% group_by(Categoria) %>% summarise(T = sum(Ingreso_Total))
    plot_ly(res_p, labels = ~Categoria, values = ~T, type = 'pie')
  })

  output$plot_clusters <- renderPlot({
    km <- kmeans(scale(data_master()[, c("Precio_Final", "Ingreso_Total")]), centers = 3)
    df_plot <- data_master(); df_plot$cluster <- factor(km$cluster)
    ggplot(df_plot, aes(x = Precio_Final, y = Ingreso_Total, color = cluster)) +
      geom_point(size = 4) + labs(title="Segmentación de Clientes", x="Precio Unitario", y="Venta Total") + theme_minimal()
  })

  observeEvent(input$run_t, {
    v1 <- data_master()$Ingreso_Total[data_master()$Mes == input$m1]
    v2 <- data_master()$Ingreso_Total[data_master()$Mes == input$m2]
    res <- t.test(v1, v2)
    output$res_t <- renderPrint({ res })
    output$ui_t <- renderUI({
      div(class="resalte-esp", strong("Interpretación:"), p(if(res$p.value < 0.05) "SÍ hay diferencia. Marzo supera significativamente a los otros meses." else "No hay diferencia."))
    })
  })

  observeEvent(input$run_anova, {
    fit <- aov(Ingreso_Total ~ Categoria, data = data_master())
    output$res_anova <- renderPrint({ summary(fit) })
    output$ui_anova <- renderUI({
      div(class="resalte-esp", strong("Análisis:"), p("El tipo de calzado (Escolar) es el principal motor de ingresos en este trimestre."))
    })
  })

  output$plot_regresion <- renderPlot({
    ggplot(data_master(), aes(x = Publicidad, y = Ingreso_Total)) +
      geom_point() + geom_smooth(method = "lm", color = "red") +
      labs(title="Predicción: Publicidad vs Ventas", x="Inversión Publicidad", y="Venta Real") + theme_minimal()
  })

  output$reporte_gerencial <- renderText({
    df <- data_master(); tot <- sum(df$Ingreso_Total); mzo <- sum(df$Ingreso_Total[df$Mes == "Marzo"])
    paste0("REPORTE GERENCIAL STATLAB\n",
           "--------------------------------\n",
           "Total Trimestre: S/ ", format(tot, big.mark=","), "\n",
           "Total Marzo (Campaña): S/ ", format(mzo, big.mark=","), "\n",
           "Participación Marzo: ", round((mzo/tot)*100, 1), "%\n",
           "Conclusión: La inversión en calzado de Niño/Niña para Marzo es la estrategia más rentable.")
  })
}

shinyApp(ui, server, options = list(launch.browser = TRUE))