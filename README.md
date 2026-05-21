library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(DT)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)

# -----------------------------------------------------------------------------
# 1. DESCARGA DE DATOS ACTUALIZADOS DESDE GAPMINDER.ORG
# -----------------------------------------------------------------------------
url <- "https://vincentarelbundock.github.io/Rdatasets/csv/dslabs/gapminder.csv"

gapminder_raw <- read.csv(url, header = TRUE)

gapminder_actualizado <- gapminder_raw %>%
  select(country, year, life_expectancy, fertility, population, gdp, continent) %>%
  rename(
    lifeExp = life_expectancy,
    pop = population,
    gdpPercap = gdp
  ) %>%
  filter(!is.na(lifeExp), !is.na(gdpPercap), !is.na(pop))

# Datos del año más reciente para regresión y mapas
gap_latest <- gapminder_actualizado %>% filter(year == max(year))

# -----------------------------------------------------------------------------
# 2. MODELO DE REGRESIÓN
# -----------------------------------------------------------------------------
model_reg <- lm(log10(gdpPercap) ~ lifeExp, data = gap_latest)

# Datos para predicción
gap_latest <- gap_latest %>%
  mutate(
    predicted_gdp = 10^predict(model_reg, newdata = gap_latest),
    residuals = gdpPercap - predicted_gdp
  )

# -----------------------------------------------------------------------------
# 3. PREPARACIÓN DE DATOS GEOGRÁFICOS
# -----------------------------------------------------------------------------
world <- ne_countries(scale = "medium", returnclass = "sf")
world_data <- world %>% 
  left_join(gap_latest, by = c("name_long" = "country"))

# -----------------------------------------------------------------------------
# 4. SISTEMA DE DISEÑO
# -----------------------------------------------------------------------------
terra_colors <- c(
  "Asia" = "#c2652a",
  "Europe" = "#64748b",
  "Africa" = "#8d4e33",
  "Americas" = "#a6a6a6",
  "Oceania" = "#5c4033"
)

terra_theme <- theme_minimal() +
  theme(
    text = element_text(family = "serif"),
    plot.title = element_text(face = "bold", size = 16, color = "#432818"),
    plot.subtitle = element_text(italic = TRUE, color = "#8d4e33"),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "#fff8f4", color = NA),
    legend.position = "bottom"
  )

# -----------------------------------------------------------------------------
# 5. INTERFAZ DE USUARIO (UI)
# -----------------------------------------------------------------------------
ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #0a3d2a; color: #d4f5e8; font-family: 'Segoe UI', sans-serif; }
      .well { background: #0e5a3a; border: 1px solid #1a7a52; }
      .shiny-input-container { color: #d4f5e8; }
      .form-control { background: #0e5a3a; color: #d4f5e8; border-color: #1a7a52; }
      .tab-pane { background: #0a3d2a; }
      .nav-tabs > li > a { color: #7fe0c0; }
      .nav-tabs > li.active > a { background: #0e5a3a; color: #ffffff; }
      
      .dataTables_wrapper .dataTables_length,
      .dataTables_wrapper .dataTables_filter,
      .dataTables_wrapper .dataTables_info,
      .dataTables_wrapper .dataTables_paginate {
        color: white !important;
      }
      table.dataTable {
        color: white !important;
        background-color: #0e5a3a !important;
      }
      table.dataTable tbody tr {
        background-color: #0e5a3a !important;
        color: white !important;
      }
      table.dataTable tbody tr:hover {
        background-color: #1a7a52 !important;
        color: white !important;
      }
      table.dataTable thead th {
        color: white !important;
        background-color: #0a3d2a !important;
      }
    "))
  ),
  
  titlePanel(h1("Dashboard Global Insights - Gapminder", style = "color: #4ade80;")),
  
  tabsetPanel(
    # Pestaña 1: Gráfico de Burbujas (original)
    tabPanel("Gráfico de Burbujas",
             sidebarLayout(
               sidebarPanel(
                 selectInput("continente", "Seleccione continente:",
                             choices = unique(gapminder_actualizado$continent),
                             selected = "Americas"),
                 
                 sliderInput("anio", "Año:",
                             min = min(gapminder_actualizado$year),
                             max = max(gapminder_actualizado$year),
                             value = max(gapminder_actualizado$year),
                             step = 5,
                             animate = TRUE),
                 
                 br(),
                 h4("Métricas", style = "color: #4ade80;"),
                 verbatimTextOutput("metricas")
               ),
               
               mainPanel(
                 plotlyOutput("grafico_interactivo", height = "500px"),
                 br(),
                 DTOutput("tabla")
               )
             )
    ),
    
    # Pestaña 2: Evolución Temporal
    tabPanel("Evolución Temporal",
             sidebarLayout(
               sidebarPanel(
                 selectInput("continente_evo", "Seleccione continente:",
                             choices = unique(gapminder_actualizado$continent),
                             selected = "Americas"),
                 selectInput("paises_evo", "Seleccione países (máx 5):",
                             choices = NULL,
                             multiple = TRUE,
                             selectize = TRUE)
               ),
               mainPanel(
                 plotlyOutput("evolucion", height = "500px")
               )
             )
    ),
    
    # Pestaña 3: Análisis de Regresión
    tabPanel("Análisis de Regresión",
             fluidRow(
               column(6,
                      plotOutput("regresion_plot", height = "400px")
               ),
               column(6,
                      wellPanel(
                        h4("Modelo Estadístico", style = "color: #4ade80;"),
                        verbatimTextOutput("regresion_summary"),
                        br(),
                        h4("Interpretación", style = "color: #4ade80;"),
                        p("El modelo muestra la relación entre Esperanza de Vida y PIB per cápita."),
                        p("R²:", textOutput("rsquared", inline = TRUE), 
                          " - Esto indica que el", strong(textOutput("rsquared_percent", inline = TRUE)), 
                          "% de la variación en el PIB se explica por la esperanza de vida.")
                      )
               )
             ),
             fluidRow(
               column(12,
                      h4("Análisis de Residuos", style = "color: #4ade80;"),
                      plotOutput("residuos_plot", height = "300px")
               )
             )
    ),
    
    # Pestaña 4: Mapa Global
    tabPanel("Mapa Global",
             sidebarLayout(
               sidebarPanel(
                 selectInput("variable_mapa", "Variable a visualizar:",
                             choices = c("Esperanza de Vida" = "lifeExp",
                                         "PIB per cápita" = "gdpPercap",
                                         "Población" = "pop"),
                             selected = "lifeExp"),
                 sliderInput("anio_mapa", "Año:",
                             min = min(gapminder_actualizado$year),
                             max = max(gapminder_actualizado$year),
                             value = max(gapminder_actualizado$year),
                             step = 10,
                             sep = "")
               ),
               mainPanel(
                 plotOutput("mapa_global", height = "600px")
               )
             )
    )
  )
)

# -----------------------------------------------------------------------------
# 6. SERVIDOR
# -----------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # Actualizar selector de países según continente (para pestaña evolución)
  observeEvent(input$continente_evo, {
    paises_disponibles <- gapminder_actualizado %>%
      filter(continent == input$continente_evo) %>%
      pull(country) %>%
      unique() %>%
      sort()
    
    updateSelectInput(session, "paises_evo",
                      choices = paises_disponibles,
                      selected = paises_disponibles[1:min(3, length(paises_disponibles))])
  })
  
  # Datos filtrados para gráfico de burbujas
  datos_filtrados <- reactive({
    gapminder_actualizado %>%
      filter(continent == input$continente,
             year == input$anio)
  })
  
  # Datos para evolución temporal
  evolucion_data <- reactive({
    req(input$paises_evo)
    gapminder_actualizado %>%
      filter(continent == input$continente_evo,
             country %in% input$paises_evo)
  })
  
  # Datos para mapa según año seleccionado
  mapa_data <- reactive({
    world %>% 
      left_join(
        gapminder_actualizado %>% filter(year == input$anio_mapa),
        by = c("name_long" = "country")
      )
  })
  
  # GRÁFICO DE BURBUJAS (interactivo)
  output$grafico_interactivo <- renderPlotly({
    df <- datos_filtrados()
    
    validate(
      need(nrow(df) > 0, "No hay datos disponibles para esta selección")
    )
    
    p <- ggplot(df, aes(x = gdpPercap, y = lifeExp,
                        size = pop, color = country,
                        text = paste("País:", country,
                                     "<br>PIB: $", round(gdpPercap),
                                     "<br>Esperanza de vida:", round(lifeExp, 1),
                                     "<br>Población:", round(pop/1e6, 1), "M"))) +
      geom_point(alpha = 0.8) +
      scale_x_log10(labels = scales::dollar) +
      scale_size_continuous(range = c(3, 20), guide = "none") +
      labs(title = paste("Relación PIB vs Esperanza de Vida -", input$continente),
           subtitle = paste("Año:", input$anio),
           x = "PIB per cápita (USD, escala log)",
           y = "Esperanza de vida (años)") +
      theme_minimal() +
      theme(plot.background = element_rect(fill = "#0a3d2a", color = NA),
            panel.background = element_rect(fill = "#0e5a3a"),
            text = element_text(color = "#d4f5e8"),
            axis.text = element_text(color = "#7fe0c0"),
            legend.position = "none")
    
    ggplotly(p, tooltip = "text") %>%
      layout(hoverlabel = list(bgcolor = "#4ade80", font = list(color = "black")))
  })
  
  # EVOLUCIÓN TEMPORAL (optimizada con plotly por grupo)
  output$evolucion <- renderPlotly({
    df_evol <- evolucion_data()
    
    validate(
      need(nrow(df_evol) > 0, "Seleccione al menos un país")
    )
    
    p <- plot_ly(df_evol, 
                 x = ~year, 
                 y = ~lifeExp,
                 color = ~country,
                 type = 'scatter', 
                 mode = 'lines+markers',
                 line = list(width = 2),
                 marker = list(size = 6),
                 hoverinfo = 'text',
                 text = ~paste(country, "<br>Año:", year, 
                               "<br>Esperanza de vida:", round(lifeExp, 1), "años")) %>%
      layout(
        title = paste("Evolución de la Esperanza de Vida -", input$continente_evo),
        xaxis = list(title = "Año", gridcolor = "#1a7a52", tickangle = -45),
        yaxis = list(title = "Esperanza de vida (años)", gridcolor = "#1a7a52"),
        plot_bgcolor = "#0a3d2a",
        paper_bgcolor = "#0a3d2a",
        font = list(color = "#d4f5e8"),
        legend = list(orientation = "h", yanchor = "bottom", y = -0.2),
        hoverlabel = list(bgcolor = "#4ade80", font = list(color = "black"))
      )
  })
  
  # MÉTRICAS
  output$metricas <- renderText({
    df <- datos_filtrados()
    if(nrow(df) == 0) return("No hay datos")
    
    paste(
      "Países:", nrow(df),
      "\nEsperanza de vida media:", round(mean(df$lifeExp, na.rm = TRUE), 1), "años",
      "\nPIB per cápita medio: $", round(mean(df$gdpPercap, na.rm = TRUE), 0),
      "\nPoblación total:", round(sum(df$pop, na.rm = TRUE)/1e9, 2), "B"
    )
  })
  
  # TABLA DE DATOS
  output$tabla <- renderDT({
    df <- datos_filtrados()
    
    df %>%
      select(country, year, lifeExp, gdpPercap, pop) %>%
      mutate(pop = round(pop/1e6, 1)) %>%
      rename(País = country, Año = year, `Esperanza vida` = lifeExp,
             `PIB per cápita` = gdpPercap, `Población (M)` = pop) %>%
      datatable(options = list(pageLength = 10, dom = 'Bfrtip'),
                rownames = FALSE,
                class = 'cell-border stripe hover') %>%
      formatCurrency("PIB per cápita", currency = "$", interval = 3) %>%
      formatRound("Esperanza vida", digits = 1)
  })
  
  # GRÁFICO DE REGRESIÓN
  output$regresion_plot <- renderPlot({
    ggplot(gap_latest, aes(x = lifeExp, y = gdpPercap)) +
      geom_point(aes(color = continent), alpha = 0.6, size = 3) +
      geom_smooth(method = "lm", color = "#432818", fill = "#c2652a", alpha = 0.2) +
      scale_y_log10(labels = scales::dollar) +
      scale_color_manual(values = terra_colors) +
      labs(
        title = "Salud vs. Riqueza (Datos Actuales)",
        subtitle = "Relación entre Esperanza de Vida y PIB per cápita",
        x = "Esperanza de Vida (Años)",
        y = "PIB per cápita (USD, Escala Log)",
        color = "Continente"
      ) +
      terra_theme
  })
  
  # SUMMARY DE LA REGRESIÓN
  output$regresion_summary <- renderPrint({
    summary(model_reg)
  })
  
  output$rsquared <- renderText({
    round(summary(model_reg)$r.squared, 3)
  })
  
  output$rsquared_percent <- renderText({
    round(summary(model_reg)$r.squared * 100, 1)
  })
  
  # GRÁFICO DE RESIDUOS
  output$residuos_plot <- renderPlot({
    gap_latest %>%
      mutate(residuals = residuals(model_reg)) %>%
      ggplot(aes(x = lifeExp, y = residuals)) +
      geom_point(aes(color = continent), alpha = 0.6, size = 3) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "#432818", size = 1) +
      scale_color_manual(values = terra_colors) +
      labs(
        title = "Análisis de Residuos",
        subtitle = "Distribución de errores del modelo",
        x = "Esperanza de Vida (Años)",
        y = "Residuos (log10 PIB)",
        color = "Continente"
      ) +
      terra_theme
  })
  
  # MAPA GLOBAL
  output$mapa_global <- renderPlot({
    df_mapa <- mapa_data()
    variable <- input$variable_mapa
    
    # Definir paleta según variable seleccionada
    if(variable == "lifeExp") {
      fill_scale <- scale_fill_gradientn(
        colors = c("#fef1e7", "#c2652a", "#8d4e33"),
        name = "Años"
      )
      title <- "Distribución Global de Esperanza de Vida"
    } else if(variable == "gdpPercap") {
      fill_scale <- scale_fill_gradientn(
        colors = c("#fef1e7", "#c2652a", "#8d4e33"),
        name = "USD",
        labels = scales::dollar
      )
      title <- "Distribución Global del PIB per cápita"
    } else {
      fill_scale <- scale_fill_gradientn(
        colors = c("#fef1e7", "#c2652a", "#8d4e33"),
        name = "Personas",
        labels = scales::comma
      )
      title <- "Distribución Global de Población"
    }
    
    ggplot(data = df_mapa) +
      geom_sf(aes(fill = .data[[variable]]), color = "white", size = 0.1) +
      fill_scale +
      labs(
        title = title,
        subtitle = paste("Año:", input$anio_mapa)
      ) +
      theme_void() +
      theme(
        text = element_text(family = "serif"),
        legend.position = "bottom",
        plot.title = element_text(face = "bold", size = 16, color = "#432818", hjust = 0.5),
        plot.subtitle = element_text(italic = TRUE, color = "#8d4e33", hjust = 0.5)
      )
  })
}

# -----------------------------------------------------------------------------
# 7. EJECUCIÓN DE LA APLICACIÓN
# -----------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
