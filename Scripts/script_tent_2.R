library(shiny)
library(shinydashboard)
library(dplyr)
library(ggplot2)
library(leaflet)
library(DT)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(scales)
library(forcats) # Necesario para ordenar las barras del gráfico de educación

# ==============================================================================
# 1. PROCESAMIENTO DE DATOS (GLOBAL)
# ==============================================================================

# Ajusta esta ruta a donde tengas tu CSV
file_path <- "Data/US_Election_dataset_v1.csv"

# --- Carga y Limpieza ---
if(file.exists(file_path)){
  df <- read.csv(file_path, stringsAsFactors = FALSE)
  
  # Limpieza de columnas numéricas
  columnas_a_convertir <- names(df)[4:ncol(df)]
  for (col in columnas_a_convertir) {
    if (is.character(df[[col]])) {
      df[[col]] <- gsub(",", "", df[[col]])
      df[[col]] <- gsub("%", "", df[[col]])
      df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    }
  }
  
  # Estandarización de nombres
  df <- df %>% mutate(
    state = case_when(
      state == "DistrictofColumbia" ~ "District of Columbia",
      state == "NewHampshire"       ~ "New Hampshire",
      state == "NewJersey"          ~ "New Jersey",
      state == "NewMexico"          ~ "New Mexico",
      state == "NewYork"            ~ "New York",
      state == "NorthCarolina"      ~ "North Carolina",
      state == "NorthDakota"        ~ "North Dakota",
      state == "SouthCarolina"      ~ "South Carolina",
      state == "SouthDakota"        ~ "South Dakota",
      state == "WestVirginia"       ~ "West Virginia",
      state == "RhodeIsland"        ~ "Rhode Island",
      TRUE ~ state
    ),
    ganador_2020 = ifelse(X2020.Republican.vote.. > X2020.Democrat.vote.., "Republicano", "Demócrata")
  )
  
} else {
  # DATOS SIMULADOS (Fallback)
  df <- data.frame(
    state = rep(c("California", "Texas", "Florida", "New York"), each=50),
    county = paste("County", 1:200),
    Median.income..dollars. = rnorm(200, 60000, 15000),
    Bachelors.Degree = runif(200, 10, 60),
    X2020.Republican.vote.. = runif(200, 20, 80),
    X2020.Democrat.vote.. = runif(200, 20, 80),
    Total.Population = rnorm(200, 100000, 50000),
    Density.per.square.km = runif(200, 10, 1000)
  )
  df$ganador_2020 <- ifelse(df$X2020.Republican.vote.. > df$X2020.Democrat.vote.., "Republicano", "Demócrata")
  # Columnas raw simuladas para que no falle el código de abajo
  df$X2020.Republican.vote.raw <- df$X2020.Republican.vote.. * 100
  df$X2020.Democrat.vote.raw <- df$X2020.Democrat.vote.. * 100
}

# --- Preparación Geográfica ---
# Usamos TU lógica de cálculo (suma de votos brutos)
datos_estado <- df %>%
  group_by(state) %>%
  summarise(
    avg_income = mean(Median.income..dollars., na.rm=TRUE),
    avg_bachelors = mean(Bachelors.Degree, na.rm=TRUE),
    # Sumar votos brutos para determinar ganador real
    total_rep = sum(X2020.Republican.vote.raw, na.rm=TRUE),
    total_dem = sum(X2020.Democrat.vote.raw, na.rm=TRUE),
    ganador_estatal = ifelse(total_rep > total_dem, "Republicano", "Demócrata")
  )

# Carga del mapa usando rnaturalearth (Tu código base)
usa_sf <- ne_states(country = "united states of america", returnclass = "sf") %>%
  select(name, geometry) %>%
  left_join(datos_estado, by = c("name" = "state"))

# ==============================================================================
# 2. UI (INTERFAZ DE USUARIO)
# ==============================================================================

ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(title = "Elecciones USA 2020"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Análisis Electoral", tabName = "dashboard", icon = icon("map")),
      menuItem("Historias de Datos", tabName = "historias", icon = icon("chart-bar")), # NUEVA PESTAÑA
      menuItem("Explorador de Datos", tabName = "datos", icon = icon("table"))
    )
  ),
  
  dashboardBody(
    tabItems(
      # --- Pestaña 1: Dashboard (Mapa + Gráfica) ---
      tabItem(tabName = "dashboard",
              fluidRow(
                # Caja para el Mapa
                box(
                  title = "Mapa Electoral Interactivo", 
                  status = "primary", 
                  solidHeader = TRUE,
                  width = 12,
                  
                  # NUEVO: Selector para cambiar la capa del mapa
                  selectInput("map_var", "Selecciona variable a visualizar:",
                              choices = c(
                                "Partido Ganador" = "ganador",
                                "Nivel Educativo (% Licenciatura)" = "educacion",
                                "Ingreso Mediano ($)" = "ingreso"
                              ), width = "300px"),
                  
                  leafletOutput("mapa", height = 400),
                  p(class="text-muted", style="margin-top:5px;", 
                    "Haz clic en un estado para filtrar la gráfica inferior.")
                )
              ),
              fluidRow(
                # Caja para la Gráfica Interactiva
                box(
                  title = "Relación Educación vs Voto Republicano", 
                  status = "info", 
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("grafica_dispersion", height = 350)
                )
              )
      ),
      
      # --- NUEVA Pestaña 2: Historias (Análisis en profundidad) ---
      tabItem(tabName = "historias",
              fluidRow(
                box(
                  title = "Brecha Educativa: Educación vs Voto por Estado",
                  status = "warning", solidHeader = TRUE, width = 12,
                  "Estados ordenados por porcentaje de población con licenciatura.",
                  plotOutput("plot_barras_educacion", height = 400)
                )
              ),
              fluidRow(
                box(
                  title = "La Brecha Urbano-Rural (Densidad)",
                  status = "danger", solidHeader = TRUE, width = 6,
                  plotOutput("plot_densidad", height = 350)
                ),
                box(
                  title = "Ingreso, Población y Voto",
                  status = "success", solidHeader = TRUE, width = 6,
                  plotOutput("plot_burbujas", height = 350)
                )
              )
      ),
      
      # --- Pestaña 3: Datos (Tabla) ---
      tabItem(tabName = "datos",
              fluidRow(
                box(
                  title = "Dataset Completo", 
                  width = 12, 
                  status = "warning",
                  DTOutput("tabla_datos")
                )
              )
      )
    )
  )
)

# ==============================================================================
# 3. SERVER (LÓGICA DEL SERVIDOR)
# ==============================================================================

server <- function(input, output) {
  
  # --- 1. Renderizado del Mapa (Actualizado con capas) ---
  output$mapa <- renderLeaflet({
    
    # Lógica para cambiar colores según el selector
    if(input$map_var == "ganador") {
      # Lógica original para Ganador
      pal <- colorFactor(palette = c("blue", "red"), domain = usa_sf$ganador_estatal, na.color = "grey")
      fill_val <- ~pal(ganador_estatal)
      legend_title <- "Ganador 2020"
      legend_vals <- ~ganador_estatal
      
    } else if(input$map_var == "educacion") {
      # Lógica para Educación
      pal <- colorNumeric("plasma", domain = usa_sf$avg_bachelors, na.color = "grey")
      fill_val <- ~pal(avg_bachelors)
      legend_title <- "% Licenciatura"
      legend_vals <- ~avg_bachelors
      
    } else { 
      # Lógica para Ingreso
      pal <- colorNumeric("Greens", domain = usa_sf$avg_income, na.color = "grey")
      fill_val <- ~pal(avg_income)
      legend_title <- "Ingreso Promedio ($)"
      legend_vals <- ~avg_income
    }
    
    # Renderizado Leaflet
    leaflet(data = usa_sf) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -96, lat = 37.8, zoom = 3) %>%
      addPolygons(
        fillColor = fill_val,
        weight = 1,
        opacity = 1,
        color = "white",
        dashArray = "3",
        fillOpacity = 0.7,
        highlight = highlightOptions(
          weight = 3,
          color = "#666",
          dashArray = "",
          fillOpacity = 0.7,
          bringToFront = TRUE
        ),
        layerId = ~name,
        # Etiqueta (Tooltip) completa con toda la info
        label = ~lapply(paste0(
          "<strong>", name, "</strong><br>",
          "Ganador: ", ganador_estatal, "<br>",
          "Ingreso: $", comma(round(avg_income)), "<br>",
          "Educación: ", round(avg_bachelors, 1), "%"
        ), htmltools::HTML)
      ) %>%
      addLegend("bottomright", pal = pal, values = legend_vals,
                title = legend_title, opacity = 1)
  })
  
  # --- 2. Lógica Interactiva (Mapa -> Gráfica) ---
  estado_seleccionado <- reactive({
    click <- input$mapa_shape_click
    if(is.null(click)) return(NULL)
    return(click$id)
  })
  
  output$grafica_dispersion <- renderPlot({
    estado <- estado_seleccionado()
    
    if (is.null(estado)) {
      data_plot <- df
      titulo_dinamico <- "Todos los Estados (Haz clic en el mapa para filtrar)"
      alfa <- 0.1
    } else {
      data_plot <- df %>% filter(state == estado)
      titulo_dinamico <- paste("Detalle de Condados en:", estado)
      alfa <- 0.6
    }
    
    ggplot(data_plot, aes(x = Bachelors.Degree, y = X2020.Republican.vote..)) +
      geom_point(aes(color = ganador_2020, size = Total.Population), alpha = alfa) +
      geom_smooth(method = "lm", color = "black", se = FALSE, linetype = "dashed") +
      scale_color_manual(values = c("Demócrata" = "blue", "Republicano" = "red")) +
      scale_x_continuous(labels = percent_format(scale = 1)) +
      labs(
        title = titulo_dinamico,
        subtitle = "Cada punto representa un condado",
        x = "Población con Título Universitario (%)",
        y = "Voto Republicano (%)",
        color = "Ganador",
        size = "Población"
      ) +
      theme_minimal() +
      theme(legend.position = "bottom")
  })
  
  # --- 3. GRÁFICAS PARA LA PESTAÑA "HISTORIAS" ---
  
  # A. Gráfico de Barras (Educación por Estado)
  output$plot_barras_educacion <- renderPlot({
    # Ordenamos los datos para que se vea la tendencia
    datos_ordenados <- datos_estado %>%
      mutate(state = fct_reorder(state, avg_bachelors))
    
    ggplot(datos_ordenados, aes(y = state, x = avg_bachelors, fill = ganador_estatal)) +
      geom_col() +
      geom_text(aes(label = paste0(round(avg_bachelors), "%")), hjust = -0.2, size = 3) +
      scale_fill_manual(values = c("Demócrata" = "#2196F3", "Republicano" = "#F44336")) +
      scale_x_continuous(limits = c(0, 65)) + # Espacio para etiquetas
      labs(y = "", x = "% Licenciatura", fill = "Ganador Estado") +
      theme_minimal()
  })
  
  # B. Boxplot (Densidad)
  output$plot_densidad <- renderPlot({
    ggplot(df, aes(x = ganador_2020, y = Density.per.square.km, fill = ganador_2020)) +
      geom_boxplot(alpha = 0.7) +
      scale_y_log10(labels = comma) + # Escala logarítmica clave para densidad
      scale_fill_manual(values = c("Demócrata" = "blue", "Republicano" = "red")) +
      labs(x = "Partido Ganador del Condado", y = "Densidad (hab/km², escala log)") +
      theme_minimal() + theme(legend.position = "none")
  })
  
  # C. Burbujas (Ingreso vs Voto)
  output$plot_burbujas <- renderPlot({
    ggplot(df, aes(x = Median.income..dollars., y = X2020.Republican.vote..)) +
      geom_point(aes(size = Total.Population, color = ganador_2020), alpha = 0.5) +
      scale_x_continuous(labels = dollar) +
      scale_size_continuous(range = c(1, 10), labels = comma) +
      scale_color_manual(values = c("Demócrata" = "blue", "Republicano" = "red")) +
      labs(x = "Ingreso Mediano ($)", y = "Voto Republicano (%)", size = "Población") +
      theme_minimal() + theme(legend.position = "bottom")
  })
  
  # --- 4. Renderizado de la Tabla ---
  output$tabla_datos <- renderDT({
    df_tabla <- df %>%
      select(
        Estado = state,
        Condado = county,
        `Ingreso Mediano` = Median.income..dollars.,
        `% Licenciatura` = Bachelors.Degree,
        `% Voto Rep` = X2020.Republican.vote..,
        `% Voto Dem` = X2020.Democrat.vote..,
        Población = Total.Population,
        Ganador = ganador_2020
      )
    
    datatable(
      df_tabla,
      filter = 'top',
      extensions = 'Buttons',
      options = list(
        pageLength = 10,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel'),
        autoWidth = TRUE,
        scrollX = TRUE
      ),
      rownames = FALSE
    ) %>%
      formatCurrency('Ingreso Mediano') %>%
      formatRound(c('% Licenciatura', '% Voto Rep', '% Voto Dem'), digits = 1)
  })
}

# Ejecutar la aplicación
shinyApp(ui, server)
