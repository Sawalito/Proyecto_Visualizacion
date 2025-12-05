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

#Saul Ubaldo Rojas Vazquez 

# Procesamiento 


file_path <- "Data/US_Election_dataset_v1.csv" #Aquí va la ruta del csv 


if(file.exists(file_path)){
  df <- read.csv(file_path, stringsAsFactors = FALSE)
  
  columnas_a_convertir <- names(df)[4:ncol(df)]
  for (col in columnas_a_convertir) {
    if (is.character(df[[col]])) {
      df[[col]] <- gsub(",", "", df[[col]])
      df[[col]] <- gsub("%", "", df[[col]])
      df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
    }
  }
  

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
  
}


datos_estado <- df %>%
  group_by(state) %>%
  summarise(
    avg_income = mean(Median.income..dollars., na.rm=TRUE),
    avg_bachelors = mean(Bachelors.Degree, na.rm=TRUE),
    ganador_estatal = ifelse(sum(X2020.Republican.vote.raw,na.rm=TRUE) > sum(X2020.Democrat.vote.raw,na.rm = TRUE), "Republicano", "Demócrata")
  )

usa_sf <- ne_states(country = "united states of america", returnclass = "sf") %>%
  select(name, geometry) %>%
  left_join(datos_estado, by = c("name" = "state"))

# UI

ui <- dashboardPage(
  skin = "blue", # Puedes cambiar el color: "blue", "black", "purple", "green", "red", "yellow"
  
  dashboardHeader(title = "Elecciones USA 2020"),
  
  dashboardSidebar(
    sidebarMenu(
      # Definimos las pestañas del menú lateral
      menuItem("Análisis Electoral", tabName = "dashboard", icon = icon("map")),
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
                  "Haz clic en un estado para filtrar la gráfica inferior.",
                  leafletOutput("mapa", height = 400)
                )
              ),
              fluidRow(
                # Caja para la Gráfica
                box(
                  title = "Relación Educación vs Voto Republicano", 
                  status = "info", 
                  solidHeader = TRUE,
                  width = 12,
                  plotOutput("grafica_dispersion", height = 350)
                )
              )
      ),
      
      # --- Pestaña 2: Datos (Tabla) ---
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


# Server

server <- function(input, output) {
  
  # 1. Mapa
  output$mapa <- renderLeaflet({
    pal <- colorFactor(palette = c("blue", "red"), domain = usa_sf$ganador_estatal)
    
    leaflet(data = usa_sf) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      setView(lng = -96, lat = 37.8, zoom = 3) %>% # Zoom ajustado para ver todo el mapa
      addPolygons(
        fillColor = ~pal(ganador_estatal),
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
        label = ~paste0(name, ": Ganador ", ganador_estatal),
        popup = ~paste0("<strong>Estado:</strong> ", name, "<br>",
                        "<strong>Ingreso Promedio:</strong> $", round(avg_income, 2), "<br>",
                        "<strong>% Licenciatura:</strong> ", round(avg_bachelors, 1), "%")
      ) %>%
      addLegend("bottomright", pal = pal, values = ~ganador_estatal,
                title = "Ganador 2020",
                opacity = 1)
  })
  
  # 2. Interactivo
  
  estado_seleccionado <- reactive({
    click <- input$mapa_shape_click
    if(is.null(click)) return(NULL) 
    return(click$id)
  })
  
  # Renderizado de la Gráfica
  output$grafica_dispersion <- renderPlot({
    estado <- estado_seleccionado()
    
    # Filtro dinámico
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
  
  # 3. Renderizado de la Tabla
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
      options = list(
        pageLength = 10,
        dom = 'rtip',
        autoWidth = TRUE,
        scrollX = TRUE 
      ),
      rownames = FALSE
    ) %>%
      formatCurrency('Ingreso Mediano') %>%
      formatRound(c('% Licenciatura', '% Voto Rep', '% Voto Dem'), digits = 1)
  })
}


shinyApp(ui, server)
