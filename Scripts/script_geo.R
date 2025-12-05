#Visualizaciones georeferenciadas 

library(dplyr)             
library(readr)             
library(sf)                
library(rnaturalearth)     
library(rnaturalearthdata) 
library(ggplot2)

str(df)
unique(ganadores_por_estado$state)
unique(df$state)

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
    
    # Si no coincide, deja el nombre original
    TRUE ~ state
  )
)


ganadores_por_estado <- df %>%
  group_by(state) %>%
  # Sumar los votos brutos de todos los condados de ese estado
  summarise(
    total_votos_dem = sum(X2020.Democrat.vote.raw, na.rm = TRUE),
    total_votos_rep = sum(X2020.Republican.vote.raw, na.rm = TRUE)
  ) %>%
  
  # Ahora sí, determinar el GANADOR DEL ESTADO
  mutate(
    ganador_estatal = ifelse(total_votos_rep > total_votos_dem, 
                             "Republican", 
                             "Democrat")
  )

geoMapa <- st_read("Data/us-states.json")


mapa_final_geojson <- left_join(
  geoMapa,             # Tu mapa leído del GeoJSON
  ganadores_por_estado,   # Tus datos del CSV
  # ¡La parte CRÍTICA!
  # Debes encontrar las columnas que coinciden
  by = c("name" = "state") 
) %>%
  filter(!is.na(ganador_estatal))


# Visualización de estados y ganadores
ggplot(data = mapa_final_geojson) +
  geom_sf(aes(fill = ganador_estatal), color = "white", linewidth = 0.1) +
  
  scale_fill_manual(
    values = c("Democrat" = "blue", "Republican" = "red")# Importante: muestra en gris si algún estado falló
  ) +
  
  labs(
    title = "Resultados Electorales",
    fill = "Partido Ganador"
  ) +
  
  # (RECOMENDADO) Añadir proyección y tema limpio
  coord_sf(crs = st_crs(102003), datum = NA) + # Proyección Albers USA
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold"),
    legend.position = "bottom"
  )



# --- CALCULAR EL NIVEL EDUCATIVO POR ESTADO (AGREGACIÓN PONDERADA) ---

# Este es el paso clave.
educacion_por_estado <- df %>%
  mutate(
    # A. Asegurar que los datos sean numéricos
    #    (parse_number es seguro si hay comas o símbolos '%')
    grad_pct = parse_number(as.character(Graduate.or.professional.degree)),
    total_pop = parse_number(as.character(Total.Population)),
    
    # B. Calcular el NÚMERO ABSOLUTO de graduados por CONDADO
    #    (El % está como 12.8, así que dividimos por 100)
    num_graduados_condado = (grad_pct / 100) * total_pop
  ) %>%
  
  # C. Agrupar por estado
  group_by(state) %>%
  
  # D. Sumar los números absolutos (NO los porcentajes)
  summarise(
    total_graduados_estado = sum(num_graduados_condado, na.rm = TRUE),
    total_poblacion_estado = sum(total_pop, na.rm = TRUE)
  ) %>%
  
  # E. Calcular el PORCENTAJE final a nivel ESTADO
  mutate(
    pct_graduados_estado = (total_graduados_estado / total_poblacion_estado) * 100
  ) 


# --- 5. UNIR MAPA Y DATOS ---
mapa_final_educacion <- left_join(
  geoMapa,                 
  educacion_por_estado,    
  by = c("name" = "state") 
) %>%
  filter(!is.na(pct_graduados_estado)) 


ggplot(data = mapa_final_educacion) +
  
  geom_sf(aes(fill = pct_graduados_estado), color = "white", linewidth = 0.1) +
  
  scale_fill_viridis_c(
    option = "plasma", 
    labels = function(x) { paste0(round(x, 0), "%") },
    name = "Porcentaje de \nGraduados"
  ) +
  
  labs(
    title = "Porcentaje de Población con Grado Profesional o Superior",
    subtitle = "Datos agregados por estado (promedio ponderado de condados)"
  ) +
  
  coord_sf(crs = st_crs(102003), datum = NA) + 
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 16),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm") # Hacer la barra de leyenda más ancha
  )


# Ocupacion por estado porcentaje 

ocupacion_por_estado <- df %>%
  mutate(
    # A. Asegurar que los datos sean numéricos
    ocup_pct = parse_number(as.character(
      `Percentage.engaged.in.Management..business..science..and.arts.occupations`
    )),
    total_pop = parse_number(as.character(
      `Total.Population`
    )),
    
    # B. Calcular el NÚMERO ABSOLUTO de personas en esa ocupación por CONDADO
    num_ocupados_condado = (ocup_pct / 100) * total_pop
  ) %>%
  
  # C. Agrupar por estado
  group_by(state) %>%
  
  # D. Sumar los números absolutos
  summarise(
    total_ocupados_estado = sum(num_ocupados_condado, na.rm = TRUE),
    total_poblacion_estado = sum(total_pop, na.rm = TRUE)
  ) %>%
  
  # E. Calcular el PORCENTAJE final a nivel ESTADO
  mutate(
    pct_ocupados_estado = (total_ocupados_estado / total_poblacion_estado) * 100
  )


mapa_final_ocupacion <- left_join(
  geoMapa,                 
  ocupacion_por_estado,    
  by = c("name" = "state") 
) %>%
  filter(!is.na(pct_ocupados_estado))


ggplot(data = mapa_final_ocupacion) +
  
  # Mapeamos 'fill' a la columna numérica continua
  geom_sf(aes(fill = pct_ocupados_estado), color = "white", linewidth = 0.1) +
  
  scale_fill_distiller(
    palette = "YlGnBu", 
    direction = 1, 
    name = "Porcentaje",
    labels = function(x) { paste0(round(x, 0), "%") }
  ) +
  
  labs(
    title = "Población en Ocupaciones de 'Management, Business,
    Science & Arts'",
    subtitle = "Datos agregados por estado (promedio ponderado)"
  ) +
  
  coord_sf(crs = st_crs(102003), datum = NA) + 
  theme_void() +
  theme(
    plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 10),
    legend.position = "bottom",
    legend.key.width = unit(1.5, "cm") # Barra de leyenda más ancha
  )


countys <- st_read("Data/counties.geojson")

names(countys)

countys$NAME

df$county


df <- df %>% mutate(
  county = str_remove(county," County")
)


