getwd()
setwd("C:/Users/rojas/OneDrive/Documentos/Proyecto_Viz")

df <- read.csv("Data/US_Election_dataset_v1.csv")

head(df)
str(df)

library(ggplot2)
library(dplyr)
library(stringr)
library(tidyr)



# Asumiendo que tu data.frame se llama 'df'
# Por ejemplo: df <- read.csv("tu_archivo.csv", stringsAsFactors = FALSE)

# 1. Identificar las columnas a convertir
# Seleccionamos los nombres de las columnas desde la 4ta hasta la última.
columnas_a_convertir <- names(df)[4:ncol(df)]

# 2. Iterar sobre las columnas seleccionadas para limpiarlas y convertirlas
for (col in columnas_a_convertir) {
  
  # Solo procesamos columnas que son de tipo 'character'
  if (is.character(df[[col]])) {
    
    # Imprimir la columna que se está procesando
    cat("Procesando la columna:", col, "\n")
    
    # a) Eliminar la coma de los números
    df[[col]] <- gsub(",", "", df[[col]])
    
    # b) Eliminar el símbolo de porcentaje
    df[[col]] <- gsub("%", "", df[[col]])
    
    # c) Convertir la columna a tipo numérico
    # suppressWarnings() se usa para evitar mensajes si hay valores NA
    df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  }
}

# 3. Verificar la nueva estructura del data.frame
cat("\n--- Estructura del data.frame después de la conversión ---\n")
str(df)

# 4. Mostrar las primeras filas del data.frame modificado
cat("\n--- Vista previa de los datos convertidos ---\n")
print(head(df))


# Cargar la librería dplyr
library(dplyr)

# Asumiendo que tu dataframe se llama 'df'
df <- df %>%
  mutate(ganador_2020 = ifelse(X2020.Republican.vote.. > X2020.Democrat.vote.., "Republicano", "Demócrata"))
# EDA

# Histograma del ingreso mediano
ggplot(df, aes(x = Median.income..dollars.)) +
  geom_histogram(bins = 50, fill = "skyblue", color = "white") +
  scale_x_continuous(labels = scales::dollar) + # Formato de dólar en el eje X
  labs(
    title = "Distribución del Ingreso Mediano por Condado",
    x = "Ingreso Mediano ($)",
    y = "Frecuencia (Nº de Condados)"
  )



# Gráfico de dispersión: Nivel educativo vs. Voto Republicano
ggplot(df, aes(x = Bachelors.Degree, y = X2020.Republican.vote..)) +
  geom_point(alpha = 0.4, color = "darkred") +
  geom_smooth(method = "lm", color = "black", se = FALSE) + # Línea de tendencia
  scale_x_continuous() +
  labs(
    title = "Gráfica 1. Encuesta sobre la Comunidad Estadounidense (ACS):educación y el voto,2020.",
    x = "Población con Título Universitario (%)",
    y = "Voto Republicano (%)",
    caption = "Elaboración propia con datos de la ACS(2022), Kaggle"
  )+
  theme_minimal()



# Gráfico de burbujas: Ingreso, Voto, Población y Ganador
ggplot(df, aes(x = Median.income..dollars., y = X2020.Republican.vote..)) +
  geom_point(aes(size = Total.Population, color = ganador_2020), alpha = 0.6) +
  scale_x_continuous(labels = scales::dollar) +
  scale_size_continuous(range = c(1, 15), labels = scales::comma) + # Ajusta el rango de tamaño de las burbujas
  scale_color_manual(values = c("Demócrata" = "blue", "Republicano" = "red")) +
  labs(
    title = "Ingreso, Voto y Población por Condado",
    x = "Ingreso Mediano ($)",
    y = "Voto Republicano (%)",
    size = "Población Total",
    color = "Ganador 2020"
  )


# Boxplot: Densidad de población por partido ganador
ggplot(df, aes(x = ganador_2020, y = Density.per.square.km, fill = ganador_2020)) +
  geom_boxplot(alpha = 0.8) +
  scale_y_log10() + # Usamos escala logarítmica porque la densidad varía muchísimo
  labs(
    title = "La Brecha Urbano-Rural en la Política",
    subtitle = "Densidad de población de los condados según el partido ganador en 2020",
    x = "Partido Ganador",
    y = "Densidad Poblacional (hab/km², escala logarítmica)"
  ) +
  scale_fill_manual(values = c("Demócrata" = "blue", "Republicano" = "red")) +
  theme(legend.position = "none")



#Para los estados

# 1. Cargar las librerías necesarias (añadimos forcats)
library(dplyr)
library(ggplot2)
library(tidyr)
library(forcats) # Librería para manejar 'factores' (como nuestra columna 'state')

# 2. Agrupar por estado y calcular los porcentajes (sin cambios aquí)
votos_por_estado <- df %>%
  group_by(state) %>%
  summarise(
    total_dem = sum(X2020.Democrat.vote.raw, na.rm = TRUE),
    total_rep = sum(X2020.Republican.vote.raw, na.rm = TRUE)
  ) %>%
  mutate(
    total_votos = total_dem + total_rep,
    pct_dem = total_dem / total_votos,
    pct_rep = total_rep / total_votos
  )

# 3. Ordenar los estados (¡AQUÍ ESTÁ LA CORRECCIÓN!)
# Convertimos la columna 'state' en un factor ordenado según el 'pct_rep'
votos_por_estado_ordenado <- votos_por_estado %>%
  mutate(
    state = fct_reorder(state, pct_rep) # Ordena 'state' usando 'pct_rep' como guía
  )

# 4. Reorganizar los datos a formato "largo"
votos_long <- votos_por_estado_ordenado %>%
  pivot_longer(
    cols = c("pct_dem", "pct_rep"),
    names_to = "partido",
    values_to = "porcentaje"
  )

# 5. Crear el gráfico (con el 'aes' simplificado)
ggplot(votos_long, aes(x = state, y = porcentaje, fill = partido)) + # Ya no se necesita reorder() aquí
  geom_col(position = "stack") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    name = "Partido",
    values = c("pct_dem" = "blue", "pct_rep" = "red"),
    labels = c("Demócrata", "Republicano")
  ) +
  coord_flip() +
  labs(
    title = "Resultado de la Votación por Estado (2020)",
    subtitle = "Estados ordenados por porcentaje de voto Republicano",
    x = "Estado",
    y = "Porcentaje de Votos"
  ) +
  theme_minimal() +
  theme(legend.position = "top")




#Otras gráficas


# 1. Cargar las librerías
library(dplyr)
library(ggplot2)

# 2. Filtrar para quedarnos solo con los condados de mayoría Demócrata
condados_democratas <- df %>%
  filter(ganador_2020 == "Demócrata")

# 3. Crear el gráfico de burbujas
ggplot(condados_democratas, aes(x = Median.income..dollars., y = Bachelors.Degree)) +
  geom_point(
    aes(size = Total.Population, color = X2020.Democrat.vote..), 
    alpha = 0.7 # Añadimos transparencia para ver puntos superpuestos
  ) +
  
  # Escalas y formato para mejorar la legibilidad
  scale_x_continuous(labels = scales::dollar) +
  scale_y_continuous(labels = scales::percent) +
  scale_size_continuous(name = "Población Total", labels = scales::comma) +
  scale_color_gradient(
    name = "Voto Demócrata (%)", 
    low = "lightblue", 
    high = "darkblue"
  ) +
  
  # Títulos y etiquetas
  labs(
    title = "Ingreso vs. Educación en Condados de Mayoría Demócrata",
    subtitle = "El color indica la fuerza del voto y el tamaño la población del condado",
    x = "Ingreso Mediano del Hogar ($)",
    y = "Población con Título Universitario (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")



#Republicanos

# 2. Filtrar para quedarnos solo con los condados de mayoría Republicana
condados_republicanos <- df %>%
  filter(ganador_2020 == "Republicano")

# 3. Crear el gráfico de burbujas
ggplot(condados_republicanos, aes(x = Median.income..dollars., y = Bachelors.Degree)) +
  geom_point(
    aes(size = Total.Population, color = X2020.Republican.vote..), 
    alpha = 0.6
  ) +
  
  # Escalas y formato
  scale_x_continuous(labels = scales::dollar) +
  scale_y_continuous(labels = scales::percent) +
  scale_size_continuous(name = "Población Total", labels = scales::comma) +
  scale_color_gradient(
    name = "Voto Republicano (%)", 
    low = "lightpink", 
    high = "darkred" # Gradiente de color rojo
  ) +
  
  # Títulos y etiquetas
  labs(
    title = "Ingreso vs. Educación en Condados de Mayoría Republicana",
    subtitle = "El color indica la fuerza del voto y el tamaño la población del condado",
    x = "Ingreso Mediano del Hogar ($)",
    y = "Población con Título Universitario (%)"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

#otras visualizaciones


# 1. Cargar las librerías necesarias
library(dplyr)
library(ggplot2)

# Asumiendo que tu data.frame completo y limpio se llama 'df'

# 2. Agrupar por estado y calcular los promedios ponderados y el ganador
datos_por_estado <- df %>%
  group_by(state) %>%
  summarise(
    # Promedio ponderado de % con Licenciatura, usando la población como peso
    bachelors_promedio = sum(Bachelors.Degree * Total.Population, na.rm = TRUE) / 
      sum(Total.Population, na.rm = TRUE),
    
    # Sumar votos brutos para determinar el ganador del estado
    total_dem = sum(X2020.Democrat.vote.raw, na.rm = TRUE),
    total_rep = sum(X2020.Republican.vote.raw, na.rm = TRUE),
    
    # Determinar el partido ganador en el estado
    ganador_estado = ifelse(total_rep > total_dem, "Republicano", "Demócrata")
  ) %>%
  # Ordenar los estados por su nivel de licenciatura para que el gráfico quede ordenado
  mutate(
    estado_ordenado = reorder(state, bachelors_promedio)
  )

datos_filtrados <- rbind(head(datos_por_estado,5),tail(datos_por_estado,5))
# 3. Crear el gráfico de barras
ggplot(datos_filtrados, aes(y = estado_ordenado, x = bachelors_promedio, fill = ganador_estado)) +
  geom_col() +
  
  # Añadir el valor exacto al final de cada barra
  geom_text(
    aes(label = paste0(round(bachelors_promedio), "%")), 
    hjust = -0.2, 
    size = 2.5 # Tamaño de letra más pequeño para que quepan todos
  ) +
  
  # Definir colores y etiquetas
  scale_fill_manual(
    name = "Partido Ganador (2020)",
    values = c("Demócrata" = "#2196F3", "Republicano" = "#F44336")
  ) +
  scale_x_continuous(
    labels = function(x) paste0(x, "%"),
    limits = c(0, 50) # Ajustar límite para dar espacio al texto
  ) +
  labs(
    title = "Gráfica 1.El porcentaje de población con estudios de licenciatura disminuye en los estados 
    republicanos en EEUU,2020.",
    y = "Estado",
    x = "% de la Población con Licenciatura",
    caption = "Elaboración propia con datos de la ACS (2022) , Kaggle"
  ) +
  
  # Tema y ajuste final
  theme_minimal() +
  theme(legend.position = "top")

# Visualizaciones más 

# 1. Asegurarnos de tener los datos completos (Demócratas y Republicanos)
# Asumiendo que 'df' es tu tabla original con todos los condados

ggplot(df, aes(x = Median.income..dollars., y = Bachelors.Degree)) +
  geom_point(
    aes(size = Total.Population, 
        color = X2020.Republican.vote..), 
    alpha = 0.7
  ) +
  
  # 1. Ajuste del Gradiente 
  scale_color_gradient2(
    name = "% Voto Republicano",
    low = "#2196F3",    
    mid = "#F5F5F5",    
    high = "#F44336",   
    midpoint = 50       
  ) +
  
  # 2. Ajuste del tamaño de los círculos
  scale_size_continuous(
    name = "Población Total", 
    labels = scales::comma,
    range = c(1, 13)    
  ) +
  
  # Formato de ejes
  scale_x_continuous(labels = scales::dollar) +
  scale_y_continuous(labels = scales::percent) +
  
  # Etiquetas
  labs(
    title = "Gráfica 1. Encuesta sobre la Comunidad Estadounidense (ACS): relación entre ingreso, educación, 
    población con título universitario y el voto, por condado,2020.",
    x = "Ingreso Mediano del Hogar ($)",
    y = "Población con Título Universitario (%)",
    caption = "Elaboración propia con datos de la ACS(2022), Kaggle"
  ) +
  
  theme_minimal() +
  # CAMBIO AQUÍ: Al moverla a la derecha ("right"), la barra se vuelve vertical
  theme(legend.position = "right")


