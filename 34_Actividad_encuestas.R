## Actividad 3.4
## Sesgo en las encuestas

library(dplyr)
library(ggplot2)

datos_alumnado <- read.csv("37_Datos_alumnado.csv", stringsAsFactors = FALSE)

# Cálculo de porcentajes por clase
porcentaje_clase <- datos_alumnado %>%
  group_by(Clase) %>%
  summarise(Deportistas = sum(Deporte),
            Total = n(),
            Porcentaje = round(100 * Deportistas / Total, 1))

print(porcentaje_clase, n = 84)

# Función para calcular % de deportistas en una muestra
calcular_porcentaje <- function(df, indices) {
  muestra <- df[indices, ]
  return(round(mean(muestra$Deporte) * 100, 1))
}

# 4. Muestreos

# A: Aleatorio total
set.seed(123)
indices_A <- sample(1:nrow(datos_alumnado), 50)

# B: Solo bachillerato
clases_bach <- datos_alumnado$ID[481:840]
indices_B <- sample(clases_bach, 50)

# C: Solo ESO
clases_eso <- datos_alumnado$ID[1:480]
indices_C <- sample(clases_eso, 50)

# D: Solo alumnos de "1BC"
clase <- which(datos_alumnado$Clase == "1BC")
indices_D <- clase

# E: Clases "1BC", "1BD", "1BE")
amigos <- which(datos_alumnado$Clase %in% c("1BC", "1BD", "1BE"))
indices_E <- sample(amigos, 50, replace = FALSE)

# F: Solo clase A de cada nivel (1A, 2A, 3A, 4A, 1BA, 2BA)
clases_A <- which(datos_alumnado$Clase %in% c("1A", "2A", "3A", "4A", "1BA", "2BA"))
indices_F <- sample(clases_A, 50, replace = FALSE)

# Calcular porcentajes para cada muestreo
cat("Porcentajes de deportistas en cada muestreo:\n")
cat("A (aleatorio total):", calcular_porcentaje(datos_alumnado, indices_A), "%\n")
cat("B (solo Bachillerato):", calcular_porcentaje(datos_alumnado, indices_B), "%\n")
cat("C (solo ESO):", calcular_porcentaje(datos_alumnado, indices_C), "%\n")
cat("D (una clase - 1BC):", calcular_porcentaje(datos_alumnado, indices_D), "%\n")
cat("E (amigos - 1BC,1BD,1BE):", calcular_porcentaje(datos_alumnado, indices_E), "%\n")
cat("F (clases A):", calcular_porcentaje(datos_alumnado, indices_F), "%\n")

# Valor real fijo para toda la población
real_global <- round(mean(porcentaje_clase$Porcentaje), 1)

# Función para calcular % deportistas en un subconjunto
porcentaje_real_subconjunto <- function(df) {
  round(mean(df$Deporte) * 100, 1)
}

# Subconjuntos poblacionales
pob_A <- datos_alumnado
pob_B <- datos_alumnado %>% filter(ID %in% 481:840)
pob_C <- datos_alumnado %>% filter(ID %in% 1:480)
pob_D <- datos_alumnado %>% filter(Clase == "1BC")
pob_E <- datos_alumnado %>% filter(Clase %in% c("1BC", "1BD", "1BE"))
pob_F <- datos_alumnado %>% filter(Clase %in% c("1A", "2A", "3A", "4A", "1BA", "2BA"))

# Crear el dataframe de resultados
resultados <- data.frame(
  Metodo = c("A: Aleatorio total",
             "B: Solo Bachillerato",
             "C: Solo ESO",
             "D: Una clase (1BC)",
             "E: Amigos (1BC,1BD,1BE)",
             "F: Clases A (1A,2A,...)"),
  Estimado = c(
    calcular_porcentaje(datos_alumnado, indices_A),
    calcular_porcentaje(datos_alumnado, indices_B),
    calcular_porcentaje(datos_alumnado, indices_C),
    calcular_porcentaje(datos_alumnado, indices_D),
    calcular_porcentaje(datos_alumnado, indices_E),
    calcular_porcentaje(datos_alumnado, indices_F)
  ),
  Real_poblacional = c(
    porcentaje_real_subconjunto(pob_A),
    porcentaje_real_subconjunto(pob_B),
    porcentaje_real_subconjunto(pob_C),
    porcentaje_real_subconjunto(pob_D),
    porcentaje_real_subconjunto(pob_E),
    porcentaje_real_subconjunto(pob_F)
  )
)

# Añadir columnas calculadas al data frame
resultados$Real <- rep(real_global, nrow(resultados))
resultados$Real_poblacional <- resultados$Real_poblacional
resultados$Diferencia <- round(resultados$Estimado - resultados$Real, 1)


# Clasificación del sesgo según umbral
umbral_sesgo <- 5
resultados$Sesgo <- ifelse(abs(resultados$Diferencia) > umbral_sesgo, "Sí", "No")

# Mostrar resultados
print(resultados)


# Actividad de ampliación: Repetición de muestreo en la ESO

set.seed(2025)
n_muestra <- 50
reps <- c(1, 10, 25, 50, 100)

# Filtrar alumnado de ESO (IDs del 1 al 480)
clases_eso <- datos_alumnado$ID[1:480]
df_eso <- datos_alumnado[datos_alumnado$ID %in% clases_eso, ]

# Calcular proporción poblacional real en ESO
pob_eso <- df_eso 
valor_real_eso <- mean(pob_eso$Deporte) * 100

# Función para estimar media de proporciones en múltiples repeticiones
simular_repeticiones <- function(df, n, repeticiones, valor_real) {
  resultados <- data.frame(Repeticiones = integer(),
                           Estimado = numeric(),
                           Poblacional = numeric(),
                           Diferencia = numeric())
  
  for (r in repeticiones) {
    muestras <- replicate(r, {
      indices <- sample(1:nrow(df), n, replace = FALSE)
      mean(df$Deporte[indices]) * 100
    })
    media_estimada <- round(mean(muestras), 1)
    diferencia <- round(media_estimada - valor_real, 1)
    
    resultados <- rbind(resultados, data.frame(
      Repeticiones = r,
      Estimado = media_estimada,
      Poblacional = valor_real,
      Diferencia = diferencia
    ))
  }
  return(resultados)
}

# Ejecutar simulación para ESO
resultados_simulacion_ESO <- simular_repeticiones(df_eso, n_muestra, reps, valor_real_eso)

print(resultados_simulacion_ESO)

ggplot(resultados_simulacion_ESO, aes(x = Repeticiones, y = Estimado)) +
  geom_line() +
  geom_point(size = 2.5) +
  geom_text(aes(label = paste0(Estimado, "%\n(", Repeticiones, " repeticiones",")")),
            vjust = -0.8, size = 3.5) +
  geom_hline(yintercept = valor_real_eso,
             linetype = "dashed", color = "red") +
  labs(title = "Estimación de proporción de deportistas en la ESO",
       subtitle = "Convergencia de la media muestral",
       y = "Proporción estimada (%)", x = "N.º de repeticiones") +
  theme_minimal()
