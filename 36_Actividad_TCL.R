## Actividad 3.6
## Teorema Central del Límite

library(ggplot2)

set.seed(42)

# Simulación de lanzamientos: 25 alumnos x 25 lanzamientos
n_alumnos <- 25
lanzamientos <- matrix(sample(1:6, n_alumnos * 25, replace = TRUE), ncol = 25) +
  matrix(sample(1:6, n_alumnos * 25, replace = TRUE), ncol = 25)

# Un alumno al azar
alumno_idx <- sample(1:n_alumnos, 1)
suma_alumno <- lanzamientos[alumno_idx, ]
df1 <- data.frame(Suma = suma_alumno)

ggplot(df1, aes(x = Suma)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black", boundary = 1.5) +
  ggtitle("Un alumno (25 lanzamientos)") +
  xlab("Suma de los dados") + ylab("Frecuencia") + theme_minimal()

# Un grupo de 5 alumnos al azar
grupo <- sample(1:n_alumnos, 5)
suma_grupo <- as.vector(lanzamientos[grupo, ])
df2 <- data.frame(Suma = suma_grupo)

ggplot(df2, aes(x = Suma)) +
  geom_histogram(binwidth = 1, fill = "lightgreen", color = "black", boundary = 1.5) +
  ggtitle("Grupo de 5 alumnos (125 lanzamientos)") +
  xlab("Suma de los dados") + ylab("Frecuencia") + theme_minimal()

# Toda la clase
suma_total <- as.vector(lanzamientos)
df3 <- data.frame(Suma = suma_total)

media_teorica <- 7
desviacion_teorica <- sqrt(5.83)

ggplot(df3, aes(x = Suma)) +
  geom_histogram(binwidth = 1, fill = "salmon", color = "black", boundary = 1.5) +
  stat_function(
    fun = function(x) dnorm(x, mean = media_teorica, sd = desviacion_teorica) * length(suma_total),
    color = "red", size = 1.2
  ) +
  ggtitle("Toda la clase (625 lanzamientos)\nCurva normal N(7, 5.83)") +
  xlab("Suma de los dados") + ylab("Frecuencia") + theme_minimal()


## Actividad ampliación

set.seed(2025)

# Función auxiliar para simular y graficar
simular_dados <- function(n_lanzamientos) {
  dados <- sample(1:6, n_lanzamientos, replace = TRUE) +
    sample(1:6, n_lanzamientos, replace = TRUE)
  
  media_teorica <- 7
  desviacion_teorica <- sqrt(5.83)
  
  df <- data.frame(Suma = dados)
  ggplot(df, aes(x = Suma)) +
    geom_histogram(
      binwidth = 1, 
      fill = "#FFCC99", color = "white", boundary = 1.5, alpha = 0.8
    ) +
    stat_function(
      fun = function(x) dnorm(x, mean = media_teorica, sd = desviacion_teorica) * n_lanzamientos,
      color = "#E31A1C", size = 1.1, linetype = "dashed"
    ) +
    ggtitle(paste("Simulación de", n_lanzamientos, "lanzamientos de dos dados")) +
    xlab("Suma de los dos dados") +
    ylab("Frecuencia") +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      panel.grid.minor = element_blank()
    )
}

# Gráficos para 1000 y 5000 lanzamientos
grafico_1000 <- simular_dados(1000)
grafico_5000 <- simular_dados(5000)

# Mostrar
grafico_1000
grafico_5000

