## Actividad 3.5
## Resultados deportivos


laliga <- read.csv("35_Datos_Laliga.csv", sep = ";")
bundesliga <- read.csv("35_Datos_Bundesliga.csv", sep = ";")
premier <- read.csv("35_Datos_Premier.csv", sep = ";")

# Función que calcula las medias para una liga
calcula_medias <- function(df) {
  data.frame(
    Puntos_Casa = mean(df$PUNTOS_C, na.rm = TRUE),
    Puntos_Fuera = mean(df$PUNTOS_F, na.rm = TRUE),
    GF_Casa = mean(df$GF_C, na.rm = TRUE),
    GF_Fuera = mean(df$GF_F, na.rm = TRUE),
    GC_Casa = mean(df$GC_C, na.rm = TRUE),
    GC_Fuera = mean(df$GC_F, na.rm = TRUE)
  )
}

# Aplicar función a cada liga
media_laliga <- calcula_medias(laliga)
media_bundesliga <- calcula_medias(bundesliga)
media_premier <- calcula_medias(premier)

# Unir resultados
tabla_medias <- rbind(
  LaLiga = media_laliga,
  Bundesliga = media_bundesliga,
  Premier = media_premier
)

# Mostrar la tabla resumen
print(round(tabla_medias, 2))
