## Sección 2.1.2
## Representaciones gráficas

# Diagrama de tallo y hojas
datos_tallo <- c(43, 46, 47, 52, 52, 53)
stem(datos_tallo)

# Histograma
alturas <- c(
  171, 185, 178, 173, 180, 183, 195, 168, 183, 195,
  177, 180, 169, 174, 193, 174, 167, 168, 176, 168,
  195, 172, 179, 178, 183, 170, 178, 181, 190, 180,
  167, 180, 177, 188, 177, 174, 177, 183, 195, 172,
  178, 185, 187, 183, 172, 185, 193, 171, 183, 190
)
hist(alturas,
     breaks = seq(165, 200, 5),   # intervalos de 5 cm como en la imagen
     col = "lightblue",
     border = "grey40",
     main = "Histograma de alturas de alumnos",
     xlab = "Altura (cm)",
     ylab = "Frecuencia"
)

# Diagrama de dispersión
horas <- c(
  7.3, 9.3, 9.4, 6.6, 2.9, 2.5, 1.3, 9.0, 6.2, 1.1,
  9.9, 3.7, 6.1, 3.6, 4.7, 8.2, 8.6, 6.6, 3.8, 3.9,
  3.7, 7.5, 6.4, 6.7, 7.3, 9.5, 2.7, 2.7, 8.7, 3.1
)
nota <- c(
  8.3, 9.1, 9.6, 7.4, 5.2, 5.2, 4.4, 9.4, 6.7, 4.7,
  8.7, 6.3, 6.4, 6.2, 6.0, 9.5, 8.9, 7.8, 5.9, 5.4,
  6.6, 8.2, 7.2, 7.1, 7.9, 10.0, 5.3, 4.8, 8.8, 5.2
)
plot(horas, nota,
     main = "Relación entre horas de estudio y nota en el examen",
     xlab = "Horas de estudio",
     ylab = "Nota (sobre 10)",
     pch = 19, col = "blue", xlim = c(0, 10), ylim = c(4, 10)
)

# Gráfico de sectores
categorias <- c("Fútbol", "Baloncesto", "Balonmano", "Tenis", "Hockey", "Otros", "Ninguno")
valores <- c(47, 27, 18, 14, 12, 22, 10)
porcentajes <- round(valores / sum(valores) * 100)
etiquetas <- paste0(categorias, "\n", porcentajes, "%")
pie(valores,
    labels = etiquetas,
    main = "Deporte practicado por los alumnos",
    col = rainbow(length(valores))
)

# Diagrama de caja
chicas <- c(160, 162, 165, 163, 167, 170, 168, 164, 166, 165,
            155, 172, 168, 166, 164, 163, 159, 161, 165, 167)
chicos <- c(170, 172, 175, 178, 180, 182, 185, 183, 177, 179,
            188, 190, 174, 176, 181, 173, 169, 171, 187, 178)
boxplot(chicas, chicos,
        names = c("Chicas", "Chicos"),
        col = c("lightblue", "pink"),
        main = "Altura de alumnos y alumnas de un insituto",
        ylab = "Altura (cm)",
        xlab = "Grupo"
)
