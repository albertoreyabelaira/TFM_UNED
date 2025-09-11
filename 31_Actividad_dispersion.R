## Actividad 3.1
## Medidas de centralización y dispersión

library(ggplot2)
library(dplyr)
library(gridExtra)
library(dplyr)

## Notas

conjunto_A <- c(7.5, 7.4, 7.6, 7.5, 7.2, 7.3, 7.8, 7.6, 7.7, 7.5,
                6.9, 7.0, 7.1, 8.0, 8.1, 6.8, 6.7, 7.5, 7.4, 7.3,
                8.3, 7.9, 7.2, 7.0, 8.2, 7.6, 6.5, 6.6, 8.0, 8.4)

conjunto_B <- c(5.9, 9.1, 6.7, 8.3, 6.1, 9.0, 7.5, 5.8, 8.6, 6.3,
                7.0, 9.4, 5.6, 8.5, 6.2, 7.3, 6.4, 8.0, 7.6, 9.3,
                5.7, 7.1, 7.8, 8.2, 6.5, 9.5, 6.9, 7.4, 8.7, 7.2)

conjunto_C <- c(5.0, 9.9, 5.2, 9.8, 5.1, 9.6, 7.5, 9.7, 5.3, 9.5,
                6.0, 8.8, 6.1, 8.9, 5.4, 8.7, 6.2, 8.6, 5.5, 8.5,
                6.3, 8.4, 6.4, 8.3, 6.5, 8.2, 6.6, 8.1, 6.7, 8.0)

df <- data.frame(
  nota = c(conjunto_A, conjunto_B, conjunto_C),
  grupo = factor(rep(c("A", "B", "C"), each = 30))
)

df %>%
  group_by(grupo) %>%
  summarise(
    Media = round(mean(nota), 2),
    Mediana = round(median(nota), 2),
    Rango = round(max(nota) - min(nota), 2),
    IQR = round(IQR(nota), 2),
    Varianza = round(var(nota), 2),
    `Desv. típica` = round(sd(nota), 2),
    CV = round(100 * sd(nota) / mean(nota), 2)
  )

p <- ggplot(df, aes(x = grupo, y = nota, fill = grupo)) +
  geom_boxplot(width = 0.6) +
  labs(title = "Comparación de la dispersión en los tres grupos",
       x = "Grupo",
       y = "Nota del examen") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")

print(p)

## Salarios
salarios <- c(
  rep(3239,   round(0.192 * 1000)),
  rep(11549,  round(0.177 * 1000)),
  rep(18718,  round(0.231 * 1000)),
  rep(26101,  round(0.143 * 1000)),
  rep(33858,  round(0.085 * 1000)),
  rep(41256,  round(0.064 * 1000)),
  rep(48769,  round(0.038 * 1000)),
  rep(56388,  round(0.021 * 1000)),
  rep(64037,  round(0.014 * 1000)),
  rep(71586,  round(0.010 * 1000)),
  rep(89452,  round(0.019 * 1000)),
  rep(128465, round(0.004 * 1000)),
  rep(280847, round(0.003 * 1000))
)

datos_salario <- data.frame(
  valor = salarios,
  grupo = "Salarial (real)"
)

media <- mean(salarios)
mediana <- median(salarios)

iqr_val <- IQR(salarios)
Q3 <- quantile(salarios, 0.75)
label_y <- Q3 + 0.05 * (max(salarios) - min(salarios))

p1 <- ggplot(datos_salario, aes(x = grupo, y = valor, fill = grupo)) +
  geom_boxplot(width = 0.5, color = "black", fill = "#f8766d") +
  geom_text(aes(x = grupo, y = label_y, label = paste0("IQR = ", round(iqr_val))),
            inherit.aes = FALSE, size = 4) +
  labs(title = "Diagrama de caja del conjunto salarial simulado (n = 1000)",
       x = NULL, y = "Salario anual (€)") +
  theme_minimal() +
  theme(legend.position = "none")

tramos <- data.frame(
  tramo = c("0–0.5", "0.5–1", "1–1.5", "1.5–2", "2–2.5", "2.5–3", "3–3.5",
            "3.5–4", "4–4.5", "4.5–5", "5–7.5", "7.5–10", "10+"),
  salario = c(3239, 11549, 18718, 26101, 33858, 41256, 48769,
              56388, 64037, 71586, 89452, 128465, 280847),
  frecuencia = c(0.192, 0.177, 0.231, 0.143, 0.085, 0.064, 0.038,
                 0.021, 0.014, 0.010, 0.019, 0.004, 0.003)
)

tramos$porcentaje <- tramos$frecuencia * 100

tramos$tramo <- factor(tramos$tramo, 
                       levels = c("0–0.5", "0.5–1", "1–1.5", "1.5–2",
                                  "2–2.5", "2.5–3", "3–3.5", "3.5–4", 
                                  "4–4.5", "4.5–5", "5–7.5", "7.5–10", "10+"))

media_idx <- which.min(abs(tramos$salario - media))
mediana_idx <- which.min(abs(tramos$salario - mediana))

p2 <- ggplot(tramos, aes(x = tramo, y = porcentaje)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  geom_vline(xintercept = media_idx, color = "red", linetype = "dashed", linewidth = 0.8) +
  geom_vline(xintercept = mediana_idx, color = "darkgreen", linetype = "dashed", linewidth = 0.8) +
  annotate("text", x = media_idx + 0.3, y = max(tramos$porcentaje)-3.5,
           label = "Media ≈ 23.600€", color = "red", angle = 90, vjust = -0.5) +
  annotate("text", x = mediana_idx - 0.3, y = max(tramos$porcentaje)-3.5,
           label = "Mediana ≈ 18.718€", color = "darkgreen", angle = 90, vjust = 1.5) +
  labs(title = "Distribución salarial por tramos",
       x = "Tramos salariales (SMI)", y = "Porcentaje (%)") +
  theme_minimal(base_size = 12) +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

p1; p2

resultados <- data.frame(
  Media = round(mean(salarios), 2),
  Mediana = round(median(salarios), 2),
  Rango = round(max(salarios) - min(salarios), 2),
  IQR = round(IQR(salarios), 2),
  Sd = round(sd(salarios), 2),
  CV = round(100 * sd(salarios) / mean(salarios), 2)
)

print(resultados)
