## Actividad 3.2
## Corrlaciones espurias

library(ggplot2)
library(ggrepel)

paises <- c("Suiza", "Suecia", "Dinamarca", "Austria", "Noruega", "Reino Unido", "Irlanda",
            "Alemania", "Países Bajos", "Bélgica", "Brasil", "China", "Francia", "FInlandia", "Canadá", "EEUU",
            "Italia", "España", "Grecia", "Portugal", "Japón", "Australia", "Polonia")

chocolate <- c(11.9, 6.4, 8.5, 8.5, 9.3, 10.0, 8.6, 11.0, 5.0, 5.1, 2.9, 0.9, 6.6, 7.2,
               4.5, 5.5, 3.8, 3.7, 2.8, 2.1, 1.8, 5.2, 4.1)

nobel <- c(32, 32, 14, 23, 21, 18, 11, 14, 11, 8, 0, 0, 10, 7, 6,
           11, 4, 2, 2, 1, 1, 5, 4)

datos <- data.frame(País = paises,
                    Chocolate = chocolate,
                    Nobel = nobel)

ggplot(datos, aes(x = Chocolate, y = Nobel)) +
  geom_point(size = 3.5, color = "chocolate") +
  geom_smooth(method = "lm", se = FALSE, color = "black", linewidth = 1) +
  geom_text_repel(aes(label = País), size = 3.2, max.overlaps = 100) +
  labs(
    title = "Consumo de chocolate y premios Nobel por país",,
    x = "Consumo de chocolate (kg per cápita)",
    y = "Premios Nobel por 10 millones de habitantes"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    panel.grid.major = element_line(color = "gray90"),
    panel.grid.minor = element_blank()
  )
