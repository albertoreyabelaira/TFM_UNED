## Sección 2.1.1
## Calculo de medidas de dispersión
x <- c(1, 2, 2, 2, 3, 4, 5, 6, 6, 8, 10, 59, 61)

media <- mean(x)
mediana <- median(x)
moda <- as.numeric(names(which.max(table(x))))
desv_tip <- sd(x)
var <- var(x)
cv <- sd(x) / abs(media)

media; mediana; moda; desv_tip; var; cv
