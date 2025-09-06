## Sección 2.1.4
## Cálculo de medidas y gráficas Cuarteto de Anscombre

data(anscombe)

get_set <- function(i) {
  data.frame(
    x = anscombe[[paste0("x", i)]],
    y = anscombe[[paste0("y", i)]]
  )
}

op <- par(mfrow = c(2, 2), mar = c(4.2, 5, 2, 1)) 
for (i in 1:4) {
  data <- get_set(i)
  mod  <- lm(y ~ x, data = data)
  
  plot(
    data$x, data$y,
    pch = 16, col = "#2C7FB8",
    xlab = "x", ylab = "y",
    main = paste("Conjunto", i),
    xlim = c(2, 20), ylim = c(2, 14),
    yaxt = "n"                          
  )
  axis(2, at = c(2, 4, 6, 8, 10, 12, 14))
  abline(mod, col = "#E69F00", lwd = 2)
}
par(op)

resumen_xy <- function(data) with(data, c(
  media_x = mean(x),
  var_x    = var(x),
  media_y = mean(y),
  var_y    = var(y),
  correl  = cor(x, y)
))

tabla <- do.call(rbind, lapply(1:4, function(i) resumen_xy(get_set(i))))
rownames(tabla) <- paste("Conjunto", 1:4)
tabla <- round(tabla, 3)

print(as.data.frame(tabla))
