
# Tasa incremental para el modelo logístico con un predictor (p. ej. presión arterial)
# objeto: ajuste glm (e.g. heart.glm2); x1, x2: valores del predictor a comparar
tasa.incremental <- function(objeto, x1, x2, decimales = 2) {
  
  coefs    <- coef(objeto)
  variable <- names(coefs)[2]
  beta1    <- unname(coefs[2])
  incre    <- abs(x1 - x2)
  
  # Predicciones en x1 y x2 (una sola llamada a predict)
  nuevos <- setNames(data.frame(c(x1, x2)), variable)
  p      <- unname(predict(objeto, nuevos, type = "response"))
  p1 <- p[1]
  p2 <- p[2]
  
  # Odds en x1 y x2
  odds1 <- p1 / (1 - p1)
  odds2 <- p2 / (1 - p2)
  
  # Tasa incremental de cambio de la probabilidad (aproximación lineal en x1)
  tasa.p <- beta1 * p1 * (1 - p1) * incre
  
  res1 <- data.frame(
    Valor = c(p1, p2, tasa.p),
    row.names = c(
      paste0("Prob. de exito en ", variable, " = ", x1),
      paste0("Prob. de exito en ", variable, " = ", x2),
      "Tasa incremental de cambio")
  )
  
  # Tasa de crecimiento de los odds de x1 a x2
  tasa.odds <- odds2 / odds1
  
  res2 <- data.frame(
    Valor = c(odds1, odds2, tasa.odds),
    row.names = c(
      paste0("Odds en ", variable, " = ", x1),
      paste0("Odds en ", variable, " = ", x2),
      "Odds Ratio (odds x2 / odds x1)")
  )
  
  # Salida por pantalla
  cat("\nVariable:", variable, "\n")
  cat("x1 =", x1, "| x2 =", x2, "| incremento =", incre, "\n\n")
  print(round(res1, decimales))
  cat("\n")
  print(round(res2, decimales))
  cat("\n")
  
  #invisible(res1)
}
