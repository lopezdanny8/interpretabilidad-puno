# 02. Exploración: ¿cuántos se capacitan? (diapositivas 2 a 4)
source("R/comun.R")

# Porcentaje ponderado con el factor de expansión de la encuesta
por_anio <- do.call(rbind, lapply(split(d, d$anio), function(x)
  data.frame(anio = x$anio[1], n = nrow(x), pct = 100 * weighted.mean(x$capacitado, x$factor))))
print(por_anio, row.names = FALSE)
write.csv(por_anio, "resultados/capacitacion_por_anio.csv", row.names = FALSE)

guardar(ggplot(por_anio, aes(anio, pct)) + geom_line() + geom_point(size = 2) + tema +
          scale_x_continuous(breaks = por_anio$anio) +
          labs(title = "Productores de Puno que recibieron capacitación", x = NULL, y = "%"),
        "01_tendencia")
