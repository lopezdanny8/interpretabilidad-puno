# 01. Datos: productores agropecuarios de Puno, ENA 2014-2025 (diapositiva 6)
d <- readRDS("data/base_capacitacion.rds")           # una fila por productor, todo el país
cat("Productores en el Perú:", nrow(d), "\n")

d <- d[d$dpto == "21", ]                             # 21 = Puno
cat("Productores de Puno:", nrow(d), "\n")

# En 2021 el INEI no preguntó lengua materna, seguro ni cuenta de ahorro
d <- d[d$anio != 2021, ]
d$selva <- as.integer(d$region == "Selva")

vars <- c("anio", "selva", "mujer", "edad", "educacion", "lengua_nativa", "asociatividad",
          "seguro_agrario", "cuenta_ahorro", "usa_info_agro", "n_cultivos", "usa_riego",
          "semilla_certificada", "cultivo_permanente", "usa_abono", "usa_fertilizante", "usa_plaguicida")
d <- d[, c("capacitado", "factor", vars)]

cat("Filas con algún dato faltante:", sum(!complete.cases(d)), "\n")
d <- d[complete.cases(d), ]
cat("Filas finales:", nrow(d), "\n")

write.csv(d, "data/puno.csv", row.names = FALSE)
