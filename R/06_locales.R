# 06. ¿Por qué ESTA predicción? SHAP, LIME y contrafactual (diapositivas 21 a 26)
source("R/comun.R")
bosque <- ajustar_bosque(train)
p_test <- prob(bosque, test)

# SHAP aproximado (muestreo de permutaciones): para cada orden al azar de las variables,
# se van "encendiendo" una a una las variables del productor sobre un productor de referencia
# y se mide cuánto cambia la predicción. Todo se predice de una sola vez para que sea rápido.
shap <- function(x, M = 400, fondo = train) {
  p <- length(VARS)
  filas <- vector("list", M); ordenes <- matrix("", M, p)
  for (m in seq_len(M)) {
    z <- fondo[sample(nrow(fondo), 1), VARS]
    orden <- sample(VARS); ordenes[m, ] <- orden
    f <- z[rep(1, p + 1), ]
    for (k in seq_len(p)) f[(k + 1):(p + 1), orden[k]] <- x[[orden[k]]]
    filas[[m]] <- f
  }
  pr <- matrix(prob(bosque, do.call(rbind, filas)), nrow = p + 1)   # columna = una permutación
  dif <- apply(pr, 2, diff)                                         # aporte de cada paso
  phi <- setNames(numeric(p), VARS)
  for (m in seq_len(M)) phi[ordenes[m, ]] <- phi[ordenes[m, ]] + dif[, m]
  phi / M
}

set.seed(4)
base <- mean(prob(bosque, train))
casos <- c(alta = which.max(p_test), baja = which.min(p_test))
for (nom in names(casos)) {
  x <- test[casos[nom], VARS]
  phi <- shap(x, M = 1000)
  cat("\nProductor con probabilidad", nom, "\n"); print(x, row.names = FALSE)
  cat("Base:", round(base, 3), " + aportes:", round(sum(phi), 3), " ~ predicción:", round(prob(bosque, x), 3), "\n")
  top <- phi[order(-abs(phi))][1:8]
  print(round(top, 3))
  g <- ggplot(data.frame(v = names(top), phi = top), aes(phi, reorder(v, abs(phi)), fill = phi > 0)) +
    geom_col(show.legend = FALSE) + tema + labs(title = paste("SHAP: caso de probabilidad", nom), x = "Aporte", y = NULL)
  guardar(g, paste0("06_shap_", nom))
}

# Resumen global: promedio del |SHAP| de 60 productores
set.seed(5)
S <- t(sapply(sample(nrow(test), 60), function(i) shap(test[i, VARS], M = 200)))
write.csv(data.frame(variable = VARS, media_abs_shap = colMeans(abs(S))), "resultados/shap_global.csv", row.names = FALSE)
print(round(sort(colMeans(abs(S)), decreasing = TRUE), 4))

# LIME: modelo lineal local alrededor del caso de probabilidad alta
set.seed(6)
x <- test[casos["alta"], VARS]
Z <- x[rep(1, 2000), ]
for (v in VARS) { cambia <- runif(2000) < 0.5; Z[[v]][cambia] <- sample(train[[v]], sum(cambia), replace = TRUE) }
igual <- sapply(VARS, function(v) as.numeric(abs(Z[[v]] - x[[v]]) <= if (v == "edad") 5 else 0))
dist2 <- rowSums(1 - igual)
peso <- exp(-dist2 / (0.75^2 * length(VARS)))
local <- lm(prob(bosque, Z) ~ igual, weights = peso)
co <- setNames(coef(local)[-1], VARS)
cat("\nLIME: cuánto suma tener el mismo valor que este productor\n")
print(round(co[order(-abs(co))][1:8], 3))
cat("R2 local:", round(summary(local)$r.squared, 2), "\n")

# Contrafactual: ¿qué cambio accionable sube más la probabilidad de alguien con poca?
i <- order(p_test)[round(0.25 * length(p_test))]
x <- test[i, VARS]
cambios <- c("asociatividad", "usa_info_agro", "cuenta_ahorro", "seguro_agrario", "usa_abono", "semilla_certificada")
cambios <- cambios[unlist(x[cambios]) == 0]
cf <- sapply(cambios, function(v) { z <- x; z[[v]] <- 1; unname(prob(bosque, z)) })
# Ojo: es lo que PREDICE el modelo, no prueba que asociarse cause recibir capacitación
cat("\nProbabilidad actual:", round(p_test[i], 3), "\n")
print(round(sort(cf, decreasing = TRUE), 3))
todo <- x; todo[cambios] <- 1
cat("Con todos los cambios a la vez:", round(prob(bosque, todo), 3), "\n")
