# 05. ¿Cómo influyen? PDP, ICE, interacción y ALE (diapositivas 14 a 20)
source("R/comun.R")
bosque <- ajustar_bosque(train)
set.seed(3)
M <- train[sample(nrow(train), 600), ]          # muestra para que corra rápido en la exposición

# Curvas ICE: una fila por productor, una columna por valor de la variable
ice <- function(v, valores, datos = M)
  sapply(valores, function(a) { z <- datos; z[[v]] <- a; prob(bosque, z) })

# PDP = promedio de las curvas ICE
for (v in c("anio", "edad", "educacion", "n_cultivos")) {
  val <- if (v == "anio") sort(unique(d$anio)) else
         sort(unique(round(quantile(d[[v]], seq(.02, .98, length.out = 20)))))
  pdp <- data.frame(x = val, p = colMeans(ice(v, val)))
  guardar(ggplot(pdp, aes(x, p)) + geom_line() + geom_point() + tema +
            labs(title = paste("Dependencia parcial:", v), x = v, y = "Prob. de capacitación"),
          paste0("03_pdp_", v))
}

# ICE coloreadas por asociatividad: ¿responden igual a lo largo de los años?
anios <- sort(unique(d$anio))
curvas <- ice("anio", anios)
largo <- data.frame(id = rep(seq_len(nrow(M)), length(anios)), anio = rep(anios, each = nrow(M)),
                    p = as.vector(curvas), asoc = rep(ifelse(M$asociatividad == 1, "asociado", "no asociado"), length(anios)))
guardar(ggplot(largo, aes(anio, p, colour = asoc)) + geom_line(aes(group = id), alpha = .04) +
          stat_summary(aes(group = asoc), fun = mean, geom = "line", linewidth = 1.4) + tema +
          labs(title = "Curvas ICE por asociatividad", x = NULL, y = "Probabilidad", colour = NULL),
        "04_ice_anio")

# Estadístico H de Friedman: 0 = sin interacción
H <- function(a, b, datos = M[1:100, ]) {
  parcial <- function(vars) {
    f <- sapply(seq_len(nrow(datos)), function(i) {
      z <- datos; for (v in vars) z[[v]] <- datos[[v]][i]; mean(prob(bosque, z)) })
    f - mean(f)
  }
  fab <- parcial(c(a, b))
  sqrt(sum((fab - parcial(a) - parcial(b))^2) / sum(fab^2))
}
# Nota: la diapositiva llama H a la raíz; la lectura escribe la fórmula como H al cuadrado
pares <- list(c("anio", "asociatividad"), c("anio", "cultivo_permanente"), c("edad", "educacion"))
for (par in pares) cat("H", par[1], "x", par[2], "=", round(H(par[1], par[2]), 3), "\n")

# ALE: cambios locales acumulados (mejor que PDP cuando hay variables correlacionadas)
ale <- function(v, K = 10) {
  q <- unique(quantile(train[[v]], seq(0, 1, length.out = K + 1)))
  dif <- sapply(seq_len(length(q) - 1), function(k) {
    z <- train[train[[v]] <= q[k + 1] & (if (k == 1) train[[v]] >= q[k] else train[[v]] > q[k]), ]
    lo <- z; hi <- z; lo[[v]] <- q[k]; hi[[v]] <- q[k + 1]
    mean(prob(bosque, hi) - prob(bosque, lo))
  })
  a <- c(0, cumsum(dif))
  data.frame(x = as.numeric(q), efecto = a - mean(a))
}
cat("Correlación edad - educación:", round(cor(d$edad, d$educacion), 2), "\n")
guardar(ggplot(ale("edad"), aes(x, efecto)) + geom_line() + geom_point() + tema +
          labs(title = "ALE: edad", x = "edad", y = "Efecto centrado"), "05_ale_edad")
