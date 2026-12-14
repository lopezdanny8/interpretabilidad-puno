# Lo que comparten todos los scripts: datos, partición, modelo y métricas
suppressPackageStartupMessages({ library(ranger); library(ggplot2) })

d <- read.csv("data/puno.csv")
VARS <- setdiff(names(d), c("capacitado", "factor"))

# 75 % para entrenar y 25 % para probar, con la misma proporción de capacitados
set.seed(2026)
i_tr  <- unlist(lapply(split(seq_len(nrow(d)), d$capacitado), function(i) sample(i, floor(0.75 * length(i)))))
train <- d[i_tr, ]
test  <- d[-i_tr, ]

ajustar_bosque <- function(datos, vars = VARS, importancia = "none")
  ranger(x = datos[, vars], y = factor(datos$capacitado, levels = c(0, 1)),
         probability = TRUE, num.trees = 500, min.node.size = 20,
         importance = importancia, seed = 2026, num.threads = 2)

# probabilidad de recibir capacitación
prob <- function(modelo, datos) predict(modelo, datos, num.threads = 2)$predictions[, "1"]

# AUC: probabilidad de ordenar bien un capacitado frente a un no capacitado
auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1); n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

guardar <- function(g, nombre) {
  print(g)                                   # se ve en el panel Plots de Positron
  ggsave(file.path("figuras", paste0(nombre, ".png")), g, width = 7, height = 4.5, dpi = 150, bg = "white")
}
tema <- theme_minimal(base_size = 13)
