# 04. ¿Qué variables pesan? Impureza, permutación y Rashomon (diapositivas 10 a 13)
source("R/comun.R")

# (a) Impureza, con una variable de puro ruido para mostrar su sesgo
set.seed(1)
tr_r <- train; tr_r$ruido <- runif(nrow(train))
m_r  <- ajustar_bosque(tr_r, c(VARS, "ruido"), importancia = "impurity")
imp_mdi <- sort(m_r$variable.importance / sum(m_r$variable.importance), decreasing = TRUE)
print(round(imp_mdi, 3))

# (b) Permutación en datos de PRUEBA: cuánto cae el AUC al desordenar cada variable
permutacion <- function(f, datos, vars, R = 20) {
  base <- auc(datos$capacitado, f(datos))
  t(sapply(vars, function(v) {
    caida <- replicate(R, { z <- datos; z[[v]] <- sample(z[[v]]); base - auc(datos$capacitado, f(z)) })
    c(media = mean(caida), de = sd(caida))
  }))
}
bosque <- ajustar_bosque(train)
set.seed(2)
imp <- as.data.frame(permutacion(function(z) prob(bosque, z), test, VARS))
imp$variable <- rownames(imp)
imp <- imp[order(-imp$media), ]
print(imp[, c("media", "de")], digits = 3)
write.csv(imp, "resultados/importancia_permutacion.csv", row.names = FALSE)

guardar(ggplot(imp, aes(media, reorder(variable, media))) + geom_col() +
          geom_errorbar(aes(xmin = media - de, xmax = media + de), width = .3) + tema +
          labs(title = "Importancia por permutación (bosque)", x = "Caída del AUC", y = NULL),
        "02_permutacion")

# (c) Efecto Rashomon: ¿la logística depende de las mismas variables?
logit <- glm(capacitado ~ ., binomial, train[, c("capacitado", VARS)])
set.seed(2)
imp_l <- permutacion(function(z) predict(logit, z, type = "response"), test, VARS)
rash <- data.frame(bosque = imp[VARS, "media"], logistica = imp_l[VARS, "media"], row.names = VARS)
print(round(rash[order(-rash$bosque), ], 4))
