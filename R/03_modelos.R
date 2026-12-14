# 03. Primero, un buen modelo (diapositivas 7 a 9)
source("R/comun.R")
library(rpart)

# Modelos interpretables: regresión logística y árbol poco profundo
logit <- glm(capacitado ~ ., binomial, train[, c("capacitado", VARS)])
arbol <- rpart(factor(capacitado) ~ ., train[, c("capacitado", VARS)], method = "class",
               control = rpart.control(maxdepth = 3, cp = 0.001))
# Caja negra
bosque <- ajustar_bosque(train)

res <- data.frame(modelo = c("logística", "árbol (profundidad 3)", "bosque aleatorio"),
                  auc_prueba = c(auc(test$capacitado, predict(logit, test, type = "response")),
                                 auc(test$capacitado, predict(arbol, test)[, "1"]),
                                 auc(test$capacitado, prob(bosque, test))))
print(res, row.names = FALSE, digits = 3)
write.csv(res, "resultados/modelos.csv", row.names = FALSE)

# Lectura de la logística: odds ratio (mayor que 1 = más opción de capacitarse)
print(round(sort(exp(coef(logit))[-1], decreasing = TRUE), 2))

# Sustituto global: un árbol que imita las PREDICCIONES del bosque
train$p_bosque <- prob(bosque, train)
sust <- rpart(p_bosque ~ ., train[, c("p_bosque", VARS)], control = rpart.control(maxdepth = 3, cp = 0.001))
obj <- prob(bosque, test)
fidelidad <- 1 - sum((obj - predict(sust, test))^2) / sum((obj - mean(obj))^2)
cat("Fidelidad del árbol sustituto (R2):", round(fidelidad, 3), "\n")
print(sust)
