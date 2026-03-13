
#Leemos los datos
dades <- read.csv("student-mat.csv", sep = ";")

#Comprobamos que se hayan cargado correctamente (395 obs, 33 variables)
nrow(dades)

#Estudio 1: G1 (nota primer trimestre) vs. G3 (nota final)

#Mostramos el diagrama de dispersión
#pch para escoger plotting character
plot(dades$G1, dades$G3, 
     main = "Relación entre Nota 1r Trimestre y Nota Final",
     xlab = "Nota G1", ylab = "Nota G3 (Final)", 
     pch = 19, col = "pink")

#Hacemos el modelo lineal (lm)
#El comando lm() crea la recta de regressión
model_g1 <- lm(G3 ~ G1, data = dades)

#Añadimos la recta de regersión al gráfico creado
abline(model_g1, col = "palevioletred", lwd = 3)

#Mostramos los resultados estadísticos
#summmary() da la pendiente, la intersección y el coeficiente R^2
summary(model_g1)

#Cálculo del coeficiente de Pearson 
cor(dades$G1, dades$G3)

#Estudio 2: Studytime vs. G3
model_study <- lm(G3 ~ studytime, data = dades)

plot(dades$studytime, dades$G3, 
     main = "Relación entre Tiempo de Estudio y Nota Final",
     xlab = "Tiempo de Estudio (1 a 4)", ylab = "Nota Final (G3)", 
     pch = 19, col = "purple")
abline(model_study, col = "yellow2", lwd = 2)

summary(model_study)
cor(dades$studytime, dades$G3)

#Estudio 3: Goout vs. G3
model_goout <- lm(G3 ~ goout, data = dades)

plot(dades$goout, dades$G3, 
     main = "Relación entre salir con amigos y Nota Final",
     xlab = "Frecuencia de salida (1 a 5)", ylab = "Nota Final (G3)", 
     pch = 19, col = "orange")
abline(model_goout, col = "steelblue", lwd = 2)

summary(model_goout)

cor(dades$goout, dades$G3)

#Estudio 4: Higher vs. G3 (Caso numérico y no numérico)
#Miramos las medias de G3 por grupos
aggregate(G3 ~ higher, data = dades, mean)

#Boxplot para mostrar el gráfico
boxplot(G3 ~ higher, data = dades,
        main = "Nota Final según deseo de cursar estudios superiores",
        xlab = "Quiere ir a la Universidad? (yes/no)",
        ylab = "Nota Final (G3)",
        col = c("lightcoral", "lightgreen")) 
