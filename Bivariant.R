
#Llegim les dades
dades <- read.csv("student-mat.csv", sep = ";")

#Comprovem que s'hagin carregat correctament (395 obs, 33 variables)
nrow(dades)

#Estudi 1: G1 (nota primer trimestre) i G3 (nota final)

#Mostrem el gràfic de dispersió
#pch per escollir plotting character
plot(dades$G1, dades$G3, 
     main = "Relació entre Nota 1r Trimestre i Nota Final",
     xlab = "Nota G1", ylab = "Nota G3 (Final)", 
     pch = 19, col = "pink")

#Fem el model lineal (lm)
#La comanda lm() crea la recta de regressió
model_g1 <- lm(G3 ~ G1, data = dades)

#Afegim la recta de regressió al gràfic que haviem creat

abline(model_g1, col = "palevioletred", lwd = 3)

#Mostrem els resultats estadístics
#summmary() ens dona el pendent, la intersecció i el coeficient R^2
summary(model_g1)

#Càlcul coeficient de Pearson
cor(dades$G1, dades$G3)

#Estudi 2: Studytime i G3
# Model lineal
model_study <- lm(G3 ~ studytime, data = dades)

# Gràfic
plot(dades$studytime, dades$G3, 
     main = "Relació: Temps d'Estudi vs Nota Final",
     xlab = "Temps d'estudi (1 a 4)", ylab = "Nota Final (G3)", 
     pch = 19, col = "forestgreen")
abline(model_study, col = "yellow2", lwd = 2)

# Resultats
summary(model_study)

#Estudi 3: Goout i G3
model_goout <- lm(G3 ~ goout, data = dades)

plot(dades$goout, dades$G3, 
     main = "Relació: Sortir amb amics vs Nota Final",
     xlab = "Freqüència de sortida (1 a 5)", ylab = "Nota Final (G3)", 
     pch = 19, col = "steelblue")
abline(model_goout, col = "orange", lwd = 2)

summary(model_goout)

cor(dades$G1, dades$G3)
cor(dades$studytime, dades$G3)
cor(dades$goout, dades$G3)
