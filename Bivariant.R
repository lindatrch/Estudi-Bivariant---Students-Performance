# Llegir les dades
dades <- read.csv("student-mat.csv", sep = ";")

# Comprovem que s'han carregat bé (mínim 50 observacions)
nrow(dades) # Hauria de sortir 395