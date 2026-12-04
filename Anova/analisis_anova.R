# Abriendo librerías
install.packages("tidyverse")
library(tidyverse)

# Importando base de datos
datos <- readxl::read_xlsx("base_anova.xlsx")

# Tabla descriptiva, mediana, p25 y p75 de la calificación por colegios
datos %>%
  group_by(colegio) %>%
  summarise(median(calificacion), 
            quantile(calificacion, c(0.25)),
            quantile(calificacion, c(0.75)))

# Creando diagramas de cajas y bigotes
ggplot(datos, aes(x=colegio, y=calificacion)) + geom_boxplot() + ylim(11,20) + theme_bw()

# Histogramas para evaluar distribución de calificaciones por colegios
ggplot(data=datos, aes(calificacion))+
  geom_histogram()+
  facet_wrap(~colegio, ncol = 1) + theme_bw()

# Calculando ANOVA
aov(datos$calificacion~datos$colegio)
resultado<-aov(datos$calificacion~datos$colegio)
summary(resultado)

# Evaluando supuesto de homogeneidad de varianzas
plot(resultado, 1)

# Bartlett's test 
bartlett.test(datos$calificacion~datos$colegio)

# Evaluanción por pares con Bonferroni
pairwise.t.test(datos$calificacion, datos$colegio, p.adjust.method = "bonferroni")


# Prueba de ruskal Wallis

kruskal.test(datos$calificacion~datos$colegio)

# Evaluación por pares
pairwise.wilcox.test(datos$calificacion, datos$colegio, p.adjust.method = "bonferroni")
