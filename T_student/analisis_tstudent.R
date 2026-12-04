# Abriendo librerías
install.packages("tidyverse")
library(tidyverse)

# Importando base de datos
datos <- readxl::read_xlsx("base_tstudent.xlsx")

# Tabla descriptiva de media y desviación estandard
datos %>%
  group_by(sexo) %>%
  summarise(Media=mean(hemoglobina), Desviación_estandard=sd(hemoglobina))

# Histograma de la hemoglobina
ggplot(data=datos, aes(hemoglobina)) + 
  geom_histogram()


# Histograma hemoglobina por cada sexo
ggplot(data=datos, aes(hemoglobina)) + 
       geom_histogram() +
       facet_wrap(~sexo, ncol = 1)

# Evaluación del supuesto de varianzas iguales
var.test(datos$hemoglobina~
         datos$sexo)

# Prueba T de Student con varianzas iguales
t.test(datos$hemoglobina~datos$sexo, var.equal=T)

# Prueba T de Student con varianzas iguales
t.test(datos$hemoglobina~datos$sexo, var.equal=F)

# Prueba U de Mann Whitney

wilcox.test(datos$hemoglobina~
              datos$sexo)

