# Abriendo librerías
install.packages("tidyverse")
library(tidyverse)

# Importando
datos <- readxl::read_xlsx("base_cor.xlsx")

# Diagrama de dispersión
ggplot(data=datos, aes(x=peso, y=presion_arterial)) + geom_point()

# Diagrama de dispersión con correlación
ggplot(data=datos, aes(x=peso, y=presion_arterial)) + 
  geom_point() + 
  geom_smooth()

# Diagrama de dispersión con correlación lineal
ggplot(data=datos, aes(x=peso, y=presion_arterial)) + 
  geom_point() + 
  geom_smooth(method = "lm")

## Distribucion normal univariada y bivariada con la prueba de Doorking-Hansen
library(mvnTest)
DH.test(data = datos)

# Calculando coeficiente de correlación de Pearson
cor.test(datos$presion_arterial, datos$peso, 
         method = "pearson")

# Calculando coeficiente de correlación de Spearman
cor.test(datos$presion_arterial, datos$peso, 
         method = "spearman")

