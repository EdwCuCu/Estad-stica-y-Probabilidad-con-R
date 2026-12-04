# Importando base de Excel
datos <- readxl::read_xlsx("base_chi2.xlsx")


# Descripción de variables

## Frecuencias absolutas
table(datos$depresion)
prop.table(table(datos$depresion))

## Frecuencias relativas
table(datos$deterioro_cognitivo)
prop.table(table(datos$deterioro_cognitivo))


# Tabla de contingencia
tab<-table(datos$depresion, datos$deterioro_cognitivo)
tab

## Prevalencia del deterioro en los grupos con/sin depresión 
prop.table(tab, 1)*100


# Chi cuadrado
chisq.test(tab, correct = F)
chi <- chisq.test(tab)


# Supuesto de los valores esperados
chi$expected


# Prueba exacta de fisher
fisher.test(tab)

