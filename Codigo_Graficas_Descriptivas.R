#Histograma para Dataset Latinos

hist(Latinos_Histograma$Tiempo,breaks=10,col='blue',
     xlab = 'Tiempos',ylab = 'Frecuencias', main = 'Histograma de Latinos')


library(ggplot2)
ggplot(Latinos_Histograma,aes(x=Tiempo))+
  geom_histogram(bins = 10,fill=rainbow(10),col='black')+
  labs(title = 'Registro de tiempos',x='Tiempo',y='Frecuencias')+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5))


#Gráfico de dispersión Latinos y estudiantes

plot(Latinos_Histograma$Tiempo ~ Latinos_Histograma$Edad,
     xlab='Edad',ylab ='Tiempo',main='Diagrama de dispersión',col='red')

ggplot(Latinos_Histograma,aes(x=Edad,y=Tiempo))+
  geom_point()+
  labs(title = 'Registro de tiempos',x='Edad',y='Tiempo')+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5))

#Gráfico de dispersión Latinos y estudiantes para varias variables
pairs(data=Estudiantes,
      ~Matematicas+Espanol+Ciencias+Historia+Deportes,pch=19,
      main='Calificaciones estudiantes')


#Matriz de correlación

mtcars_cor$Modelo=NULL

mtcars_cor1=cor(mtcars_cor,method='pearson')
round_cars=round(mtcars_cor1,digits = 1)     
round_cars
install.packages('corplot')
library(corrplot)
corrplot(round_cars)


library(ggcorrplot)
ggcorrplot(round_cars,method = 'circle',type='lower',lab = TRUE)+
  ggtitle('Matriz de correlación')+
  theme_minimal()

#Gráfico de caja y bigotes
boxplot(Latinos$Tiempo,xlab='Tiempo',col='blue')
summary(Latinos)

boxplot(Latinos$Tiempo~Latinos$Pais, xlab='Tiempo por nacionalidad',
        col=c('blue','red','green','yellow'))


ggplot(Latinos,aes(factor(0),y=Tiempo))+
  geom_boxplot(fill='blue')+
  labs(title = 'Caja y bigotes',x='Edad',y='Tiempo')+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5))

ggplot(Latinos,aes(x=Pais,y=Tiempo))+
  geom_boxplot(aes(fill=Pais))+
  labs(title = 'Caja y bigotes',x='Edad',y='Tiempo')+
  theme_classic()+
  theme(plot.title = element_text(hjust = 0.5))


#Gráfico de barras

# Establecer las categorías como rownames
Estudiante=read.csv(file='Estudiantes_d.csv',row.names=1,sep = ',',dec = '.')
View(Estudiante)
barplot(Estudiante$Matematicas,main = 'Calificaciones de matemáticas',
        names.arg = row.names(Estudiante),ylim = c(0,16), col='blue')


library(dplyr)
Por_pais=group_by(Latinos,Pais)
count_porpais=summarise(Por_pais,total_porpais=length(Pais))
count_porpais
barplot(count_porpais$total_porpais,main = 'Calificaciones de matemáticas',
        names.arg = row.names(Estudiante),ylim = c(0,16), col='blue')


tabla1=table(Latinos$Pais)
tabla1
xx <- barplot(tabla1, ylim=c(0, 16), col=gray(0.9),
              xlab='Estrato socioeconómico',
              ylab='Frecuencia relativa', las=1)

text(x=xx, y=tabla1, pos=3, cex=0.8, col="red",
     label=round(tabla1, 4))
