# Convencion: pnorm(x, mean, sd) calcula P(X <= x).
# Para P(X > x), use pnorm(x, ..., lower.tail = FALSE).
# Para P(a <= X <= b), reste las probabilidades acumuladas.

mostrar <- function(etiqueta, valor) {
  cat(sprintf('%-65s %.7f\n', etiqueta, valor))
}

# ================================================================
# PROBLEMA 1. PROBABILIDADES CON LA NORMAL ESTANDAR Z ~ N(0,1)
# Calcule P(Z <= 1.5), P(Z <= 1), P(1 <= Z <= 1.5)
# y P(0 <= Z <= 2.5).
# ================================================================
mostrar('P(Z <= 1.5)', pnorm(1.5))
mostrar('P(Z <= 1)', pnorm(1))
mostrar('P(1 <= Z <= 1.5)', pnorm(1.5) - pnorm(1))
mostrar('P(0 <= Z <= 2.5)', pnorm(2.5) - pnorm(0))

# ================================================================
# PROBLEMA 2. MAS PROBABILIDADES CON Z ~ N(0,1)
# Calcule P(0 <= Z <= 0.83), P(-1.57 <= Z <= 0),
# P(Z > 0.44) y P(Z > -0.23).
# ATENCION: algunas cifras del material original eran incorrectas.
# P(-1.57 <= Z <= 0) no es 0.2967306.
# P(Z > -0.23) = pnorm(0.23), NO 1 - pnorm(0.23).
# ================================================================
mostrar('P(0 <= Z <= 0.83)', pnorm(0.83) - pnorm(0))
mostrar('P(-1.57 <= Z <= 0)', pnorm(0) - pnorm(-1.57))
mostrar('P(Z > 0.44)', pnorm(0.44, lower.tail = FALSE))
mostrar('P(Z > -0.23)', pnorm(-0.23, lower.tail = FALSE))

# ================================================================
# PROBLEMA 3. POBLACION NORMAL CON MEDIA 20 Y DESVIACION 4
# a) Obtenga z para X = 25.
# b) Calcule P(20 <= X <= 25).
# c) Calcule P(X < 18).
# ================================================================
mu <- 20
sigma <- 4
z_25 <- (25 - mu) / sigma
mostrar('a) z para X = 25', z_25)
mostrar('b) P(20 <= X <= 25)', pnorm(25, mu, sigma) - pnorm(20, mu, sigma))
mostrar('c) P(X < 18)', pnorm(18, mu, sigma))

# ================================================================
# PROBLEMA 4. POBLACION NORMAL CON MEDIA 12.2 Y DESVIACION 2.5
# a) Obtenga z para X = 14.3.
# b) Calcule P(12.2 <= X <= 14.3).
# c) Calcule P(X < 10).
# ================================================================
mu <- 12.2
sigma <- 2.5
mostrar('a) z para X = 14.3', (14.3 - mu) / sigma)
mostrar('b) P(12.2 <= X <= 14.3)', pnorm(14.3, mu, sigma) - pnorm(12.2, mu, sigma))
mostrar('c) P(X < 10)', pnorm(10, mu, sigma))

# ================================================================
# PROBLEMA 5. SALARIOS POR HORA EN EQUIPOS DE MANTENIMIENTO
# Suponga X ~ N(20.50, 3.50^2), en unidades monetarias por hora.
# a) Probabilidad de ganar entre 20.50 y 24.00.
# b) Probabilidad de ganar mas de 24.00.
# c) Probabilidad de ganar menos de 19.00.
# CORRECCION: en el material original, b) usaba z = 0,
# pero para 24.00 corresponde z = 1.
# En c), se habia calculado la cola superior, no la inferior.
# ================================================================
mu <- 20.50
sigma <- 3.50
mostrar('a) P(20.50 <= X <= 24)', pnorm(24, mu, sigma) - pnorm(20.50, mu, sigma))
mostrar('b) P(X > 24)', pnorm(24, mu, sigma, lower.tail = FALSE))
mostrar('c) P(X < 19)', pnorm(19, mu, sigma))

# ================================================================
# PROBLEMA 6. DISTRIBUCION NORMAL DE PESOS
# Suponga X ~ N(400, 10^2), medida en libras.
# a) Area entre 400 y 415 libras.
# b) Area entre 395 y 400 libras.
# c) Probabilidad de seleccionar un valor menor que 395 libras.
# CORRECCION: en el material original, la respuesta de b)
# correspondia al intervalo [400,415], no a [395,400].
# En c), se habia calculado P(X > 395), no P(X < 395).
# ================================================================
mu <- 400
sigma <- 10
mostrar('a) P(400 <= X <= 415)', pnorm(415, mu, sigma) - pnorm(400, mu, sigma))
mostrar('b) P(395 <= X <= 400)', pnorm(400, mu, sigma) - pnorm(395, mu, sigma))
mostrar('c) P(X < 395)', pnorm(395, mu, sigma))

# ================================================================
# PRACTICA ADICIONAL 1. VISUALIZACION DE LA NORMAL
# Observe la densidad de una normal con media 20 y desviacion 4.
# Cambie mu y sigma para estudiar el efecto de los parametros.
# ================================================================
mu <- 20
sigma <- 4
x <- seq(mu - 4 * sigma, mu + 4 * sigma, length.out = 500)
plot(x, dnorm(x, mean = mu, sd = sigma), type = 'l', lwd = 2,
     main = 'Densidad de la distribucion normal',
     xlab = 'Valor de X', ylab = 'Densidad')
abline(v = mu, lty = 2)

# ================================================================
# PRACTICA ADICIONAL 2. SIMULACION Y COMPARACION
# Simule 10000 observaciones de N(20, 4^2) y estime P(X < 18).
# Compare la frecuencia relativa con la probabilidad teorica.
# Repita cambiando n a 100, 1000 y 100000.
# ================================================================
set.seed(2026)
n <- 10000
muestra <- rnorm(n, mean = 20, sd = 4)
mostrar('Probabilidad simulada P(X < 18)', mean(muestra < 18))
mostrar('Probabilidad teorica P(X < 18)', pnorm(18, mean = 20, sd = 4))

# ================================================================
# ACTIVIDADES PARA RESOLVER SIN CODIGO PREPARADO
# 1. Para Z ~ N(0,1), calcule P(-1.2 <= Z <= 1.8).
# 2. Para X ~ N(50, 6^2), calcule P(X > 58).
# 3. Para X ~ N(400, 10^2), encuentre el percentil 90 con qnorm().
# 4. Explique por que P(Z > -0.23) es mayor que 0.5.
# 5. Dibuje un histograma de la muestra simulada y superponga
#    la curva normal teorica utilizando hist(..., probability=TRUE)
#    y curve(dnorm(x, 20, 4), add=TRUE).
