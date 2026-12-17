
set.seed(33)

#(1.b)
X_dist <- function(n){
  res <- runif(n,0,14)
  return(res)
}

#(1.c)
muchas_X <- X_dist(10**4)
muchos_promedios <- numeric(10**4)

for(n in 1:10**4){
  muchos_promedios[n] <- mean(muchas_X[1:n])
}

plot(muchos_promedios, type = "l", main="Representación gráfica del promedio de la muestra de X en función de tamaño muestral (n)", xlab="Tamaño de la muestra (n)", ylab="Promedio muestral")

abline(h =7, col = "red", lwd = 2)

#(1.d)
promedios_acum <- function (R){
  xs<- X_dist(R)
  res <- numeric(R)
  for(n in 1:R){
    res[n] <- mean(xs[1:n])
  }
  return (res)
}

plot(promedios_acum(10**4),ylim = c(3.5,10.5), main="30 simulaciones del promedio muestral de X en función de cantidad de realizaciones (R)", xlab="Cantidad de realizaciones (R)", ylab="Promedio muestral")
for(c in 2:30){
  lines(1:10**4,promedios_acum(10**4),col= c)
}

#(1.e)
par(mfrow = c(1,2))

hist(
  X_dist(100),
  freq = F,
  main="Histograma de 100 realizaciones de X",
  xlab="Valores",
  ylab="Densidad"
)
curve(dunif(x,0,14),add=T,col="red", lwd=2)

hist(
  X_dist(10**4),
  freq = F,
  main="Histograma de 10000 realizaciones de X",
  xlab="Valores",
  ylab="Densidad"
)
curve(dunif(x,0,14),add=T,col="red", lwd=2)









#(2.b)
Y_dist <- function(n){
  res <- rexp(n,1/7)
  return(res)
}

#(2.c)
muchas_Y <- Y_dist(10**4)
muchos_promedios_v2 <- numeric(10**4)

for(n in 1:10**4){
  muchos_promedios_v2[n] <- mean(muchas_Y[1:n])
}

plot(muchos_promedios_v2, type = "l", main="Representación gráfica del promedio de la muestra de Y en función de tamaño muestral (n)", xlab="Tamaño de la muestra (n)", ylab="Promedio muestral")

abline(h =7, col = "red", lwd = 2)

#(2.d)
promedios_acum_v2 <- function (R){
  xs<- Y_dist(R)
  res <- numeric(R)
  for(n in 1:R){
    res[n] <- mean(xs[1:n])
  }
  return (res)
}

plot(promedios_acum_v2(10**4),ylim = c(3.5,10.5), main="30 simulaciones del promedio muestral de Y en función de cantidad de realizaciones (R)", xlab="Cantidad de realizaciones (R)", ylab="Promedio muestral")
for(c in 2:30){
  lines(1:10**4,promedios_acum_v2(10**4),col= c)
}

#(2.e)
par(mfrow = c(1,2))

hist(
  Y_dist(100),
  main = "Histograma de 100 realizaciones de Y",
  xlab = "Realizaciones",
  ylab = "Densidad",
  freq = F,
)
curve(dexp(x,1/7),add=T,col="red", lwd=2)

hist(
  Y_dist(10**4),
  main = "Histograma de 10000 realizaciones de Y",
  xlab = "Realizaciones",
  ylab="Densidad",
  freq = F,
)
curve(dexp(x,1/7),add=T,col="red", lwd=2)

#(3.c)
Xn_dist <- function(n,R){
  res <- numeric(R)
  for(r in 1:R){
    res[r] <- mean(X_dist(n))
  }
  return (res)
}

#(3.d)
hist(
  Xn_dist(15,10**4),
  main = "10000 realizaciones de distribución del promedio de 15 valores de X",
  xlab = "Promedios",
  ylab= "Densidad",
  freq = F
)

#(4.a)
par(mfrow= c(1,2))
hist(
  X_dist(10**6),
  freq = F,
  main="Histograma de 10^6 realizaciones de X",
  xlab="Valores",
  ylab="Densidad"
)
curve(dunif(x,0,14),add=T,col="red", lwd=2)

hist(
  Xn_dist(40,10**6),
  freq = F,
  main="Histograma de 10^6 realizaciones de promedio de 40 Xs ",
  xlab="Valores",
  ylab="Densidad"
)
curve(dnorm(x,7,49/120),add=T,col="red", lwd=2)


hist(
  Y_dist(10**6),
  freq = F,
  main="Histograma de 10^6 realizaciones de Y",
  xlab="Valores",
  ylab="Densidad"
)
curve(dexp(x,1/7),add=T,col="red", lwd=2)

Yn_dist <- function(n,R){
  res <- numeric(R)
  for(r in 1:R){
    res[r] <- mean(Y_dist(n))
  }
  return (res)
}

hist(
  Yn_dist(40,10**6),
  freq = F,
  main="Histograma de 1^6 realizaciones de promedio de 40 Ys ",
  xlab="Valores",
  ylab="Densidad"
)
curve(dnorm(x,7,49/40),add=T,col="red", lwd=2)

#(4.b)
par(mfcol=c(2,5),mfrow= c(5,2), mar=c(2,2,2,1))

hist(
  Xn_dist(1,10**2),
  freq = F,
  main="Histograma de promedio de X, n=1, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Xn_dist(1,10**6),
  freq = F,
  main="Histograma de promedio de X, n=1, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Xn_dist(2,10**2),
  freq = F,
  main="Histograma de promedio de X, n=2, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Xn_dist(2,10**6),
  freq = F,
  main="Histograma de promedio de X, n=2, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Xn_dist(5,10**2),
  freq = F,
  main="Histograma de promedio de X, n=5, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Xn_dist(5,10**6),
  freq = F,
  main="Histograma de promedio de X, n=5, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Xn_dist(15,10**2),
  freq = F,
  main="Histograma de promedio de X, n=15, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Xn_dist(15,10**6),
  freq = F,
  main="Histograma de promedio de X, n=15, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Xn_dist(40,10**2),
  freq = F,
  main="Histograma de promedio de X, n=40, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Xn_dist(40,10**6),
  freq = F,
  main="Histograma de promedio de X, n=40, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

#(4.c)

hist(
  Yn_dist(1,10**2),
  freq = F,
  main="Histograma de promedio de Y, n=1, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Yn_dist(1,10**6),
  freq = F,
  main="Histograma de promedio de Y, n=1, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Yn_dist(2,10**2),
  freq = F,
  main="Histograma de promedio de Y, n=2, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Yn_dist(2,10**6),
  freq = F,
  main="Histograma de promedio de Y, n=2, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Yn_dist(5,10**2),
  freq = F,
  main="Histograma de promedio de Y, n=5, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Yn_dist(5,10**6),
  freq = F,
  main="Histograma de promedio de Y, n=5, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Yn_dist(15,10**2),
  freq = F,
  main="Histograma de promedio de Y, n=15, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Yn_dist(15,10**6),
  freq = F,
  main="Histograma de promedio de Y, n=15, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)


hist(
  Yn_dist(40,10**2),
  freq = F,
  main="Histograma de promedio de Y, n=40, R=1e2",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)

hist(
  Yn_dist(40,10**6),
  freq = F,
  main="Histograma de promedio de Y, n=40, R=1e6",
  xlab="Valores",
  ylab="Densidad",
  xlim = c(0,14)
)
