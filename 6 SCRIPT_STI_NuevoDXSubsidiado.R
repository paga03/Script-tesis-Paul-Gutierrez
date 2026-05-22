################################################################
# Codigo de datos de consultas NuevoDxHombre #			                                #
#################################################################

# Instalar paquetes

# install.packages("tseries")
# install.packages("lubridate")
# install.packages("tidyverse")
# install.packages("car")
# install.packages("astsa")
# install.packages("foreign")
# install.packages("timsac")
# install.packages("vars")
# install.packages("lmtest")
# install.packages("mFilter")
# install.packages("nlme")
# install.packages("dynlm")
# install.packages("broom")
# install.packages("kableExtra")
# install.packages("knitr")
# install.packages("MASS")
# install.packages("parallel")
# install.packages("mlogit")
# install.packages("dplyr")
# install.packages("tidyr")
# install.packages("forecast")
# install.packages("fpp2")
# install.packages("quantmod")
# install.packages("zoo")
# install.packages("readxl")
# install.packages("uroot")
# install.packages("ggplot2")
# install.packages("ggpmisc")
# install.packages("pBrackets")

# Cargar librerias

library(tseries)
library(lubridate)
library(tidyverse)
library(car)
library(astsa)
library(foreign)
library(timsac)
library(vars)
library(lmtest)
library(mFilter)
library(dynlm)
library(nlme)
library(broom)
library(kableExtra)
library(knitr)
library(MASS)
library(parallel)
library(mlogit)
library(dplyr)
library(tidyr)
library(forecast)
library(fpp2)
library(stats)
library(quantmod)
library(zoo)
library(readxl)
library(uroot)
library(ggplot2)
library(ggpmisc)
library(pBrackets)

set.seed(123)
options(scipen = 999)

# Parte 1: 

# Carga de datos
NuevoDxSubsidiado <- read_excel("Series.xlsx", sheet = "Data");NuevoDxSubsidiado
SerieNuevoDxSubsidiado <- as.data.frame(NuevoDxSubsidiado)
SerieNuevoDxSubsidiado <- SerieNuevoDxSubsidiado[,c(8,21)];SerieNuevoDxSubsidiado
SerieNuevoDxSubsidiado$Periodo <- as.Date(SerieNuevoDxSubsidiado$Periodo)

# GRaficar la serie de tiempo "NuevoDxSubsidiado"
SerieTemoral <- ggplot(SerieNuevoDxSubsidiado, aes(x = Periodo, y = Nuevos.Dx.Subsidiado)) +
  labs(x = "Periodos", y = "Atenciones NuevoDxSubsidiado")+
  ggtitle("Serie temporal de atenciones NuevoDxSubsidiado")+
  geom_smooth(method = "lm", se = TRUE, color = "blue",formula = 'y ~ x')+
  scale_x_date(breaks = c(as.Date("2016-03-25"),
                          as.Date("2020-03-25"),
                          as.Date("2022-03-25")))+
  geom_line()+
  geom_point()+
  geom_vline(xintercept = as.Date("2020-03-25"),
             linetype = 2, color = 3, linewidth = 1);SerieTemoral


# Parte 2

# Convertir los datos en una serie de tiempo de 24 periodos anuales.
NuevoDxSubsidiado.ts <- ts(NuevoDxSubsidiado[,21], frequency=24, start=c(2016,6));NuevoDxSubsidiado.ts

# Ver los datos en una serie por año.# Ver los datos en una smax()erie por año.
seasonplot(NuevoDxSubsidiado.ts, col=rainbow(6), year.labels = TRUE, main = "Serie de tiempo de cada año de la serie NuevoDxSubsidiado", xlab = "Quincenas", ylab = "Número de atenciones")

# Ver ACF/PACF de SerieTemoral sin  diferenciar para ver tendencia y posible estacionalidad
acf2(NuevoDxSubsidiado.ts, main = "Autocorrelación de serie NuevoDxSubsidiado")

# Prueba de tendencia de la Serie
adf.test(NuevoDxSubsidiado.ts) #No es estacionaria

# Parte 3

# Convertir la serie en una serie estacionaria y graficarla
plot(diff(NuevoDxSubsidiado.ts),
     xlab = "Periodos", ylab = "Atenciones NuevoDxSubsidiados",
     main = "Serie temporal de atenciones NuevoDxSubsidiados con diferencia regular")


# Prueba de tendencia de la Serie Temporal Diferenciada
adf.test(diff(NuevoDxSubsidiado.ts))

# Ver ACF/PACF de SerieTemoralDiferenciada para ver posible estacionalidad
acf2(diff(NuevoDxSubsidiado.ts), main = "Serie temporal de atenciones NuevoDxSubsidiados con diferencia regular")# buscar si la serie presenta ciclos o estacionalidad

# Convertir la serie sin tendencia y sin efecto estacional
plot(diff(diff(NuevoDxSubsidiado.ts, lag = 24)),
     xlab = "Periodos", ylab = "Atenciones NuevoDxSubsidiado",
     main = "Serie temporal de atenciones NuevoDxSubsidiado diferenciada con D = 1 y d = 1")

# Ver ACF/PACF de Serie y diferenciar para quitar el efecto estacional
acf2(diff(diff(NuevoDxSubsidiado.ts,lag=24)), main = "Autocorrelación de serie NuevoDxSubsidiados diferenciada con D = 1 y d = 1") # lag de 24 por periodos estacionales al año
adf.test(diff(diff(NuevoDxSubsidiado.ts,lag=24)))


# Parte 4

#Posible modelo ARIMA(p,d,q)x(P,D,Q)
#ARIMA(2,1,1)x(1,1,1)

# Variable que representa peridos de sin intervencion a con intervencion
Intervencion <- NuevoDxSubsidiado$Intervencion_1;Intervencion
# [1] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [48] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [95] 0 0 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
# [142] 1 1 1

# Realizacion de proceso con parametros propuestos ARIMA(p,d,q)x(P,D,Q)

modelo1.1 = arima(NuevoDxSubsidiado.ts, xreg=Intervencion, order=c(2,1,1), seasonal=list(order=c(1,1,1), period=24));modelo1.1
modelo1.2 <- auto.arima(NuevoDxSubsidiado.ts, seasonal=TRUE, xreg=Intervencion, stepwise=TRUE, trace=TRUE, d = 1, D = 1, nmodels = 188)

summary(modelo1.1);summary(modelo1.2)
confint(modelo1.1);confint(modelo1.2)

# Vectores de criterios para de los modelos
Modelo1.1 <- c(summary(modelo1.1)$aic,summary(modelo1.1)$aicc,summary(modelo1.1)$bic)
Modelo1.2 <- c(summary(modelo1.2)$aic,summary(modelo1.2)$aicc,summary(modelo1.2)$bic)
criterio1 <- data.frame(Modelo1.1, Modelo1.2);rownames(criterio1) <- c("AIC", "AICC", "BIC");criterio1
accuracy(modelo1.1)#modelo1.1 ARIMA(3,1,1)x(1,1,1)
accuracy(modelo1.2)#modelo1.2 ARIMA(2,1,2)x(2,1,0)

# Verificacion de los residuales
checkresiduals(modelo1.1)
Box.test(modelo1.1$residuals, lag = 24, type = "Ljung-Box")

checkresiduals(modelo1.2)
Box.test(modelo1.2$residuals, lag = 24, type = "Ljung-Box")


# Mejor modelo propuesto
modelo1 <- modelo1.1 # ARIMA(3,1,1)x(1,1,1)

# Parte 5

# Realizacion de proceso automatico de parametros ARIMA(p,d,q)x(P,D,Q) con 0 < p,q < 5
modelo2 <- auto.arima(NuevoDxSubsidiado.ts, xreg=Intervencion, seasonal=TRUE, stepwise=TRUE, trace=TRUE, nmodels = 188, max.p = 5,max.q = 5);modelo2
summary(modelo2);confint(modelo2)


# Vectores de criterios para de los modelos
Modelo1 <- c(summary(modelo1)$aic,summary(modelo1)$aicc,summary(modelo1)$bic)
Modelo2 <- c(summary(modelo2)$aic,summary(modelo2)$aicc,summary(modelo2)$bic)
criterio2 <- data.frame(Modelo1, Modelo2);rownames(criterio2) <- c("AIC", "AICC", "BIC");criterio2
accuracy(modelo1)#modelo1 ARIMA(3,1,1)x(1,1,1)
accuracy(modelo2)#modelo2 ARIMA(2,1,1)x(2,0,0)

# Verificacion de los residuales
checkresiduals(modelo2)
Box.test(modelo2$residuals, lag = 24, type = "Ljung-Box")


# Parte 6

# Estimacion de contrafactual para los 48 periodos de intervencion.

modelo3 <- Arima(window(NuevoDxSubsidiado.ts, end=c(2020,5)), order=c(2,1,1), seasonal=list(order=c(1,1,1), period=24));summary(modelo3)
# Al no estimar pronosticos, se toma el modelo propuesto que es similar en pruebas de Ho.


# Parte 7

# Establecer los 48 periodos post-intervencion y combina serie con pronosticos
fc <- forecast::forecast(modelo3, h=48)
fc.ts <- ts(as.numeric(fc$mean), start=c(2020,6), frequency=24)
Modelo1_3 <- ts.union(NuevoDxSubsidiado.ts, fc.ts);Modelo1_3


# GRafico final de contrafactual
plot(Modelo1_3, type="l", plot.type="s", col=c('blue','red'),
     xlab="Quincenas", ylab="Atenciones NuevoDxSubsidiadoes",
     ylim = c(4000,18000),
     main = "Gráfico del contrafractual de la serie NuevoDxSubsidiado con diferencia neta en la intervención")
abline(v=2020.2, lty="dashed", col="gray")
abline(h=4534, lty="dashed", col="gray")
abline(h=10801, lty="dashed", col="gray")
brackets(x1 = 2020.2, y1 = 4534, x2 = 2020.2, y2 = 10801, h = 0.1, type = 3, col = "red", lwd = 2)
text(2019.6, 7700, cex=0.9, "6.267 atenciones", family = "serif")
