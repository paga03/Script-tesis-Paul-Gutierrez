################################################################
# Codigo de datos de consultas Totales #			                                #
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
TotalSubsidiado <- read_excel("Series.xlsx", sheet = "Data");TotalSubsidiado
SerieTotalSubsidiado <- as.data.frame(TotalSubsidiado)
SerieTotalSubsidiado <- SerieTotalSubsidiado[,c(8,23)];SerieTotalSubsidiado
SerieTotalSubsidiado$Periodo <- as.Date(SerieTotalSubsidiado$Periodo)

# GRaficar la serie de tiempo "TotalSubsidiado"

SerieTemoral <- ggplot(SerieTotalSubsidiado, aes(x = Periodo, y = Total.Subsidiado)) +
  labs(x = "Periodos", y = "Atenciones TotalSubsidiado")+
  ggtitle("Serie temporal de atenciones TotalSubsidiado")+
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
TotalSubsidiado.ts <- ts(TotalSubsidiado[,23], frequency=24, start=c(2016,6));TotalSubsidiado.ts


# Ver los datos en una serie por año.# Ver los datos en una serie por año.
seasonplot(TotalSubsidiado.ts, col=rainbow(6), year.labels = TRUE, main = "Serie de tiempo de cada año de la serie TotalSubsidiado", xlab = "Quincenas", ylab = "Número de atenciones")

# Ver ACF/PACF de SerieTemoral sin  diferenciar para ver tendencia y posible estacionalidad
acf2(TotalSubsidiado.ts, main = "Autocorrelación de serie TotalSubsidiado")


# Prueba de tendencia de la Serie
adf.test(TotalSubsidiado.ts)

# Parte 3

# Convertir la serie en una serie estacionaria y graficarla
plot(diff(TotalSubsidiado.ts),
     xlab = "Periodos", ylab = "Atenciones TotalSubsidiado",
     main = "Serie Temporal de atenciones TotalSubsidiado con diferencia regular")


# Prueba de tendencia de la Serie Temporal Diferenciada
adf.test(diff(TotalSubsidiado.ts))


# Ver ACF/PACF de SerieTemoralDiferenciada para ver posible estacionalidad
acf2(diff(TotalSubsidiado.ts), main = "Autocorrelación de serie TotalSubsidiado con diferencia regular")# buscar si la serie presenta ciclos o estacionalidad


# Convertir la serie sin tendencia y sin efecto estacional
plot(diff(diff(TotalSubsidiado.ts, lag = 24)),
     xlab = "Periodos", ylab = "Atenciones TotalSubsidiado",
     main = "Serie temporal de atenciones TotalSubsidiado diferenciada con D = 1 y d = 1")

# Ver ACF/PACF de Serie y diferenciar para quitar el efecto estacional
acf2(diff(diff(TotalSubsidiado.ts,lag=24)),main = "Autocorrelación de serie TotalSubsidiado diferenciada con D = 1 y d = 1") # lag de 24 por periodos estacionales al año
adf.test(diff(diff(TotalSubsidiado.ts,lag=24)))


# Parte 4

#Posible modelo ARIMA(p,d,q)x(P,D,Q)
#ARIMA(2,1,1)x(1,1,1)

# Variable que representa peridos de sin intervencion a con intervencion
Intervencion <- TotalSubsidiado$Intervencion_1;Intervencion
# [1] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [48] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [95] 0 0 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
# [142] 1 1 1

# Realizacion de proceso con parametros propuestos ARIMA(p,d,q)x(P,D,Q)

modelo1.1 = arima(TotalSubsidiado.ts, xreg=Intervencion, order=c(2,1,1), seasonal=list(order=c(1,1,1), period=24));modelo1.1
modelo1.2 <- auto.arima(TotalSubsidiado.ts, seasonal=TRUE, xreg=Intervencion, stepwise=TRUE, trace=TRUE, d = 1, D = 1, nmodels = 188)

summary(modelo1.1);summary(modelo1.2)
confint(modelo1.1);confint(modelo1.2)

# Vectores de criterios para de los modelos
Modelo1.1 <- c(summary(modelo1.1)$aic,summary(modelo1.1)$aicc,summary(modelo1.1)$bic)
Modelo1.2 <- c(summary(modelo1.2)$aic,summary(modelo1.2)$aicc,summary(modelo1.2)$bic)
criterio1 <- data.frame(Modelo1.1, Modelo1.2);rownames(criterio1) <- c("AIC", "AICC", "BIC");criterio1
accuracy(modelo1.1)#modelo1.1 ARIMA(2,1,1)x(1,1,1)
accuracy(modelo1.2)#modelo1.2 ARIMA(2,1,2)x(2,1,1)

# Verificacion de los residuales
checkresiduals(modelo1.1)
Box.test(modelo1.1$residuals, lag = 24, type = "Ljung-Box")

checkresiduals(modelo1.2)
Box.test(modelo1.2$residuals, lag = 24, type = "Ljung-Box")


# Mejor modelo propuesto
modelo1 <- modelo1.1 # ARIMA(2,1,1)x(1,1,1)

# Parte 5

# Realizacion de proceso automatico de parametros ARIMA(p,d,q)x(P,D,Q) con 0 < p,q < 5
modelo2 <- auto.arima(TotalSubsidiado.ts, xreg=Intervencion, seasonal=TRUE, stepwise=TRUE, trace=TRUE, nmodels = 188, max.p = 5,max.q = 5);modelo2
summary(modelo2);confint(modelo2)


# Vectores de criterios para de los modelos
Modelo1 <- c(summary(modelo1)$aic,summary(modelo1)$aicc,summary(modelo1)$bic)
Modelo2 <- c(summary(modelo2)$aic,summary(modelo2)$aicc,summary(modelo2)$bic)
criterio2 <- data.frame(Modelo1, Modelo2);rownames(criterio2) <- c("AIC", "AICC", "BIC");criterio2
accuracy(modelo1)#modelo1 ARIMA(2,1,1)x(1,1,1)
accuracy(modelo2)#modelo2 ARIMA(0,1,1)x(0,0,2)

# Verificacion de los residuales
checkresiduals(modelo2)
Box.test(modelo2$residuals, lag = 24, type = "Ljung-Box")


# Parte 6

# Estimacion de contrafactual para los 48 periodos de intervencion.

modelo3 <- Arima(window(TotalSubsidiado.ts, end=c(2020,5)), order=c(2,1,1), seasonal=list(order=c(1,1,1), period=24));summary(modelo3)

# Parte 7

# Establecer los 48 periodos post-intervencion y combina serie con pronosticos
fc <- forecast::forecast(modelo3, h=48)
fc.ts <- ts(as.numeric(fc$mean), start=c(2020,6), frequency=24)
Modelo1_3 <- ts.union(TotalSubsidiado.ts, fc.ts);Modelo1_3


# GRafico final de contrafactual
plot(Modelo1_3, type="l", plot.type="s", col=c('blue','red'),
     xlab="Quincenas", ylab="Atenciones TotalSubsidiado",
     ylim = c(50000,270000),
     main = "Gráfico del contrafractual de la serie TotalSubsidiado con diferencia neta en la intervención")
abline(v=2020.2, lty="dashed", col="gray")
abline(h=125594, lty="dashed", col="gray")
abline(h=196105 , lty="dashed", col="gray")
brackets(x1 = 2020.2, y1 = 125594 , x2 = 2020.2, y2 = 196105, h = 0.1, type = 3, col = "red", lwd = 2)
text(2019.6, 160000, cex=0.9, "70.511 atenciones", family = "serif")
