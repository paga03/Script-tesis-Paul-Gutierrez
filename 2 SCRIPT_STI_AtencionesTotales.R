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
Total <- read_excel("Series.xlsx", sheet = "Data");Total
SerieTotal <- as.data.frame(Total)
SerieTotal <- SerieTotal[,c(8,15)];SerieTotal
SerieTotal$Periodo <- as.Date(SerieTotal$Periodo)

# GRaficar la serie de tiempo

SerieTemoral <- ggplot(SerieTotal, aes(x = Periodo, y = Total)) +
  labs(x = "Periodos", y = "Atenciones Totales")+
  ggtitle("Serie temporal de atenciones totales de HTA por quincenas")+
  geom_smooth(method = "lm", se = TRUE, color = "blue",formula = 'y ~ x')+
  scale_x_date(breaks = c(as.Date("2016-03-25"),
                          as.Date("2020-03-25"),
                          as.Date("2022-03-25")))+
  scale_y_continuous(labels = function(x) format(x, scientific = FALSE))+
  geom_line()+
  geom_point()+
  geom_vline(xintercept = as.Date("2020-03-25"),
             linetype = 2, color = 3, linewidth = 1);SerieTemoral


# Parte 2

# Convertir los datos en una serie de tiempo de 24 periodos anuales.
Total.ts <- ts(Total[,15], frequency=24, start=c(2016,6));Total.ts


# Prueba de tendencia de la Serie
adf.test(Total.ts)


# Parte 3

# Convertir la serie en una serie estacionaria y graficarla
plot(diff(Total.ts),
     xlab = "Periodos", ylab = "Atenciones Totales",
     main = "Serie temporal diferenciada de \natenciones totales de HTA por quincenas")


# Prueba de tendencia de la Serie Temporal Diferenciada
adf.test(diff(Total.ts))


# Ver ACF/PACF de Serie Temporal Diferenciada para ver posible estacionalidad
acf2(diff(Total.ts), main = "Serie temporal diferenciada de atenciones totales de HTA por quincenas")# buscar si la serie presenta ciclos o estacionalidad

# Ver los datos en una serie por año.# Ver los datos en una serie por año.
seasonplot(Total.ts, col=rainbow(6), year.labels = TRUE, main = "Serie temporal de atenciones totales de HTA por quincenas", xlab = "Quincenas", ylab = "Número de atenciones")

# Convertir la serie sin tendencia y sin efecto estacional
plot(diff(diff(Total.ts, lag = 24)),
     xlab = "Periodos", ylab = "Atenciones totales",
     main = "Serie temporal con doble diferenciada de \natenciones totales de HTA por quincenas")

# Ver ACF/PACF de Serie diferenciada y con diferencia estacional
acf2(diff(diff(Total.ts,lag=24)),main = "Serie temporal con doble diferenciada de atenciones totales de HTA por quincenas con estacionalidad cada 24 periodos")# buscar si la serie presenta) # lag de 24 por periodos estacionales al año


# Parte 4

#Posible modelo ARIMA(p,d,q)x(P,D,Q)
#ARIMA(4,1,1)x(1,1,1)

# Variable que representa peridos de sin intervencion a con intervencion
Intervencion <- Total$Intervencion_1;Intervencion
# [1] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [48] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [95] 0 0 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
# [142] 1 1 1

# Realizacion de proceso con parametros propuestos y automaticos ARIMA(p,d,q)x(P,D,Q)

modelo1.1 = arima(Total.ts, xreg=Intervencion, order=c(4,1,1), seasonal=list(order=c(1,1,1), period=24));modelo1.1
modelo1.2 <- auto.arima(Total.ts, seasonal=TRUE, xreg=Intervencion, stepwise=FALSE, approximation = FALSE, trace=TRUE, d = 1, D = 1, nmodels = 188)
modelo1.3 <- auto.arima(Total.ts, seasonal=TRUE, xreg=Intervencion, stepwise=FALSE, approximation = FALSE, trace=TRUE, nmodels = 188)

summary(modelo1.1);summary(modelo1.2);summary(modelo1.3)
confint(modelo1.1);confint(modelo1.2);confint(modelo1.3)

# Vectores de criterios para de los modelos
Modelo1.1 <- c(summary(modelo1.1)$aic,summary(modelo1.1)$aicc,summary(modelo1.1)$bic)
Modelo1.2 <- c(summary(modelo1.2)$aic,summary(modelo1.2)$aicc,summary(modelo1.2)$bic)
Modelo1.3 <- c(summary(modelo1.3)$aic,summary(modelo1.3)$aicc,summary(modelo1.3)$bic)
criterio1 <- data.frame(Modelo1.1, Modelo1.2, Modelo1.3);rownames(criterio1) <- c("AIC", "AICC", "BIC");criterio1
accuracy(modelo1.1)#modelo1.1 ARIMA(4,1,1)x(1,1,1)
accuracy(modelo1.2)#modelo1.2 ARIMA(0,1,2)x(2,1,0)
accuracy(modelo1.3)#modelo1.3 ARIMA(0,1,2)x(2,0,0)


# Verificacion de los residuales
checkresiduals(modelo1.1);Box.test(modelo1.1$residuals, lag = 24, type = "Ljung-Box")

checkresiduals(modelo1.2);Box.test(modelo1.2$residuals, lag = 24, type = "Ljung-Box")

checkresiduals(modelo1.3);Box.test(modelo1.3$residuals, lag = 24, type = "Ljung-Box")


# Mejor modelo propuesto
modelo1.1 # SARIMA(4,1,1)x(1,1,1)

# Parte 6

# Estimacion de contrafactual para los 48 periodos de intervencion.

modelo2 <- Arima(window(Total.ts, end=c(2020,5)), order=c(4,1,1), seasonal=list(order=c(1,1,1), period=24));summary(modelo2)
confint(modelo2)
# Parte 7

# Establecer los 48 periodos post-intervencion y combina serie con pronosticos
fc <- forecast::forecast(modelo2, h=48)
fc.ts <- ts(as.numeric(fc$mean), start=c(2020,6), frequency=24)
Modelo1_2 <- ts.union(Total.ts, fc.ts);Modelo1_2


# GRafico de contrafactual
plot(Modelo1_2, type="l", plot.type="s", col=c('blue','red'),
     xlab="Quincenas", ylab="Atenciones totales",
     ylim = c(150000,600000),
     main = "Gráfico del contrafactual de la serie - Atenciones totales")
abline(v=2020.2, lty="dashed", col="gray")



# modelo final seleccionado SARIMA(4,1,1)x(1,1,1)
summary(modelo1.1);confint(modelo1.1)


# GRafico de modelo final con impacto
plot(Modelo1_2, type="l", plot.type="s", col=c('blue','red'),
     xlab="Quincenas", ylab="Atenciones Totales",
     ylim = c(150000,620000),
     main = "Gráfico del contrafactual de la serie - Atenciones totales")
abline(v=2020.2, lty="dashed", col="gray")
abline(h=326080, lty="dashed", col="gray")
abline(h=419581.8, lty="dashed", col="gray")
brackets(x1 = 2020.2, y1 = 326080, x2 = 2020.2, y2 = 419581.8, h = 0.1, type = 3, col = "red", lwd = 2)
text(2019.6, 371000, cex=0.9, "93.501 atenciones", family = "serif")



