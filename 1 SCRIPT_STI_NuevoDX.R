################################################################
# Codigo de datos de consultas NuevoDx #			                                #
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
NuevoDx <- read_excel("Series.xlsx", sheet = "Data");NuevoDx
SerieNuevoDx <- as.data.frame(NuevoDx)
SerieNuevoDx <- SerieNuevoDx[,c(8,14)];SerieNuevoDx$Nuevos.Dx;SerieNuevoDx$Nuevos.Dx
SerieNuevoDx$Periodo <- as.Date(SerieNuevoDx$Periodo)

# GRaficar la serie de tiempo "NuevoDx"

SerieTemoral <- ggplot(SerieNuevoDx, aes(x = Periodo, y = Nuevos.Dx)) +
  labs(x = "Periodos", y = "Atenciones con Dx nuevos")+
  ggtitle("Serie temporal de atenciones con Dx nuevos asociados a HTA")+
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
NuevoDx.ts <- ts(NuevoDx[,14], frequency=24, start=c(2016,6));NuevoDx.ts

# Prueba de tendencia de la Serie
adf.test(NuevoDx.ts)


# Parte 3

# Convertir la serie en una serie estacionaria y graficarla
plot(diff(NuevoDx.ts),
     xlab = "Periodos", ylab = "Atenciones con Dx nuevos",
     main = "Serie Temporal diferenciada de atenciones con Dx nuevos")


# Prueba de tendencia de la Serie Temporal Diferenciada
adf.test(diff(NuevoDx.ts))

# Ver ACF/PACF de SerieTemoralDiferenciada para ver posible estacionalidad
acf2(diff(NuevoDx.ts),main = "Función de autocorrelación de serie diferenciada de atenciones con Dx nuevos")# buscar si la serie presenta ciclos o estacionalidad

# Ver los datos en una serie por año.# Ver los datos en una smax()erie por año.
seasonplot(NuevoDx.ts, col=rainbow(6), year.labels = TRUE, main = "Serie de tiempo diferenciada anual - Atenciones con Nuevo Dx HTA", xlab = "Quincenas", ylab = "Número de atenciones")

# Convertir la serie sin tendencia y sin efecto estacional
plot(diff(diff(NuevoDx.ts, lag = 24)),
     xlab = "Periodos", ylab = "Atenciones con Dx nuevos",
     main = "Serie Temporal diferenciada regular y estacionalmente de atenciones con Dx nuevos")

# Ver ACF/PACF de Serie y diferenciar para quitar el efecto estacional
acf2(diff(diff(NuevoDx.ts,lag=24)),main = "Serie Temporal diferenciada regular y estacionalmente de atenciones con Dx nuevos") # lag de 24 por periodos estacionales al año
adf.test(diff(diff(NuevoDx.ts,lag=24)))


# Parte 4

#Posible modelo ARIMA(p,d,q)x(P,D,Q)
#ARIMA(1,1,1)x(1,1,1)

# Variable que representa peridos de sin intervencion a con intervencion
Intervencion <- NuevoDx$Intervencion_1;Intervencion
# [1] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [48] 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
# [95] 0 0 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1
# [142] 1 1 1

# Realizacion de proceso con parametros propuestos ARIMA(p,d,q)x(P,D,Q)

modelo1.1 = arima(NuevoDx.ts, xreg=Intervencion, order=c(1,1,1), seasonal=list(order=c(1,1,1), period=24));modelo1.1
modelo1.2 <- auto.arima(NuevoDx.ts, seasonal=TRUE, xreg=Intervencion, stepwise=FALSE, approximation = FALSE, trace=TRUE,d = 1, D = 1, nmodels = 188)


summary(modelo1.1);summary(modelo1.2)
confint(modelo1.1);confint(modelo1.2)

# Vectores de criterios para de los modelos
Modelo1.1 <- c(summary(modelo1.1)$aic,summary(modelo1.1)$aicc,summary(modelo1.1)$bic)
Modelo1.2 <- c(summary(modelo1.2)$aic,summary(modelo1.2)$aicc,summary(modelo1.2)$bic)
criterio1 <- data.frame(Modelo1.1, Modelo1.2);rownames(criterio1) <- c("AIC", "AICC", "BIC");criterio1
accuracy(modelo1.1)#modelo1.1 ARIMA(1,1,1)x(1,1,1)
accuracy(modelo1.2)#modelo1.2 ARIMA(0,1,4)x(1,1,0)

# Verificacion de los residuales
checkresiduals(modelo1.1);Box.test(modelo1.1$residuals, lag = 24, type = "Ljung-Box")

checkresiduals(modelo1.2);Box.test(modelo1.2$residuals, lag = 24, type = "Ljung-Box")


# Mejor modelo propuesto
modelo1.2 # ARIMA(0,1,4)x(1,1,0)


# Parte 5
# Estimacion de contrafactual para los 48 periodos de intervencion.

modelo2 <- Arima(window(NuevoDx.ts, end=c(2020,5)), order=c(0,1,4), seasonal=list(order=c(1,1,0), period=24));summary(modelo2)
confint(modelo2)


# Parte 7

# Establecer los 48 periodos post-intervencion y combina serie con pronosticos
fc <- forecast::forecast(modelo2, h=48)
fc.ts <- ts(as.numeric(fc$mean), start=c(2020,6), frequency=24)
Modelo1_2 <- ts.union(NuevoDx.ts, fc.ts);Modelo1_2


# GRafico final de contrafactual
plot(Modelo1_2, type="l", plot.type="s", col=c('blue','red'),
     xlab="Quincenas", ylab="Atenciones de NuevoDx",
     ylim = c(0,50000),
     main = "Gráfico de contrafactual - Atenciones con Dx nuevos")
abline(v=2020.2, lty="dashed", col="gray")


# modelo final seleccionado SARIMA(4,1,1)x(1,1,1)
summary(modelo1.2);confint(modelo1.2)


# GRafico final de contrafactual
plot(Modelo1_2, type="l", plot.type="s", col=c('blue','red'),
     xlab="Quincenas", ylab="Atenciones de NuevoDx",
     ylim = c(0,50000),
     main = "Gráfico de evaluacion de impacto de la serie - Atenciones con Dx nuevos")
abline(v=2020.2, lty="dashed", col="gray")
abline(h=11429, lty="dashed", col="gray")
abline(h=20358.52, lty="dashed", col="gray")
brackets(x1 = 2020.1, y1 = 11429, x2 = 2020.1, y2 = 20358.52, h = 0.1, type = 3, col = "red", lwd = 2)
text(2020.1, 9900, cex=0.9, "8.929 atenciones", family = "serif")


