
TotalHombre <- read_excel("Series.xlsx", sheet = "Data");TotalHombre
SerieTotalHombre <- as.data.frame(TotalHombre)
SerieTotalHombre <- SerieTotalHombre[,c(8,18)];SerieTotalHombre
SerieTotalHombre$Periodo <- as.Date(SerieTotalHombre$Periodo)

TotalMujer <- read_excel("Series.xlsx", sheet = "Data");TotalMujer
SerieTotalMujer <- as.data.frame(TotalMujer)
SerieTotalMujer <- SerieTotalMujer[,c(8,19)];SerieTotalMujer
SerieTotalMujer$Periodo <- as.Date(SerieTotalMujer$Periodo)

TotalSexo <- read_excel("Series.xlsx", sheet = "Data");TotalSexo
TotalSexo <- as.data.frame(TotalSexo)
TotalSexo <- TotalSexo[,c(8,18,19)];TotalSexo
TotalSexo$Periodo <- as.Date(TotalSexo$Periodo)
TotalSexo


SerieTemporal <- ggplot(TotalSexo, aes(x = Periodo)) +
  geom_line(aes(y = Total.Hombres, color = "Hombres"),linewidth = 1) +
  geom_line(aes(y = Total.Mujeres,  color = "Mujeres"),linewidth = 1) +
  geom_point(aes(y = Total.Hombres, color = "Hombres"),size = 2) +
  geom_point(aes(y = Total.Mujeres,  color = "Mujeres"),size = 2) +
  geom_vline(xintercept = as.Date("2020-03-25"),
             linetype = "dashed",se = TRUE,color = 3,linewidth = 1) +
  scale_x_date(breaks = as.Date(c(
    "2016-03-25",
    "2020-03-25",
    "2022-03-25"))) +
  labs(title = "Serie temporal de atenciones por sexo",
    x = "Periodo",
    y = "Atenciones totales",
    color = "Sexo") +
  
  theme(legend.position = "bottom");SerieTemporal

#**********************************

TotalContributivo <- read_excel("Series.xlsx", sheet = "Data");TotalContributivo
SerieTotalContributivo <- as.data.frame(TotalContributivo)
SerieTotalContributivo <- SerieTotalContributivo[,c(8,22)];SerieTotalContributivo
SerieTotalContributivo$Periodo <- as.Date(SerieTotalContributivo$Periodo)

TotalSubsidiado <- read_excel("Series.xlsx", sheet = "Data");TotalSubsidiado
SerieTotalSubsidiado <- as.data.frame(TotalSubsidiado)
SerieTotalSubsidiado <- SerieTotalSubsidiado[,c(8,23)];SerieTotalSubsidiado
SerieTotalSubsidiado$Periodo <- as.Date(SerieTotalSubsidiado$Periodo)

TotalRegimen <- read_excel("Series.xlsx", sheet = "Data");TotalRegimen
TotalRegimen <- as.data.frame(TotalRegimen)
TotalRegimen <- TotalRegimen[,c(8,22,23)];TotalRegimen
TotalRegimen$Periodo <- as.Date(TotalRegimen$Periodo)

SerieTemporal <- ggplot(TotalRegimen, aes(x = Periodo)) +
  geom_line(aes(y = Total.Contributivo, color = "Contributivo"),linewidth = 1) +
  geom_line(aes(y = Total.Subsidiado,  color = "Subsidiado"),linewidth = 1) +
  geom_point(aes(y = Total.Contributivo, color = "Contributivo"),size = 2) +
  geom_point(aes(y = Total.Subsidiado,  color = "Subsidiado"),size = 2) +
  geom_vline(xintercept = as.Date("2020-03-25"),
             linetype = "dashed",se = TRUE,color = 3,linewidth = 1) +
  scale_x_date(breaks = as.Date(c(
    "2016-03-25",
    "2020-03-25",
    "2022-03-25"))) +
  labs(title = "Serie temporal de atenciones por régimen",
       x = "Periodo",
       y = "Atenciones totales",
       color = "Régimen") +
  
  theme(legend.position = "bottom");SerieTemporal

#**********************************

NuevoDxSexo <- read_excel("Series.xlsx", sheet = "Data");NuevoDxSexo
NuevoDxSexo <- as.data.frame(NuevoDxSexo)
NuevoDxSexo <- NuevoDxSexo[,c(8,16,17)];NuevoDxSexo
NuevoDxSexo$Periodo <- as.Date(NuevoDxSexo$Periodo)
NuevoDxSexo


SerieTemporal <- ggplot(NuevoDxSexo, aes(x = Periodo)) +
  geom_line(aes(y = Nuevos.Dx.hombres, color = "Hombres"),linewidth = 1) +
  geom_line(aes(y = Nuevos.Dx.mujeres,  color = "Mujeres"),linewidth = 1) +
  geom_point(aes(y = Nuevos.Dx.hombres, color = "Hombres"),size = 2) +
  geom_point(aes(y = Nuevos.Dx.mujeres,  color = "Mujeres"),size = 2) +
  geom_vline(xintercept = as.Date("2020-03-25"),
             linetype = "dashed",se = TRUE,color = 3,linewidth = 1) +
  scale_x_date(breaks = as.Date(c(
    "2016-03-25",
    "2020-03-25",
    "2022-03-25"))) +
  labs(title = "Serie temporal de atenciones con dianóstico nuevo confirmado de HTA segun el sexo",
       x = "Periodo",
       y = "Atenciones con Dx nuevo de HTA",
       color = "Sexo") +
  
  theme(legend.position = "bottom");SerieTemporal

#**********************************

NuevoDxRegimen <- read_excel("Series.xlsx", sheet = "Data");NuevoDxRegimen
NuevoDxRegimen <- as.data.frame(NuevoDxRegimen)
NuevoDxRegimen <- NuevoDxRegimen[,c(8,20,21)];NuevoDxRegimen
NuevoDxRegimen$Periodo <- as.Date(NuevoDxRegimen$Periodo)

SerieTemporal <- ggplot(NuevoDxRegimen, aes(x = Periodo)) +
  geom_line(aes(y = Nuevos.Dx.Contributivo, color = "Contributivo"),linewidth = 1) +
  geom_line(aes(y = Nuevos.Dx.Subsidiado,  color = "Subsidiado"),linewidth = 1) +
  geom_point(aes(y = Nuevos.Dx.Contributivo, color = "Contributivo"),size = 2) +
  geom_point(aes(y = Nuevos.Dx.Subsidiado,  color = "Subsidiado"),size = 2) +
  geom_vline(xintercept = as.Date("2020-03-25"),
             linetype = "dashed",se = TRUE,color = 3,linewidth = 1) +
  scale_x_date(breaks = as.Date(c(
    "2016-03-25",
    "2020-03-25",
    "2022-03-25"))) +
  labs(title = "Serie temporal de atenciones con dianóstico nuevo confirmado de HTA segun el régimen de salud",
       x = "Periodo",
       y = "Atenciones con Dx nuevo de HTA",
       color = "Régimen") +
  
  theme(legend.position = "bottom");SerieTemporal



