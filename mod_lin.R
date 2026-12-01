# Modelos de regresion lineal

library(readxl)

# Importar los datos

url <- "https://raw.githubusercontent.com/taticorrea05/Articulo_regresion/main/datos.xlsx"

download.file(url, "datos.xlsx", mode = "wb")
datos <- read_excel("datos.xlsx")

# Variables de estudio

vo2_gas <- datos$VT1_GAS_VO2_ml_kg_min
vo2_hrvt <- datos$`HRVT_VO2_ml/kg/min`

hr_gas <- datos$VT1_GAS_HR_lpm
hr_hrvt <- datos$HRVT_HR_lpm

# Modelos de regresion lineal simple

modelo_vo2 <- lm(vo2_hrvt ~ vo2_gas)
summary(modelo_vo2)

modelo_hr <- lm(hr_hrvt ~ hr_gas)
summary(modelo_hr)

# Coeficientes de los modelos
coef(modelo_vo2)
coef(modelo_hr)

# Coeficientes de los modelos
coef(modelo_vo2)
coef(modelo_hr)

# Intervalos de confianza

confint(modelo_vo2)
confint(modelo_hr)

# Correlacion de Pearson

cor(vo2_gas, vo2_hrvt)
cor(hr_gas, hr_hrvt)

cor.test(vo2_gas, vo2_hrvt)
cor.test(hr_gas, hr_hrvt)

# Figura 2: Regresiones lineales

par(mfrow = c(2, 1))

# Figura 2A: Consumo de oxigeno

plot(vo2_gas, vo2_hrvt,
     main = "A. Consumo de oxigeno",
     xlab = "VT1 GAS (ml/kg/min)",
     ylab = "HRVT (ml/kg/min)",
     xlim = c(25, 65),
     ylim = c(25, 65),
     pch = 19)

abline(modelo_vo2, lwd = 2)
abline(a = 0, b = 1, col = "gray")

# Figura 2B: Frecuencia cardiaca

plot(hr_gas, hr_hrvt,
     main = "B. Frecuencia cardiaca",
     xlab = "VT1 GAS (lpm)",
     ylab = "HRVT (lpm)",
     xlim = c(100, 190),
     ylim = c(100, 190),
     pch = 19)

abline(modelo_hr, lwd = 2)
abline(a = 0, b = 1, col = "gray")

# Figura 3: Bland-Altman

# Consumo de oxigeno

promedio_vo2 <- (vo2_gas + vo2_hrvt) / 2
diferencia_vo2 <- vo2_gas - vo2_hrvt

media_vo2 <- mean(diferencia_vo2)
ds_vo2 <- sd(diferencia_vo2)

inferior_vo2 <- media_vo2 - 1.96 * ds_vo2
superior_vo2 <- media_vo2 + 1.96 * ds_vo2

# Frecuencia cardiaca

promedio_hr <- (hr_gas + hr_hrvt) / 2
diferencia_hr <- hr_gas - hr_hrvt

media_hr <- mean(diferencia_hr)
ds_hr <- sd(diferencia_hr)

inferior_hr <- media_hr - 1.96 * ds_hr
superior_hr <- media_hr + 1.96 * ds_hr

# Resultados de Bland-Altman

media_vo2
inferior_vo2
superior_vo2

media_hr
inferior_hr
superior_hr

# Figura 3A: Consumo de oxigeno

par(mfrow = c(2, 1))

plot(promedio_vo2, diferencia_vo2,
     main = "A. Bland-Altman VO2",
     xlab = "Promedio VO2",
     ylab = "Diferencia VO2",
     ylim = range(diferencia_vo2, inferior_vo2, superior_vo2),
     pch = 19)

abline(h = media_vo2, lwd = 2)
abline(h = inferior_vo2, lty = 2)
abline(h = superior_vo2, lty = 2)

# Figura 3B: Frecuencia cardiaca

plot(promedio_hr, diferencia_hr,
     main = "B. Bland-Altman HR",
     xlab = "Promedio HR",
     ylab = "Diferencia HR",
     ylim = range(diferencia_hr, inferior_hr, superior_hr),
     pch = 19)

abline(h = media_hr, lwd = 2)
abline(h = inferior_hr, lty = 2)
abline(h = superior_hr, lty = 2)

par(mfrow = c(1, 1))

# Coeficientes de determinacion
summary(modelo_vo2)$r.squared
summary(modelo_hr)$r.squared

# Coeficientes de determinacion
summary(modelo_vo2)$r.squared
summary(modelo_hr)$r.squared
