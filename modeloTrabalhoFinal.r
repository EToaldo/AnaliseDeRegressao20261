# Pacotes
library(readxl)
library(hnp)
library(lmtest)
library(car)
library(tseries)
library(corrplot)
library(sandwich)

# Descritiva
dados <- read_excel("Folds5x2_pp.xlsx")

head(dados)
summary(dados)
pairs(dados, panel = panel.smooth)
cor(dados)


fit1 <- lm(PE ~ AT + V + AP + RH, data = dados)
summary(fit1)
step(fit1)

# TESTES DE DIAGNÓSTICO / MODELO 1
resettest(fit1)

bptest(fit1, studentize = TRUE)
dwtest(fit1)
vif(fit1)
jarque.bera.test(resid(fit1))
coeftest(fit1, vcov = vcovHC(fit1, type = "HC3"))

# GRÁFICOS DE DIAGNÓSTICO / MODELO 1

# Resíduos Studentizados
rstud1 <- rstudent(fit1)
plot(rstud1, type = "p", pch = "+",
     main = "Resíduos Studentizados", xlab = "Índice")
abline(h = c(-2, 0, 2), lty = 3)

# Alavancagem

n <- nrow(dados)
p <- length(coef(fit1))

hat <- hatvalues(fit1)
limite_hat <- 2 * p / n
plot(hat, ylab = "Alavancagem", main = "Alavancagem")
abline(h = limite_hat, col = "red", lty = 2)

# Distância de Cook

cook <- cooks.distance(fit1)
limite_cook <- 4 / n
plot(cook, ylab = "Distância de Cook", main = "Distância de Cook")
abline(h = limite_cook, col = "red", lty = 2)

# DFFITS

dff <- dffits(fit1)
limite_dff <- 2 * sqrt(p / n)
plot(dff, ylab = "DFFITS", main = "DFFITS")
abline(h = c(-limite_dff, limite_dff), col = "red", lty = 2)

# Envelope Simulado
hnp(fit1, resid.type = "student", halfnormal = FALSE, main = "Envelope Simulado")


# |rstudent| > 3

outliers1 <- which(abs(rstudent(fit1)) > 3)
dados2 <- dados[-outliers1, ]
fit2 <- lm(PE ~ AT + V + AP + RH, data = dados2)

# TESTES DE DIAGNÓSTICO / MODELO 2 
resettest(fit2)
bptest(fit2)
coeftest(fit2, vcov = vcovHC(fit2, type = "HC3"))

# GRÁFICOS DE DIAGNÓSTICO / MODELO 2 

rstud2 <- rstudent(fit2)
plot(rstud2, type = "p", pch = "+",
     main = "Resíduos Studentizados (final)", xlab = "Índice")
abline(h = c(-2, 0, 2), lty = 3)

hnp(fit2, resid.type = "student", halfnormal = FALSE,
    main = "Envelope Simulado (final)")



