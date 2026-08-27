library(rio)
library(corrplot)
library(car)
library(dplyr)
library(forecast)
library(MASS)
library(sandwich)
library(lmtest)     
library(ggplot2)
library(dplyr)

########################
## SEPARAR DATA NUEVA ##
########################

data <- import(file.choose())
data <- data[complete.cases(data), ]
data$month <- as.factor(data$month)
data$datetime <- as.Date(data$datetime)
data <- data[order(data$datetime), ]

n <- nrow(data)
n10 <- ceiling(0.10 * n)
data_new <- data[(n - n10 + 1):n, ]
data <- data[1:(n - n10), ]


######################
## SPLIT TRAIN TEST ##
######################

set.seed(69420)
n <- nrow(data)
idx <- 1:floor(0.8*n)

train <- data[idx, ]
test  <- data[-idx, ]

dim(train)
dim(test)

#########################
## ANALISIS PRELIMINAR ##
#########################

corrplot(cor(train %>% select(where(is.numeric)) ,use="complete.obs"))
cor(train$MP2_5, train$vel_viento_max, use="complete.obs")
cor(train$MP2_5, train$oeste_este_mean, use="complete.obs")

boxplot(MP2_5  ~  year, data=train)
boxplot(MP2_5  ~  month, data=train)
boxplot(MP2_5  ~  weekday, data=train)
plot(MP2_5  ~  humedad_mean_bc, data=train)
plot(MP2_5  ~  temperatura_mean, data=train)
plot(MP2_5  ~  vel_viento_mean, data=train)
plot(MP2_5  ~  oeste_este_mean, data=train)
plot(MP2_5  ~  sur_norte_mean, data=train)


hist(train$MP2_5)
hist(train$humedad_mean)
hist(train$temperatura_mean)
hist(train$vel_viento_mean)
hist(train$oeste_este_mean)
hist(train$sur_norte_mean)

add_columns <- function(df) {
  df$summer <- as.numeric(df$month %in% c(1, 2, 12, 11))
  df$weird_months <- as.numeric(df$month %in% c(4, 5, 6, 7))
  return(df)
}

train <- add_columns(train)

###################
## TRANSFORMADAS ##
###################

make_positive_vars <- function(df) {
  df$temperatura_mean_tras <- df$temperatura_mean + 1.81
  df$oeste_este_mean_tras <- df$oeste_este_mean + 0.93
  df$sur_norte_mean_tras <- df$sur_norte_mean + 0.94
  df$MP2_5_tras <- df$MP2_5 + 0.0000001
  return(df)
}

train <- make_positive_vars(train)

labmda <- BoxCox.lambda(train$MP2_5)
train$MP_trans <- BoxCox(train$MP2_5, labmda)

bc1 <- powerTransform(cbind(humedad_mean, temperatura_mean_tras, vel_viento_mean, oeste_este_mean_tras, sur_norte_mean_tras) ~ 1, train)
lambdas <- bc1$lambda

train$humedad_mean_bc <- bcPower(train$humedad_mean, lambdas["humedad_mean"])
train$temperatura_mean_bc <- bcPower(train$temperatura_mean_tras, lambdas["temperatura_mean_tras"])
train$vel_viento_mean_bc <- bcPower(train$vel_viento_mean, lambdas["vel_viento_mean"])
train$oeste_este_mean_bc <- bcPower(train$oeste_este_mean_tras, lambdas["oeste_este_mean_tras"])
train$sur_norte_mean_bc <- bcPower(train$sur_norte_mean_tras, lambdas["sur_norte_mean_tras"])

plot(MP2_5  ~  humedad_mean_bc, data=train)
plot(MP2_5  ~  temperatura_mean_bc, data=train)
plot(MP2_5  ~  vel_viento_mean_bc, data=train)
plot(MP2_5  ~  oeste_este_mean_bc, data=train)
plot(MP2_5  ~  sur_norte_mean_bc, data=train)


######################
## ELECCCION MODELO ##
######################

train <- train %>%
  group_by(year) %>% 
  mutate(MP_trans_lag1 = lag(MP_trans, n = 1)) %>%
  ungroup()

train <- train[!is.na(train$MP_trans_lag1), ]

mod_completo <- lm(MP_trans ~ ., data= subset(train_lag365, select = -c(MP_trans_prev_year, weekday, month, MP2_5, MP2_5_tras)))

library(lubridate)
summary(mod_completo)

train <- train %>%
  arrange(datetime) %>% # Asegurarse de que esté ordenado por fecha
  # Usamos group_by(year) en el lag diario, pero para el lag anual,
  # debemos tratar toda la serie completa.
  mutate(MP_trans_prev_year = lag(MP_trans, n = 365))

# 2. Revisar cuántos valores NA se introdujeron
# Las primeras 365 filas (correspondientes al primer año) tendrán NA.
# Estos deben ser eliminados antes de entrenar el modelo.

n_na_prev_year <- sum(is.na(train$MP_trans_prev_year))
print(paste("Número de filas con NA en el lag anual:", n_na_prev_year))

# 3. Filtrar los valores NA (necesario si vas a usar esta variable)
train_lag365 <- train[!is.na(train$MP_trans_prev_year), ]



aic_both <- stepAIC(mod_completo, direction = "both")
aic_forward <- stepAIC(mod_completo, direction = "forward")
aic_backward <- stepAIC(mod_completo, direction = "backward")

bic_both <- step(mod_completo, k = log(n), direction = "both")
bic_forward <- step(mod_completo, k = log(n), direction = "forward")
bic_backward <- step(mod_completo, k = log(n), direction = "backward")

mod_vacio <- lm(MP_trans ~ 1, data = train)

modelos <- list(
  aic_both = aic_both,
  aic_forward = aic_forward,
  aic_backward = aic_backward,
  bic_both = bic_both,
  bic_forward = bic_forward,
  bic_backward = bic_backward
)

for(mod in modelos) {
  print("--------------------")
  print(summary(mod)$r.squared)
  print(max(summary(mod)$coefficients[, "Pr(>|t|)"]))
}

summary(bic_backward)
vif(bic_backward)

mod_red <- lm(MP_trans ~ year + humedad_mean + temperatura_max + vel_viento_max + oeste_este_mean
                + sur_norte_mean + MP_trans_lag1 + weird_months, data = train)

summary(mod_red)
vif(mod_red)

library(sandwich)
coeftest(mod_red, vcov = vcovHC(mod_red, type = "HC3"))
# SACAMOS humedad_mean (no es significativo)
mod_final <- update(mod_red, . ~ . - humedad_mean)
summary(mod_final)



#######################
## Revisar Supuestos ##
#######################

res <- residuals(mod_final)

# PONER ESTE GRAFICO
par(mfrow=c(1,1))
hist(res, breaks = 30, freq = FALSE, xlab = "Residuos", ylab = "Densidad",main="Histograma de residuos",col="purple")
x <- seq(min(res), max(res), length = 100)
y <- dnorm(x, mean = mean(res), sd = sd(res))
lines(x, y, lwd = 2, lty = 2)
legend("topright",
       legend = "Curva normal", lwd = 2, lty = 2)



par(mfrow = c(2,2))
plot(mod_final)
par(mfrow = c(1, 1))


## Tests de hipótesis
# Normalidad
shapiro.test(res)$p.value  
ks.test(res, "pnorm", mean = mean(res), sd = sd(res))$p.value
tseries::jarque.bera.test(res)
# NO PASA NINGUNO 

# Test homocedasticidad
lmtest::bptest(mod_final)$p.value

# Test autocorrelación
acf(res, main ="ACF of Residuals")
lmtest::dwtest(mod_final)
Box.test(res, lag = 10, type = "Ljung-Box")


########################
## Corrección Robusta ##
########################

V_HC3 <- vcovHC(mod_final, type = "HC3")

se_classic <- sqrt(diag(vcov(mod_final)))
se_HC3 <- sqrt(diag(V_HC3))
cbind(mod = se_classic, HC3 = se_HC3)

T1 <- mod_final$coef/se_classic
T2 <- mod_final$coef/se_HC3

rbind(round(2*(1-pt(abs(T1), df = mod_final$df)),6),
      round(2*(1-pt(abs(T2), df = mod_final$df)),6))

coef_HC3 <- cbind(
  l = mod_final$coef - qnorm(0.975) * se_HC3,
  u = mod_final$coef + qnorm(0.975) * se_HC3
)

coef_orig <- cbind(
  l = mod_final$coef - qnorm(0.975) * se_classic,
  u = mod_final$coef + qnorm(0.975) * se_classic
)

coef_HC3
coef_orig


### Evaluación de test y data_new

# orden temporal
train <- train %>% arrange(datetime)
test  <- test  %>% arrange(datetime)
data_new <- data_new %>% arrange(datetime)

# weird_months
add_weird <- function(df) {
  df$month <- as.factor(df$month)
  df$weird_months <- as.numeric(df$month %in% c(4, 5, 6, 7))
  df
}

test <- add_weird(test)
data_new <- add_weird(data_new)

# Transformar MP2_5 a MP_trans 
eps <- 1e-7
test$MP_trans <- forecast::BoxCox(test$MP2_5 + eps, labmda)
data_new$MP_trans <- forecast::BoxCox(data_new$MP2_5 + eps, labmda)

# Lag-1 de MP_trans 
#test
last_train_MPtrans <- tail(train$MP_trans, 1)
test$MP_trans_lag1 <- c(last_train_MPtrans, head(test$MP_trans, -1))
#data_new
last_test_MPtrans <- tail(test$MP_trans, 1)
data_new$MP_trans_lag1 <- c(last_test_MPtrans, head(data_new$MP_trans, -1))

# Predicción en escala transformada
pred_test_trans <- predict(mod_final, newdata = test)
pred_new_trans  <- predict(mod_final, newdata = data_new)

# Volver a escala og
pred_test <- forecast::InvBoxCox(pred_test_trans, labmda) - eps
pred_new  <- forecast::InvBoxCox(pred_new_trans,  labmda) - eps

# Métricas
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))
mae  <- function(y, yhat) mean(abs(y - yhat), na.rm = TRUE)

y_test <- test$MP2_5
y_new  <- data_new$MP2_5

RMSE_test <- rmse(y_test, pred_test)
MAE_test  <- mae(y_test, pred_test)

RMSE_new <- rmse(y_new, pred_new)
MAE_new  <- mae(y_new, pred_new)

RMSE_test
MAE_test
RMSE_new
MAE_new
