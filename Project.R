all <- read.csv("C:/Users/ASUS/Desktop/GWU/Time Series/Project/yellow_stone.csv",header = TRUE)
attach(all)
head(all)
install.packages("forecast")
library(forecast)
install.packages("Metrics")
library(Metrics)
# acf pacf
acf(Visits,col="blue",lag=12)
pacf(Visits,col="blue",lag=12)
Target <- log(all$Visits)
V = ts(data=Target, start=c(1986, 1), frequency=12)
length(V)
plot.ts(V,
        col = "blue",
        ylab = "log(visits)",
        main = "Monthly Visits to Yellowstone National Park Jan 1986 - Dec 2016")
acf(V,col='blue',lag=12)
pacf(V,col='blue',lag=12)
# First difference of the series
Visit <- diff(log(Visits),lag=12)

#Partial ACF
par(mfrow=c(1,1))
acf(Visit,col="blue")
pacf(Visit,col="blue")


# boxplot
boxplot(log(Visits)~month)
n_Visits <- log(Visits)[1:(372-72)]
n_MONTH <- month[1:(372-72)]
n_averagetemp <- averagetemperature[1:(372-72)]
n_totalprecipitation <- totalprecipitation[1:300]
n_totalsnowfall <- totalsnowfall[1:300]
n_consumerpriceindex <- consumerpriceindex[1:300]
n_unemployment <- unemployment[1:300]
time = seq(1,length(n_Visits))


holdout_visits <- log(Visits)[301:372]
holdout_MONTH <- month[301:372]
holdout_averagetemp <- averagetemperature[301:372]
holdout_totalprecipitation <- totalprecipitation[301:372]
holdout_totalsnowfall <- totalsnowfall[301:372]
holdout_consumerpriceindex <- consumerpriceindex[301:372]
holdout_unemployment <- unemployment[301:372]






````
# Seasonal Dummies and Trend
fit1 <- lm(n_Visits~time+as.factor(n_MONTH))
summary(fit1)

train_pred_dummies <- predict(fit1)
test_Visits <-holdout_visits
time_n <- seq(301, 372)
n_MONTH_test <- rep(1:12, length.out = length(test_Visits))

# Create the new data frame for prediction (corrected)
test_data <- data.frame(time = time_n, n_MONTH = as.factor(n_MONTH_test))

# Predict on testing data (hold-out sample)
test_pred_dummies <- predict(fit1, newdata = test_data)



# Training Performance
RMSE_train <- rmse(exp(n_Visits), exp(train_pred_dummies))
MAE_train <- mae(exp(n_Visits), exp(train_pred_dummies))
MAPE_train <- mape(exp(n_Visits), exp(train_pred_dummies))

# Testing Performance
RMSE_test <- rmse(exp(test_Visits), exp(test_pred_dummies))
MAE_test <- mae(exp(test_Visits), exp(test_pred_dummies))
MAPE_test <- mape(exp(test_Visits), exp(test_pred_dummies))

# Display Results
cat("RMSE (Train, original scale):", RMSE_train, "\n")
cat("MAE (Train, original scale):", MAE_train, "\n")
cat("MAPE (Train, original scale):", MAPE_train, "\n")


cat("RMSE (original scale):", RMSE_test, "\n")
cat("MAE (original scale):", MAE_test, "\n")
cat("MAPE (original scale):", MAPE_test, "\n")
````
````
# Cyclical Trend
library(TSA)

detrend<-lm(n_Visits~time)

prdgrm=periodogram(detrend$residuals,col="blue")

period=1/prdgrm$freq
frequency=prdgrm$freq
amplitude=prdgrm$spec
show <- data.frame(period, frequency, amplitude)


show[order(-show$amplitude), ][1:10, ]

# Creating the sine and cosine terms
sin12 <- sin(2 * pi * (1 / 12) * time)
cos12 <- cos(2 * pi * (1 / 12) * time)
sin6 <- sin(2 * pi * (1 / 6) * time)
cos6 <- cos(2 * pi * (1 / 6) * time)
sin4 <- sin(2 * pi * (1 / 4) * time)
cos4 <- cos(2 * pi * (1 / 4) * time)
fit2 <- lm(n_Visits~time+cos4+sin4+cos6+sin6+cos12+sin12)
summary(fit2)

pred=predict(fit2,data.frame(time=time,cos4=cos4,sin4=sin4,cos6=cos6,sin6=sin6,cos12=cos12,sin12=sin12))                

actual_visits <- exp(n_Visits[1:300])
pred_visits <- exp(pred)


mape_2 <- mean(abs(actual_visits - pred_visits) / actual_visits)
rmse_2 <- sqrt(mean((actual_visits - pred_visits)^2))
mae_2 <- mean(abs(actual_visits - pred_visits))


cat("MAPE (original scale):", mape_2, "\n")
cat("RMSE (original scale):", rmse_2, "\n")
cat("MAE (original scale):", mae_2, "\n")


#Hold out sample prediction 301-372
time_n=c(301:372)
cos4_n=cos(2*pi*(1/4)*time_n)
sin4_n=sin(2*pi*(1/4)*time_n)
cos6_n=cos(2*pi*(1/6)*time_n)
sin6_n=sin(2*pi*(1/6)*time_n)
cos12_n=cos(2*pi*(1/12)*time_n)
sin12_n=sin(2*pi*(1/12)*time_n)
length(cos4_n)
pred2=predict(fit2,data.frame(time=time_n,cos4=cos4_n,sin4=sin4_n,cos6=cos6_n,sin6=sin6_n,
                              cos12=cos12_n,sin12=sin12_n))                

pred2_actual <- exp(pred2)


actual_visits <- Visits[301:372]

mape2 <- mean(abs(actual_visits - pred2_actual) / actual_visits)
rmse2 <- sqrt(mean((actual_visits - pred2_actual)^2))
mae2 <- mean(abs(actual_visits - pred2_actual))

mape2
rmse2
mae2


#ACF of residuals
par(mfrow=c(1,2))
acf(residuals(fit1),lag=24,col="red")
acf(residuals(fit2),lag=24,col="red")

````

````
#model 3--> Simple Exponential Smoothing
library(forecast)
viss=window(V,start=c(1986, 1),end=c(2010, 12))
simple_es=ses(viss,h=4)
summary(simple_es,h=4)
pred_es1=fitted(simple_es)
actual_es1 <- viss

pred_es1_actual <- exp(pred_es1)
actual_es1_actual <- exp(actual_es1)
##Plot ACF of residuals to check if residuals behave like white noise
residual_ses=residuals((simple_es))
par(mfrow=c(1,1))
acf(residual_ses,col="blue",lwd=2)
#In sample prediction
mape_es <- mean(abs(actual_es1_actual - pred_es1_actual) / actual_es1_actual)
rmse_es <- sqrt(mean((actual_es1_actual - pred_es1_actual)^2))
mae_es <- mean(abs(actual_es1_actual - pred_es1_actual))

cat("MAPE (SES, original scale):", mape_es, "\n")
cat("RMSE (SES, original scale):", rmse_es, "\n")
cat("MAE (SES, original scale):", mae_es, "\n")
#hold out sample predictions using alpha obtained by the model
all_pred3=rep(0,372)
# first 300 periods are from the training sample based model
all_pred3[1:300]=pred_es1[1:300]
alpha =0.9999
# Forecasts for period 301-372
for (t in 301:n){
  all_pred3[t]=alpha*V[t-1]+(1-alpha)*all_pred3[t-1]
}
#hold out sample evaluation
actual_visits <- exp(V[301:372])
predicted_visits <- exp(all_pred3[301:372])

mape3 <- mean(abs(actual_visits - predicted_visits) / actual_visits)
rmse3 <- sqrt(mean((actual_visits - predicted_visits)^2))
mae3 <- mean(abs(actual_visits - predicted_visits))

mape3
rmse3
mae3

# Winter Holt 
Visits_hw <- window(V,start = c(1986,1), end = c(2010,12))

hw_es = hw(Visits_hw)
summary(hw_es)
pred = hw_es$fitted
pred
length(Visits_hw)

#Winter MAPE
L_t=rep(0,372)
T_t=rep(0,372)
S_t=rep(0,372)
alpha = 0.0747 
beta  = 1e-04 
gamma = 0.1422 

L0 = 11.2507
T0 = 0.0012 
s1 = -1.5003
s2 = -2.1303
s3 = 0.3225
s4 = 1.4117
s5 = 2.0008
s6 = 2.0969
s7 = 1.7278
s8 = 0.797
s9 = -1.1565
s10 = -1.5042
s11 = -0.8679
s12 = -1.1975
# S0 ~S-11
S = rep(0,12)
S[1:12] <- c(s1,s2,s3,s4,s5,s6,s7,s8,s9,s10,s11,s12)

#level = alpha * (Yt-St-m)+(1-alpha)*(Lt-1+Tt-1)
L_t[1] <- alpha * (Visits_hw[1] - S[12-1+1]) + (1 - alpha) * (L0 + T0)

# trend
T_t[1] <- beta * (L_t[1]-L0)+ (1-beta) * T0

# seasonal 

S_t[1] <- gamma * (Visits_hw[1] - L_t[1]) + (1-gamma) * S[12-1+1]


for (t in 2:12){
  L_t[t] = alpha * (Visits_hw[t] - S[12-t+1]) + (1 - alpha) * (L_t[t-1] + T_t[t-1])
  T_t[t] = beta*(L_t[t] - L_t[t-1]) + (1-beta) * T_t[t-1]
  S_t[t] = gamma * (Visits_hw[t] - L_t[t]) + (1 - gamma) * S[12-t+1]
}

for (t in 13:372){
  L_t[t] = alpha * (Visits_hw[t] - S_t[t-12]) + (1 - alpha) * (L_t[t-1] + T_t[t-1])
  T_t[t] = beta*(L_t[t] - L_t[t-1]) + (1-beta) * T_t[t-1]
  S_t[t] = gamma * (Visits_hw[t] - L_t[t]) + (1 - gamma) * S_t[t-12]
}

all_pred3 = rep(0,372)
all_pred3[1:300] = pred[1:300]
for(t in 301:372){
  all_pred3[t] = L_t[t-1]+T_t[t-1] + S_t[t-12]
  L_t[t] = alpha * (V[t] - S_t[t-12]) + (1 - alpha) * (L_t[t-1] + T_t[t-1])
  T_t[t] = beta*(L_t[t] - L_t[t-1]) + (1-beta) * T_t[t-1]
  S_t[t] = gamma * (V[t] - L_t[t]) + (1 - gamma) * S_t[t-12]
}
length(viss)
all_pred3_actual <- exp(all_pred3)
# Training error
RMSE_train_dummies <- rmse(Visits[1:300], all_pred3_actual[1:300])
MAE_train_dummies <- mae(Visits[1:300], all_pred3_actual[1:300])
MAPE_train_dummies <- mape(Visits[1:300], all_pred3_actual[1:300])

# Testing error
RMSE_test_dummies <- rmse(Visits[301:372], all_pred3_actual[301:372])
MAE_test_dummies <- mae(Visits[301:372], all_pred3_actual[301:372])
MAPE_test_dummies <- mape(Visits[301:372], all_pred3_actual[301:372])
cat("Train RMSE:", RMSE_train_dummies, "\n")
cat("Train MAE :", MAE_train_dummies, "\n")
cat("Train MAPE:", MAPE_train_dummies, "\n\n")

cat("Test RMSE:", RMSE_test_dummies, "\n")
cat("Test MAE :", MAE_test_dummies, "\n")
cat("Test MAPE:", MAPE_test_dummies, "\n")

residual_hw <- log(Visits[1:372]) - all_pred3

par(mfrow=c(1,2))
acf(residual_hw, col = "blue", lwd = 2, main = "ACF of Residuals (Winter Holt)")

````


#Correlation
cor(all[, ])
pairs(all[, c("Visits", "averagetemperature", "totalprecipitation", "totalsnowfall", 
               "consumerpriceindex", "unemployment", "month")],
      col = "blue", pch = 20)
mlrfit<-lm(n_Visits~n_averagetemp+n_totalprecipitation+n_totalsnowfall+n_consumerpriceindex+n_unemployment)
summary(mlrfit)
par(mfrow=c(1,2))
res=residuals(mlrfit)
acf(res,main="ACF of Regression Residuals",col="blue",lag=20)
pacf(res,main="PACF of Regression Residuals",col="blue",lag=20)

#Estimating the corrected regression model with AR2 residuals
x=cbind(n_averagetemp,n_totalprecipitation,n_totalsnowfall,n_consumerpriceindex,n_unemployment)
regar2<-Arima(n_Visits, order = c(2, 0, 0), xreg=x)
summary(regar2)
regar2$coef

phi_1=regar2$coef[1]
phi_2=regar2$coef[2]
beta_0=regar2$coef[3]
beta_temp=regar2$coef[4]
beta_perc=regar2$coef[5]
beta_snow=regar2$coef[6]
beta_cpi=regar2$coef[7]
beta_unemp=regar2$coef[8]

#Checking residuals of the corrected regression model
par(mfrow=c(1,1))
acf(regar2$residuals,col="blue")
Box.test(regar2$residuals,lag=24)

#In sample prediction
pred_6 = exp(fitted(regar2))       # 預測值回到原始 scale
actual_6 = exp(n_Visits[1:300])    

mape_6 = mean(abs(actual_6 - pred_6) / actual_6)
rmse_6 = sqrt(mean((actual_6 - pred_6)^2))
mae_6 = mean(abs(actual_6 - pred_6))

mape_6
rmse_6
mae_6

# One-step ahead predictions for periods 1-300
preds=fitted(regar2)

# regression residuals
reg_res=n_Visits-(beta_0+beta_temp*averagetemperature+beta_perc*totalprecipitation+beta_snow*totalsnowfall+beta_cpi*consumerpriceindex+beta_unemp*unemployment)
reg_res[299:372]

# One-step ahead prediction computation for 301-372
# 預測 (log scale)
vis_1step = rep(0, 372)
ape = rep(0, 372)

for (t in 3:372) {
  vis_1step[t] = (beta_0 +
                    beta_temp * averagetemperature[t] +
                    beta_perc * totalprecipitation[t] +
                    beta_snow * totalsnowfall[t] +
                    beta_cpi * consumerpriceindex[t] +
                    beta_unemp * unemployment[t]) +
    phi_1 * reg_res[t-1] + phi_2 * reg_res[t-2]
  
  ape[t] = abs((n_Visits[t] - vis_1step[t]) / n_Visits[t])  # 都是 log scale
}


actual_test = Visits[301:372]
pred_test = exp(vis_1step[301:372])

mape6 = mean(abs(actual_test - pred_test) / actual_test)
rmse6 = sqrt(mean((actual_test - pred_test)^2))
mae6 = mean(abs(actual_test - pred_test))

mape6
rmse6
mae6





#Estimating the corrected regression model with AR1 residuals
x=cbind(n_averagetemp,n_totalprecipitation,n_totalsnowfall,n_consumerpriceindex,n_unemployment)
regar<-Arima(n_Visits, order = c(1, 0, 0), xreg=x)
summary(regar)
regar$coef

phi_1=regar$coef[1]
beta_0=regar$coef[2]
beta_temp=regar$coef[3]
beta_perc=regar$coef[4]
beta_snow=regar$coef[5]
beta_cpi=regar$coef[6]
beta_unemp=regar$coef[7]

#Checking residuals of the corrected regression model
par(mfrow=c(1,1))
acf(regar$residuals,col="blue")
Box.test(regar$residuals,lag=24)

#In sample prediction
pred_5 = exp(fitted(regar))         
actual_5 = Visits[1:300]            

mape_5 = mean(abs(actual_5 - pred_5) / actual_5)
rmse_5 = sqrt(mean((actual_5 - pred_5)^2))
mae_5 = mean(abs(actual_5 - pred_5))

mape_5
rmse_5
mae_5

# regression residuals (on log scale)
reg_res = log(Visits) - (beta_0 +
                        beta_temp * averagetemperature +
                        beta_perc * totalprecipitation +
                        beta_snow * totalsnowfall +
                        beta_cpi * consumerpriceindex +
                        beta_unemp * unemployment)

# One-step-ahead prediction (log scale)
vis_1step = rep(0, 372)
ape = rep(0, 372)

for (t in 2:372) {
  vis_1step[t] = (beta_0 +
                    beta_temp * averagetemperature[t] +
                    beta_perc * totalprecipitation[t] +
                    beta_snow * totalsnowfall[t] +
                    beta_cpi * consumerpriceindex[t] +
                    beta_unemp * unemployment[t]) +
    phi_1 * reg_res[t - 1]
  
  ape[t] = abs((n_Visits[t] - vis_1step[t]) / n_Visits[t])  # still on log scale
}

# Convert prediction back to original scale
actual_test = Visits[301:372]
pred_test = exp(vis_1step[301:372])  # from log back to real values

# Evaluation metrics
mape5 = mean(abs(actual_test - pred_test) / actual_test)
rmse5 = sqrt(mean((actual_test - pred_test)^2))
mae5 = mean(abs(actual_test - pred_test))

mape5
rmse5
mae5



par(mfrow = c(1, 2))  # 1 row, 2 columns

# ACF of residuals from AR(1) model
acf(regar$residuals, 
    main = "ACF of Residuals - AR(1) Model", 
    col = "blue")

# ACF of residuals from AR(2) model
acf(regar2$residuals, 
    main = "ACF of Residuals - AR(2) Model", 
    col = "red")
