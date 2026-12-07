#########################################
install.packages("tseries")
install.packages("forecast")
install.packages("lmtest")
install.packages("seastests")

library(tseries)
library(forecast)
library(lmtest)
library(seastests)
library(readxl)
#######MODERN APPROUCH###########
#Reloading Data
Electric_Production <- read_excel("C:/Users/admin/Desktop/DataSets/Electric_Production.xlsx")
View(Electric_Production)

attach(Electric_Production)
data <- as.vector(IPG2211A2N)

### Time Series Plot

data.to.plot <- ts(data,frequency = 12,start =c(1985,1))

ts.plot(data.to.plot, main= "Electricity Production Over Time", 
        ylab = "Electric_Production",
        col = "#1F4E79",lwd = 1.4)

### Checking Seasonality
kw(data.to.plot, freq = 12)   # < 0.05 p-value suggest seasonality

nonseas_data <- yearly[1:33]
nonseas_data
nonseas_data.to.plot <- ts(nonseas_data,start = c(1985,1))
ts.plot(nonseas_data.to.plot, main= "TS after removing seasonality",
        ylab = "Electric_Production",xlab="year",
        col = "#1F4E79",lwd = 1.4)

acf(nonseas_data, lag.max = 15,col = "#EA700D",lwd = 1.4)
pacf(nonseas_data, lag.max = 15,col = "#EA700D",lwd = 1.4)

adf.test(nonseas_data) 

#applying log transformation
log_nonseas_data <- log(nonseas_data)
log_ts <- ts(log_nonseas_data, start = 1985, frequency = 1)
ts.plot(log_ts, 
        main = "Log-transformed TS", 
        ylab = "log(Electric_Production)", 
        xlab = "YEARS")

ts.plot(ts(data, start = 1985), ts(log_nonseas_data, start = 1985), 
        col = c("#1F4E79", "#EA700D"), 
        lty = 1:2,
        main = "Original (blue) vs Log-transformed (orange)")
# Since it doesnt make any deffreince so we'll ignore it

### Transforming to Stationarity

st_diff = diff(nonseas_data , differences=1)
ts.plot(st_diff,main=  "First difference",col = "#EA700D",lwd = 1.4)
acf(st_diff,lag.max = 15,col = "#EA700D",lwd = 1.4)
pacf(st_diff, lag.max = 15, col = "#EA700D", lwd = 1.4)

nd_diff = diff(nonseas_data, differences=2)
ts.plot(nd_diff,main="Second difference", col = "#EA700D", lwd = 1.4)
acf(nd_diff,lag.max = 15, col = "#EA700D", lwd = 1.4)
pacf(nd_diff,lag.max = 15, col = "#EA700D", lwd = 1.4)

# Specifying the Initial Model

Model1 = arima(nonseas_data,order = c(1,1,0), method = c("ML"))
summary (Model1)
Model2 = arima(nonseas_data,order = c(1,1,1), method = c("ML"))
summary (Model2)
Model3 = arima(nonseas_data,order = c(1,2,0), method = c("ML"))
summary (Model3)
Model4 = arima(nonseas_data,order = c(1,2,1), method = c("ML"))
summary (Model4)
#Model5 = arima(nonseas_data,order = c(0,1,0), method = c("ML"))
#summary (Model5)
Model6 = arima(nonseas_data,order = c(1,1,2), method = c("ML"))
summary (Model6)
Model7 = arima(nonseas_data,order = c(0,1,1), method = c("ML"))
summary (Model7)
Model8 = arima(nonseas_data,order = c(0,1,2), method = c("ML"))
summary (Model8)
Model9 = arima(nonseas_data,order = c(2,2,0), method = c("ML"))
summary (Model9)
Model10 = arima(nonseas_data,order = c(2,2,1), method = c("ML"))
summary (Model10)
Model11 = arima(nonseas_data,order = c(0,2,2), method = c("ML"))
summary (Model11)


# Diagnosis Tests

##1## the significance of the coefficients
coeftest(Model1)        
coeftest(Model2)
coeftest(Model3)
coeftest(Model4)
#coeftest(Model5)
coeftest(Model6)
coeftest(Model7)
coeftest(Model8)  
coeftest(Model9)
coeftest(Model10)
coeftest(Model11)

##2## The randomness of the noise
Residuals = residuals(Model3)
acf(Residuals)
pacf(Residuals)
Box.test(Residuals,type="Ljung",lag=10,fitdf=1)
Box.test(Residuals,type="Box-Pierce",lag=10,fitdf=1)  # fitdf = p+q
#ignore this too bec its first difference 

Residuals = residuals(Model9)
acf(Residuals)
pacf(Residuals)
Box.test(Residuals,type="Ljung",lag=10,fitdf=2)
Box.test(Residuals,type="Box-Pierce",lag=10,fitdf=2)  # fitdf = p+q

Residuals = residuals(Model10)
acf(Residuals,main = "Residuals of ARIMA (2,2,1)",col = "#EA700D",lwd= 1.4 )
pacf(Residuals,main = "Residuals of ARIMA (2,2,1)",col = "#EA700D",lwd= 1.4 )
Box.test(Residuals,type="Ljung",lag=10,fitdf=3)
Box.test(Residuals,type="Box-Pierce",lag=10,fitdf=3)  # fitdf = p+q

##3## the accuracy measures

accuracy(Model9)                 ## the accuracy measures: MAE, RMSE, MAPE
accuracy(Model10)               ## the accuracy measures: MAE, RMSE, MAPE


##4## the stationarity and invertibility

# Forecasting
f=forecast(Model9, h = 20)
f
plot(f, 
     col = "#1F4E79",lwd= 1.4 ,
     fcol = "#EA700D", 
     main = "Forecast of Electricity Production", 
     xlab = "Year", ylab = "Production")

f=forecast(Model10,h=20)
f
plot(f, 
     col = "#1F4E79", lwd= 1.4 ,
     fcol = "#EA700D", 
     main = "Forecast of ARIMA (2,2,1)", 
     xlab = "Year", ylab = "Production")

########## model 10 & 9 (Forecasting error)
# Load necessary package
if (!require(forecast)) install.packages("forecast")
if (!require(knitr)) install.packages("knitr")
library(forecast)
library(knitr)

# Function to generate error metric table for ARIMA models
evaluate_models <- function(models, model_names) {
  metrics <- data.frame(
    Model = character(),
    MAD = numeric(),
    MSE = numeric(),
    MAPE = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (i in seq_along(models)) {
    acc <- accuracy(models[[i]])
    metrics[i, ] <- c(
      model_names[i],
      round(acc[1, "MAE"], 5),
      round(acc[1, "RMSE"]^2, 5),   # MSE = RMSE^2
      round(acc[1, "MAPE"], 5)
    )
  }
  
  kable(metrics, caption = "Model Comparison: Error Metrics")
}
# Example models (already fitted with arima)
models <- list(Model9, Model10)
model_names <- c("ARIMA(2,2,0)", "ARIMA(2,2,1)")

# Call the function
evaluate_models(models, model_names)

# Once model 10 have the least error 
##########model 10

# Load necessary packages
if (!require(forecast)) install.packages("forecast")
if (!require(knitr)) install.packages("knitr")
library(forecast)
library(knitr)

# Fit the models
model_arima221 <- arima(nonseas_data, order = c(2,2,1))
model_ar2      <- arima(nonseas_data, order = c(2,2,0))
model_ma1      <- arima(nonseas_data, order = c(0,2,1))
model_ma2      <- arima(nonseas_data, order = c(0,2,2))

# List of models and their names
models <- list(model_arima221, model_ar2, model_ma1, model_ma2)
model_names <- c("ARIMA (2, 2, 1)", "AR (2)", "MA (1)", "MA (2)")

# Create performance table
metrics <- data.frame(
  Model = character(),
  MAD = numeric(),
  MSE = numeric(),
  MAPE = numeric(),
  stringsAsFactors = FALSE
)

for (i in seq_along(models)) {
  acc <- accuracy(models[[i]])
  metrics[i, ] <- c(
    model_names[i],
    round(acc[1, "MAE"], 5),
    round(acc[1, "RMSE"]^2, 5),  # MSE = RMSE^2
    round(acc[1, "MAPE"], 5)
  )
}

# Convert numeric columns
metrics$MAD <- as.numeric(metrics$MAD)
metrics$MSE <- as.numeric(metrics$MSE)
metrics$MAPE <- as.nu
