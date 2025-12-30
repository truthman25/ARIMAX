##### load libraries
library(tseries)
library(forecast)


#### Read dataset
setwd("https://github.com/truthman25/ARIMAX.git")
dataAn = read.csv("AnwarUpdatedData.csv")
dataAn


#### Summary
summary(dataAn)

#### correlation
cor(dataAn$Adimission, dataAn$Public_H)
cor(dataAn$Adimission, dataAn$Temperature)
cor(dataAn$Adimission, dataAn$RoadAccidentCases)

#### data as time series
ts_an = ts(dataAn$Adimission, start=2012, frequency=12)
plot(ts_an, ylab = "Admission")
test = adf.test(ts_an)
test

#### decomposition 
dec_an = decompose(ts_an, "additive")
plot(dec_an)

##### model fitting
xreg = as.matrix(dataAn[,c("Temperature","RoadAccidentCases")])
xreg1 = dataAn$Temperature
xreg1
future_xreg <- as.matrix(dataAn[1:12, c("Temperature", "RoadAccidentCases")])

model_an = auto.arima(dataAn$Adimission, ic="aic", 
                     trace = T, seasonal = T, xreg = xreg)####
model1= Arima(dataAn$Adimission, order = c(1, 0,0), xreg = xreg)
model1
model2= Arima(dataAn$Adimission, order = c(0, 0,1), xreg = xreg)
model3= Arima(dataAn$Adimission, order = c(1, 0,0), xreg = xreg)
model4= Arima(dataAn$Adimission, order = c(0, 0,0), xreg = xreg)

##### forecast
forecast1 <- forecast(model1, h = 12, xreg = future_xreg, level = 95)
plot(forecast1)
dates <- seq(as.Date("2012-01-01"), Sys.Date(), by = "month")
forecast2 <- forecast(model2, h = 12, xreg = future_xreg, level = 95)
plot(forecast2, main = "Forecast from ARIMA (0,0,1) Model", 
     xlab = "Date", ylab = "Admission")

forecast3 <- forecast(model3, h = 12, xreg = future_xreg, level = 95)
plot(forecast3)
forecast4 <- forecast(model4, h = 12, xreg = future_xreg, level = 95)
plot(forecast4)


accuracy(model1)
accuracy(model2)
accuracy(model3)
accuracy(model4)

write.csv(forecast2,"https://github.com/truthman25/ARIMAX.git/forecast.csv")


