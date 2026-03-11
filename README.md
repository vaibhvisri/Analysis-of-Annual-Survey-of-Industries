# Analysis-of-Annual-Survey-of-Industries
This repository contains the RStudio-based code implementation for Annual Survey of Industries (ASI). It includes scripts and workflows designed for statistical modeling, data analysis, and inference techniques covered in the ASI curriculum.
---
title: ANNUAL SURVEY OF INDUSTRIES
output: EXCEL DATA
date: "2024-06-10"
---
```{r}
library(readxl)
library(tseries)
library(forecast)
library(urca)
```

```{r}
library(readxl)
asi_data <- read_excel("C:/Users/vaibh/OneDrive/Documents/ASI DATA (1).xlsx")
asi_data
asi_data$t = c(0:36)

View(asi_data)
summary(asi_data)

model <- lm (asi_data$`No. of factories` ~ asi_data$t)

summary(model)
```

--------------------------------------------------------------------------------



```{r}
nva.ts <- ts(data=asi_data$`Net Value Added (NVA)`, start= c(1981,1), frequency=1)
plot(nva.ts)
noofac.ts <- ts(data=asi_data$`No. of factories`, start= c(1981,1), frequency=1)
plot(noofac.ts)



```
Model Selection and Fitting for Net Value Added

Check stationarity:

Use the Augmented Dickey-Fuller test:

```{r}
adf.test <- adf.test(nva.ts)
```
Apply differencing if the p-value is high (indicating non-stationarity):
```{r}
ndiffs(nva.ts)

```



```{r}
adf.test(diff(nva.ts))
adf.test(diff(diff(nva.ts)))
```
 Build an ARIMA model:
```{r}
asi_model <- auto.arima(nva.ts, ic="aic", trace= TRUE)
summary(asi_model)
```
Model Evaluation

Analyze:
```{r}
par(mfrow=c(1,2))
acf(nva.ts, lag.max=10)
pacf(nva.ts, lag.max=10)
```
Running ARIMA to find the best fit model= (1,2,0)
```{r}
arima.nva<- Arima(nva.ts, order= c(1,2,0))
summary(arima.nva)
```

Forecasting

Predict future values:
```{r}
forecast <- forecast(asi_model, h = 5)  # Forecast for 5 years
plot(forecast)
summary(forecast)
```
```{r}
forecast <- forecast(arima.nva, h = 5)  # Forecast for 5 years
plot(forecast)
summary(forecast)
```
|
|
|
|
|
--------------------------------------------------------------------------------------------------------------------------------------------------
--------------------------------------------------------------------------------------------------------------------------------------------------
|
|
|
|
|
Model Selection and Fitting for No. of Factories

Check stationarity:

Use the Augmented Dickey-Fuller test:
```{r}
adf.test(noofac.ts)
```
Apply differencing if the p-value is high (indicating non-stationarity):
```{r}
ndiffs(noofac.ts)
```

```{r}
adf.test(diff(noofac.ts))
adf.test(diff(diff(noofac.ts)))
# Log transform the time series
log_ts_nof <- log(noofac.ts)
```
Build an ARIMA model:

```{r}
ASI_model <- auto.arima(noofac.ts, ic="aic", trace= TRUE)
summary(ASI_model)
```
Model Evaluation

Analyze:
```{r}
par(mfrow=c(1,2))
acf(noofac.ts, lag.max=10)
pacf(noofac.ts, lag.max=10)
```
Running ARIMA to find the best fit model= (1,2,0)

```{r}
arima.nof<- Arima(noofac.ts, order= c(1,2,0))
summary(arima.nof)
```



```{r}
A1<- Arima(noofac.ts, order= c(1,2,1))
summary(A1)
```
```{r}
A2<- Arima(noofac.ts, order= c(1,2,1))
summary(A2)
```
```{r}
A3<- Arima(noofac.ts, order= c(0,2,1))
summary(A3)
```

--------------------------------------------------------------------------------

Forecasting

Predict future values:
```{r}
FORECAST <- forecast(ASI_model, h = 5)  # Forecast for 5 years
plot(FORECAST)
summary(FORECAST)
```
```{r}
FORECAST <- forecast(arima.nof, h = 5)  # Forecast for 5 years
plot(FORECAST)
summary(FORECAST)
```

