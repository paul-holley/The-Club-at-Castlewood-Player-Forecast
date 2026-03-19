library(readxl)
library(dplyr)
library(forecast)
# helper function for plot formatting
format_plot <- function(){
  lines( c(2024, 2024), c(0, 4500))
  text(2018, 4500, "Training")
  text(2025, 4500, "Validation")
  arrows(2014, 4200, 2024, 4200, code = 3, length = 0.1,
         lwd = 1, angle = 30)
  arrows(2024, 4200, 2028, 4200, code = 3, length = 0.1,
         lwd = 1, angle = 30)
}

# prepossessing data
data.14.24 <- read_excel("2025 Rounds Report.xlsx", sheet = "2014-2024")
data.24.25 <- read_excel("2025 Rounds Report.xlsx", sheet = "2020-2025")

# data is segmented, I have to combine sources to get complete time series
hill.front <- data.14.24[1:12, 3:12]
valley.front <- data.14.24[16:28, 3:12]

hill.back <- data.24.25[1:12, 7:8]
valley.back <- data.24.25[16:28, 7:8]

hill <- as.data.frame(cbind(hill.front, hill.back))
valley <- as.data.frame(cbind(valley.front, valley.back))

hill.ts <- ts(unlist(as.vector(hill)), start = c(2014, 1), end = c(2025, 12),
              frequency = 12)
valley.ts <- ts(unlist(as.vector(valley)), start = c(2014, 1),
                           end = c(2025, 12), frequency = 12)

# interpolate values where it equals 0

# plot data
plot(hill.ts,
     main = "Hill Course Monthly Player Count",
     ylab = "Player Count",
     ylim = c(0, 4500))

plot(valley.ts, 
     main = "Valley Course Monthly Player Count",
     ylab = "Player Count",
     ylim = c(0, 4500))

# training validation split
nTrain = 120
nValid = length(hill.ts) - nTrain

hill.train.ts <- window(hill.ts, start = c(2014, 1), end = c(2014, nTrain))
valley.train.ts <- window(valley.ts, start = c(2014, 1), end = c(2014, nTrain))
                          
hill.valid.ts <- window(hill.ts, start = c(2014, nTrain + 1),
                        end = c(2014, nTrain + nValid))                          
valley.valid.ts <- window(valley.ts, start = c(2014, nTrain + 1),
                          end = c(2014, nTrain + nValid))

# test 5 models for each course, linear regression, quadratic regression,
# Two level model, Holt-Winter's, and auto arima

hill.train.lin.seas <- tslm(hill.train.ts ~ trend + season)
valley.train.lin.seas <- tslm(valley.train.ts ~ trend + season)

summary(hill.train.lin.seas)
summary(valley.train.lin.seas)

hill.train.lin.seas.pred <- forecast(hill.train.lin.seas, h = nValid, level = 0)
valley.train.lin.seas.pred <- forecast(valley.train.lin.seas, h = nValid, level = 0)

plot(hill.train.lin.seas.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill Regression with Linear Trend and Seasonality")
lines(hill.train.lin.seas.pred$fitted, col = "blue")
lines(hill.valid.ts)
format_plot()

plot(valley.train.lin.seas.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "red",
     ylab = "Player Count",
     main = "Valley Regression with Linear Trend and Seasonality")
lines(valley.train.lin.seas.pred$fitted, col = "red")
lines(valley.valid.ts)
format_plot()


# quadratic trend with season
hill.train.quad.seas <- tslm(hill.train.ts ~ trend + I(trend^2) + season)
valley.train.quad.seas <- tslm(valley.train.ts ~ trend + I(trend^2) + season)

summary(hill.train.quad.seas)
summary(valley.train.quad.seas)

hill.train.quad.seas.pred <- forecast(hill.train.quad.seas, h = nValid, level = 0)
valley.train.quad.seas.pred <- forecast(valley.train.quad.seas, h = nValid, level = 0)

plot(hill.train.quad.seas.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill Regression with Quadratic Trend and Seasonality")
lines(hill.train.quad.seas.pred$fitted, col = "blue")
lines(hill.valid.ts)
format_plot()

plot(valley.train.quad.seas.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "red",
     ylab = "Player Count",
     main = "Valley Regression with Quadratic Trend and Seasonality")
lines(valley.train.quad.seas.pred$fitted, col = "red")
lines(valley.valid.ts)
format_plot()


# two level model linear regression with season + AR(1) on residuals
Acf(hill.train.lin.seas$residuals, lag.max = 12) # one significant lag
Acf(valley.train.lin.seas$residuals, lag.max = 12) # two significant lag



hill.res.ar1 <- Arima(hill.train.lin.seas$residuals, order = c(1, 0, 0))
valley.res.ar2 <- Arima(valley.train.lin.seas$residuals, order = c(2, 0, 0))

#forecast residuals
hill.res.ar1.pred <- forecast(hill.res.ar1, h = nValid, level = 0)
valley.res.ar2.pred <- forecast(valley.res.ar2, h = nValid, level = 0)

# combined forecast
hill.train.2level.pred <- hill.train.lin.seas.pred$mean + hill.res.ar1.pred$mean
valley.train.2level.pred <- valley.train.lin.seas.pred$mean + valley.res.ar2.pred$mean

hill.train.2level.pred <- 
#plot results
plot(hill.train.2level.pred,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill 2 Level Regression")
lines(hill.train.lin.seas.pred$fitted + hill.res.ar1$fitted, col = "blue")
lines(hill.valid.ts)
format_plot()

plot(valley.train.2level.pred,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "red",
     ylab = "Player Count",
     main = "Valley 2 Level Regression")
lines(valley.train.lin.seas.pred$fitted + valley.res.ar2$fitted, col = "red")
lines(valley.valid.ts)
format_plot()


# Holt Winter Model
hill.train.HW.ZZZ <- ets(hill.train.ts, model = "ZZZ")
valley.train.HW.ZZZ <- ets(valley.train.ts, model = "AAA")

summary(hill.train.HW.ZZZ)
summary(valley.train.HW.ZZZ)

hill.train.HW.ZZZ.pred = forecast(hill.train.HW.ZZZ, h = nValid, level = 0)
valley.train.HW.ZZZ.pred = forecast(valley.train.HW.ZZZ, h = nValid, level = 0)


plot(hill.train.HW.ZZZ.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill HW ANA")
lines(hill.train.HW.ZZZ.pred$fitted, col = "blue")
lines(hill.valid.ts)
format_plot()

plot(valley.train.HW.ZZZ.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "red",
     ylab = "Player Count",
     main = "Valley HW AAA")
lines(valley.train.HW.ZZZ.pred$fitted, col = "red")
lines(valley.valid.ts)
format_plot()

# auto arima model
hill.train.auto.arima <- auto.arima(hill.train.ts)
valley.train.auto.arima <- auto.arima(valley.train.ts)

summary(hill.train.auto.arima)
summary(valley.train.auto.arima)

hill.train.auto.arima.pred <- forecast(hill.train.auto.arima, h = nValid, level = 0)
valley.train.auto.arima.pred <- forecast(valley.train.auto.arima, h = nValid, level = 0)


plot(hill.train.auto.arima.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill Arima(1, 0, 0)(0, 1, 1)[12]")
lines(hill.train.auto.arima.pred$fitted, col = "blue")
lines(hill.valid.ts)
format_plot()

plot(valley.train.auto.arima.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "red",
     ylab = "Player Count",
     main = "Valley Arima(3, 0, 1)")
lines(valley.train.auto.arima.pred$fitted, col = "red")
lines(valley.valid.ts)
format_plot()

# hill comparisons
round(accuracy(hill.train.lin.seas.pred$fitted, hill.ts), 3)
round(accuracy(hill.train.quad.seas.pred$fitted, hill.ts), 3)
round(accuracy(hill.train.lin.seas.pred$fitted + hill.res.ar1$fitted, hill.ts), 3)
round(accuracy(hill.train.HW.ZZZ.pred$fitted, hill.ts), 3)
round(accuracy(hill.train.auto.arima.pred$fitted, hill.ts), 3)
# quadratic trend + season is best for hill
# can I improve it with a two level model
Acf(hill.train.quad.seas$residuals)
# significant values at lag = 1, going to use an AR(1) model for this
hill.quad.res.ar1 <- Arima(hill.train.quad.seas$residuals, order = c(1, 0, 0))
hill.quad.res.ar1.pred <- forecast(hill.quad.res.ar1, h = nValid, level = 0)
round(accuracy(hill.train.quad.seas.pred$fitted + hill.quad.res.ar1.pred$fitted, hill.ts), 3)

hill.train.quad.2level <- hill.train.quad.seas.pred$mean + hill.quad.res.ar1.pred$mean
plot(hill.train.quad.2level,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill 2 Quadratic Level Regression")
lines(hill.train.quad.seas.pred$fitted + hill.quad.res.ar1.pred$fitted, col = "blue")
lines(hill.valid.ts)
format_plot()

# valley comparisons
round(accuracy(valley.train.lin.seas.pred$fitted, valley.ts), 3)
round(accuracy(valley.train.quad.seas.pred$fitted, valley.ts), 3)
round(accuracy(valley.train.lin.seas.pred$fitted + valley.res.ar2$fitted, valley.ts), 3)
round(accuracy(valley.train.HW.ZZZ.pred$fitted, valley.ts), 3)
round(accuracy(valley.train.auto.arima.pred$fitted, valley.ts), 3)

# valley quad 2level
Acf(valley.train.quad.seas$residuals)
valley.quad.res.ar2 <- Arima(valley.train.quad.seas$residuals, order = c(2, 0, 0))
valley.quad.res.ar2.pred <- forecast(valley.quad.res.ar2, h = nValid, level = 0)
round(accuracy(valley.train.quad.seas.pred$fitted + valley.quad.res.ar2.pred$fitted, valley.ts))
# Atuo Arima best for Valley



# best three for hill: 2level Quadratic trend + season + AR(), Holt-Winters,
# and Auto.arima

hill.tot.quad.seas <- tslm(hill.ts ~ trend + I(trend^2) + season)
Pacf(hill.tot.quad.seas$residuals)
hill.tot.res.ar1 <- Arima(hill.tot.quad.seas$residuals, order = c(1, 0, 0))
hill.tot.res.ar1.pred <- forecast(hill.tot.res.ar1, h = 12, level = 0)
hill.tot.quad.seas.pred <- forecast(hill.tot.quad.seas, h = 12, level = 0)
hill.tot.2level <- hill.tot.res.ar1.pred$mean + hill.tot.quad.seas.pred$mean

plot(hill.tot.2level,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill 2 Quadratic Level Regression")
lines(hill.ts)
format_plot()

hill.tot.2level


# HW ZZZ
hill.tot.HW.ZZZ <- ets(hill.ts, model = "ZZZ", alpha = 0.9)
summary(hill.tot.HW.ZZZ)

hill.tot.HW.ZZZ.pred <- forecast(hill.tot.HW.ZZZ, h  = 12, level = 0)
hill.tot.HW.ZZZ.pred$mean

plot(hill.tot.HW.ZZZ.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill 2 Quadratic Level Regression")
lines(hill.ts)


# auto arima
hill.tot.auto.arima <- auto.arima(hill.ts)
summary(hill.tot.auto.arima)
hill.tot.auto.arima.pred <- forecast(hill.tot.auto.arima, h = 12, level = 0)

plot(hill.tot.auto.arima.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill 2 Quadratic Level Regression")
lines(hill.ts)


round(accuracy(hill.tot.auto.arima$fitted, hill.ts), 3)
round(accuracy(hill.tot.HW.ZZZ$fitted, hill.ts), 3)
round(accuracy(hill.tot.res.ar1$fitted + hill.tot.quad.seas.pred$fitted, hill.ts), 3)
round(accuracy(naive(hill.ts)$fitted, hill.ts), 3)
round(accuracy(snaive(hill.ts)$fitted, hill.ts), 3)

#quadratic 2level is best forecast for hill
hill.tot.2level



# 4 best valley predictors
# linear 2 level
valley.tot.lin.seas <- tslm(valley.ts ~ trend + season)
Acf(valley.tot.lin.seas$residuals) # 2 significant residuals

valley.tot.ar2 <- Arima(valley.tot.lin.seas$residuals, order = c(2, 0, 0))

valley.tot.ar2.pred = forecast(valley.tot.ar2, level = 0, h = 12)
valley.tot.lin.seas.pred <- forecast(valley.tot.lin.seas, level = 0, h =  12)

valley.tot.2level.pred <- valley.tot.ar2.pred$mean + valley.tot.lin.seas.pred$mean
plot(valley.tot.2level.pred,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Valley 2 level linear")
lines(valley.ts)
format_plot()
# quadratic 2level

valley.tot.quad.seas <- tslm(valley.ts ~ trend + I(trend^2) + season)
Acf(valley.tot.quad.seas$residuals) # two significant lags

valley.tot.quad.ar2 <- Arima(valley.tot.quad.seas$residuals, order = c(2, 0, 0))

valley.tot.quad.seas.pred <- forecast(valley.tot.quad.seas, h = 12, level = 0)
valley.tot.quad.ar2.pred <- forecast(valley.tot.quad.ar2, h = 12, level = 0)

valley.tot.quad.2level.pred <-  valley.tot.quad.seas.pred$mean + valley.tot.quad.ar2.pred$mean
plot(valley.tot.quad.2level.pred,
    xlim = c(2014, 2028),
    ylim = c(0, 4500),
    col = "blue",
    ylab = "Player Count",
    main = "Valley 2 level quadratic")
lines(valley.ts)
format_plot()

# holt winters# holt wintersseasonplot()
valley.tot.HW.ZZZ <- ets(valley.ts, model = "ANA", alpha = 0.9)
summary(valley.tot.HW.ZZZ)

valley.tot.HW.ZZZ.pred <- forecast(valley.tot.HW.ZZZ, h  = 12, level = 0)
valley.tot.HW.ZZZ.pred$mean

plot(valley.tot.HW.ZZZ.pred,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Valley HW ANA")
lines(valley.ts)
format_plot()


# auto arima
valley.tot.auto.arima <- auto.arima(valley.ts)
summary(valley.tot.auto.arima)
valley.tot.auto.arima.pred <- forecast(valley.tot.auto.arima, h = 12, level = 0)

plot(valley.tot.auto.arima.pred$mean,
     xlim = c(2014, 2028),
     ylim = c(0, 4500),
     col = "blue",
     ylab = "Player Count",
     main = "Hill 2 Quadratic Level Regression")
lines(hill.ts)

round(accuracy(valley.tot.auto.arima$fitted, valley.ts), 3)
round(accuracy(valley.tot.HW.ZZZ$fitted, valley.ts), 3)
round(accuracy(valley.tot.ar2.pred$fitted + valley.tot.lin.seas.pred$fitted, valley.ts), 3)
round(accuracy(valley.tot.quad.ar2.pred$fitted + valley.tot.quad.seas.pred$fitted, valley.ts), 3)
round(accuracy(naive(valley.ts)$fitted, valley.ts), 3)
round(accuracy(snaive(valley.ts)$fitted, valley.ts), 3)

# best valley predictors
valley.tot.auto.arima.pred$mean

write.csv(valley.tot.auto.arima.pred$mean, file = "Valley forecast 2026.csv", row.names = FALSE)
write.csv(hill.tot.2level, file = "Hill forecast 2026.csv", row.names = FALSE)

