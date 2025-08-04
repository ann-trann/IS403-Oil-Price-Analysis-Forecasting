library(readr)
library(forecast)
library(tseries)
library(ggplot2)
library(Metrics)

# Đọc dữ liệu
df <- read_csv('./Final_Data.csv')
df <- df[, c("Month", "Cushing_OK_WTI_Spot_Price (Dollars per Barrel)")]

# Chuyển cột Month thành định dạng Date 
df$Month <- as.Date(df$Month, format = "%m/%d/%Y")

# Vẽ biểu đồ thời gian
ggplot(df, aes(x = Month, y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`)) +
  geom_line() +
  ggtitle("Cushing WTI Spot Price") +
  xlab("Month") + ylab("Spot Price")

# Kiểm tra tính dừng bằng ADF test
x <- na.omit(df$`Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`)
adf_test <- adf.test(x, k = 1)$p.value

if (adf_test < 0.05) {
  cat(sprintf("%.4f: dữ liệu trên đã dừng\n", adf_test))
  cat("Chọn d = 0\n")  # Dữ liệu dừng rồi thì không cần sai phân
} else {
  cat(sprintf("%.4f: dữ liệu chưa dừng\n", adf_test))
  cat("Chọn d = 1\n")
}

# Vẽ ACF và PACF
par(mfrow = c(1, 2))
acf(df$`Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`, main = "ACF Plot (Determining MA(q))")
pacf(df$`Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`, main = "PACF Plot (Determining AR(p))")
par(mfrow = c(1, 1))

# Chuẩn bị dữ liệu
series <- ts(df$`Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`)

# Tách train/test
train_size <- floor(length(series) * 0.8)
train <- ts(series[1:train_size])
test <- ts(series[(train_size + 1):length(series)], start = train_size + 1)

# Vẽ dữ liệu train/test
plot.ts(train, col = "black", ylab = "Spot Price", main = "Train and Test Data Split", xlim = c(1, length(series)))
lines(test, col = "blue")

# Thêm đường phân cách giữa train và test
abline(v = train_size, col = "red", lty = 2)

# Thêm chú thích
legend("topleft", legend = c("Train", "Test", "Split Point"),
       col = c("black", "blue", "red"), lty = c(1, 1, 2), bty = "n")

# Huấn luyện mô hình ARIMA thủ công
model <- arima(train, order = c(2, 0, 0))
forecast_values <- forecast(model, h = length(test))

# Vẽ kết quả dự báo
plot(forecast_values, main = "ARIMA Forecast vs Actual Test Data")
lines(test, col = "red", lty = 2)
legend("topright", legend = c("Forecast", "Actual Test"), 
       col = c("blue", "red"), lty = c(1, 2), bty = "n")

pred <- forecast_values$mean

# Tính sai số so với test
library(Metrics)

mae_test <- mae(test, pred)
mse_test <- mse(test, pred)
rmse_test <- rmse(test, pred)
mape_test <- mape(test, pred) * 100

cat(sprintf("MAE: %.2f\nMSE: %.2f\nRMSE: %.2f\nMAPE: %.2f%%\n", 
            mae_test, mse_test, rmse_test, mape_test))

summary(model)

# Sử dụng auto.arima để tìm mô hình tốt nhất
auto_model <- auto.arima(train, d = 0, max.p = 5, max.q = 5,
                         start.p = 0, start.q = 0,
                         seasonal = FALSE, stepwise = TRUE, trace = TRUE)

# ARIMAX

y <- df$`Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`
exog <- df[, c("GPRHC_USA", "USD_Dollar_Index")]

# Chia train/test
train_size <- floor(0.8 * length(y))
y_train <- y[1:train_size]
y_test <- y[(train_size + 1):length(y)]

exog_train <- as.matrix(exog[1:train_size, ])
exog_test <- as.matrix(exog[(train_size + 1):nrow(exog), ])

# Huấn luyện mô hình ARIMAX
model <- Arima(y_train, order = c(2, 0, 0), xreg = exog_train)

# Dự báo
n_forecast <- length(y_test)
forecast_result <- forecast(model, h = n_forecast, xreg = exog_test)

# Biểu đồ
forecast_df <- data.frame(
  Time = seq_along(y),
  Actual = y,
  Forecast = c(rep(NA, train_size), forecast_result$mean),
  Lower = c(rep(NA, train_size), forecast_result$lower[,2]),
  Upper = c(rep(NA, train_size), forecast_result$upper[,2])
)

ggplot(forecast_df, aes(x = Time)) +
  geom_line(aes(y = Actual), color = "black", size = 1, alpha = 0.8) +
  geom_line(aes(y = Forecast), color = "red", size = 1) +
  geom_ribbon(aes(ymin = Lower, ymax = Upper), fill = "pink", alpha = 0.3) +
  geom_vline(xintercept = train_size, linetype = "dashed", color = "gray") +
  labs(title = "Dự báo ARIMAX", y = "Giá dầu", x = "Thời gian") +
  theme_minimal()

summary(model)

# So sánh với y_test
pred <- forecast_result$mean

# Tính sai số
library(Metrics)
mae_test <- mae(y_test, pred)
rmse_test <- rmse(y_test, pred)
mape_test <- mape(y_test, pred) * 100

cat(sprintf("MAE: %.2f\nMSE: %.2f\nRMSE: %.2f\nMAPE: %.2f%%\n", 
            mae_test, mse_test, rmse_test, mape_test))


