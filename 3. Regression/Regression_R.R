# Cài đặt các gói nếu chưa có
if (!require("tidyverse")) install.packages("tidyverse")
if (!require("caret")) install.packages("caret")
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("gridExtra")) install.packages("gridExtra")
if (!require("car")) install.packages("car")

# Load các thư viện cần thiết
library(tidyverse)
library(caret)
library(ggplot2)
library(gridExtra)
library(car)

# Đọc dữ liệu
df <- read.csv("C:\\Users\\trant\\Downloads\\process_data\\Final_Data.csv")

# --- MÔ HÌNH HỒI QUY TUYẾN TÍNH ---

# Lựa chọn biến độc lập và biến phụ thuộc
X <- df[, c(
  'GDP',
  'USD_EUR_Price',
  'USD_Dollar_Index',
  'GPRHC_USA',
  'Ending_Stocks..Thousand.Barrels.',
  'Exports_Crude_Oil..Thousand.Barrels.',
  'Imports_Crude_Oil..Thousand.Barrels.',
  'Product_Supplied..Thousand.Barrels.per.Day.',
  'Cushing_OK_Ending_Stocks..Thousand.Barrels.'
)]
y <- df[, 'Cushing_OK_WTI_Spot_Price..Dollars.per.Barrel.']

# Gộp dữ liệu làm một data frame để dễ dàng chia tập huấn luyện và kiểm tra
data <- cbind(X, price = y)

# Phân chia dữ liệu thành tập huấn luyện và tập kiểm tra
set.seed(42)
train_indices <- createDataPartition(data$price, p = 0.8, list = FALSE)
train_data <- data[train_indices, ]
test_data <- data[-train_indices, ]

# Xây dựng mô hình trên tập huấn luyện
model <- lm(price ~ ., data = train_data)
cat("\nKết quả mô hình:\n")
summary_model <- summary(model)
print(summary_model)

# Kiểm tra đa cộng tuyến
vif_result <- vif(model)
cat("\nKiểm tra đa cộng tuyến (VIF):\n")
print(vif_result)

# Dự đoán và đánh giá mô hình trên tập kiểm tra
predictions <- predict(model, test_data)

# Hàm tính MAPE
mean_absolute_percentage_error <- function(actual, predicted) {
  mean(abs((actual - predicted) / actual)) * 100
}

# Các chỉ số đánh giá
mse <- mean((test_data$price - predictions)^2)
rmse <- sqrt(mse)
mae <- mean(abs(test_data$price - predictions))
r2 <- 1 - sum((test_data$price - predictions)^2) / sum((test_data$price - mean(test_data$price))^2)
mape <- mean_absolute_percentage_error(test_data$price, predictions)

cat("\nĐánh giá mô hình tuyến tính trên tập kiểm tra:\n")
cat(sprintf("MSE: %.4f\n", mse))
cat(sprintf("RMSE: %.4f\n", rmse))
cat(sprintf("MAE: %.4f\n", mae))
cat(sprintf("R²: %.4f\n", r2))
cat(sprintf("MAPE: %.2f%%\n", mape))

# Biểu đồ giá trị thực tế và dự đoán
p1 <- ggplot(data.frame(actual = test_data$price, predicted = predictions), aes(x = actual, y = predicted)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(
    x = "Giá dầu thực tế ($/thùng)",
    y = "Giá dầu dự đoán ($/thùng)",
    title = "So sánh giá dầu thực tế và dự đoán (Mô hình tuyến tính)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Biểu đồ phân bố sai số
residuals <- test_data$price - predictions
p2 <- ggplot(data.frame(residuals = residuals), aes(x = residuals)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "skyblue", alpha = 0.7) +
  geom_density(color = "blue") +
  labs(
    x = "Sai số",
    y = "Mật độ",
    title = "Phân bố sai số (Mô hình tuyến tính)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

p3 <- ggplot(data.frame(predicted = predictions, residuals = residuals), aes(x = predicted, y = residuals)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(
    x = "Giá trị dự đoán",
    y = "Sai số",
    title = "Sai số và giá trị dự đoán (Mô hình tuyến tính)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Hiển thị các biểu đồ cho mô hình tuyến tính
grid.arrange(p1, p2, p3, ncol = 2)

# --- MÔ HÌNH THỨ 2: LOẠI BỎ BIẾN IMPORTS_CRUDE_OIL ---

# Tạo tập dữ liệu mới không có biến Imports_Crude_Oil
X_2 <- df[, c(
  'GDP',
  'USD_EUR_Price',
  'USD_Dollar_Index',
  'GPRHC_USA',
  'Ending_Stocks..Thousand.Barrels.',
  'Exports_Crude_Oil..Thousand.Barrels.',
  'Product_Supplied..Thousand.Barrels.per.Day.',
  'Cushing_OK_Ending_Stocks..Thousand.Barrels.'
)]
data_2 <- cbind(X_2, price = y)

# Sử dụng cùng phương pháp phân chia để so sánh hiệu suất
train_data_2 <- data_2[train_indices, ]
test_data_2 <- data_2[-train_indices, ]

# Xây dựng mô hình mới
model_2 <- lm(price ~ ., data = train_data_2)
cat("\nKết quả mô hình loại bỏ biến Imports_Crude_Oil:\n")
summary_model_2 <- summary(model_2)
print(summary_model_2)

# Kiểm tra đa cộng tuyến cho mô hình mới
vif_result_2 <- vif(model_2)
cat("\nKiểm tra đa cộng tuyến (VIF) cho mô hình mới:\n")
print(vif_result_2)

# Dự đoán trên tập kiểm tra với mô hình mới
predictions_2 <- predict(model_2, test_data_2)

# Các chỉ số đánh giá cho mô hình mới
mse_2 <- mean((test_data_2$price - predictions_2)^2)
rmse_2 <- sqrt(mse_2)
mae_2 <- mean(abs(test_data_2$price - predictions_2))
r2_2 <- 1 - sum((test_data_2$price - predictions_2)^2) / sum((test_data_2$price - mean(test_data_2$price))^2)
mape_2 <- mean_absolute_percentage_error(test_data_2$price, predictions_2)

cat("\nĐánh giá mô hình mới trên tập kiểm tra:\n")
cat(sprintf("MSE: %.4f\n", mse_2))
cat(sprintf("RMSE: %.4f\n", rmse_2))
cat(sprintf("MAE: %.4f\n", mae_2))
cat(sprintf("R²: %.4f\n", r2_2))
cat(sprintf("MAPE: %.2f%%\n", mape_2))

# Biểu đồ giá trị thực tế và dự đoán cho mô hình mới
p4 <- ggplot(data.frame(actual = test_data_2$price, predicted = predictions_2), aes(x = actual, y = predicted)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(
    x = "Giá dầu thực tế ($/thùng)",
    y = "Giá dầu dự đoán ($/thùng)",
    title = "So sánh giá dầu thực tế và dự đoán (Mô hình 2)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Biểu đồ phân bố sai số cho mô hình mới
residuals_2 <- test_data_2$price - predictions_2
p5 <- ggplot(data.frame(residuals = residuals_2), aes(x = residuals)) +
  geom_histogram(aes(y = after_stat(density)), bins = 30, fill = "skyblue", alpha = 0.7) +
  geom_density(color = "blue") +
  labs(
    x = "Sai số",
    y = "Mật độ",
    title = "Phân bố sai số (Mô hình 2)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

p6 <- ggplot(data.frame(predicted = predictions_2, residuals = residuals_2), aes(x = predicted, y = residuals)) +
  geom_point() +
  geom_hline(yintercept = 0, color = "red", linetype = "dashed") +
  labs(
    x = "Giá trị dự đoán",
    y = "Sai số",
    title = "Sai số và giá trị dự đoán (Mô hình 2)"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Hiển thị các biểu đồ cho mô hình mới
grid.arrange(p4, p5, p6, ncol = 2)

# So sánh chất lượng hai mô hình
comparison_df <- data.frame(
  Metric = c("MSE", "RMSE", "MAE", "R²", "MAPE (%)"),
  Model_1 = c(mse, rmse, mae, r2, mape),
  Model_2 = c(mse_2, rmse_2, mae_2, r2_2, mape_2)
)

cat("\nSo sánh hai mô hình:\n")
print(comparison_df)