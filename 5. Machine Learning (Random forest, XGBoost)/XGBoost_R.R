# Load libraries
library(tidyverse)
library(caret)
library(lubridate)
library(xgboost)
library(corrplot)

# Đọc dữ liệu
df <- read.csv(file.choose())

# Chuẩn hóa tên cột để tránh lỗi do ký tự đặc biệt
names(df) <- make.names(names(df))

# Xử lý ngày tháng
df$Month <- mdy(df$Month)
df$Year <- year(df$Month)
df$Month_Num <- month(df$Month)
df$Month <- NULL  # Xoá cột gốc

# Biến mục tiêu
target <- "Cushing_OK_WTI_Spot_Price..Dollars.per.Barrel."
y <- df[[target]]
X <- df %>% select(-all_of(target))

# Train-test split
set.seed(42)
trainIndex <- createDataPartition(y, p = 0.8, list = FALSE)
X_train <- X[trainIndex, ]
X_test <- X[-trainIndex, ]
y_train <- y[trainIndex]
y_test <- y[-trainIndex]

# Chuyển dữ liệu thành ma trận cho xgboost
X_train_matrix <- as.matrix(X_train)
X_test_matrix <- as.matrix(X_test)

# Huấn luyện mô hình XGBoost
dtrain <- xgb.DMatrix(data = X_train_matrix, label = y_train)
dtest <- xgb.DMatrix(data = X_test_matrix, label = y_test)

xgb_model <- xgboost(
  data = dtrain,
  objective = "reg:squarederror",
  nrounds = 100,
  max_depth = 6,
  eta = 0.1,
  verbose = 0
)

# Dự đoán
y_pred <- predict(xgb_model, newdata = dtest)
residuals <- y_test - y_pred

# Đánh giá mô hình
mae <- mean(abs(residuals))
mse <- mean((residuals)^2)
rmse <- sqrt(mse)
r2 <- 1 - sum((y_test - y_pred)^2) / sum((y_test - mean(y_test))^2)
mape <- mean(abs(residuals / y_test)) * 100
max_err <- max(abs(residuals))

cat(sprintf("MAE: %.4f\nMSE: %.4f\nRMSE: %.4f\nR²: %.4f\nMAPE: %.2f%%\nMax Error: %.4f\n",
            mae, mse, rmse, r2, mape, max_err))

# Biểu đồ phân phối residuals
ggplot(data.frame(residuals), aes(x = residuals)) +
  geom_histogram(bins = 30, fill = "orange", color = "black", alpha = 0.7) +
  geom_density(color = "blue") +
  labs(title = "Residuals Distribution", x = "Residuals", y = "Frequency") +
  theme_minimal()

# Biểu đồ actual vs predicted
ggplot(data.frame(Actual = y_test, Predicted = y_pred), aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.7) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Actual vs. Predicted Fuel Prices", x = "Actual Price", y = "Predicted Price") +
  theme_minimal()

# Biểu đồ lỗi theo thời gian
ggplot(data.frame(Index = 1:length(residuals), Error = residuals), aes(x = Index, y = Error)) +
  geom_line() +
  geom_point() +
  labs(title = "Prediction Errors Over Time", x = "Sample Index", y = "Error (Actual - Predicted)") +
  theme_minimal()

# Importance của các đặc trưng
importance_matrix <- xgb.importance(model = xgb_model)
importance_df <- as_tibble(importance_matrix)

ggplot(importance_df, aes(x = reorder(Feature, Gain), y = Gain)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Feature Importance (Gain)", x = "Feature", y = "Gain") +
  theme_minimal()

# Correlation heatmap
cor_matrix <- cor(df, use = "complete.obs")
corrplot(cor_matrix, method = "color", tl.cex = 0.8,
         col = colorRampPalette(c("red", "white", "blue"))(200),
         title = "Correlation Heatmap", mar = c(0,0,1,0))
