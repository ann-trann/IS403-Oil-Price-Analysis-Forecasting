library(tidyverse)
library(randomForest)
library(caret)
library(lubridate)
library(corrplot)

# Đọc dữ liệu
df <- read.csv(file.choose())

# Xử lý ngày tháng
df$Month <- mdy(df$Month)  # Định dạng trong dataset là dạng "1/1/2005"
df$Year <- year(df$Month)
df$Month_Num <- month(df$Month)
df$Month <- NULL  # Xoá cột gốc

# Đổi tên biến mục tiêu cho dễ sử dụng (tránh ký tự đặc biệt)
colnames(df)[colnames(df) == "Cushing_OK_WTI_Spot_Price (Dollars per Barrel)"] <- "WTI_Price"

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

# Huấn luyện mô hình Random Forest
model <- randomForest(x = X_train, y = y_train, ntree = 100, importance = TRUE)

# Dự đoán và tính toán sai số
y_pred <- predict(model, newdata = X_test)
residuals <- y_test - y_pred

# Đánh giá mô hình
mae <- mean(abs(residuals))
mse <- mean(residuals^2)
rmse <- sqrt(mse)
r2 <- 1 - sum((y_test - y_pred)^2) / sum((y_test - mean(y_test))^2)
mape <- mean(abs(residuals / y_test)) * 100
max_err <- max(abs(residuals))

cat("MAE:", mae, "\nMSE:", mse, "\nRMSE:", rmse, "\nR2:", r2, "\nMAPE:", mape, "%\nMax Error:", max_err, "\n")

# Vẽ phân phối residuals
ggplot(data.frame(residuals), aes(x = residuals)) +
  geom_histogram(bins = 30, fill = "orange", color = "black", alpha = 0.7) +
  geom_density(color = "blue") +
  labs(title = "Residuals Distribution", x = "Residuals", y = "Frequency") +
  theme_minimal()

# Biểu đồ thực tế vs. dự đoán
ggplot(data.frame(Actual = y_test, Predicted = y_pred), aes(x = Actual, y = Predicted)) +
  geom_point(alpha = 0.7) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed") +
  labs(title = "Actual vs. Predicted Fuel Prices", x = "Actual Price", y = "Predicted Price") +
  theme_minimal()

# Biểu đồ sai số theo thời gian
ggplot(data.frame(Index = 1:length(residuals), Error = residuals), aes(x = Index, y = Error)) +
  geom_line() +
  geom_point() +
  labs(title = "Prediction Errors Over Time", x = "Sample Index", y = "Error (Actual - Predicted)") +
  theme_minimal()

# Feature importance theo %IncMSE
importance_df <- as.data.frame(importance(model))
importance_df$Feature <- rownames(importance_df)
importance_df <- importance_df %>% arrange(desc(`%IncMSE`))

ggplot(importance_df, aes(x = reorder(Feature, `%IncMSE`), y = `%IncMSE`)) +
  geom_bar(stat = "identity", fill = "darkgreen") +
  coord_flip() +
  labs(title = "Feature Importance (%IncMSE)", x = "Feature", y = "% Increase in MSE") +
  theme_minimal()

# Feature importance theo IncNodePurity
importance_df <- importance_df %>% arrange(desc(IncNodePurity))

ggplot(importance_df, aes(x = reorder(Feature, IncNodePurity), y = IncNodePurity)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(title = "Feature Importance (IncNodePurity)", x = "Feature", y = "Node Purity Increase") +
  theme_minimal()

# Heatmap tương quan
cor_matrix <- cor(df, use = "complete.obs")
corrplot(cor_matrix, method = "color", tl.cex = 0.8,
         col = colorRampPalette(c("red", "white", "blue"))(200),
         title = "Correlation Heatmap", mar = c(0,0,1,0))
