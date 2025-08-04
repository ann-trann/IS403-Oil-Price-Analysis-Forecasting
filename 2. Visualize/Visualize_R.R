library(readr)
library(dplyr)
library(ggplot2)
library(scales)
library(lubridate)

# ---- Đọc dữ liệu ----
df <- read_csv('C:\\Users\\trant\\Downloads\\process_data\\Merged_Data.csv')

# ---- Chuyển đổi định dạng thời gian ----
df$Month <- as.Date(df$Month, format = "%m/%d/%Y")



# ---- Biểu đồ giá WTI ----
ggplot(df, aes(x = Month, y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`)) +
  geom_line(color = "blue") +
  labs(title = "Biểu đồ giá WTI theo thời gian",
       x = "Thời gian",
       y = "Giá WTI (USD/thùng)") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))




# ---- Biểu đồ các biến kinh tế vi mô ----

# Các biến kinh tế vi mô
micro_vars <- c("GDP", "USD_EUR_Price", "USD_Dollar_Index", "GPRHC_USA")

# Vẽ biểu đồ cho từng biến vi mô
for (col in micro_vars) {
  # Thiết lập cho 2 trục
  p <- ggplot(df, aes(x = Month)) +
    geom_line(aes_string(y = col), color = "blue") +
    labs(title = paste0("Biểu đồ - ", col, " và Cushing OK WTI Spot Price theo thời gian"),
         x = "Thời gian") +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  # Tạo scale_factor phù hợp
  scale_factor <- max(df[[col]], na.rm = TRUE) / 
    max(df$`Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`, na.rm = TRUE)
  
  # Thêm trục phải cho WTI
  p <- p + 
    geom_line(aes(y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)` * scale_factor), 
              color = "orange", linetype = "dashed") +
    scale_y_continuous(name = col,
                       sec.axis = sec_axis(~./scale_factor, 
                                           name = "Cushing OK WTI Spot Price (Dollars per Barrel)"))
  
  print(p)
}



# ---- Biểu đồ nhóm giá dầu thô ----
# Nhóm giá cả dầu thô
price_vars <- c("First_Purchase_Price (Dollars per Barrel)",
                "Landed_Costs (Dollars per Barrel)",
                "Cushing_OK_WTI_Spot_Price (Dollars per Barrel)")

# Chuyển đổi dữ liệu
df_long <- df %>%
  select(Month, all_of(price_vars)) %>%
  filter(if_all(all_of(price_vars), ~!is.na(.))) %>%
  pivot_longer(-Month, names_to = "Price_Type", values_to = "Value")

# Vẽ biểu đồ
ggplot(df_long, aes(x = Month, y = Value, color = Price_Type)) +
  geom_line() +
  labs(title = "Biểu đồ đường - Nhóm Giá cả dầu thô",
       x = "Thời gian", 
       y = "Giá (USD/thùng)") +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



# ---- Biểu đồ Sản xuất, Cung cấp và Giá dầu WTI ---- 

# Tính số lượng Product_Supplied theo tháng
df <- df %>%
  mutate(Days_in_Month = days_in_month(Month),
         `Product_Supplied (Thousand Barrels per Month)` = 
           `Product_Supplied (Thousand Barrels per Day)` * Days_in_Month)

# Tạo biểu đồ 2 trục
ggplot(df, aes(x = Month)) +
  # Trục trái: Sản xuất và cung cấp
  geom_line(aes(y = `Field_Production (Thousand Barrels)`, color = "Sản xuất dầu")) +
  geom_line(aes(y = `Product_Supplied (Thousand Barrels per Month)`, color = "Dầu được cung cấp")) +
  # Màu sắc và nhãn
  scale_color_manual(values = c("Sản xuất dầu" = "blue", 
                                "Dầu được cung cấp" = "green",
                                "Giá dầu WTI" = "red")) +
  # Trục phải: Giá dầu WTI
  geom_line(aes(y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)` * 1000, 
                color = "Giá dầu WTI"), linetype = "dashed") +
  scale_y_continuous(name = "Số lượng (nghìn thùng)",
                     sec.axis = sec_axis(~./1000, name = "Giá dầu WTI (USD/thùng)")) +
  # Tiêu đề và định dạng
  labs(title = "Biểu đồ 2 trục: Sản xuất, Cung cấp và Giá dầu WTI theo thời gian",
       x = "Thời gian", color = "") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





# ---- Biểu đồ Dự trữ cuối kỳ và Giá WTI ---- 
# Biểu đồ dự trữ dầu và giá WTI
ggplot(df, aes(x = Month)) +
  # Trục trái: Ending Stocks
  geom_line(aes(y = `Ending_Stocks (Thousand Barrels)`), color = "blue") +
  # Trục phải: WTI Spot Price
  geom_line(aes(y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)` * 1000), 
            color = "red", linetype = "dashed") +
  scale_y_continuous(name = "Ending Stocks (nghìn thùng)",
                     sec.axis = sec_axis(~./1000, name = "Giá WTI (USD/thùng)")) +
  labs(title = "Dự trữ dầu cuối kỳ và Giá WTI", 
       x = "Thời gian") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))




# ---- Biểu đồ Xuất - Nhập khẩu dầu thô ---- 

# Lọc dữ liệu
df_plot <- df %>%
  select(Month, 
         `Exports_Crude_Oil (Thousand Barrels)`, 
         `Imports_Crude_Oil (Thousand Barrels)`, 
         `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`) %>%
  drop_na()

# Tìm hệ số scale thích hợp cho trục phải
scale_factor <- 1000 # Điều chỉnh theo dữ liệu thực tế

# Vẽ biểu đồ
ggplot(df_plot, aes(x = Month)) +
  # Trục trái: Xuất/Nhập khẩu
  geom_line(aes(y = `Exports_Crude_Oil (Thousand Barrels)`, color = "Xuất khẩu dầu thô")) +
  geom_line(aes(y = `Imports_Crude_Oil (Thousand Barrels)`, color = "Nhập khẩu dầu thô")) +
  # Trục phải: Giá WTI
  geom_line(aes(y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)` * scale_factor, 
                color = "WTI Spot Price"), linetype = "dashed") +
  # Màu sắc và nhãn
  scale_color_manual(values = c("Xuất khẩu dầu thô" = "green", 
                                "Nhập khẩu dầu thô" = "blue", 
                                "WTI Spot Price" = "red")) +
  scale_y_continuous(name = "Xuất/Nhập khẩu dầu thô (nghìn thùng)",
                     sec.axis = sec_axis(~./scale_factor, name = "Giá dầu WTI (USD/thùng)")) +
  # Tiêu đề và định dạng
  labs(title = "Biểu đồ hai trục: Xuất/Nhập khẩu dầu thô và Giá WTI theo thời gian",
       x = "Thời gian", color = "") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



# ---- Biểu đồ cột chồng Nhập khẩu theo nguồn ---- 
# Thêm cột Year để nhóm
df <- df %>%
  mutate(Year = year(Month))

# Tổng hợp dữ liệu theo năm
imports_by_year <- df %>%
  group_by(Year) %>%
  summarise(
    Persian_Gulf = sum(`Imports_from_Persian_Gulf (Thousand Barrels)`, na.rm = TRUE),
    OPEC = sum(`Imports_from_OPEC (Thousand Barrels)`, na.rm = TRUE),
    Non_OPEC = sum(`Imports_from_Non-OPEC (Thousand Barrels)`, na.rm = TRUE)
  ) %>%
  pivot_longer(-Year, names_to = "Source", values_to = "Volume")

# Vẽ biểu đồ cột chồng
ggplot(imports_by_year, aes(x = factor(Year), y = Volume, fill = Source)) +
  geom_bar(stat = "identity", alpha = 0.85) +
  # Màu sắc giống như Python
  scale_fill_manual(values = c("Persian_Gulf" = "#1f77b4", 
                               "OPEC" = "#ff7f0e", 
                               "Non_OPEC" = "#2ca02c")) +
  labs(title = "Biểu đồ cột chồng Nhập khẩu dầu thô theo nguồn (Persian Gulf, OPEC, Non-OPEC)",
       x = "Năm", 
       y = "Lượng nhập khẩu (Nghìn thùng)") +
  theme_minimal() +
  theme(legend.position = "upper left",
        legend.title = element_blank())



# ---- Biểu đồ hai trục Tồn kho tại Cushing và Giá WTI ---- 

# Lọc dữ liệu cho Cushing
df_cushing <- df %>%
  select(Month, 
         `Cushing_OK_Ending_Stocks (Thousand Barrels)`, 
         `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)`) %>%
  drop_na()

# Hệ số tỷ lệ phù hợp
scale_factor <- 1000 # Điều chỉnh theo dữ liệu thực tế

# Vẽ biểu đồ
ggplot(df_cushing, aes(x = Month)) +
  # Trục trái: Tồn kho
  geom_line(aes(y = `Cushing_OK_Ending_Stocks (Thousand Barrels)`), color = "blue") +
  # Trục phải: Giá WTI
  geom_line(aes(y = `Cushing_OK_WTI_Spot_Price (Dollars per Barrel)` * scale_factor), 
            color = "red", linetype = "dashed") +
  scale_y_continuous(name = "Tồn kho (nghìn thùng)",
                     sec.axis = sec_axis(~./scale_factor, name = "Giá dầu WTI (USD/thùng)")) +
  # Tiêu đề và định dạng
  labs(title = "Biểu đồ hai trục: Tồn kho dầu và Giá WTI tại Cushing, OK", 
       x = "Thời gian") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
