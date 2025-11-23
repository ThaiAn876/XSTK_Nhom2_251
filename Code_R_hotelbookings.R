## A. Preprocess

# 1. Read the data:
# Read the data from CSV file và save as hotel_bookings
hotel_bookings <- read.csv("D:/hotel_bookings.csv")

# Review the first few lines of the dataset to verify
head(hotel_bookings)

# Remove duplicate entries
hotel_bookings <- unique(hotel_bookings)

# Extract required columns from the original dataset and store in new_data
new_data <- hotel_bookings[, c("lead_time", "stays_in_weekend_nights", "stays_in_week_nights", 
                               "meal", "adults", "children", "babies", "reserved_room_type", 
                               "customer_type", "market_segment", "adr")]

# Verify the structure of new_data to confirm correct column selection
str(new_data)

# 2. Check for missing data:
# Load the questionr library to use the freq.na() function to check the proportion of missing (NA) values in each column
library(questionr)
freq.na(new_data)

# Remove rows containing missing (NA) values from the entire dataset
new_data <- na.omit(new_data)

# Remove outliers based on IQR
# Calculate IQR for 'adr'
Q1 <- quantile(new_data[["adr"]], 0.25)
Q3 <- quantile(new_data[["adr"]], 0.75)
IQR <- Q3 - Q1

# Remove outliers
lower_bound <- Q1 - 1.5 * IQR
upper_bound <- Q3 + 1.5 * IQR
new_data2 <- new_data[new_data[["adr"]] >= lower_bound & new_data[["adr"]] <= upper_bound, ]

# Remove zero or negative ADR
new_data3 <- new_data2[new_data2$adr > 0, ]
# Thêm biến 'hotel' vào phân tích
new_data$hotel <- hotel_bookings$hotel[match(rownames(new_data), rownames(hotel_bookings))]
new_data2$hotel <- hotel_bookings$hotel[match(rownames(new_data2), rownames(hotel_bookings))]
new_data3$hotel <- hotel_bookings$hotel[match(rownames(new_data3), rownames(hotel_bookings))]


## B. Descriptive statistics:

# 1. Calculate descriptive statistics for numeric columns:
# Identify numeric columns in new_data
num_col <- sapply(new_data, is.numeric)

# Filter numeric columns from new_data into num_data
num_data <- new_data[, num_col]

# Compute descriptive statistics (Mean, SD, Min, Q1, Median, Q3, Max) for each variable in num_data
num_col <- sapply(new_data, is.numeric)
num_data <- new_data[, num_col]
summary_result <- sapply(num_data, function(x) {
  c(
    Mean = mean(x),                  # Trung bình
    SD = sd(x),                      # Độ lệch chuẩn
    Min = min(x),                    # Giá trị nhỏ nhất
    Q1 = quantile(x, 0.25),          # Phân vị 25% (Q1)
    Median = median(x),              # Trung vị (Median)
    Q3 = quantile(x, 0.75),          # Phân vị 75% (Q3)
    Max = max(x)                     # Giá trị lớn nhất
  )
})

# In kết quả thống kê mô tả cho các biến số học (numeric)
summary_result

# 2. Kiểm tra các cột có kiểu dữ liệu chuỗi (categorical):
# Xác định các cột không phải là kiểu numeric (tức là các cột chuỗi)
chr_col <- !sapply(new_data, is.numeric)

# Lọc ra các cột chuỗi từ new_data
chr_data <- new_data[, chr_col]

# Chuyển các cột chuỗi thành kiểu factor để dễ dàng phân tích và thống kê
chr_data <- lapply(chr_data, as.factor)

# Chuyển kết quả thành một data.frame để dễ dàng xử lý
chr_data <- as.data.frame(chr_data)

# Lập bảng thống kê tần số (frequency) cho các biến phân loại (categorical)
summary(chr_data)

# 2. Vẽ các đồ thị

# Nạp thư viện ggplot2 để vẽ đồ thị
library(ggplot2)

# Vẽ histogram cho cột 'adr' với ggplot2
# Cấu hình biểu đồ histogram với binwidth = 1, màu sắc và alpha cho thanh histogram
ggplot(new_data, aes(x = adr)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black", alpha = 0.7) +
  theme_minimal() +  # Sử dụng theme tối giản
  labs(title = "Histogram of ADR", x = "ADR", y = "Frequency") +  # Thêm tiêu đề và nhãn cho trục
  theme(
    plot.title = element_text(hjust = 0.5),  # Căn giữa tiêu đề
    axis.text = element_text(size = 12),  # Định dạng kích thước chữ cho trục
    axis.title = element_text(size = 14)  # Định dạng kích thước chữ cho nhãn trục
  )

# Tính toán IQR (Interquartile Range) để phát hiện các ngoại lai
column_name <- 'adr'

# Tính Q1 (phân vị 25%) và Q3 (phân vị 75%) của cột 'adr'
Q1 <- quantile(new_data[[column_name]], 0.25)
Q3 <- quantile(new_data[[column_name]], 0.75)
IQR <- Q3 - Q1  # Tính IQR

# Xác định các giới hạn của ngoại lai
lower_bound <- Q1 - 1.5 * IQR  # Giới hạn dưới
upper_bound <- Q3 + 1.5 * IQR  # Giới hạn trên

# Lọc dữ liệu, chỉ giữ lại các giá trị không phải ngoại lai (ADR nằm trong khoảng IQR)
new_data2 <- new_data[new_data[[column_name]] >= lower_bound & new_data[[column_name]] <= upper_bound, ]

# Vẽ histogram cho 'adr' sau khi loại bỏ các ngoại lai
ggplot(new_data2, aes(x = adr)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black", alpha = 0.7) +
  theme_minimal() +
  labs(title = "Histogram of ADR", x = "ADR", y = "Frequency") +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 14)
  )

# Tính số lượng quan sát ban đầu và số lượng sau khi loại bỏ ngoại lai
total_rows <- nrow(new_data)  # Số lượng quan sát ban đầu
filtered_rows <- nrow(new_data2)  # Số lượng quan sát sau khi lọc ngoại lai

# Tính số lượng ngoại lai đã loại bỏ
outliers_removed <- total_rows - filtered_rows

# Tính tỷ lệ ngoại lai bị loại bỏ
outliers_removed / total_rows * 100  # Tỷ lệ ngoại lai bị loại bỏ

# Lọc bỏ các quan sát có giá trị 'adr' nhỏ hơn hoặc bằng 0
new_data3 <- new_data2[new_data2$adr > 0, ]

# Tính số lượng quan sát ban đầu và số lượng sau khi lọc (loại bỏ các giá trị adr <= 0)
total_rows <- nrow(new_data2)  # Số lượng quan sát ban đầu
filtered_rows <- nrow(new_data3)  # Số lượng quan sát sau khi lọc

# Tính tỷ lệ quan sát bị loại bỏ (adr <= 0)
removed_rows <- total_rows - filtered_rows
removed_rows / total_rows * 100  # Tỷ lệ loại bỏ theo phần trăm

# Vẽ histogram cho 'adr' sau khi loại bỏ các giá trị <= 0
ggplot(new_data3, aes(x = adr)) +
  geom_histogram(binwidth = 1, fill = "skyblue", color = "black", alpha = 0.7) +
  theme_minimal() +
  labs(title = "Histogram of ADR", x = "ADR", y = "Frequency") +
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 14)
  )

# Kiểm tra các cột là kiểu số trong 'new_data3'
continuous_cols <- sapply(new_data3, is.numeric)

# Lọc các cột liên tục, bỏ cột adr ra khỏi danh sách các cột liên tục
continuous_cols <- names(continuous_cols)[continuous_cols]
continuous_cols <- continuous_cols[continuous_cols != "adr"]

# Vẽ đồ thị phân tán giữa 'adr' và các biến liên tục trong 'new_data3'
for (col in continuous_cols) {
  # Tạo đồ thị phân tán giữa 'adr' và từng biến liên tục
  p <- ggplot(new_data3, aes_string(x = col, y = "adr")) +
    geom_point(color = "blue", alpha = 0.6) +  # Tạo điểm với màu sắc và độ trong suốt
    labs(title = paste("Scatter plot of adr vs", col),  # Tiêu đề của đồ thị
         x = col, y = "adr") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5))  # Căn giữa tiêu đề
  
  # In đồ thị ra
  print(p)
}

# Kiểm tra các cột là kiểu phân loại trong 'new_data3'
categorical_cols <- !sapply(new_data3, is.numeric)

# Lọc các cột phân loại, bỏ cột adr ra khỏi danh sách
categorical_cols <- names(categorical_cols)[categorical_cols]
categorical_cols <- categorical_cols[categorical_cols != "adr"]

# Vẽ boxplot giữa 'adr' và các biến phân loại trong 'new_data3'
for (col in categorical_cols) {
  # Tạo đồ thị boxplot giữa 'adr' và từng biến phân loại
  p <- ggplot(new_data3, aes_string(x = col, y = "adr")) +
    geom_boxplot(color = "blue", fill = "lightblue", alpha = 0.6) +  # Tạo boxplot với màu sắc
    labs(title = paste("Boxplot of adr by", col),  # Tiêu đề của đồ thị
         x = col, y = "adr") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5))  # Căn giữa tiêu đề
  
  # In đồ thị ra
  print(p)
}

# Nạp thư viện corrplot để vẽ ma trận tương quan
library(corrplot)

# Lấy ra bộ dữ liệu chỉ gồm các cột liên tục (numeric) từ 'new_data3'
continuous_data <- new_data3[, continuous_cols]

# Tính ma trận tương quan giữa các biến liên tục
cor_matrix <- cor(continuous_data, use = "complete.obs")  # "complete.obs" để bỏ qua các giá trị thiếu

# In ma trận tương quan
print(cor_matrix)

# Vẽ đồ thị ma trận tương quan sử dụng hàm corrplot
corrplot(cor_matrix, method = "square", tl.col = "black",  # Hiển thị ma trận tương quan dưới dạng hình vuông
         tl.cex = 0.8, addCoef.col = "black", number.cex = 0.7)  # Thêm giá trị hệ số tương quan vào ma trận


## C. Thống kê suy diễn

# 1. Thiết lập mô hình huấn luyện và kiểm tra:

# Chọn một số ngẫu nhiên để đảm bảo tính tái lập (reproducibility) cho các bước tiếp theo
set.seed(9)

# Chọn ngẫu nhiên 80% số hàng trong dữ liệu 'new_data3' làm tập huấn luyện (train)
train.rows <- sample(rownames(new_data3), dim(new_data3)[1] * 0.8)  # Tạo mẫu huấn luyện từ 80% số hàng
train_data <- new_data3[train.rows, ]  # Tạo tập huấn luyện từ dữ liệu đã chọn

# Xác định các hàng còn lại làm tập kiểm tra (test)
test.rows <- setdiff(rownames(new_data3), train.rows)  # Các hàng không có trong tập huấn luyện sẽ là tập kiểm tra
test_data <- new_data3[test.rows, ]  # Tạo tập kiểm tra

# 2. Xây dựng mô hình hồi quy tuyến tính trên tập huấn luyện:
# Mô hình hồi quy tuyến tính đầu tiên sử dụng một số biến số để dự báo 'adr'
model <- lm(adr ~ lead_time + stays_in_weekend_nights + stays_in_week_nights 
            + meal + adults + children + babies + reserved_room_type + customer_type 
            + market_segment, train_data)

# In kết quả tóm tắt của mô hình (summary) để xem các hệ số và các chỉ số đánh giá mô hình
summary(model)

# Mô hình hồi quy tuyến tính thứ hai với một số biến số khác
model2 <- lm(adr ~ stays_in_weekend_nights + stays_in_week_nights
             + meal + adults + children + reserved_room_type + customer_type
             + market_segment, train_data)

# In kết quả tóm tắt của mô hình thứ hai
summary(model2)

# So sánh mô hình đầy đủ và mô hình rút gọn bằng ANOVA
anova(model2, model)

# Vẽ các đồ thị chẩn đoán (diagnostic plots) cho mô hình thứ hai
par(mfrow=c(2,2))  # Chia cửa sổ vẽ thành 2x2 đồ thị
plot(model2)

# 3. Dự báo trên tập kiểm tra (test_data)
# Dự báo giá trị 'adr' dựa trên mô hình thứ hai
predictions <- predict(model2, newdata = test_data)

# In ra vài dự báo để kiểm tra kết quả
head(predictions)

# 4. Đánh giá mô hình với các chỉ số đánh giá
# So sánh giá trị thực tế với giá trị dự báo để tính toán các chỉ số đánh giá mô hình

# Lấy giá trị thực tế 'adr' từ tập kiểm tra
actual_values <- test_data$adr  

# Tính R-squared (Hệ số xác định) - Đo lường mức độ phù hợp của mô hình
rsq <- 1 - sum((actual_values - predictions)^2) / sum((actual_values - mean(actual_values))^2)
print(rsq)  # In kết quả R-squared

# Tính MSE (Mean Squared Error) - Đo độ lệch bình quân của dự báo so với giá trị thực tế
mse <- mean((actual_values - predictions)^2)
print(mse)  # In kết quả MSE

# Tính RMSE (Root Mean Squared Error) - Căn bậc hai của MSE, giúp hiểu rõ hơn độ lệch dự báo
rmse <- sqrt(mse)
print(rmse)  # In kết quả RMSE

# Tính MAE (Mean Absolute Error) - Đo độ lệch tuyệt đối trung bình của dự báo
mae <- mean(abs(actual_values - predictions))
print(mae)  # In kết quả MAE

## 5. Mở rộng mô hình:

# =========================
# CÂU HỎI NGHIÊN CỨU MỞ RỘNG (ANOVA một chiều)
# =========================

# ADR có khác nhau giữa các loại khách hàng không?
summary(aov(adr ~ customer_type, data = new_data3))

# ADR có khác nhau giữa các phân khúc thị trường không?
summary(aov(adr ~ market_segment, data = new_data3))

# ADR có khác nhau theo tháng đến (mùa vụ) không?
# Ta cần thêm lại biến arrival_date_month vào dữ liệu nếu đã loại bỏ
if (!"arrival_date_month" %in% names(new_data3)) {
  new_data3$arrival_date_month <- hotel_bookings$arrival_date_month[match(rownames(new_data3), rownames(hotel_bookings))]
}
summary(aov(adr ~ arrival_date_month, data = new_data3))

# Lọc bỏ các quan sát có giá trị 'adr' nhỏ hơn hoặc bằng 0 (vì log(adr) sẽ không xác định nếu adr = 0)
new_DF <- new_data[new_data$adr > 0, ]
new_DF$adr_log <- log(new_DF$adr)  # Tạo cột log(adr) để tránh log(0)

# Vẽ histogram cho log(ADR) để kiểm tra phân phối dữ liệu sau khi biến đổi
ggplot(new_DF, aes(x = adr_log)) +
  geom_histogram(fill = "skyblue", color = "black", alpha = 0.7) +
  theme_minimal() +  # Sử dụng theme tối giản
  labs(title = "Histogram of log(ADR)", x = "log(ADR)", y = "Frequency") +  # Thêm tiêu đề và nhãn trục
  theme(
    plot.title = element_text(hjust = 0.5),
    axis.text = element_text(size = 12),
    axis.title = element_text(size = 14)
  )

# Chọn lại 80% số hàng làm tập huấn luyện và 20% còn lại làm tập kiểm tra cho dữ liệu mới
set.seed(9)  # Đảm bảo tính tái lập
train.rows2 <- sample(rownames(new_DF), dim(new_DF)[1] * 0.8)  # Chọn 80% hàng làm tập huấn luyện
train_data2 <- new_DF[train.rows2, ]  # Tạo tập huấn luyện từ dữ liệu đã chọn
test.rows2 <- setdiff(rownames(new_DF), train.rows2)  # Các hàng còn lại làm tập kiểm tra
test_data2 <- new_DF[test.rows2, ]  # Tạo tập kiểm tra

# Xây dựng mô hình hồi quy tuyến tính thứ ba với dữ liệu log(adr)
model3 <- lm(adr_log ~ lead_time + stays_in_weekend_nights + stays_in_week_nights
             + meal + adults + children + babies + reserved_room_type + customer_type 
             + market_segment, train_data2)

# In kết quả tóm tắt của mô hình thứ ba
summary(model3)

# Mô hình hồi quy tuyến tính thứ tư với một số biến số khác
model4 <- lm(adr_log ~ lead_time + stays_in_weekend_nights + stays_in_week_nights
             + meal + adults + children + reserved_room_type + customer_type 
             + market_segment, train_data2)

# In kết quả tóm tắt của mô hình thứ tư
summary(model4)

# So sánh mô hình log-transformed giữa model3 và model4 bằng ANOVA
anova(model4, model3)

# Vẽ các đồ thị chẩn đoán cho mô hình thứ tư
par(mfrow=c(2,2))
plot(model4)

# 6. Dự báo trên tập kiểm tra và đánh giá mô hình với các chỉ số
# Dự báo log(adr) trên tập kiểm tra
predictions_log <- predict(model4, newdata = test_data2)

# Chuyển đổi giá trị dự báo từ log(adr) về adr bằng cách sử dụng hàm exp
predictions <- exp(predictions_log)

# In ra vài dự báo để kiểm tra kết quả
head(predictions)

# Đánh giá mô hình với các chỉ số đánh giá như R-squared, MSE, RMSE và MAE

# Lấy giá trị thực tế 'adr' từ tập kiểm tra
actual_values <- test_data2$adr  

# Tính R-squared cho mô hình dự báo 'adr'
rsq <- 1 - sum((actual_values - predictions)^2) / sum((actual_values - mean(actual_values))^2)
print(rsq)  # In kết quả R-squared

# Tính MSE (Mean Squared Error) cho mô hình
mse <- mean((actual_values - predictions)^2)
print(mse)  # In kết quả MSE

# Tính RMSE (Root Mean Squared Error) cho mô hình
rmse <- sqrt(mse)
print(rmse)  # In kết quả RMSE

# Tính MAE (Mean Absolute Error) cho mô hình
mae <- mean(abs(actual_values - predictions))
print(mae)  # In kết quả MAE

# =========================
# MỞ RỘNG MÔ HÌNH VỚI BIẾN 'hotel'
# =========================

# Bổ sung phân tích ANOVA một chiều cho hotel
summary(aov(adr ~ hotel, data = new_data3))

# Bổ sung mô hình hồi quy có biến hotel
model_with_hotel <- lm(adr ~ hotel + stays_in_weekend_nights + stays_in_week_nights
                       + meal + adults + children + reserved_room_type + customer_type
                       + market_segment, data = train_data)
summary(model_with_hotel)

# So sánh mô hình có và không có hotel
anova(model2, model_with_hotel)

# Vẽ biểu đồ boxplot ADR theo loại khách sạn
library(ggplot2)
ggplot(new_data3, aes(x = hotel, y = adr)) +
  geom_boxplot(fill = "lightblue", color = "black") +
  theme_minimal() +
  labs(title = "Boxplot of ADR by Hotel Type", x = "Hotel Type", y = "ADR") +
  theme(plot.title = element_text(hjust = 0.5))

# Giải thích:
# Biểu đồ boxplot trên cho thấy city hotel và resort hotel có sự khác biệt đáng kể về mức giá trung bình (ADR).
# Mô hình hồi quy được mở rộng với biến 'hotel' giúp kiểm định vai trò của loại khách sạn trong việc ảnh hưởng đến giá phòng.