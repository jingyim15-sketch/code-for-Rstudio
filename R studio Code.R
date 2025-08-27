install.packages(c("vader", "dplyr", "ggplot2"))
library(vader)
library(dplyr)
library(ggplot2)
reviews <- fread("C:/Users/35073/Desktop/毕业论文/reviews.csv")
reviews <- reviews %>%
  mutate(comments = ifelse(is.na(comments), "", comments)) %>%
  mutate(comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = "")) %>%
  mutate(comments = gsub("[^[:print:]]", "", comments))  

batch_size <- 5000
total <- nrow(reviews)
batches <- split(reviews, ceiling(seq_len(total) / batch_size))

all_results <- list()

for (i in seq_along(batches)) {
  cat(sprintf("Processing batch %d of %d...\n", i, length(batches)))
  
  batch <- batches[[i]]
  vader_result <- vader_df(batch$comments)
  
  batch_sentiment <- cbind(batch, vader_result)
  all_results[[i]] <- batch_sentiment
  
  # 每处理一个批次就保存一次（防止崩溃丢失）
  fwrite(batch_sentiment, paste0("sentiment_batch_", i, ".csv"))
}

target_reviews <- reviews %>%
  filter(listing_id == 19091) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews$comments)
target_reviews_sentiment <- cbind(target_reviews, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 19091",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews1 <- reviews %>%
  filter(listing_id == 665259) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews1$comments)
target_reviews_sentiment <- cbind(target_reviews1, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 665259",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews2 <- reviews %>%
  filter(listing_id == 79609) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews2$comments)
target_reviews_sentiment <- cbind(target_reviews2, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 79609",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews3 <- reviews %>%
  filter(listing_id == 755827) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews3$comments)
target_reviews_sentiment <- cbind(target_reviews3, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 755827",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)


target_reviews4 <- reviews %>%
  filter(listing_id == 71624) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews4$comments)
target_reviews_sentiment <- cbind(target_reviews4, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 71624",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews5 <- reviews %>%
  filter(listing_id == 760661) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews5$comments)
target_reviews_sentiment <- cbind(target_reviews5, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 760661",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews6 <- reviews %>%
  filter(listing_id == 780112) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews6$comments)
target_reviews_sentiment <- cbind(target_reviews6, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 780112",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews7 <- reviews %>%
  filter(listing_id == 786938) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews7$comments)
target_reviews_sentiment <- cbind(target_reviews7, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 786938",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

target_reviews8 <- reviews %>%
  filter(listing_id == 74498) %>%
  mutate(
    comments = ifelse(is.na(comments), "", comments),
    comments = iconv(comments, from = "UTF-8", to = "UTF-8", sub = ""),
    comments = gsub("[^[:print:]]", "", comments)
  )

vader_result <- vader_df(target_reviews8$comments)
target_reviews_sentiment <- cbind(target_reviews8, vader_result)

ggplot(target_reviews_sentiment, aes(x = compound)) + geom_histogram(binwidth = 0.1, fill = "#0073C2FF", color = "white", boundary = 0) +
  labs(
    title = "Sentiment Score Distribution for Listing 74498",
    x = "Compound Sentiment Score",
    y = "Number of Comments"
  ) +
  theme_minimal(base_size = 14)

vader_result <- vader_df(target_reviews8$comments)
target_reviews_sentiment <- cbind(target_reviews8, vader_result)

sentiment_summary <- target_reviews_sentiment %>%
  summarise(
    listing_id = 74498,
    count_comments = n(),
    mean_compound = mean(compound, na.rm = TRUE),
    median_compound = median(compound, na.rm = TRUE),
    sd_compound = sd(compound, na.rm = TRUE)
  )

length(unique(reviews$listing_id))
length(unique(listings$listing_id))
n_distinct(reviews$listing_id)
n_distinct(listings$listing_id)
library(tidyr)
library(dplyr)
library(tidytext)
library(stringr)
library(wordcloud)
library(RColorBrewer)

amenities_clean <- listings %>%
  select(amenities) %>%
  filter(!is.na(amenities)) %>%
  mutate(amenities = str_replace_all(amenities, "[{}\"']", "")) %>%
  separate_rows(amenities, sep = ",\\s*") %>%
  mutate(amenities = str_trim(amenities))  # 去除空格

amenity_counts <- amenities_clean %>%
  count(amenities, sort = TRUE) %>%
  filter(n > 10)  # 可根据需要调整过滤条件
amenities_clean$amenities <- stringi::stri_trans_general(amenities_clean$amenities, "latin-ascii")
amenities_clean$amenities <- str_replace_all(amenities_clean$amenities, "\\\\u[0-9a-fA-F]{4}", "")

amenities_clean$amenities <- str_to_title(amenities_clean$amenities)  # 或 str_to_lower()
amenities_clean$amenities <- str_replace_all(amenities_clean$amenities, "[\\(\\)\\[\\]\\{\\}]", "")


pal <- brewer.pal(8, "Dark2")

# 画词云
set.seed(123)
wordcloud(
  words = amenity_counts$amenities,
  freq = amenity_counts$n,
  min.freq = 5,
  max.words = 100,
  random.order = FALSE,
  colors = pal,
  scale = c(3, 0.5
          )
  
)
install.packages("geosphere")
library(geosphere)

city_center <- c(-90.0715, 29.9511)

listings <- listings[listings$longitude >= -180 & listings$longitude <= 180, ]
listings <- listings[listings$latitude >= -90 & listings$latitude <= 90, ]
listings$longitude <- as.numeric(listings$longitude)
listings$latitude <- as.numeric(listings$latitude)
bad_lon <- listings$longitude[is.na(as.numeric(listings$longitude))]
bad_lat <- listings$latitude[is.na(as.numeric(listings$latitude))]

print(bad_lon)
print(bad_lat)
listings$longitude[listings$longitude == ""] <- NA
listings$latitude[listings$latitude == ""] <- NA

listings$longitude[listings$longitude == "NULL"] <- NA
listings$latitude[listings$latitude == "NULL"] <- NA
listings$longitude <- as.numeric(listings$longitude)
listings$latitude <- as.numeric(listings$latitude)

listings <- listings[!is.na(listings$longitude) & !is.na(listings$latitude), ]
listings$distance_to_center <- distHaversine(
  matrix(c(listings$longitude, listings$latitude), ncol = 2),
  city_center
)

# 可选：转换为公里
listings$distance_to_center_km <- listings$distance_to_center / 1000

head(listings$distance_to_center_km)

cols <- c("review_scores_rating", "review_scores_accuracy", "review_scores_cleanliness",
          "review_scores_checkin", "review_scores_communication", "review_scores_location", "review_scores_value")

listings[, cols] <- lapply(listings[, cols], function(x) as.numeric(as.character(x)))
listings$review_score_avg <- rowMeans(
  listings[, c("review_scores_rating", "review_scores_accuracy", "review_scores_cleanliness", "review_scores_checkin", "review_scores_communication", "review_scores_location", "review_scores_value")],
  na.rm = TRUE
)

head(listings$review_score_avg)

listings$first_review <- as.Date(listings$first_review)
listings$last_review <- as.Date(listings$last_review)

listings$time_interval <- NA

valid_rows <- !is.na(listings$first_review) & !is.na(listings$last_review)

listings$time_interval[valid_rows] <- as.numeric(
  listings$last_review[valid_rows] - listings$first_review[valid_rows]
)

head(listings$time_interval)

library(ggplot2)
library(dplyr)
library(ggplot2)

# 清洗数据，去除NA
listings_clean <- listings %>%
  filter(!is.na(time_interval))

# 自定义区间分组：每500天一组，从0到5500
listings_clean <- listings_clean %>%
  mutate(interval_group = cut(time_interval,
                              breaks = seq(0, 5500, by = 500),
                              right = FALSE,
                              include.lowest = TRUE))

# 统计每组中的房源数量
group_counts <- listings_clean %>%
  group_by(interval_group) %>%
  summarise(count = n(), .groups = 'drop')

# 画折线图
ggplot(group_counts, aes(x = interval_group, y = count, group = 1)) +
  geom_line(color = "steelblue") +
  geom_point(color = "steelblue") +
  labs(
    title = "Number of Listings by Time Interval (500-day Bins)",
    x = "Time Interval Group (days)",
    y = "Number of Listings"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggplot(group_counts, aes(x = interval_group, y = count)) +
  geom_col(fill = "darkgreen") +
  labs(
    title = "Number of Listings by Time Interval (500-day Bins)",
    x = "Time Interval Group (days)",
    y = "Number of Listings"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

listings_clean <- listings_clean %>%
  mutate(interval_group = floor(time_interval / 500) * 500) %>%
  filter(interval_group <= 5000)  # 只保留0–5500的范围

# 统计每组数量
group_counts <- listings_clean %>%
  group_by(interval_group) %>%
  summarise(count = n(), .groups = 'drop')

# 绘制柱状图，x轴为数字
ggplot(group_counts, aes(x = interval_group, y = count)) +
  geom_col(fill = "darkgreen") +
  scale_x_continuous(breaks = seq(0, 5000, by = 500)) +
  labs(
    title = "Number of Listings by Time Interval (500-day Groups)",
    x = "Time Interval Start (days)",
    y = "Number of Listings"
  ) +
  theme_minimal()

library(dplyr)
library(ggplot2)

# 清洗数据
listings_clean <- listings %>%
  filter(!is.na(time_interval))

# 自定义 breaks（每500天一组，从0到5500）
breaks <- seq(0, 5500, by = 500)

# 创建分组，并自定义标签为完整数字格式
labels <- paste0("[", head(breaks, -1), ",", tail(breaks, -1), ")")

listings_clean <- listings_clean %>%
  mutate(interval_group = cut(time_interval,
                              breaks = breaks,
                              labels = labels,
                              right = FALSE,
                              include.lowest = TRUE))

# 统计每组数量
group_counts <- listings_clean %>%
  group_by(interval_group) %>%
  summarise(count = n(), .groups = 'drop')

# 绘制柱状图
ggplot(group_counts, aes(x = interval_group, y = count)) +
  geom_col(fill = "darkgreen") +
  labs(
    title = "Number of Listings by Time Interval (500-day Bins)",
    x = "Time Interval Group",
    y = "Number of Listings"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

library(ggplot2)
head(listings$distance_to_center)
ggplot(listings, aes(x = distance_to_center/1000)) +
  geom_histogram(aes(y = ..density..), binwidth = 0.5, fill = "steelblue", color = "black", alpha = 0.6) +
  geom_density(color = "red", size = 1) +
  labs(
    title = "Distribution of Distance to City Center",
    x = "Distance to City Center (km)",
    y = "Density"
  ) +
  theme_minimal()

# 过滤距离 <= 10公里的房源
listings_filtered <- listings %>%
  filter(distance_to_center <= 10000)  # 距离单位是米

# 绘图
ggplot(listings_filtered, aes(x = distance_to_center / 1000)) +
  geom_histogram(aes(y = ..density..), binwidth = 0.5, fill = "yellow", color = "black", alpha = 0.6) +
  geom_density(color = "orange", size = 1) +
  labs(
    title = "Distribution of Distance to City Center (<= 10 km)",
    x = "Distance to City Center (km)",
    y = "Density"
  ) +
  theme_minimal()


head(listings$review_score_avg)
listings_clean <- listings[!is.na(listings$review_score_avg), ]

ggplot(listings_clean, aes(y = review_score_avg)) +
  geom_boxplot(fill = "lightblue", color = "darkblue", outlier.color = "red") +
  labs(
    title = "Boxplot of Average Review Score",
    y = "Average Review Score"
  ) +
  coord_cartesian(ylim = c(4.5, 5)) +
  theme_minimal()
library(dplyr)
library(ggplot2)

# 数据清洗和分组
listings_clean <- listings %>%
  filter(!is.na(review_score_avg), !is.na(price)) %>%
  filter(review_score_avg >= 4.5, review_score_avg <= 5) %>%
  mutate(score_group = round(review_score_avg, 3))

# 计算每个评分段的平均价格
avg_price_by_score <- listings_clean %>%
  group_by(score_group) %>%
  summarise(avg_price = mean(price), .groups = "drop")

# 散点图
ggplot(avg_price_by_score, aes(x = score_group, y = avg_price)) +
  geom_point(color = "darkorange", size = 1.8, alpha = 0.7) +
  labs(
    title = "Average Price by Review Score (Grouped to 3 Decimal Places)",
    x = "Review Score (Grouped)",
    y = "Average Price"
  ) + geom_smooth(method = "loess", se = FALSE, color = "blue")
  theme_minimal()

  
  avg_price_by_score <- listings_clean %>%
    group_by(score_group) %>%
    summarise(avg_price = mean(price), .groups = "drop")
  
  # 折线图
  ggplot(avg_price_by_score, aes(x = score_group, y = avg_price)) +
    geom_line(color = "steelblue", size = 0.8) +
    labs(
      title = "Average Price by Review Score (Grouped to 3 Decimal Places)",
      x = "Review Score (Grouped to 0.001)",
      y = "Average Price"
    ) +
    theme_minimal()
head(listings$distance_to_center_km)

ggplot(listings_clean, aes(x = distance_to_center_km, y = price)) +
  geom_point(alpha = 0.4, color = "steelblue") +
  geom_smooth(method = "loess", color = "darkred", se = FALSE) +
  labs(
    title = "Relationship Between Distance to City Center and Price",
    x = "Distance to City Center (km)",
    y = "Price"
  ) +
  theme_minimal()


listings$price <- as.numeric(gsub("[\\$,]", "", listings$price))
listings$review_score_avg_factor <- factor(listings$review_score_avg, 
                                           levels = seq(4.5, 5, by = 0.1))

ggplot(listings, aes(x = review_score_avg_factor)) +
  geom_bar(fill = "steelblue", color = "black", alpha = 0.7) +
  labs(
    title = "Distribution of Review Scores (4.5 to 5)",
    x = "Review Score Average",
    y = "Count"
  ) +
  theme_minimal()

listings$price[is.na(listings$price)] <- median(listings$price, na.rm = TRUE)

listings$review_score_avg[is.na(listings$review_score_avg)] <- median(listings$review_score_avg, na.rm = TRUE)

listings$distance_to_center_km[is.na(listings$distance_to_center_km)] <- median(listings$distance_to_center_km, na.rm = TRUE)

listings$time_interval[is.na(listings$time_interval)] <- median(listings$time_interval, na.rm = TRUE)


ggplot(listings, aes(x = review_score_avg, y = price)) +
  geom_point(alpha = 0.3, color = "steelblue") +
  geom_smooth(method = "loess", color = "red") +
  labs(
    title = "Price vs. Review Score",
    x = "Review Score Average",
    y = "Price"
  ) +coord_cartesian(ylim = c(0, 750)) +
  theme_minimal()

ggplot(avg_price_by_score, aes(x = factor(review_score_avg), y = avg_price)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  labs(
    title = "Average Price by Review Score",
    x = "Review Score Average",
    y = "Average Price"
  ) +
  coord_cartesian(ylim = c(0, 1000)) +  # 调整这里的最大值
  theme_minimal()


listings$first_review <- as.Date(listings$first_review)
listings$last_review <- as.Date(listings$last_review)

listings$time_interval <- as.numeric(difftime(listings$last_review, listings$first_review, units = "days"))


library(dplyr)
library(ggplot2)
breaks <- seq(0, 5500, by = 500)
labels <- paste(head(breaks, -1), breaks[-1], sep = "–")

# 4. 将时间差分组
listings$time_group <- cut(
  listings$time_interval,
  breaks = breaks,
  labels = labels,
  include.lowest = TRUE,
  right = FALSE
)

# 5. 汇总计算每组数量和平均价格
summary_df <- listings %>%
  group_by(time_group) %>%
  summarise(
    count = n(),
    avg_price = mean(price, na.rm = TRUE)
  ) %>%
  ungroup()

# 6. 计算最大值用于双轴映射
max_count <- max(summary_df$count, na.rm = TRUE)
max_price <- max(summary_df$avg_price, na.rm = TRUE)

# 7. 映射函数
price_to_count <- function(price) price / max_price * max_count
count_to_price <- function(count) count / max_count * max_price

# 8. 绘图
ggplot(summary_df, aes(x = time_group)) +
  geom_bar(aes(y = count), stat = "identity", fill = "darkgreen", alpha = 0.7) +
  geom_line(aes(y = price_to_count(avg_price), group = 1), color = "green", size = 1.2) +
  geom_point(aes(y = price_to_count(avg_price)), color = "green", size = 2) +
  scale_y_continuous(
    name = "Number of Listings",
    sec.axis = sec_axis(~ count_to_price(.), name = "Average Price")
  ) +
  labs(
    title = "Listings Count and Average Price by Review Time Interval (Days)",
    x = "Review Time Interval (Days)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

head(listings$host_is_superhost)
listings$host_is_superhost <- ifelse(listings$host_is_superhost == "t", 1, 0)
listings$host_identity_verified <- ifelse(listings$host_identity_verified == "t", 1, 0)


listings$amenities <- as.character(listings$amenities)

# 关键词列表
keywords <- c("hangers", "kitchen", "smoke alarm", "hot water", "fire extinguisher")
class(listings$amenities)
# 循环生成新列
for (k in keywords) {
  colname <- gsub(" ", "_", k)  # 空格转下划线
  listings[[colname]] <- ifelse(grepl(k, listings$amenities, ignore.case = TRUE), 1, 0)
}
head(listings$hangers)

write.csv(listings, "C:/Users/35073/Desktop/毕业论文/listings_processed.csv", row.names = FALSE)


library(ggplot2)
library(dplyr)
library(tidyr)
df<-listings_processed
# 定义变量
numeric_vars <- c("accommodates", "bedrooms", "beds", "bathrooms", "host_listings_count",
                  "availability_365", "availability_90", "number_of_reviews", "review_score_avg",
                  "minimum_nights", "maximum_nights", "distance_to_center_km", "time_interval")

binary_vars <- c(
                 "host_is_superhost", "host_identity_verified")

# 计算相关系数和p值函数
calc_cor_p <- function(x, y){
  res <- cor.test(x, y, method = "pearson")
  return(c(correlation = res$estimate, p_value = res$p.value))
}

# 准备结果表
results <- data.frame(Variable=character(), Correlation=numeric(), P_value=numeric(), stringsAsFactors=FALSE)

# 计算数值变量相关系数
for (var in numeric_vars){
  if(all(is.na(df[[var]]))) next
  tmp <- calc_cor_p(df[[var]], df$price)
  results <- rbind(results, data.frame(Variable=var, Correlation=tmp[1], P_value=tmp[2]))
}

# 计算二元变量相关系数
for (var in binary_vars){
  if(all(is.na(df[[var]]))) next
  tmp <- calc_cor_p(df[[var]], df$price)
  results <- rbind(results, data.frame(Variable=var, Correlation=tmp[1], P_value=tmp[2]))
}

# 添加显著性标记
results$Significant <- results$P_value < 0.05

# 排序
results <- results %>% arrange(desc(abs(Correlation)))

# 打印结果
print(results)

# 画相关系数条形图
ggplot(results, aes(x = reorder(Variable, Correlation), y = Correlation, fill = Significant)) +
  geom_col() +
  coord_flip() +
  labs(title = "各自变量与价格的Pearson相关系数", x = "变量", y = "相关系数") +
  scale_fill_manual(values = c("TRUE"="steelblue", "FALSE"="grey")) +
  theme_minimal()

# 多元线性回归模型
formula_str <- paste("price ~", paste(c(numeric_vars, binary_vars), collapse = " + "))
model <- lm(as.formula(formula_str), data = df)

# 回归结果摘要
summary(model)


# 安装并加载必要的包
install.packages("rpart")
install.packages("rpart.plot")

library(rpart)
library(rpart.plot)

# 假设你的数据框叫 listings，因变量是 price，自变量包括下面这些
# 注意：这里假设已经处理好缺失值和类型
formula <- price ~ accommodates + bedrooms + beds + bathrooms +
  hangers + kitchen + smoke_alarm + hot_water + fire_extinguisher +
  host_is_superhost + host_listings_count + host_identity_verified +
  host_response_time + availability_365 + availability_90 + 
  number_of_reviews + review_score_avg + minimum_nights + maximum_nights +
  distance_to_center_km + time_interval + reviews_per_month

# 建立决策树模型
set.seed(123)  # 保证结果可重复
tree_model <- rpart(formula, data = listings, method = "anova")

# 输出模型摘要
summary(tree_model)


# 绘制决策树
rpart.plot(tree_model, main = "Decision Tree for Airbnb Price Prediction")

# 如果想保存模型预测结果
predictions <- predict(tree_model, listings)

# 保存预测结果到 CSV
listings$predicted_price <- predictions
write.csv(listings, "predicted_prices_tree.csv", row.names = FALSE)


fit_log <- rpart(
  formula = log(price) ~ accommodates + bedrooms + beds + bathrooms +
    host_listings_count + availability_365 + availability_90 +
    number_of_reviews + review_score_avg + minimum_nights +
    maximum_nights + distance_to_center_km + time_interval +
    host_is_superhost + host_identity_verified +
    reviews_per_month,
  data = listings,
  method = "anova"
)

# 查看模型
summary(fit_log)

# 画出树
library(rpart.plot)
rpart.plot(fit_log)

# 如果要预测价格，需要反变换（指数）
pred_log <- predict(fit_log, listings)
pred_price <- exp(pred_log)

# 安装并加载包
install.packages("randomForest")
library(randomForest)

# 确保目标变量是数值型
listings$price <- as.numeric(listings$price)

df<-df_with_sentiment
# 构建随机森林模型
set.seed(123)  # 保证可重复
rf_model <- randomForest(
  price ~ accommodates + bedrooms + beds + bathrooms +
    hangers + kitchen + smoke_alarm + hot_water + fire_extinguisher +
    host_is_superhost + host_listings_count + host_identity_verified +
    availability_365 + availability_90 +
    number_of_reviews + review_score_avg + minimum_nights + maximum_nights +
    distance_to_center_km + time_interval + reviews_per_month + sentiment_score,
  data = df,
  ntree = 500,        # 树的数量
  mtry = 5,           # 每次分裂随机选择的变量数（可调整）
  importance = TRUE   # 计算变量重要性
)

# 查看模型摘要
print(rf_model)

# 变量重要性
importance(rf_model)
varImpPlot(rf_model)

# 预测
pred_rf <- predict(rf_model, listings)

# 保存预测结果
listings$predicted_price <- pred_rf
write.csv(listings, "predicted_prices_rf.csv", row.names = FALSE)



install.packages("xgboost")
library(xgboost)

library(Matrix)
library(dplyr)
library(ggplot2)

## 1) 选择字段 & 基本清洗 ----------------------------------------------------
vars <- c(
  "price",
  "accommodates","bedrooms","beds","bathrooms",
  "hangers","kitchen","smoke_alarm","hot_water","fire_extinguisher",
  "host_is_superhost","host_listings_count","host_identity_verified",
  "host_response_time","availability_365","availability_90",
  "number_of_reviews","review_score_avg","minimum_nights","maximum_nights",
  "distance_to_center_km","time_interval","reviews_per_month",
  "sentiment_score"
)

# 仅保留这些列（存在的）
vars <- intersect(vars, names(df))
dat <- df[, vars]

# 目标变量确保为数值
dat$price <- as.numeric(dat$price)

# （可选）对极端价格做对数变换，提升稳健性：
use_log_price <- FALSE  # 想用请设 TRUE
if (use_log_price) dat$price <- log(pmax(dat$price, 1))

# 简单数值缺失填补（中位数），分类缺失填 “Unknown”
num_cols <- names(which(sapply(dat, is.numeric)))
cat_cols <- setdiff(names(dat), num_cols)
for (v in num_cols) dat[[v]][is.na(dat[[v]])] <- median(dat[[v]], na.rm = TRUE)
for (v in cat_cols) {
  dat[[v]] <- as.character(dat[[v]])
  dat[[v]][is.na(dat[[v]]) | dat[[v]]==""] <- "Unknown"
  dat[[v]] <- factor(dat[[v]])
}

## 2) 训练/测试集划分 --------------------------------------------------------
set.seed(123)
idx <- sample(seq_len(nrow(dat)), size = floor(0.7 * nrow(dat)))
train <- dat[idx, ]
test  <- dat[-idx, ]

## 3) One-Hot 编码 -> 稀疏矩阵 ------------------------------------------------
# 注意 ~ . - 1 去掉截距；price 不参与自变量
x_train_mm <- model.matrix(price ~ . - 1, data = train)
x_test_mm  <- model.matrix(price ~ . - 1, data = test)

dtrain <- xgb.DMatrix(data = x_train_mm, label = train$price)
dtest  <- xgb.DMatrix(data = x_test_mm,  label = test$price)

## 4) XGBoost 参数 & 交叉验证（早停） -----------------------------------------
params <- list(
  objective = "reg:squarederror",
  eval_metric = "rmse",
  eta = 0.05,              # 学习率
  max_depth = 6,           # 树深
  subsample = 0.8,         # 行采样
  colsample_bytree = 0.8,  # 列采样
  min_child_weight = 1,
  gamma = 0
)

set.seed(123)
cv <- xgb.cv(
  params = params,
  data = dtrain,
  nrounds = 3000,
  nfold = 5,
  early_stopping_rounds = 100,
  verbose = 0
)

best_nrounds <- cv$best_iteration
cat("Best nrounds from CV:", best_nrounds, "\n")

## 5) 最终训练 ----------------------------------------------------------------
watchlist <- list(train = dtrain, eval = dtest)
set.seed(123)
xgb_model <- xgb.train(
  params = params,
  data = dtrain,
  nrounds = best_nrounds,
  watchlist = watchlist,
  verbose = 0
)

## 6) 预测 & 评估 -------------------------------------------------------------
pred <- predict(xgb_model, dtest)

# 如果用了 log(price)，把预测反变换回原尺度
if (use_log_price) {
  pred_price <- exp(pred)
  truth_price <- exp(test$price)
} else {
  pred_price <- pred
  truth_price <- test$price
}

rmse <- sqrt(mean((pred_price - truth_price)^2))
r2   <- 1 - sum((pred_price - truth_price)^2) / sum((truth_price - mean(truth_price))^2)

cat(sprintf("Test RMSE: %.3f\n", rmse))
cat(sprintf("Test R^2 : %.3f\n", r2))

## 7) 特征重要性 --------------------------------------------------------------
imp <- xgb.importance(model = xgb_model, feature_names = colnames(x_train_mm))
print(head(imp, 15))

# 可视化 Top 20 重要特征
xgb.plot.importance(imp[1:min(20, nrow(imp)), ])


library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)

# 假设你的重要性表是 imp（包含 Feature, Gain, Cover, Frequency）
# 选前20个按 Gain 排序（可自行调整）
top_n <- 20
imp_top <- imp %>%
  arrange(desc(Gain)) %>%
  slice_head(n = min(top_n, n()))

# ① 分面条形图：同时展示 Gain / Cover / Frequency
imp_long <- imp_top %>%
  pivot_longer(cols = c(Gain, Cover, Frequency),
               names_to = "Metric", values_to = "Value")

gg1 <- ggplot(imp_long,
              aes(x = reorder(Feature, Value), y = Value)) +
  geom_col() +
  coord_flip() +
  facet_wrap(~ Metric, scales = "free_y") +
  scale_y_continuous(labels = percent_format(accuracy = 0.1)) +
  labs(title = "XGBoost Feature Importance (Top by Gain)",
       x = "Feature", y = "Value (proportion)") +
  theme_minimal(base_size = 12)
print(gg1)

library(glmnet)
library(dplyr)

## 1) 选取字段 & 基础清洗 ------------------------------------
vars <- c(
  "price",
  "accommodates","bedrooms","beds","bathrooms",
  "hangers","kitchen","smoke_alarm","hot_water","fire_extinguisher",
  "host_is_superhost","host_listings_count","host_identity_verified",
  "host_response_time","availability_365","availability_90",
  "number_of_reviews","review_score_avg","minimum_nights","maximum_nights",
  "distance_to_center_km","time_interval","reviews_per_month",
  "sentiment_score"
)

vars <- intersect(vars, names(df))
dat  <- df[, vars]

# 目标变量设为数值
dat$price <- as.numeric(dat$price)

# （可选）对数化目标，极端值更稳：设 TRUE 开启
use_log_price <- FALSE
if (use_log_price) dat$price <- log(pmax(dat$price, 1))

# 缺失值处理：数值→中位数；字符/因子→"Unknown"
num_cols <- names(which(sapply(dat, is.numeric)))
cat_cols <- setdiff(names(dat), num_cols)
for (v in num_cols) dat[[v]][is.na(dat[[v]])] <- median(dat[[v]], na.rm = TRUE)
for (v in cat_cols) {
  x <- as.character(dat[[v]])
  x[is.na(x) | x == ""] <- "Unknown"
  dat[[v]] <- factor(x)
}

## 2) 切分训练/测试 ------------------------------------------
set.seed(123)
idx_train <- sample(seq_len(nrow(dat)), floor(0.7 * nrow(dat)))
train <- dat[idx_train, ]
test  <- dat[-idx_train, ]

## 3) 构建设计矩阵（One-Hot，不含截距） -----------------------
x_train <- model.matrix(price ~ . - 1, data = train)
x_test  <- model.matrix(price ~ . - 1, data = test)
y_train <- train$price
y_test  <- test$price

## 4) Lasso：α=1，CV 选 λ ------------------------------------
set.seed(123)
cv_lasso <- cv.glmnet(
  x = x_train, y = y_train,
  alpha = 1,                # Lasso
  family = "gaussian",
  nfolds = 5,
  standardize = TRUE,
  parallel = FALSE
)
lambda_lasso <- cv_lasso$lambda.min
lasso_fit <- glmnet(x_train, y_train, alpha = 1, lambda = lambda_lasso, standardize = TRUE)

# 预测与评估（还原尺度）
pred_lasso <- as.numeric(predict(lasso_fit, x_test))
if (use_log_price) {
  pred_price_lasso <- exp(pred_lasso)
  truth_price      <- exp(y_test)
} else {
  pred_price_lasso <- pred_lasso
  truth_price      <- y_test
}
rmse_lasso <- sqrt(mean((pred_price_lasso - truth_price)^2))
r2_lasso   <- 1 - sum((pred_price_lasso - truth_price)^2) / sum((truth_price - mean(truth_price))^2)

cat(sprintf("Lasso  | lambda.min = %.4g | RMSE = %.3f | R^2 = %.3f\n",
            lambda_lasso, rmse_lasso, r2_lasso))

# Lasso 非零系数
coef_lasso <- as.matrix(coef(lasso_fit))
nz_lasso   <- coef_lasso[coef_lasso[,1] != 0, , drop = FALSE]
# write.csv(nz_lasso, "lasso_nonzero_coefs.csv")  # 如需导出取消注释

## 5) Ridge：α=0，CV 选 λ -------------------------------------
set.seed(123)
cv_ridge <- cv.glmnet(
  x = x_train, y = y_train,
  alpha = 0,                # Ridge
  family = "gaussian",
  nfolds = 5,
  standardize = TRUE
)
lambda_ridge <- cv_ridge$lambda.min
ridge_fit <- glmnet(x_train, y_train, alpha = 0, lambda = lambda_ridge, standardize = TRUE)

# 预测与评估
pred_ridge <- as.numeric(predict(ridge_fit, x_test))
if (use_log_price) {
  pred_price_ridge <- exp(pred_ridge)
} else {
  pred_price_ridge <- pred_ridge
}
rmse_ridge <- sqrt(mean((pred_price_ridge - truth_price)^2))
r2_ridge   <- 1 - sum((pred_price_ridge - truth_price)^2) / sum((truth_price - mean(truth_price))^2)

cat(sprintf("Ridge  | lambda.min = %.4g | RMSE = %.3f | R^2 = %.3f\n",
            lambda_ridge, rmse_ridge, r2_ridge))

# Ridge 系数（全部有值）
coef_ridge <- as.matrix(coef(ridge_fit))
# write.csv(coef_ridge, "ridge_coefs.csv")  # 如需导出取消注释

## 6) 可选：对比 1-SE 的更保守 λ（更强正则） --------------------
lambda_lasso_1se <- cv_lasso$lambda.1se
lambda_ridge_1se <- cv_ridge$lambda.1se
cat(sprintf("Lasso  lambda.1se = %.4g | Ridge lambda.1se = %.4g\n",
            lambda_lasso_1se, lambda_ridge_1se))
coef_ridge_df <- data.frame(
  Feature = rownames(coef_ridge),
  Coefficient = as.numeric(coef_ridge)
)

coef_ridge_df <- data.frame(
  Feature = rownames(coef_ridge),
  Coefficient = as.numeric(coef_ridge)
)

coef_ridge_df %>%
  arrange(desc(abs(Coefficient))) %>%
  slice_head(n = 20) %>%
  ggplot(aes(x = reorder(Feature, Coefficient), y = Coefficient)) +
  geom_col(fill = "darkred") +
  coord_flip() +
  labs(title = "Ridge: Top 20 Coefficients by Magnitude", x = "Feature", y = "Coefficient") +
  theme_minimal()


# 提取 Lasso 系数（假设模型对象是 lasso_fit）
coef_lasso_df <- data.frame(
  Feature = rownames(coef(lasso_fit)),
  Coefficient = as.numeric(coef(lasso_fit))
)

# 过滤掉截距项和系数为 0 的变量
coef_lasso_df <- coef_lasso_df %>%
  filter(Feature != "(Intercept)", Coefficient != 0)

# 按系数大小排序画图
ggplot(coef_lasso_df, aes(x = reorder(Feature, Coefficient), y = Coefficient)) +
  geom_col(fill = "darkgreen") +
  coord_flip() +
  labs(
    title = "Lasso: Coefficients",
    x = "Feature",
    y = "Coefficient"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 20, face = "bold"), # 增大标题字体
    axis.title.x = element_text(size = 14),
    axis.title.y = element_text(size = 14),
    axis.text = element_text(size = 12)
  )

