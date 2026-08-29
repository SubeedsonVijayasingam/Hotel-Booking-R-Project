# Load dataset
data <- read.csv("data/hotel_bookings.csv")

# Dataset overview
head(data)
str(data)
summary(data)

# Check missing values
colSums(is.na(data))

# Create cleaned dataset
clean_data <- data

# Handle missing values in children
clean_data$children[is.na(clean_data$children)] <- 0

# Replace NULL values
clean_data$agent[clean_data$agent == "NULL"] <- "Unknown"
clean_data$company[clean_data$company == "NULL"] <- "Unknown"

# Check duplicates
sum(duplicated(clean_data))

# Remove duplicates
clean_data <- clean_data[!duplicated(clean_data), ]

# Confirm duplicates removed
nrow(clean_data)
sum(duplicated(clean_data))

# ADR outlier detection
Q1 <- quantile(clean_data$adr, 0.25)
Q3 <- quantile(clean_data$adr, 0.75)
IQR_value <- IQR(clean_data$adr)

lower_limit <- Q1 - 1.5 * IQR_value
upper_limit <- Q3 + 1.5 * IQR_value

sum(clean_data$adr < lower_limit | clean_data$adr > upper_limit)
sum(clean_data$adr > upper_limit)
sum(clean_data$adr < lower_limit)

# Investigate ADR outliers
sort(clean_data$adr, decreasing = TRUE)[1:10]
summary(clean_data$adr)

# Check negative ADR
sum(clean_data$adr < 0)
clean_data[clean_data$adr < 0, ]

# Replace negative ADR with NA
clean_data$adr[clean_data$adr < 0] <- NA

# Replace missing ADR with median
median_adr <- median(clean_data$adr, na.rm = TRUE)
clean_data$adr[is.na(clean_data$adr)] <- median_adr

# Lead time normalization
min_lead <- min(clean_data$lead_time)
max_lead <- max(clean_data$lead_time)

clean_data$lead_time_normalized <-
  (clean_data$lead_time - min_lead) /
  (max_lead - min_lead)

summary(clean_data$lead_time_normalized)

# Hotel encoding
clean_data$hotel_encoded <- ifelse(
  clean_data$hotel == "Resort Hotel", 0, 1
)

table(clean_data$hotel, clean_data$hotel_encoded)

# Final missing value check
clean_data$children[is.na(clean_data$children)] <- 0
sum(is.na(clean_data))

# Cancellation rate
cancellation_rate <- mean(clean_data$is_canceled) * 100
cancellation_rate
table(clean_data$is_canceled)

# Hotel distribution
table(clean_data$hotel)
prop.table(table(clean_data$hotel)) * 100

# ADR by hotel
aggregate(adr ~ hotel, data = clean_data, mean)
aggregate(adr ~ hotel, data = clean_data, median)

# Lead time analysis
mean(clean_data$lead_time)
median(clean_data$lead_time)
quantile(clean_data$lead_time)

# Correlation analysis
cor_data <- clean_data[, c(
  "lead_time",
  "adr",
  "stays_in_weekend_nights",
  "stays_in_week_nights",
  "adults",
  "children",
  "babies",
  "booking_changes",
  "total_of_special_requests"
)]

cor(cor_data)

# Correlation plot
library(corrplot)
corrplot(cor(cor_data))