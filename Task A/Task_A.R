#Loading the dataset into R
hotel_data <- read.csv("HOTELS_2025.csv")

#Attaching the dataset for easy variable access
attach(hotel_data)

# View the first few rows of the data
head(hotel_data)

# View the structure of the data
str(hotel_data)

#View the statistical summary of the dataset
summary(hotel_data)

# Generating statistical summary for chosen variables
summary(Revenue)

summary(OccupancyRate)

summary(ADR)

# Counting the number of hotels in each Quality Rank
counts <- table(hotel_data$HotelQualityRank)
barplot(counts, main="Hotel Distribution by Quality Rank", xlab="Quality Rank", ylab="Number of Hotels", col=c("orange", "green", "blue"))


hist(hotel_data$Revenue, main="Distribution of Monthly Revenue", xlab="Revenue (USD)", col="skyblue", border="white")

#Normality Test
library(nortest)

ad.test(hotel_data$Revenue)

#Spearman Correlation Test
cor.test(hotel_data$MarketingSpend, hotel_data$Revenue, method="spearman")

#Regression Analysis 
model <- lm(Revenue ~ MarketingSpend, data=hotel_data)
summary(model)

#Regression Line plot
plot(hotel_data$MarketingSpend, hotel_data$Revenue, main="Marketing Spend vs Revenue", 
     xlab="Marketing Spend", ylab="Revenue", pch=19, col="blue")
abline(model, col="red", lwd=2)
