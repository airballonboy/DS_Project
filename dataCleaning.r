# Stage 1: Load and Inspect the Dataset 

data <- read.csv("DS_project/House_Price.csv")

# Check rows and columns (8000 rows, 8 columns)
dim(data)

# Check column names and data types (int and num)
str(data)

# View the first 6 rows and summary statistics (Min, Median, Mean, Max)
head(data)
summary(data)

# Stage 2: Data Cleaning (Section 6)

# 1. Check and remove duplicate rows 
sum(duplicated(data))          
data[duplicated(data), ]       

data <- unique(data)           # Keeps only unique rows
sum(duplicated(data))          

# 2. Check data types 
is.numeric(data$Price)         
is.integer(data$Bedrooms)      

# 3. Check and remove missing or blank values
sum(is.na(data))               # Checks NA and NaN 
sum(data == "")                # Checks blank entries 

data <- na.omit(data)          # Removes any rows with NA 

# 4. Inspect outliers using boxplots 
boxplot_price  <- boxplot(data$Price, main = "Price")
boxplot_bed    <- boxplot(data$Bedrooms, main = "Bedrooms")
boxplot_bath   <- boxplot(data$Bathrooms, main = "Bathrooms")
boxplot_living <- boxplot(data$Living_Area, main = "Living Area")
boxplot_land   <- boxplot(data$Land_Area, main = "Land Area")



outlier_price  <- (boxplot_price)$out
outlier_bed    <- (boxplot_bed)$out
outlier_bath   <- (boxplot_bath)$out
outlier_living <- (boxplot_living)$out
outlier_land   <- (boxplot_land)$out

# Count how many boxplot outliers exist in each column
length(outlier_price)          
length(outlier_bed)            
length(outlier_bath)           
length(outlier_living)         
length(outlier_land)
# Remove ONLY that impossible typo row
data_clean <- data

# 5. Get rows of all outliers. By updating the boxplots and getting index of rows containing outliers by 1st and 5th and remove outliers
outlier_rows_price <- which(data_clean$Price < boxplot_price$stats[1] | data_clean$Price > boxplot_price$stats[5])
data_clean <- data_clean[-outlier_rows_price, ]

outlier_rows_bed <- which(data_clean$Bedrooms < boxplot_bed$stats[1] | data_clean$Bedrooms > boxplot_bed$stats[5])
data_clean <- data_clean[-outlier_rows_bed, ]

outlier_rows_bath <- which(data_clean$Bathrooms < boxplot_bath$stats[1] | data_clean$Bathrooms > boxplot_bath$stats[5])
data_clean <- data_clean[-outlier_rows_bath, ]

outlier_rows_living <- which(data_clean$Living_Area < boxplot_living$stats[1] | data_clean$Living_Area > boxplot_living$stats[5])
data_clean <- data_clean[-outlier_rows_living, ]

outlier_rows_land <- which(data_clean$Land_Area < boxplot_land$stats[1] | data_clean$Land_Area > boxplot_land$stats[5])
data_clean <- data_clean[-outlier_rows_land, ]

# Remove ONLY that impossible typo row
data_clean <- data

# 5. Get rows of all outliers. By updating the boxplots and getting index of rows containing outliers by 1st and 5th and remove outliers
outlier_rows_price <- which(data_clean$Price < boxplot_price$stats[1] | data_clean$Price > boxplot_price$stats[5])
data_clean <- data_clean[-outlier_rows_price, ]

outlier_rows_bed <- which(data_clean$Bedrooms < boxplot_bed$stats[1] | data_clean$Bedrooms > boxplot_bed$stats[5])
data_clean <- data_clean[-outlier_rows_bed, ]

outlier_rows_bath <- which(data_clean$Bathrooms < boxplot_bath$stats[1] | data_clean$Bathrooms > boxplot_bath$stats[5])
data_clean <- data_clean[-outlier_rows_bath, ]

outlier_rows_living <- which(data_clean$Living_Area < boxplot_living$stats[1] | data_clean$Living_Area > boxplot_living$stats[5])
data_clean <- data_clean[-outlier_rows_living, ]

outlier_rows_land <- which(data_clean$Land_Area < boxplot_land$stats[1] | data_clean$Land_Area > boxplot_land$stats[5])
data_clean <- data_clean[-outlier_rows_land, ]



# 7. Report row counts before and after cleaning
print(paste("Rows before cleaning:", 8000))
print(paste("Rows after cleaning:", nrow(data_clean)))

# # 8. Save the cleaned dataset to CSV
write.csv(data_clean, "House_Price_Cleaned.csv", row.names = FALSE)


boxplot_price  <- boxplot(data_clean$Price, main = "Price Cleaned")
boxplot_bed    <- boxplot(data_clean$Bedrooms, main = "Bedrooms Cleaned")
boxplot_bath   <- boxplot(data_clean$Bathrooms, main = "Bathrooms Cleaned")
boxplot_living <- boxplot(data_clean$Living_Area, main = "Living Area Cleaned")
boxplot_land   <- boxplot(data_clean$Land_Area, main = "Land Area Cleaned")