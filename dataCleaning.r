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

# Display the impossible bedroom record
data[which(data$Bedrooms == 33), ]

# Remove ONLY that impossible typo row 
data_clean <- data[-which(data$Bedrooms == 33), ]

# Get rows of outliers. get index of rows containing outliers
outliers_price <- boxplot.stats(data_clean$Price)$out
outlier_rows <- which(data_clean$Price %in% outliers_price)
# print(outlier_rows) print index of rows with outliers

# # Remove outliers 
data_clean <- data_clean[-which(data_clean$Price %in% outlier_price), ]
data_clean <- data_clean[-outlier_rows, ]
# data_clean <- data_clean[-which(data_clean$Bedrooms %in% outlier_bed), ]
# data_clean <- data_clean[-which(data_clean$Bathrooms %in% outlier_bath), ]
# data_clean <- data_clean[-which(data_clean$Living_Area %in% outlier_living), ]
# data_clean <- data_clean[-which(data_clean$Land_Area %in% outlier_land), ]

# # 5. Report row counts before and after cleaning
print(paste("Rows before cleaning:", 8000))
print(paste("Rows after cleaning:", nrow(data_clean)))

# # 6. Save the cleaned dataset to CSV
write.csv(data_clean, "House_Price_Cleaned.csv", row.names = FALSE)


boxplot_price  <- boxplot(data_clean$Price, main = "Price")
# boxplot_bed    <- boxplot(data_clean$Bedrooms, main = "Bedrooms")
# boxplot_bath   <- boxplot(data_clean$Bathrooms, main = "Bathrooms")
# boxplot_living <- boxplot(data_clean$Living_Area, main = "Living Area")
# boxplot_land   <- boxplot(data_clean$Land_Area, main = "Land Area")