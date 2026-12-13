install.packages("reader")
library(reader)

# Stage 1: Load and Inspect the Dataset 
house <- read.csv(file.choose())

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
boxplot_price  <- boxplot(data$Price, main = "Price Before", plot=FALSE)
boxplot_bed    <- boxplot(data$Bedrooms, main = "Bedrooms Before", plot=FALSE)
boxplot_bath   <- boxplot(data$Bathrooms, main = "Bathrooms Before", plot=FALSE)
boxplot_living <- boxplot(data$Living_Area, main = "Living Area Before", plot=FALSE)
boxplot_land   <- boxplot(data$Land_Area, main = "Land Area Before", plot=FALSE)

# Stage 5: Outlier Detection & Removal
data_clean <- data

outlier_colums <- c("Price","Bedrooms","Bathrooms","Living_Area","Land_Area")
#!Calculating constants
Q1 <- c()
Q3 <- c()
IQ <- c()
Lower <- c()
Upper <- c()
Extreme_Lower <- c()
Extreme_Upper <- c()


for(i in 1:5){
  
  Q1[i] <- quantile(data_clean[[outlier_colums[i]]],  0.25)
  Q3[i] <- quantile(data_clean[[outlier_colums[i]]],  0.75)
  
  IQ[i] <- ( Q3[i] - Q1[i] )
  
  Lower[i]         <- Q1[i] - (1.5 * IQ[i])
  Upper[i]         <- Q3[i] + (1.5 * IQ[i])
  Extreme_Lower[i] <- Q1[i] - (3 * IQ[i])
  Extreme_Upper[i] <- Q3[i] + (3 * IQ[i])
  
}

Normal_Outlier_Count <- c()
Extreme_Outlier_Count <- c()

#!work el fallah le rasd el outlier b naga7
for (i in 1:nrow(data_clean)){
  Normal_Count <- 0 
  Extreme_Count <- 0  
  
  for (b in 1:5) {  
    row_value <- data_clean[i,outlier_colums[b]]
    
    if (row_value < Extreme_Lower[b] || row_value > Extreme_Upper[b]) {
      Extreme_Count <- Extreme_Count + 1
    }
    else if (row_value < Lower[b] || row_value > Upper[b]) {
      Normal_Count <- Normal_Count + 1
    }
  }
  
  Normal_Outlier_Count[i] <- Normal_Count
  Extreme_Outlier_Count[i] <- Extreme_Count  
  
} 


#! m3 belal lel 8aseel mafish mosta7eel 🧺🔥 remove outlier
Rows_To_Remove <- c()

for(i in 1:nrow(data_clean)){
  Remove_Flag <- 0
  
  if (Normal_Outlier_Count[i] >= 2 || Extreme_Outlier_Count[i] >= 1){
    Remove_Flag <- 1
  }
  Rows_To_Remove[i] <- Remove_Flag 
}

sum(Rows_To_Remove == 1)

for(i in nrow(data_clean):1){
  
  if(Rows_To_Remove[i]==1){
    data_clean <- data_clean[-i,]
  }
}

# 6. Report row counts before and after cleaning
print(paste("Rows before cleaning:", 8000))
print(paste("Rows after cleaning:", nrow(data_clean)))

# 7. Save the cleaned dataset to CSV
write.csv(data_clean, "House_Price_Cleaned.csv", row.names = FALSE)

# 8. Inspect outliers using boxplots after cleaning to double check
boxplot(data_clean$Price, main = "Price Cleaned", plot=FALSE)
boxplot(data_clean$Bedrooms, main = "Bedrooms Cleaned", plot=FALSE)
boxplot(data_clean$Bathrooms, main = "Bathrooms Cleaned", plot=FALSE)
boxplot(data_clean$Living_Area, main = "Living Area Cleaned", plot=FALSE)
boxplot(data_clean$Land_Area, main = "Land Area Cleaned", plot=FALSE)

#9 K-means Clustering
kmeans = kmeans(data_clean,centers = 2)
print(kmeans)

















#Q1 we need to know which price occurs frequently and distribution of prices so we will make it by histogram plot
hist( d$price ,
      col= skyblue ,
      border = black ,
      main= "Distribution of House prices" , 
      ylab="frequency" ,
      xlab=" House prices " )

#Q2 We need to compare house prices by bedroom count so use the scatter plot (bedrooms VS prices)
plot( d$bedrooms, 
      d$Price, main = " bedrooms count VS prices",
      xlab="Bedrooms number " , 
      ylab="prices",col="lightblue" )

#We need to compare house prices by Condition of the house so use the scatter plot (bedrooms VS prices)
plot( d$condition,
      d$Price, main = " bedrooms condition VS prices", 
      xlab="House condition" ,
      ylab="prices",
      col="purple" )




#another ans for Q2
 boxplot(Price ~ Condition,
        data = df,
        xlab = "Condition",
        ylab = "Price",
        main = "House Prices VS Condition")

 boxplot(Price ~ bedrooms,
         data = df,
         xlab = "bedrooms",
         ylab = "Price",
         main = "House Prices VS bedrooms")

