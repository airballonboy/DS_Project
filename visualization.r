<<<<<<< Updated upstream
install.packages("reader")
library(reader)

# Stage 1: Load and Inspect the Dataset 
data <- read.csv(file.choose())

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
















par(c(2,1))
#Q1 we need to know which price occurs frequently and distribution of prices so we will make it by histogram plot
hist( data_clean$Price,
      col= "skyblue" ,
      border = "black" ,
      main= "Distribution of House prices" , 
      ylab="frequency" ,
      xlab=" House prices " )

 

boxplot(data_clean$Price ~ data_clean$Bedrooms,
       data = data_clean,
       xlab = "bedrooms",
       ylab = "Price",
       main = "House Prices VS bedrooms")


# scatter to show relations Q3 {living area vs prices}
plot(data_clean$Living_Area, data_clean$Price, main = "Living area versus prices", xlab="living area" , ylab="prices",col="lightblue" )
#Living area has direct relationship with price that means larger houses have higher prices than smaller ones , there is someoutliars

<<<<<<< Updated upstream
#Q4 each attribute vs price
plot(data_clean$Living_Area, data_clean$Price, main = "Living area versus prices", xlab="living area" , ylab="prices", col="pink")
plot(data_clean$Land_Area, data_clean$Price, main= "Land area versus prices", xlab ="Land Area", ylab = "prices",col="brown" )
plot(data_clean$Floors,data_clean$Price, main= "Floors versus prices", xlab ="Floors", ylab = "prices", col="slateblue" )
plot(data_clean$Bathrooms,data_clean$Price, main= "Bathrooms versus prices", xlab ="Bathrooms", ylab = "prices",col="darkolivegreen" )
plot(data_clean$Bedrooms,data_clean$Price, main= "Bedrooms versus prices", xlab ="Bedrooms", ylab = "prices", col="deeppink3" )
plot(data_clean$Condition,data_clean$Price, main= "Condition versus prices", xlab ="Condition", ylab = "prices", col="orchid" )
plot(data_clean$Year_Built,data_clean$Price, main= "Year of construction versus prices", xlab ="Year of construction", ylab = "prices",col="palevioletred" )
#The stongest relations is living area & bathrooms due to direct relations
#Q5
plot(data_clean$Year_Built,data_clean$Price, main= "House prices and year of construction", xlab ="Constuction year", ylab = "House prices", col="aquamarine4" )
boxplot(data_clean$Price, main= "Unusual house price", ylab= "house prices",col="pink")
# The boxplot shows many high prices outliers. some houses have high prices but it can be real depemding on its condition
=======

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

>>>>>>> Stashed changes
=======
plot_visualization_fn <- function(data_clean, plot_type = "price_hist") {
  if (is.null(data_clean) || nrow(data_clean) == 0) {
    return(invisible(NULL))
  }

  if (plot_type == "price_hist") {
    hist(
      data_clean$Price,
      col = "skyblue",
      border = "black",
      main = "Distribution of House prices",
      ylab = "frequency",
      xlab = "House prices"
    )
  } else if (plot_type == "price_by_bedrooms") {
    boxplot(
      data_clean$Price ~ data_clean$Bedrooms,
      data = data_clean,
      xlab = "bedrooms",
      ylab = "Price",
      main = "House Prices VS bedrooms"
    )
  } else if (plot_type == "living_vs_price") {
    plot(
      data_clean$Living_Area, data_clean$Price,
      main = "Living area versus prices",
      xlab = "living area",
      ylab = "prices",
      col = "lightblue"
    )
  } else if (plot_type == "land_vs_price") {
    plot(
      data_clean$Land_Area, data_clean$Price,
      main = "Land area versus prices",
      xlab = "Land Area",
      ylab = "prices",
      col = "brown"
    )
  } else if (plot_type == "floors_vs_price") {
    plot(
      data_clean$Floors, data_clean$Price,
      main = "Floors versus prices",
      xlab = "Floors",
      ylab = "prices",
      col = "slateblue"
    )
  } else if (plot_type == "bathrooms_vs_price") {
    plot(
      data_clean$Bathrooms, data_clean$Price,
      main = "Bathrooms versus prices",
      xlab = "Bathrooms",
      ylab = "prices",
      col = "darkolivegreen"
    )
  } else if (plot_type == "bedrooms_vs_price") {
    plot(
      data_clean$Bedrooms, data_clean$Price,
      main = "Bedrooms versus prices",
      xlab = "Bedrooms",
      ylab = "prices",
      col = "deeppink3"
    )
  } else if (plot_type == "condition_vs_price") {
    plot(
      data_clean$Condition, data_clean$Price,
      main = "Condition versus prices",
      xlab = "Condition",
      ylab = "prices",
      col = "orchid"
    )
  } else if (plot_type == "year_vs_price") {
    plot(
      data_clean$Year_Built, data_clean$Price,
      main = "Year of construction versus prices",
      xlab = "Year of construction",
      ylab = "prices",
      col = "palevioletred"
    )
  } else if (plot_type == "price_outliers") {
    boxplot(
      data_clean$Price,
      main = "Unusual house price",
      ylab = "house prices",
      col = "pink"
    )
  }
}
>>>>>>> Stashed changes
