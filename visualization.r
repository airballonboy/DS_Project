data_clean <- read.csv("housePriceCleaned.csv")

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