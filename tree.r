install.packages("rpart")
library(rpart)
install.packages("rpart.plot")
library(rpart.plot)


trainingData <- read.csv("House_Price_Cleaned.csv")
#head(trainingData)
tree <- rpart(Price ~ Bedrooms + Bathrooms + Living_Area + Land_Area + Floors + Condition + Year_Built, data = trainingData, method = "anova", minsplit = 2, maxdepth = 6)
rpart.plot(tree, main = "Decision Tree for House Price Prediction", extra = 101, box.palette = "RdBu", shadow.col = "gray", nn = TRUE)  
