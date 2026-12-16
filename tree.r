# install.packages("rpart")
library(rpart)
# install.packages("rpart.plot")
library(rpart.plot)


trainingData <- read.csv("house_price_apriori.csv")
#head(trainingData)
tree <- rpart(priceCat ~ bedroomCount + bathroomCount + livingAreaCat + landAreaCat + floorCount + conditionCat + yearBuiltCat, data = trainingData, method = "class", minsplit = 2)
rpart.plot(tree, main = "Decision Tree for House Price Prediction", extra = 101, box.palette = "RdBu", shadow.col = "gray", nn = TRUE)  
