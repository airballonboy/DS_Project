library(rpart)
library(rpart.plot)

trainingData <- read.csv("DS_Project/housePriceCategorised.csv", stringsAsFactors = TRUE)

tree <- rpart(priceCat ~ ., data = trainingData, method = "class", minsplit = 2)
rpart.plot(tree, extra = 104)
