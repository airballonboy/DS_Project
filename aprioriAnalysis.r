#################################################################
###########################  PHASE 1  ###########################
############ DISCRETISATION OF NUMERICAL ATTRITBUTES ############
#################################################################


#################################################################
# reading the cleaned data .csv file as a dataframe (data)
#################################################################

data <- read.csv(file = "DS_Project/housePriceCleaned.csv")

#################################################################
# Using the quantile-based categorisation, the main boundaries
# have been identified with the intervals:
# [0, 1/3] [1/3, 2/3] [2/3, 1]
# Quantile function will be only used for the categories with
# huge variance in their values (e.g. price, area, year, etc.)
#################################################################

quantile(data$Price, probs = c(0, 1/3, 2/3, 1))
quantile(data$Living_Area, probs = c(0, 1/3, 2/3, 1))
quantile(data$Land_Area, probs = c(0, 1/3, 2/3, 1))
quantile(data$Year_Built, probs = c(0, 1/3, 2/3, 1))
quantile(data$Condition, probs = c(0, 1/3, 2/3, 1))


#################################################################
# Using the cut() built-in function, the following code block
# assigns the records to their suitable categories.
# The "-Cat" prefix refers to "Category".
#################################################################

data$priceCat <- cut(
    data$Price,
    breaks = c(81000, 348000, 535000, 1600000),
    labels = c("Low", "Medium", "High"),
    include.lowest = TRUE
)

data$bedroomCount <- cut(
    data$Bedrooms,
    breaks = c(0, 2, 4, Inf),
    labels = c("Few", "Moderate", "Many"),
    include.lowest = TRUE
)

data$bathroomCount <- cut(
    data$Bathrooms,
    breaks = c(1, 2, 3, Inf),
    labels = c("Few", "Moderate", "Many"),
    include.lowest = TRUE
)

data$livingAreaCat <- cut(
    data$Living_Area,
    breaks = c(370, 1530, 2180, 4800),
    labels = c("Small", "Medium", "Large"),
    include.lowest = TRUE
)

data$landAreaCat <- cut(
    data$Land_Area,
    breaks = c(520, 5640, 8548, 27586),
    labels = c("Small", "Medium", "Large"),
    include.lowest = TRUE
)

data$floorCount <- cut(
    data$Floors,
    breaks = c(0, 1, 2, Inf),
    labels = c("Few", "Moderate", "Many"),
    include.lowest = TRUE
)

data$conditionCat <- cut(
    data$Condition,
    breaks = c(0, 1, 2, 3, 4, 5),
    labels = c("1", "2", "3", "4", "5"),
    include.lowest = TRUE
)

data$yearBuiltCat <- cut(
    data$Year_Built,
    breaks = c(1900, 1958, 1988, 2015),
    labels = c("1900-1958", "1956-1988", "1989-2015"),
    include.lowest = TRUE
)

head(data, n=5)


##################################################################
# Creating a new dataset (catData) containing only the categorical
# attributes, including the discretised numerical attributes that
# have been jusust created and added to the (data) dataframe.
##################################################################

catData <- data[-c(1:8)]
head(catData)

str(catData)

#################################################################
###########################  PHASE 2  ###########################
####################### APRIORI ANALYSIS ########################
#################################################################

#################################################################
# Installing the "arules" package using install.packages()
# Importing the package using library()
# Checking the documentation of the "arules" package via the
# help() command.
# Generating an items set with the categories of dataCat dataset
#################################################################

install.packages("arules")
library("arules")
help(package="arules")
transData <- transactions(catData)
print(head(transData))
inspect(head(transData), n=2)

#################################################################
# Creating a new dataset that contains the association rules
# that pass the minimum support and confidence.
# Filtering them out to only have a-rules with lift > 1
# into a new dataset (positiveArules)
#################################################################

aprioriRules <- apriori(
    transData,
    parameter = list(
        supp = 0.05,
        conf = 0.6
    )
)

print(aprioriRules)
summary(aprioriRules)
items(aprioriRules)
View(inspect(head(aprioriRules, n = 10)))
positiveArules <- subset(aprioriRules, lift > 1)

print(positiveArules)
summary(positiveArules)


write.csv(catData, file = "DS_Project/housePriceCategorised.csv", row.names = FALSE)
