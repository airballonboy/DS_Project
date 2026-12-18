install.packages("rpart")
library(rpart)
install.packages("rpart.plot")
library(rpart.plot)

<<<<<<< Updated upstream

trainingData <- read.csv("House_Price_Cleaned.csv")
#head(trainingData)
tree <- rpart(Price ~ Bedrooms + Bathrooms + Living_Area + Land_Area + Floors + Condition + Year_Built, data = trainingData, method = "anova", minsplit = 2, maxdepth = 6)
rpart.plot(tree, main = "Decision Tree for House Price Prediction", extra = 101, box.palette = "RdBu", shadow.col = "gray", nn = TRUE)  
=======
run_tree_fn <- function(data) {
  cat_data <- categorise_data_fn(data)
  if (is.null(cat_data)) {
    return(list(
      error = "Dataset must include the house price columns (or categorised columns with priceCat)."
    ))
  }

  training_data <- cat_data[!is.na(cat_data$priceCat), , drop = FALSE]
  if (nrow(training_data) < 2) {
    return(list(
      error = "Not enough valid rows with a non-missing priceCat to train the Decision Tree."
    ))
  }

  tree <- rpart(priceCat ~ ., data = training_data, method = "class", minsplit = 2, model = TRUE)

  # Extract readable rules table from rpart.plot
  raw_rules <- rpart.rules(tree, style = "wide")
  rule_lines <- apply(raw_rules[, -(1:2), drop = FALSE], 1, function(r) {
    trimws(gsub("\\s+", " ", paste(r, collapse = " ")))
  })
  rules_df <- data.frame(
    Predicted = as.character(raw_rules[[1]]),
    Probabilities = trimws(as.character(raw_rules[[2]])),
    Condition = rule_lines,
    stringsAsFactors = FALSE
  )
  preds <- predict(tree, training_data, type = "class")
  accuracy <- mean(preds == training_data$priceCat) * 100

  status <- paste(
    sprintf("Training rows: %d", nrow(training_data)),
    sprintf("Target: priceCat (%s)", paste(levels(training_data$priceCat), collapse = ", ")),
    sprintf("Leaf nodes: %d", sum(tree$frame$var == "<leaf>")),
    sprintf("Training accuracy: %.2f%%", accuracy),
    sep = "\n"
  )

  list(
    error = NULL,
    tree = tree,
    rules_df = rules_df,
    status = status
  )
}

plot_tree_fn <- function(tree) {
  if (is.null(tree)) {
    return(invisible(NULL))
  }
  rpart.plot(tree, extra = 104)
}
>>>>>>> Stashed changes
