install.packages("rpart")
library(rpart)
install.packages("rpart.plot")
library(rpart.plot)

run_tree_fn <- function(data) {
  training_data <- data
  tree <- rpart(Price ~ Bedrooms + Bathrooms + Living_Area + Land_Area + Floors + Condition + Year_Built, data = training_data, method = "anova", minsplit = 2, maxdepth = 6)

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
  preds <- predict(tree, training_data)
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
  rpart.plot(tree, main = "Decision Tree for House Price Prediction", extra = 101, box.palette = "RdBu", shadow.col = "gray", nn = TRUE)
}
