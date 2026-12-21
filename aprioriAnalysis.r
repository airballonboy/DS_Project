library(arules)

categorise_data_fn <- function(data) {
  cat_data <- data.frame(
    priceCat = cut(
        data$Price,
        breaks = quantile(data$Price, probs = c(0, 1/3, 2/3, 1), names = FALSE),
        labels = c("Low", "Medium", "High"),
        include.lowest = TRUE
    ),

    bedroomCount = cut(
        data$Bedrooms,
        breaks = c(0, 2, 4, Inf),
        labels = c("Few", "Moderate", "Many"),
        include.lowest = TRUE
    ),

    bathroomCount = cut(
        data$Bathrooms,
        breaks = c(1, 2, 3, Inf),
        labels = c("Few", "Moderate", "Many"),
        include.lowest = TRUE
    ),

    livingAreaCat = cut(
        data$Living_Area,
        breaks = quantile(data$Living_Area, probs = c(0, 1/3, 2/3, 1), names = FALSE),
        labels = c("Small", "Medium", "Large"),
        include.lowest = TRUE
    ),

    landAreaCat = cut(
        data$Land_Area,
        breaks = quantile(data$Land_Area, probs = c(0, 1/3, 2/3, 1), names = FALSE),
        labels = c("Small", "Medium", "Large"),
        include.lowest = TRUE
    ),

    floorCount = cut(
        data$Floors,
        breaks = c(0, 1, 2, Inf),
        labels = c("Few", "Moderate", "Many"),
        include.lowest = TRUE
    ),

    conditionCat = cut(
        data$Condition,
        breaks = c(0, 1, 2, 3, 4, 5),
        labels = c("1", "2", "3", "4", "5"),
        include.lowest = TRUE
    ),

    yearBuiltCat = cut(
        data$Year_Built,
        breaks = quantile(data$Year_Built, probs = c(0, 1/3, 2/3, 1), names = FALSE),
        labels = c("1900-1958", "1956-1988", "1989-2015"),
        include.lowest = TRUE
    )
  )
  cat_data 
}

run_apriori_fn <- function(data, supp = 0.05, conf = 0.6, positive_only = TRUE) {
  cat_data <- categorise_data_fn(data)
  trans_data <- transactions(cat_data)
  apriori_rules <- apriori(
    trans_data,
    parameter = list(supp = supp, conf = conf)
  )
  total_rules <- length(apriori_rules)
  selected_rules <- apriori_rules

  selected_rules <- apriori_rules
  if (isTRUE(positive_only) && total_rules > 0) {
    selected_rules <- subset(apriori_rules, lift > 1)
  }

  if (length(selected_rules) == 0) {
    rules_df <- data.frame()
  } else {
    selected_rules <- sort(selected_rules, by = "lift", decreasing = TRUE)
    rules_df <- DATAFRAME(selected_rules, separate = TRUE)
    names(rules_df)[1:2] <- c("LHS", "RHS")
    rules_df$support <- round(rules_df$support, 4)
    rules_df$confidence <- round(rules_df$confidence, 4)
    rules_df$coverage <- round(rules_df$coverage, 4)
    rules_df$lift <- round(rules_df$lift, 4)
  }

  status <- paste(
    sprintf("Transactions: %d", length(trans_data)),
    sprintf("Total rules found (supp >= %.3f, conf >= %.3f): %d", supp, conf, total_rules),
    sprintf("Rules displayed%s: %d", if (isTRUE(positive_only)) " (lift > 1)" else "", nrow(rules_df)),
    sep = "\n"
  )

  list(
    error = NULL,
    cat_data = cat_data,
    rules = selected_rules,
    rules_df = rules_df,
    status = status
  )
}

plot_apriori_fn <- function(rules_df) {
  if (is.null(rules_df) || nrow(rules_df) == 0) {
    return(invisible(NULL))
  }
  top_n <- min(10, nrow(rules_df))
  top_rules <- rules_df[seq_len(top_n), , drop = FALSE]
  labels <- paste(top_rules$LHS, "=>", top_rules$RHS)

  old_par <- par(mar = c(5, 16, 4, 2))
  on.exit(par(old_par), add = TRUE)
  barplot(
    rev(top_rules$lift),
    names.arg = rev(labels),
    horiz = TRUE,
    las = 1,
    col = "steelblue",
    xlab = "Lift",
    main = paste("Top", top_n, "Association Rules by Lift"),
    cex.names = 0.75
  )
}
