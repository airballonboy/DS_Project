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
