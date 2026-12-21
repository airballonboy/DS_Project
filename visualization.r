plot_visualization_fn <- function(data_clean, plot_type = "price_hist") {

  #Q4 each attribute vs price
  if(plot_type == "price_hist") {
    hist(data_clean$Price, main = "House Price Distribution", xlab = "Price", col = "lightblue", border = "black")
  } else if (plot_type == "living_vs_price") {
    plot(data_clean$Living_Area, data_clean$Price, main = "Living area versus prices", xlab="living area" , ylab="prices", col="pink")
  } else if (plot_type == "land_vs_price") {
    plot(data_clean$Land_Area, data_clean$Price, main= "Land area versus prices", xlab ="Land Area", ylab = "prices",col="brown" )
  } else if (plot_type == "floors_vs_price") {
    boxplot(Price ~ Floors,
            data = data_clean,
            main= "Floors versus prices", 
            xlab ="Floors", 
            ylab = "prices", 
            col="slateblue" )
  } else if (plot_type == "bathrooms_vs_price") {
    boxplot(Price ~ Bathrooms,
            data = data_clean, 
            main= "Bathrooms versus prices", 
            xlab ="Bathrooms", 
            ylab = "prices",
            col="darkolivegreen" )
  } else if (plot_type == "bedrooms_vs_price") {
    boxplot(Price ~ Bedrooms,
            data = data_clean,
            xlab = "bedrooms",
            ylab = "Price",
            main = "House Prices VS bedrooms")
  } else if (plot_type == "condition_vs_price") {
    boxplot(Price ~ Condition,
            data = data_clean,
            xlab = "Condition",
            ylab = "Price",
            main = "House Prices VS Condition")
  } else if (plot_type == "condition_vs_price_bar") {
    barplot(data_clean$Price, data_clean$Condition,
            xlab = "Condition",
            ylab = "Price",
            main = "House Prices VS Condition")
  } else if (plot_type == "year_vs_price") {
    plot(data_clean$Year_Built,data_clean$Price, main= "Year of construction versus prices", xlab ="Year of construction", ylab = "prices",col="palevioletred" )
  } else if (plot_type == "price_outliers") {
    boxplot(data_clean$Price, 
            main= "Unusual house price", 
            ylab= "house prices",col="pink")
  }

}