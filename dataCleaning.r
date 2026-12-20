clean_data_fn <- function(data) {
  rows_before <- nrow(data)
  cols_before <- ncol(data)
  data_clean <- data

  rows_before_unique <- nrow(data_clean)
  data_clean <- unique(data)           # Keeps only unique rows
  duplicates_removed <- rows_before_unique - nrow(data_clean)


# 3. Check and remove missing or blank values
  data_clean <- na.omit(data_clean)          # Removes any rows with NA 
  na_rows_removed <- sum(is.na(data_clean))                          

# 4. Inspect outliers using boxplots 
  boxplot_price  <- boxplot(data_clean$Price, main = "Price Before", plot=FALSE)
  boxplot_bed    <- boxplot(data_clean$Bedrooms, main = "Bedrooms Before", plot=FALSE)
  boxplot_bath   <- boxplot(data_clean$Bathrooms, main = "Bathrooms Before", plot=FALSE)
  boxplot_living <- boxplot(data_clean$Living_Area, main = "Living Area Before", plot=FALSE)
  boxplot_land   <- boxplot(data_clean$Land_Area, main = "Land Area Before", plot=FALSE)

  rows_before_outlier <- nrow(data_clean)

  outlier_colums <- c("Price","Bedrooms","Bathrooms","Living_Area","Land_Area")
  #!Calculating constants
  Q1 <- c()
  Q3 <- c()
  IQ <- c()
  Lower <- c()
  Upper <- c()
  Extreme_Lower <- c()
  Extreme_Upper <- c()


  for(i in 1:5){

      Q1[i] <- quantile(data_clean[[outlier_colums[i]]],  0.25)
      Q3[i] <- quantile(data_clean[[outlier_colums[i]]],  0.75)

      IQ[i] <- ( Q3[i] - Q1[i] )

      Lower[i]         <- Q1[i] - (1.5 * IQ[i])
      Upper[i]         <- Q3[i] + (1.5 * IQ[i])
      Extreme_Lower[i] <- Q1[i] - (3 * IQ[i])
      Extreme_Upper[i] <- Q3[i] + (3 * IQ[i])

  }

  Normal_Outlier_Count <- c()
  Extreme_Outlier_Count <- c()

  #!work el fallah le rasd el outlier b naga7
  for (i in 1:nrow(data_clean)){
      Normal_Count <- 0 
      Extreme_Count <- 0  

          for (b in 1:5) {  
              row_value <- data_clean[i,outlier_colums[b]]

              if (row_value < Extreme_Lower[b] || row_value > Extreme_Upper[b]) {
                  Extreme_Count <- Extreme_Count + 1
                  }
              else if (row_value < Lower[b] || row_value > Upper[b]) {
                      Normal_Count <- Normal_Count + 1
                  }
      }

  Normal_Outlier_Count[i] <- Normal_Count
  Extreme_Outlier_Count[i] <- Extreme_Count  

  } 


  #! m3 belal lel 8aseel mafish mosta7eel 🧺🔥 remove outlier
  Rows_To_Remove <- c()

  for(i in 1:nrow(data_clean)){
      Remove_Flag <- 0

      if (Normal_Outlier_Count[i] >= 2 || Extreme_Outlier_Count[i] >= 1){
          Remove_Flag <- 1
      }
      Rows_To_Remove[i] <- Remove_Flag 
  }
  for(i in nrow(data_clean):1){

    if(Rows_To_Remove[i]==1){
        data_clean <- data_clean[-i,]
    }
  }
  outliers_removed <- rows_before_outlier - nrow(data_clean)
  report <- paste(
    sprintf("Rows before cleaning: %d", rows_before),
    sprintf("Rows after cleaning: %d", nrow(data_clean)),
    sprintf("Columns: %d -> %d", cols_before, ncol(data_clean)),
    sprintf("Duplicates removed: %d", duplicates_removed),
    sprintf("Missing-value rows removed: %d", na_rows_removed),
    sprintf("Outlier rows removed: %d", outliers_removed),
    sep = "\n"
  )

  list(
    data = data_clean,
    report = report,
    rows_before = rows_before,
    rows_after = nrow(data_clean)
  )
}
