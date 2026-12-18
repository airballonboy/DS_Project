<<<<<<< Updated upstream
# Stage 1: Load and Inspect the Dataset 

data <- read.csv("House_Price.csv")
=======
clean_data_fn <- function(data,
                          remove_duplicates = TRUE,
                          na_strategy = "drop_rows",
                          remove_outliers = TRUE,
                          columns_to_drop = NULL) {
  rows_before <- nrow(data)
  cols_before <- ncol(data)
  data_clean <- data

  # Drop selected columns if any
  if (!is.null(columns_to_drop) && length(columns_to_drop) > 0) {
    keep_cols <- setdiff(names(data_clean), columns_to_drop)
    data_clean <- data_clean[, keep_cols, drop = FALSE]
  }
>>>>>>> Stashed changes

  # 1. Remove duplicate rows
  duplicates_removed <- 0
  if (isTRUE(remove_duplicates)) {
    before_dup <- nrow(data_clean)
    data_clean <- unique(data_clean)
    duplicates_removed <- before_dup - nrow(data_clean)
  }

<<<<<<< Updated upstream
# Check column names and data types (int and num)
str(data)

# View the first 6 rows and summary statistics (Min, Median, Mean, Max)
head(data)
summary(data)

# Stage 2: Data Cleaning (Section 6)

# 1. Check and remove duplicate rows 
sum(duplicated(data))          
data[duplicated(data), ]       

data <- unique(data)           # Keeps only unique rows
sum(duplicated(data))          

# 2. Check data types 
is.numeric(data$Price)         
is.integer(data$Bedrooms)      

# 3. Check and remove missing or blank values
sum(is.na(data))               # Checks NA and NaN 
sum(data == "")                # Checks blank entries 
data <- na.omit(data)          # Removes any rows with NA 


# 4. Inspect outliers using boxplots 
boxplot_price  <- boxplot(data$Price, main = "Price Before", plot=FALSE)
boxplot_bed    <- boxplot(data$Bedrooms, main = "Bedrooms Before", plot=FALSE)
boxplot_bath   <- boxplot(data$Bathrooms, main = "Bathrooms Before", plot=FALSE)
boxplot_living <- boxplot(data$Living_Area, main = "Living Area Before", plot=FALSE)
boxplot_land   <- boxplot(data$Land_Area, main = "Land Area Before", plot=FALSE)

# Stage 5: Outlier Detection & Removal
data_clean <- data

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
=======
  # 2. Handle missing or blank values
  for (col_name in names(data_clean)) {
    if (is.character(data_clean[[col_name]])) {
      data_clean[[col_name]][trimws(data_clean[[col_name]]) == ""] <- NA
    }
  }

  rows_before_na <- nrow(data_clean)
  cols_before_na <- ncol(data_clean)
  if (na_strategy == "drop_rows") {
    data_clean <- na.omit(data_clean)
  } else if (na_strategy == "drop_columns") {
    keep_no_na <- colSums(is.na(data_clean)) == 0
    data_clean <- data_clean[, keep_no_na, drop = FALSE]
  } else if (na_strategy == "impute") {
    for (col_name in names(data_clean)) {
      col_vals <- data_clean[[col_name]]
      if (any(is.na(col_vals))) {
        if (is.numeric(col_vals)) {
          med_val <- median(col_vals, na.rm = TRUE)
          col_vals[is.na(col_vals)] <- med_val
        } else {
          non_na <- col_vals[!is.na(col_vals)]
          if (length(non_na) > 0) {
            mode_val <- names(sort(table(non_na), decreasing = TRUE))[1]
            col_vals[is.na(col_vals)] <- mode_val
          }
        }
        data_clean[[col_name]] <- col_vals
      }
    }
  }
  na_rows_removed <- rows_before_na - nrow(data_clean)
  na_cols_removed <- cols_before_na - ncol(data_clean)
>>>>>>> Stashed changes

  # 3. Remove IQR / extreme outliers on house price columns
  outliers_removed <- 0
  outlier_columns <- intersect(
    c("Price", "Bedrooms", "Bathrooms", "Living_Area", "Land_Area"),
    names(data_clean)
  )
  outlier_columns <- outlier_columns[vapply(data_clean[outlier_columns], is.numeric, logical(1))]

<<<<<<< Updated upstream
for(i in nrow(data_clean):1){

    if(Rows_To_Remove[i]==1){
        data_clean <- data_clean[-i,]
    }
}

# 6. Report row counts before and after cleaning
print(paste("Rows before cleaning:", 8000))
print(paste("Rows after cleaning:", nrow(data_clean)))

# 7. Save the cleaned dataset to CSV
write.csv(data_clean, "House_Price_Cleaned.csv", row.names = FALSE)

# 8. Inspect outliers using boxplots after cleaning to double check
boxplot(data_clean$Price, main = "Price Cleaned", plot=FALSE)
boxplot(data_clean$Bedrooms, main = "Bedrooms Cleaned", plot=FALSE)
boxplot(data_clean$Bathrooms, main = "Bathrooms Cleaned", plot=FALSE)
boxplot(data_clean$Living_Area, main = "Living Area Cleaned", plot=FALSE)
boxplot(data_clean$Land_Area, main = "Land Area Cleaned", plot=FALSE)

=======
  if (isTRUE(remove_outliers) && nrow(data_clean) > 0 && length(outlier_columns) > 0) {
    normal_outlier_count <- integer(nrow(data_clean))
    extreme_outlier_count <- integer(nrow(data_clean))

    for (col_name in outlier_columns) {
      vals <- data_clean[[col_name]]
      q1 <- quantile(vals, 0.25, na.rm = TRUE)
      q3 <- quantile(vals, 0.75, na.rm = TRUE)
      iq <- q3 - q1

      lower <- q1 - (1.5 * iq)
      upper <- q3 + (1.5 * iq)
      extreme_lower <- q1 - (3 * iq)
      extreme_upper <- q3 + (3 * iq)

      is_extreme <- !is.na(vals) & (vals < extreme_lower | vals > extreme_upper)
      is_normal <- !is.na(vals) & !is_extreme & (vals < lower | vals > upper)

      extreme_outlier_count <- extreme_outlier_count + as.integer(is_extreme)
      normal_outlier_count <- normal_outlier_count + as.integer(is_normal)
    }

    rows_to_remove <- (normal_outlier_count >= 2) | (extreme_outlier_count >= 1)
    outliers_removed <- sum(rows_to_remove)
    data_clean <- data_clean[!rows_to_remove, , drop = FALSE]
  }

  rownames(data_clean) <- NULL

  report <- paste(
    sprintf("Rows before cleaning: %d", rows_before),
    sprintf("Rows after cleaning: %d", nrow(data_clean)),
    sprintf("Columns: %d -> %d", cols_before, ncol(data_clean)),
    sprintf("Duplicates removed: %d", duplicates_removed),
    sprintf("Missing-value rows removed: %d | columns removed: %d", na_rows_removed, na_cols_removed),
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
>>>>>>> Stashed changes
