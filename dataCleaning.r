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

  # 1. Remove duplicate rows
  duplicates_removed <- 0
  if (isTRUE(remove_duplicates)) {
    before_dup <- nrow(data_clean)
    data_clean <- unique(data_clean)
    duplicates_removed <- before_dup - nrow(data_clean)
  }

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

  # 3. Remove IQR / extreme outliers on house price columns
  outliers_removed <- 0
  outlier_columns <- intersect(
    c("Price", "Bedrooms", "Bathrooms", "Living_Area", "Land_Area"),
    names(data_clean)
  )
  outlier_columns <- outlier_columns[vapply(data_clean[outlier_columns], is.numeric, logical(1))]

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
