library(shiny)
library(ggplot2)
library(arules)
library(rpart)
library(rpart.plot)

for (f in c("dataCleaning.r", "aprioriAnalysis.r", "tree.r", "visualization.r")) {
  if (file.exists(f)) {
    source(f, local = FALSE)
  } else {
    stop(paste("Missing required script:", f))
  }
}

ui <- fluidPage(
  titlePanel("CSV Data Analysis Workbench"),

  sidebarLayout(
    sidebarPanel(
      h4("1. Load your data"),
      fileInput(
        "csv_file",
        "Choose a CSV file",
        accept = c(".csv", "text/csv")
      ),
      actionButton("load_csv", "Load CSV", class = "btn-primary"),
      tags$hr(),
      textOutput("dataset_status"),
      width = 3
    ),

    mainPanel(
      tabsetPanel(
        tabPanel(
          "Data",
          h3("Dataset preview"),
          helpText("The preview displays up to 20 rows. The complete dataset remains available to the analysis tabs."),
          tableOutput("data_preview"),
          h3("Dataset structure and summary"),
          verbatimTextOutput("data_summary"),
          h3("Missing values by column"),
          tableOutput("missing_summary")
        ),

        tabPanel(
          "Cleaning",
          h3("Prepare the dataset"),
          uiOutput("cleaning_controls"),
          checkboxInput("remove_duplicates", "Remove duplicate rows", value = TRUE),
          checkboxInput("remove_outliers", "Remove IQR and extreme outliers", value = TRUE),
          selectInput(
            "na_strategy",
            "How should missing values be handled?",
            choices = c(
              "Remove rows containing missing values" = "drop_rows",
              "Leave them unchanged" = "none",
              "Remove columns containing missing values" = "drop_columns",
              "Impute numeric columns with median and categorical columns with mode" = "impute"
            ),
            selected = "drop_rows"
          ),
          actionButton("apply_cleaning", "Apply cleaning", class = "btn-primary"),
          tags$hr(),
          strong("Cleaning report"),
          verbatimTextOutput("cleaning_report"),
          h4("Cleaned data preview"),
          tableOutput("cleaned_preview")
        ),

        tabPanel(
          "Visualization",
          h3("Explore dataset plots"),
          uiOutput("visualization_controls"),
          plotOutput("data_plot", height = "420px")
        ),

        tabPanel(
          "Apriori",
          h3("Apriori association-rule mining"),
          p("Discretises the cleaned house price dataset and mines association rules using arules."),
          numericInput("support", "Minimum support (0, 1]", value = 0.05, min = 0.001, max = 1, step = 0.01),
          numericInput("confidence", "Minimum confidence (0, 1]", value = 0.60, min = 0.001, max = 1, step = 0.05),
          checkboxInput("positive_lift", "Only keep positive rules (lift > 1)", value = TRUE),
          actionButton("run_apriori", "Run Apriori", class = "btn-primary"),
          tags$hr(),
          verbatimTextOutput("apriori_status"),
          tableOutput("apriori_rules"),
          plotOutput("apriori_plot", height = "420px")
        ),

        tabPanel(
          "Decision Tree",
          h3("Decision Tree"),
          p("Decision Trees make rules that map house attributes to price categories (priceCat)."),
          actionButton("run_tree", "Run Decision Tree", class = "btn-primary"),
          tags$hr(),
          verbatimTextOutput("tree_status"),
          plotOutput("tree_plot", height = "420px"),
          tableOutput("tree_rules")
        ),

        tabPanel(
          "Export",
          h3("Download your results"),
          p("The cleaned dataset and Apriori rules are exported as CSV files."),
          downloadButton("download_cleaned", "Download cleaned dataset (HousePriceCleaned.csv)"),
          br(), br(),
          downloadButton("download_rules", "Download Apriori rules (AprioriRules.csv)")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  raw_data <- reactiveVal(NULL)
  cleaned_data <- reactiveVal(NULL)
  cleaning_message <- reactiveVal("No cleaning operation has been applied yet.")
  apriori_result <- reactiveVal(NULL)
  tree_result <- reactiveVal(NULL)

  # 1. Load CSV
  observeEvent(input$load_csv, {
    if (is.null(input$csv_file)) {
      showNotification("Please choose a CSV file first.", type = "error")
      return()
    }
    if (tolower(tools::file_ext(input$csv_file$name)) != "csv") {
      showNotification("Please choose a file with a .csv extension.", type = "error")
      return()
    }

    loaded <- read.csv(input$csv_file$datapath)
    if (is.null(loaded) || nrow(loaded) == 0) {
      showNotification("The uploaded CSV file is empty.", type = "error")
      return()
    }

    raw_data(loaded)
    cleaned_data(loaded)
    apriori_result(NULL)
    tree_result(NULL)
    cleaning_message("The original dataset has been loaded. No cleaning has been applied yet.")
    showNotification(paste("Loaded", nrow(loaded), "rows and", ncol(loaded), "columns."), type = "message")
  })

  # Sidebar status
  output$dataset_status <- renderText({
    df <- cleaned_data()
    if (is.null(df)) {
      "No dataset loaded yet."
    } else {
      paste0("Active dataset: ", nrow(df), " rows x ", ncol(df), " columns")
    }
  })

  # Data tab outputs
  output$data_preview <- renderTable({
    req(raw_data())
    head(raw_data(), 20)
  })

  output$data_summary <- renderPrint({
    req(raw_data())
    str(raw_data())
    cat("\n")
    summary(raw_data())
  })

  output$missing_summary <- renderTable({
    req(raw_data())
    df <- raw_data()
    data.frame(
      Column = names(df),
      Missing_Count = as.integer(colSums(is.na(df))),
      Blank_Count = as.integer(vapply(df, function(x) if (is.character(x)) sum(trimws(x) == "", na.rm = TRUE) else 0L, integer(1)))
    )
  })

  # Cleaning tab controls & logic
  output$cleaning_controls <- renderUI({
    df <- raw_data()
    if (is.null(df)) {
      return(helpText("Load a CSV file first to select columns."))
    }
    selectizeInput(
      "columns_to_drop",
      "Columns to drop (optional)",
      choices = names(df),
      multiple = TRUE
    )
  })

  observeEvent(input$apply_cleaning, {
    df <- raw_data()
    if (is.null(df)) {
      showNotification("Load a CSV file before applying cleaning.", type = "error")
      return()
    }

    res <- clean_data_fn(
      data = df,
      remove_duplicates = input$remove_duplicates,
      na_strategy = input$na_strategy,
      remove_outliers = input$remove_outliers,
      columns_to_drop = input$columns_to_drop
    )

    if (nrow(res$data) == 0 || ncol(res$data) == 0) {
      showNotification("Cleaning removed all rows or columns. Adjust your cleaning options.", type = "error")
      return()
    }

    cleaned_data(res$data)
    cleaning_message(res$report)
    apriori_result(NULL)
    tree_result(NULL)
    showNotification(paste("Cleaning complete:", nrow(res$data), "rows remaining."), type = "message")
  })

  output$cleaning_report <- renderText({
    cleaning_message()
  })

  output$cleaned_preview <- renderTable({
    req(cleaned_data())
    head(cleaned_data(), 20)
  })

  # Visualization tab
  output$visualization_controls <- renderUI({
    selectInput(
      "plot_type",
      "Choose a plot",
      choices = c(
        "Distribution of House prices (Histogram)" = "price_hist",
        "House Prices vs Bedrooms (Boxplot)" = "price_by_bedrooms",
        "Living Area vs Prices (Scatter)" = "living_vs_price",
        "Land Area vs Prices (Scatter)" = "land_vs_price",
        "Floors vs Prices (Scatter)" = "floors_vs_price",
        "Bathrooms vs Prices (Scatter)" = "bathrooms_vs_price",
        "Bedrooms vs Prices (Scatter)" = "bedrooms_vs_price",
        "Condition vs Prices (Scatter)" = "condition_vs_price",
        "Year Built vs Prices (Scatter)" = "year_vs_price",
        "Unusual House Price Outliers (Boxplot)" = "price_outliers"
      ),
      selected = "price_hist"
    )
  })

  output$data_plot <- renderPlot({
    df <- cleaned_data()
    validate(need(!is.null(df) && nrow(df) > 0, "Load a CSV file first to view plots."))
    req(input$plot_type)
    needed <- switch(
      input$plot_type,
      price_hist = "Price",
      price_outliers = "Price",
      price_by_bedrooms = c("Price", "Bedrooms"),
      living_vs_price = c("Price", "Living_Area"),
      land_vs_price = c("Price", "Land_Area"),
      floors_vs_price = c("Price", "Floors"),
      bathrooms_vs_price = c("Price", "Bathrooms"),
      bedrooms_vs_price = c("Price", "Bedrooms"),
      condition_vs_price = c("Price", "Condition"),
      year_vs_price = c("Price", "Year_Built"),
      "Price"
    )
    missing_cols <- setdiff(needed, names(df))
    validate(need(length(missing_cols) == 0, paste("Missing required column(s):", paste(missing_cols, collapse = ", "))))
    plot_visualization_fn(df, input$plot_type)
  })

  # Apriori tab
  observeEvent(input$run_apriori, {
    df <- cleaned_data()
    if (is.null(df)) {
      showNotification("Load a CSV file before running Apriori.", type = "error")
      return()
    }
    if (is.na(input$support) || input$support <= 0 || input$support > 1) {
      showNotification("Minimum support must be between 0 and 1.", type = "error")
      return()
    }
    if (is.na(input$confidence) || input$confidence <= 0 || input$confidence > 1) {
      showNotification("Minimum confidence must be between 0 and 1.", type = "error")
      return()
    }

    res <- run_apriori_fn(
      data = df,
      supp = input$support,
      conf = input$confidence,
      positive_only = input$positive_lift
    )

    if (!is.null(res$error)) {
      showNotification(res$error, type = "error")
      return()
    }

    apriori_result(res)
    if (nrow(res$rules_df) == 0) {
      showNotification("No association rules matched those thresholds. Try lowering support or confidence.", type = "warning")
    } else {
      showNotification(paste("Apriori finished:", nrow(res$rules_df), "rules found."), type = "message")
    }
  })

  output$apriori_status <- renderText({
    res <- apriori_result()
    if (is.null(res)) "Click 'Run Apriori' to generate association rules." else res$status
  })

  output$apriori_rules <- renderTable({
    res <- apriori_result()
    req(res)
    if (nrow(res$rules_df) == 0) return(NULL)
    head(res$rules_df, 50)
  })

  output$apriori_plot <- renderPlot({
    res <- apriori_result()
    req(res)
    if (nrow(res$rules_df) == 0) return(NULL)
    plot_apriori_fn(res$rules_df)
  })

  # Decision Tree tab
  observeEvent(input$run_tree, {
    df <- cleaned_data()
    if (is.null(df)) {
      showNotification("Load a CSV file before running the Decision Tree.", type = "error")
      return()
    }

    res <- run_tree_fn(df)
    if (!is.null(res$error)) {
      showNotification(res$error, type = "error")
      return()
    }

    tree_result(res)
    showNotification("Decision Tree built successfully.", type = "message")
  })

  output$tree_status <- renderText({
    res <- tree_result()
    if (is.null(res)) "Click 'Run Decision Tree' to train the model." else res$status
  })

  output$tree_plot <- renderPlot({
    res <- tree_result()
    req(res)
    plot_tree_fn(res$tree)
  })

  output$tree_rules <- renderTable({
    res <- tree_result()
    req(res)
    res$rules_df
  })

  # Export tab
  output$download_cleaned <- downloadHandler(
    filename = function() {
      "HousePriceCleaned.csv"
    },
    content = function(file) {
      df <- cleaned_data()
      if (is.null(df)) {
        showNotification("No dataset available to export.", type = "error")
        write.csv(data.frame(), file, row.names = FALSE)
        return()
      }
      write.csv(df, file, row.names = FALSE)
    }
  )

  output$download_rules <- downloadHandler(
    filename = function() {
      "AprioriRules.csv"
    },
    content = function(file) {
      res <- apriori_result()
      if (is.null(res) || nrow(res$rules_df) == 0) {
        showNotification("Run Apriori first to export rules.", type = "error")
        write.csv(data.frame(), file, row.names = FALSE)
        return()
      }
      write.csv(res$rules_df, file, row.names = FALSE)
    }
  )
}

shinyApp(ui = ui, server = server)
