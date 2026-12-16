if (!requireNamespace("shiny", quietly = TRUE)) 
  install.packages("shiny")
if (!requireNamespace("gWidgets2", quietly = TRUE)) 
  install.packages(c("gWidgets2","gWidgets2tcltk"))

library(shiny)
library(gWidgets2); options("guiToolkit"="tcltk")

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
          selectInput(
            "na_strategy",
            "How should missing values be handled?",
            choices = c(
              "Leave them unchanged" = "none",
              "Remove rows containing missing values" = "drop_rows",
              "Remove columns containing missing values" = "drop_columns",
              "Impute numeric columns with median and categorical columns with mode" = "impute"
            ),
            selected = "none"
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
          h3("Explore numeric columns"),
          uiOutput("visualization_controls"),
          plotOutput("data_plot", height = "420px")
        ),
        
        tabPanel(
          "Apriori",
          h3("Apriori association-rule mining"),
          p("Apriori discovers item combinations and rules such as {Bread} => {Milk}. Your data must represent shopping baskets or transactions."),
          selectInput(
            "transaction_format",
            "How is the transaction data arranged?",
            choices = c(
              "Long format: one row per transaction-item pair" = "long",
              "Basket rows: each row is a transaction, cells contain items" = "basket",
              "One-hot: columns are items and cells are 0/1 or TRUE/FALSE" = "onehot"
            ),
            selected = "long"
          ),
          uiOutput("apriori_column_controls"),
          numericInput("support", "Minimum support (0, 1]", value = 0.10, min = 0.001, max = 1, step = 0.01),
          numericInput("confidence", "Minimum confidence (0, 1]", value = 0.50, min = 0.001, max = 1, step = 0.01),
          actionButton("run_apriori", "Run Apriori", class = "btn-primary"),
          tags$hr(),
          verbatimTextOutput("apriori_status"),
          tableOutput("apriori_rules"),
          plotOutput("apriori_plot", height = "420px")
        ),
        
        tabPanel(
          "Desicion Tree",
          h3("Desicion Tree"),
          p("Desicion Trees make rules that map choices, conditions, and outcomes"),
          actionButton("run_tree", "Run Desicion Tree", class = "btn-primary"),
          tags$hr(),
          verbatimTextOutput("apriori_status"),
          tableOutput("tree_rules"),
          plotOutput("tree_plot", height = "420px")
        ),
        
        tabPanel(
          "Export",
          h3("Download your results"),
          p("The cleaned dataset and algorithm results are exported as CSV files."),
          downloadButton("download_cleaned", "Download cleaned dataset"),
          br(), br(),
          downloadButton("download_clusters", "Download K-means assignments"),
          br(), br(),
          downloadButton("download_rules", "Download Apriori rules")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  raw_data <- reactiveVal(NULL)
  cleaned_data <- reactiveVal(NULL)
  cleaning_message <- reactiveVal("No cleaning operation has been applied yet.")
  
  observeEvent(input$load_csv, {
    req(input$csv_file)
    if (tolower(tools::file_ext(input$csv_file$name)) != "csv") {
      showNotification("Please choose a file with a .csv extension.", type = "error")
      return()
    }
    
    loaded <- read.csv(input$csv_file$datapath)
    
    
    if (!is.null(loaded)) {
      raw_data(loaded)
      cleaned_data(loaded)
      cleaning_message("The original dataset has been loaded. No cleaning has been applied yet.")
      updateSelectizeInput(session, "columns_to_drop", choices = names(loaded), selected = character())
      showNotification(paste("Loaded", nrow(loaded), "rows and", ncol(loaded), "columns."), type = "message")
    }
  })
}

shinyApp(ui = ui, server = server)