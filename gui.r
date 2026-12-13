install.packages("shiny")
library(shiny)

ui <- fluidPage(
  fileInput("file1", "Choose CSV", accept=".csv"),
  tableOutput("contents")
)