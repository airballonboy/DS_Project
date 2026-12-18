# CSV Data Analysis Workbench

<p align="center">

**An Interactive Data Science Application for Data Cleaning, Exploration, Association Rule Mining, and Predictive Modeling.**

[![Live Demo](https://img.shields.io/badge/Live%20Demo-Launch%20App-blue?style=for-the-badge)](https://tayam.shinyapps.io/ds-project/)

</p>

---

## Overview

The **CSV Data Analysis Workbench** is an interactive web application developed using R and Shiny. It provides an integrated environment for exploring datasets, performing data preprocessing, visualizing patterns, discovering associations, and building predictive models.

The application demonstrates a complete data analysis workflow, taking raw data through cleaning and exploration to machine learning and downloadable results.

The project uses a House Price dataset to demonstrate how data science techniques can uncover meaningful patterns and relationships between property characteristics and their prices.

## Live Application

**Try the application here:**

https://tayam.shinyapps.io/ds-project/

No local installation is required to explore the deployed application.

---

## Features

### 1. Data Exploration
- Preview the uploaded dataset.
- Examine dataset structure and summary statistics.
- Inspect missing values across columns.
- Understand the dataset before preprocessing.

### 2. Data Cleaning & Preprocessing
- Remove duplicate records.
- Detect and remove outliers using the Interquartile Range (IQR) method.
- Handle missing values using configurable options.
- Generate a cleaning report.
- Preview the cleaned dataset.

### 3. Data Visualization
- Explore the dataset through graphical visualizations.
- Identify distributions, trends, and relationships between variables.
- Gain insights into the underlying data.

### 4. Association Rule Mining (Apriori)

Discover relationships between property characteristics using the Apriori algorithm and the `arules` package.

Key capabilities:
- Discretize numerical variables into categories.
- Configure minimum support and confidence thresholds.
- Generate frequent itemsets and association rules.
- Filter positive associations using Lift > 1.
- Explore relationships between property attributes and price categories.

### 5. Decision Tree Modeling

Apply Decision Tree classification to identify patterns that explain different house price categories.

The model aims to:
- Explore relationships between property features and price categories.
- Generate interpretable decision rules.
- Understand which attributes contribute to classification decisions.

### 6. Export Results
Download analysis results for further investigation or reporting.

Available exports:
- `HousePriceCleaned.csv` — The cleaned dataset.
- `AprioriRules.csv` — The generated association rules.

---

## Technology Stack

| Technology | Purpose |
|---|---|
| R | Data analysis and processing |
| Shiny | Interactive web application |
| arules | Association rule mining |
| Data Visualization | Exploring and interpreting data |
| Decision Trees | Classification and predictive modeling |
| CSV | Dataset input and result export |

---

## Application Workflow

The application follows a structured data science pipeline:

```text
       Raw Dataset
            |
            v
     Data Exploration
            |
            v
     Data Preprocessing
            |
            v
      Data Cleaning
            |
            v
   Exploratory Visualization
            |
       +----+----+
       |         |
       v         v
    Apriori   Decision Tree
       |         |
       v         v
 Association  Classification
    Rules        Rules
       |         |
       +----+----+
            |
            v
      Export Results
```

---

## Dataset

The project uses a House Price dataset containing property-related attributes and corresponding price information.

The dataset is used to demonstrate:
- Data preprocessing and quality assessment.
- Numerical data discretization.
- Association discovery between property attributes.
- Classification of properties into price categories.

---

## Getting Started

### Prerequisites

To run the project locally, you need:

- [R](https://cran.r-project.org/)
- [RStudio](https://posit.co/download/rstudio-desktop/)
- Required R packages used by the application.

### Installation

1. Clone the repository:

```bash
git clone https://github.com/YOUR_USERNAME/YOUR_REPOSITORY.git
```

2. Navigate to the project directory:

```bash
cd YOUR_REPOSITORY
```

3. Open the project in RStudio.

4. Install the required packages if they are not already installed.

5. Run the Shiny application:

```r
shiny::runApp()
```

---

## Project Objectives

This project aims to demonstrate the practical application of data science concepts through an interactive environment.

Its main objectives are:

- Understand and implement data preprocessing techniques.
- Explore datasets using statistical summaries and visualizations.
- Apply association rule mining to discover meaningful relationships.
- Use Decision Trees for interpretable classification.
- Build an interactive application that makes data analysis more accessible.
- Export processed data and analytical results for further use.

---

## Future Improvements

Potential extensions include:

- Support for uploading custom CSV datasets.
- Additional machine learning algorithms.
- More advanced visualization options.
- Improved model evaluation and performance metrics.
- Interactive filtering and comparison of discovered patterns.

---

## Authors

Developed as an academic Data Science project.

---

## License

This project is available for educational and learning purposes.
