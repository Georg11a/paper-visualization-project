# Interactive Paper Visualization with Shiny

This project provides an interactive visualization of academic papers using t-SNE dimensionality reduction and k-means clustering.

## Features
- Interactive scatter plot of papers based on semantic similarity
- Dynamic clustering with adjustable number of clusters
- Filtering by year and publisher
- Click on dots to view full paper details
- Hover to see paper titles

## Requirements
- R (version 4.0+)
- Required R packages:
  - shiny
  - plotly
  - dplyr
  - tidyr
  - tm
  - Rtsne
  - ggplot2

## Installation

Install required packages:
```R
install.packages(c("shiny", "plotly", "dplyr", "tidyr", "tm", "Rtsne", "ggplot2"))
```

## Usage

1. Place your CSV file (`unique.csv`) in the same directory as the R script
2. Update the file path in the script if needed
3. Run the Shiny app:
```R
source("Final_project_Georgia.R")
```

## Data Format

The CSV file should contain the following columns:
- `title`: Paper title
- `abstract`: Paper abstract
- `authors`: Author names
- `year`: Publication year
- `publisher`: Publisher/database name
- `venue`: Publication venue
- `link`: URL to the paper

## License
MIT License









