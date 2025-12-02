# Interactive Paper Visualization with Cluster Groups
library(shiny)
library(plotly)
library(dplyr)
library(tidyr)
library(tm)
library(Rtsne)
library(ggplot2)

data <- read.csv("~/Desktop/unique.csv", stringsAsFactors = FALSE)

data$year <- as.numeric(gsub("[^0-9]", "", data$year))
data <- data %>% filter(!is.na(year) & year >= 2016 & year <= 2025)

# Create text features for clustering
data$combined_text <- paste(data$title, data$abstract, sep = " ")

# Text preprocessing function
preprocess_text <- function(text) {
  if(is.na(text) || text == "") return("")
  text <- tolower(text)
  text <- gsub("[^a-z0-9\\s]", " ", text)
  text <- gsub("\\s+", " ", text)
  return(trimws(text))
}

data$processed_text <- sapply(data$combined_text, preprocess_text)
data <- data %>% filter(processed_text != "")

print(paste("Processing", nrow(data), "papers for visualization..."))

# Create document-term matrix for semantic similarity
corpus <- Corpus(VectorSource(data$processed_text))
dtm <- DocumentTermMatrix(corpus, control = list(
  weighting = weightTfIdf,
  removePunctuation = TRUE,
  removeNumbers = FALSE,
  stopwords = TRUE,
  minWordLength = 3
))

dtm_matrix <- as.matrix(dtm)
col_vars <- apply(dtm_matrix, 2, var)
dtm_matrix <- dtm_matrix[, col_vars > 0]

print("Running t-SNE dimensionality reduction...")

# t-SNE
set.seed(42)
perplexity_val <- min(30, floor((nrow(dtm_matrix) - 1) / 3))
tsne_result <- Rtsne(dtm_matrix, dims = 2, perplexity = perplexity_val, 
                     max_iter = 500, check_duplicates = FALSE)

data$tsne_x <- tsne_result$Y[, 1]
data$tsne_y <- tsne_result$Y[, 2]

# Add unique ID for click tracking
data$paper_id <- 1:nrow(data)

print("Starting Shiny app...")

# Shiny UI
ui <- fluidPage(
  titlePanel("Interactive Paper Visualization with Cluster Groups"),
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Filters"),
      sliderInput("year_range",
                  "Year Range:",
                  min = 2016,
                  max = 2025,
                  value = c(2016, 2025),
                  step = 1,
                  sep = ""),
      
      selectInput("publisher_filter",
                  "Publisher/Database:",
                  choices = c("All", sort(unique(data$publisher))),
                  selected = "All"),
      
      hr(),
      h4("Clustering Settings"),
      sliderInput("n_clusters",
                  "Number of Clusters:",
                  min = 2,
                  max = 10,
                  value = 5,
                  step = 1),
      
      checkboxGroupInput("show_clusters",
                         "Show Clusters:",
                         choices = 1:5,
                         selected = 1:5),
      
      hr(),
      h4("Statistics"),
      textOutput("paper_count"),
      
      hr(),
      h4("About Clusters"),
      p("Each cluster represents papers with similar topics based on titles and abstracts."),
      p("Different colors represent different semantic groups."),
      p(""),
      p("💡 Hover over dots to see titles"),
      p("💡 Click on dots for full details")
    ),
    
    mainPanel(
      width = 9,
      plotlyOutput("scatterplot", height = "700px"),
      hr(),
      h4("Selected Paper Details"),
      verbatimTextOutput("paper_info")
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive clustering based on number selected
  clustered_data <- reactive({
    n <- input$n_clusters
    set.seed(42)
    clusters <- kmeans(tsne_result$Y, centers = n, nstart = 50, iter.max = 100)
    temp_data <- data
    temp_data$cluster <- as.factor(clusters$cluster)
    
    # Update checkbox choices
    updateCheckboxGroupInput(session, "show_clusters",
                             choices = 1:n,
                             selected = 1:n)
    
    return(temp_data)
  })
  
  # Filtered data
  filtered_data <- reactive({
    df <- clustered_data() %>%
      filter(year >= input$year_range[1] & year <= input$year_range[2])
    
    if (input$publisher_filter != "All") {
      df <- df %>% filter(publisher == input$publisher_filter)
    }
    
    # Filter by selected clusters
    if (length(input$show_clusters) > 0) {
      df <- df %>% filter(cluster %in% input$show_clusters)
    }
    
    return(df)
  })
  
  # Create scatter plot
  output$scatterplot <- renderPlotly({
    df <- filtered_data()
    
    # Create hover text
    df$hover_text <- paste0(
      "<b>", df$title, "</b><br>",
      "Cluster: ", df$cluster, "<br>",
      "Year: ", df$year, "<br>",
      "Publisher: ", df$publisher
    )
    
    # Cluster colors - vibrant and diverse (warm + cool colors)
    cluster_colors <- c(
      "#FF6B6B",  # Bright Red
      "#4ECDC4",  # Turquoise
      "#FFD93D",  # Yellow
      "#6C5CE7",  # Purple
      "#A8E6CF",  # Mint Green
      "#FF8B94",  # Pink
      "#FFA07A",  # Light Salmon/Orange
      "#95E1D3",  # Aqua
      "#C7CEEA",  # Lavender
      "#FDCB82"   # Peach
    )
    
    # Create plot
    p <- plot_ly()
    
    # Add background regions for each cluster (20% transparency, no borders)
    for(clust in unique(df$cluster)) {
      cluster_data <- df %>% filter(cluster == clust)
      if(nrow(cluster_data) >= 3) {
        # Get convex hull
        hull_idx <- chull(cluster_data$tsne_x, cluster_data$tsne_y)
        hull_points <- cluster_data[hull_idx, ]
        
        # Add filled region with 10% opacity
        p <- p %>% add_trace(
          x = c(hull_points$tsne_x, hull_points$tsne_x[1]),
          y = c(hull_points$tsne_y, hull_points$tsne_y[1]),
          type = 'scatter',
          mode = 'lines',
          fill = 'toself',
          fillcolor = paste0(cluster_colors[as.numeric(clust)], "1A"),  # 1A = 10% in hex
          line = list(width = 0, color = 'rgba(0,0,0,0)'),  # No border
          showlegend = FALSE,
          hoverinfo = 'skip'
        )
      }
    }
    
    # Add dots on top with cluster coloring
    p <- p %>% add_trace(
      data = df,
      x = ~tsne_x, 
      y = ~tsne_y,
      type = 'scatter',
      mode = 'markers',
      color = ~cluster,
      colors = cluster_colors,
      marker = list(
        size = 9,
        opacity = 0.8
      ),
      text = ~hover_text,
      hoverinfo = 'text',
      customdata = ~paper_id,
      source = "scatter"
    )
    
    p <- p %>% layout(
      title = "Papers Visualized by Semantic Similarity (t-SNE) - Grouped by Clusters",
      xaxis = list(title = "t-SNE Dimension 1", zeroline = FALSE, showgrid = TRUE),
      yaxis = list(title = "t-SNE Dimension 2", zeroline = FALSE, showgrid = TRUE),
      hovermode = 'closest',
      showlegend = TRUE,
      legend = list(
        title = list(text = "Clusters"),
        orientation = "v",
        x = 1.02,
        y = 1
      )
    ) %>%
      event_register('plotly_click')
    
    p
  })
  
  # Display paper count
  output$paper_count <- renderText({
    paste("Showing", nrow(filtered_data()), "papers")
  })
  
  # Display selected paper information
  output$paper_info <- renderPrint({
    click_data <- event_data("plotly_click", source = "scatter")
    
    if (is.null(click_data)) {
      cat("Click on a dot to see paper details")
    } else {
      df <- clustered_data()
      
      # Get the paper ID from customdata
      if (!is.null(click_data$customdata)) {
        paper_id <- click_data$customdata
        paper <- df[df$paper_id == paper_id, ]
        
        if (nrow(paper) > 0) {
          paper <- paper[1, ]
          cat("========================================\n")
          cat("PAPER DETAILS\n")
          cat("========================================\n\n")
          cat("Title:\n", paper$title, "\n\n")
          cat("Authors:\n", paper$authors, "\n\n")
          cat("Year:", paper$year, "\n\n")
          cat("Publisher:", paper$publisher, "\n\n")
          cat("Venue:\n", paper$venue, "\n\n")
          cat("Cluster Group:", as.character(paper$cluster), "\n\n")
          cat("Abstract:\n", substr(paper$abstract, 1, 500), "...\n\n")
          if(!is.na(paper$link) && paper$link != "") {
            cat("Link:", paper$link, "\n")
          }
          cat("\n========================================\n")
        } else {
          cat("Paper not found. Please try clicking again.")
        }
      } else {
        cat("Click event not captured properly. Please try clicking again.")
      }
    }
  })
}

# Run the app
shinyApp(ui = ui, server = server)