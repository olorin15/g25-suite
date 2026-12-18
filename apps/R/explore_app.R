# G25 Explore App - PCA + kNN
# This file is included via ## file: app.R in explore.qmd

library(shiny)
library(bslib)
library(plotly)

ui <- page_fillable(
  theme = bs_theme(
    version = 5,
    bg = "#1f1f28",
    fg = "#dcd7ba",
    primary = "#7e9cd8",
    secondary = "#957fb8",
    success = "#98bb6c",
    info = "#7fb4ca",
    warning = "#e6c384",
    danger = "#e46876",
    base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto", "sans-serif"),
    code_font = font_collection("SF Mono", "Fira Code", "JetBrains Mono", "Menlo", "Consolas", "monospace")
  ),
  
  layout_sidebar(
    sidebar = sidebar(
      title = "Settings",
      width = 300,
      
      h5("Data Upload"),
      fileInput("ref_file", 
                "Reference Dataset",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload reference G25 file"),
      fileInput("target_file", 
                "Target Samples (optional)",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload your G25 file"),
      
      hr(),
      h5("Analysis"),
      radioButtons("analysis_type", 
                   "Analysis Type",
                   choices = c("PCA" = "pca", "kNN" = "knn"),
                   selected = "pca"),
      
      conditionalPanel(
        condition = "input.analysis_type == 'pca'",
        sliderInput("pc_x", "X-axis PC", min = 1, max = 10, value = 1),
        sliderInput("pc_y", "Y-axis PC", min = 1, max = 10, value = 2),
        checkboxInput("show_labels", "Show sample labels", value = FALSE)
      ),
      
      conditionalPanel(
        condition = "input.analysis_type == 'knn'",
        selectInput("knn_target", "Target Sample", choices = NULL),
        sliderInput("knn_k", "Number of neighbors", min = 5, max = 50, value = 15)
      ),
      
      hr(),
      h5("Appearance"),
      selectInput("theme", "Color Theme",
                  choices = c("Kanagawa" = "kanagawa",
                              "Nord" = "nord",
                              "One Dark" = "one",
                              "Atom One" = "atom",
                              "Material" = "material"),
                  selected = "kanagawa")
    ),
    
    div(
      class = "p-3",
      uiOutput("status"),
      uiOutput("main_output")
    )
  )
)

server <- function(input, output, session) {
  
  # Reactive: parsed reference data
  ref_data <- reactive({
    req(input$ref_file)
    tryCatch({
      df <- g25_parse_file(input$ref_file$datapath)
      valid <- g25_validate(df)
      if (!valid$valid) {
        showNotification(valid$message, type = "error")
        return(NULL)
      }
      df
    }, error = function(e) {
      showNotification(paste("Error parsing file:", e$message), type = "error")
      NULL
    })
  })
  
  # Reactive: parsed target data
  target_data <- reactive({
    req(input$target_file)
    tryCatch({
      df <- g25_parse_file(input$target_file$datapath)
      valid <- g25_validate(df)
      if (!valid$valid) {
        showNotification(valid$message, type = "error")
        return(NULL)
      }
      df
    }, error = function(e) {
      showNotification(paste("Error parsing file:", e$message), type = "error")
      NULL
    })
  })
  
  # Status message
  output$status <- renderUI({
    if (is.null(ref_data())) {
      div(class = "alert alert-info",
          icon("info-circle"), " Please upload a reference dataset to begin.")
    } else {
      n_ref <- nrow(ref_data())
      n_target <- if (!is.null(target_data())) nrow(target_data()) else 0
      div(class = "alert alert-success",
          icon("check-circle"),
          sprintf(" Loaded %d reference samples", n_ref),
          if (n_target > 0) sprintf(" and %d target samples", n_target) else "")
    }
  })
  
  # Update kNN target choices when data changes
  observe({
    req(target_data())
    choices <- target_data()$sample
    updateSelectInput(session, "knn_target", choices = choices)
  })
  
  # PCA analysis
  pca_result <- reactive({
    req(ref_data())
    req(input$analysis_type == "pca")
    mat <- g25_to_matrix(ref_data())
    tryCatch({
      prcomp(mat, center = TRUE, scale. = TRUE)
    }, error = function(e) {
      showNotification(paste("PCA error:", e$message), type = "error")
      NULL
    })
  })
  
  # kNN analysis
  knn_result <- reactive({
    req(ref_data())
    req(target_data())
    req(input$analysis_type == "knn")
    
    ref_mat <- g25_to_matrix(ref_data())
    target_mat <- g25_to_matrix(target_data())
    
    tryCatch({
      # Combine for kNN
      combined <- rbind(ref_mat, target_mat)
      nn <- dbscan::kNN(combined, k = min(input$knn_k + 1, nrow(combined) - 1))
      
      # Extract results for target samples only
      n_ref <- nrow(ref_mat)
      target_indices <- (n_ref + 1):nrow(combined)
      
      results <- data.frame()
      for (i in seq_along(target_indices)) {
        idx <- target_indices[i]
        neighbors <- nn$id[idx, ]
        distances <- nn$dist[idx, ]
        
        # Remove self (distance 0)
        keep <- distances > 0
        neighbors <- neighbors[keep]
        distances <- distances[keep]
        
        # Map indices to names
        neighbor_names <- rownames(combined)[neighbors]
        
        results <- rbind(results, data.frame(
          target = rownames(combined)[idx],
          neighbor = neighbor_names,
          distance = distances,
          stringsAsFactors = FALSE
        ))
      }
      results
    }, error = function(e) {
      showNotification(paste("kNN error:", e$message), type = "error")
      NULL
    })
  })
  
  # Main output
  output$main_output <- renderUI({
    req(ref_data())
    
    if (input$analysis_type == "pca") {
      req(pca_result())
      tagList(
        h4("Principal Component Analysis"),
        plotlyOutput("pca_plot", height = "600px"),
        hr(),
        h5("Variance Explained"),
        plotlyOutput("variance_plot", height = "300px")
      )
    } else {
      req(knn_result())
      req(input$knn_target)
      tagList(
        h4("k-Nearest Neighbors"),
        plotlyOutput("knn_plot", height = "500px"),
        hr(),
        h5("Distance Table"),
        tableOutput("knn_table")
      )
    }
  })
  
  # PCA plot
  output$pca_plot <- renderPlotly({
    req(pca_result())
    req(ref_data())
    g25_plot_pca(
      pca_result(),
      ref_data(),
      pc_x = input$pc_x,
      pc_y = input$pc_y,
      theme_name = input$theme,
      show_labels = input$show_labels
    )
  })
  
  # Variance explained plot
  output$variance_plot <- renderPlotly({
    req(pca_result())
    th <- g25_get_theme(input$theme)
    
    var_exp <- summary(pca_result())$importance[2, 1:10] * 100
    
    plot_ly(
      x = paste0("PC", 1:10),
      y = var_exp,
      type = "bar",
      marker = list(color = th$colors[5])
    ) %>%
      layout(
        xaxis = list(title = "Principal Component",
                     tickfont = list(color = th$fg),
                     titlefont = list(color = th$fg)),
        yaxis = list(title = "Variance Explained (%)",
                     tickfont = list(color = th$fg),
                     titlefont = list(color = th$fg),
                     gridcolor = th$bg_alt),
        paper_bgcolor = th$bg,
        plot_bgcolor = th$bg,
        font = list(color = th$fg),
        margin = list(l = 60, r = 30, t = 30, b = 50)
      )
  })
  
  # kNN plot
  output$knn_plot <- renderPlotly({
    req(knn_result())
    req(input$knn_target)
    g25_plot_knn(
      knn_result(),
      input$knn_target,
      theme_name = input$theme,
      top_n = input$knn_k
    )
  })
  
  # kNN table
  output$knn_table <- renderTable({
    req(knn_result())
    req(input$knn_target)
    
    df <- knn_result()[knn_result()$target == input$knn_target, ]
    df <- df[order(df$distance), ]
    df$distance <- round(df$distance, 4)
    head(df, input$knn_k)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui, server)
