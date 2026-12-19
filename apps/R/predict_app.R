# G25 Predict App - Ancestry Classification (LDA + kNN)
# Note: XGBoost cannot run in WebAssembly. Using LDA + kNN instead.
# Using LDA (MASS package) and kNN classification instead.

library(shiny)
library(bslib)
library(plotly)

# CSS injected INSIDE the shinylive iframe to fix plotly tooltips
tooltip_css <- tags$style(HTML("
  .js-plotly-plot .plotly .hoverlayer .hovertext rect,
  .plotly .hoverlayer .hovertext rect,
  .hoverlayer .hovertext rect {
    fill: #1f1f28 !important;
    stroke: #7e9cd8 !important;
    stroke-width: 1px !important;
  }
  .js-plotly-plot .plotly .hoverlayer .hovertext text,
  .plotly .hoverlayer .hovertext text,
  .hoverlayer .hovertext text {
    fill: #dcd7ba !important;
  }
  .js-plotly-plot .plotly .hoverlayer .hovertext path,
  .plotly .hoverlayer .hovertext path,
  .hoverlayer .hovertext path {
    fill: #1f1f28 !important;
    stroke: #7e9cd8 !important;
  }

  /* Fill the iframe height */
  html, body {
    height: 100% !important;
    margin: 0 !important;
    padding: 0 !important;
  }
  body > div {
    height: 100% !important;
  }
  .bslib-page-fill,
  .page-fill,
  .bslib-sidebar-layout,
  .sidebar-layout {
    height: 100% !important;
    min-height: 100% !important;
  }
  .bslib-sidebar-layout > .main,
  .bslib-sidebar-layout > .content,
  .sidebar-layout > .main {
    height: 100% !important;
    overflow-y: auto !important;
  }
  div.p-3 {
    min-height: 100% !important;
    box-sizing: border-box !important;
  }
"))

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
    danger = "#e46876"
  ),

  tooltip_css,

  layout_sidebar(
    sidebar = sidebar(
      title = "Settings",
      width = 320,

      h5("Data Upload"),
      fileInput("train_file",
                "Training Data (labeled)",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload labeled reference G25 file"),
      fileInput("target_file",
                "Target Samples (to predict)",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload your G25 file"),

      hr(),
      h5("Label Extraction"),
      selectInput("label_pattern", "Extract labels from sample names:",
                  choices = c("Text before colon (Russian:Sample1)" = "colon",
                              "Text before underscore (Russian_Sample1)" = "underscore",
                              "First word (Russian Sample1)" = "word"),
                  selected = "colon",
                  selectize = FALSE),

      hr(),
      h5("Classification Method"),
      radioButtons("method", "Method",
                   choices = c("LDA (Linear Discriminant Analysis)" = "lda",
                               "kNN (k-Nearest Neighbors)" = "knn"),
                   selected = "lda"),

      conditionalPanel(
        condition = "input.method == 'knn'",
        sliderInput("knn_k", "Number of Neighbors (k)",
                    min = 1, max = 50, value = 15)
      ),

      hr(),
      actionButton("train_btn", "Train & Predict",
                   class = "btn-primary w-100",
                   icon = icon("play")),

      hr(),
      h5("Appearance"),
      selectInput("theme", "Color Theme",
                  choices = c("Kanagawa" = "kanagawa",
                              "Nord" = "nord",
                              "One Dark" = "one",
                              "Atom One" = "atom",
                              "Material" = "material"),
                  selected = "kanagawa",
                  selectize = FALSE)
    ),

    div(
      class = "p-3",
      uiOutput("status"),
      uiOutput("placeholder"),

      h4("Prediction Results"),
      selectInput("selected_sample", "Select Sample to Visualize",
                  choices = NULL, selectize = FALSE),
      plotlyOutput("prediction_plot", height = "800px"),
      hr(),
      h4("All Predictions"),
      downloadButton("download_csv", "Download CSV"),
      tableOutput("prediction_table")
    )
  )
)

server <- function(input, output, session) {

  train_data <- reactive({
    req(input$train_file)
    tryCatch({
      df <- g25_parse_file(input$train_file$datapath)
      valid <- g25_validate(df)
      if (!valid$valid) {
        showNotification(valid$message, type = "error")
        return(NULL)
      }

      # Extract labels
      if (input$label_pattern == "colon") {
        df$label <- sub(":.*$", "", df$sample)
      } else if (input$label_pattern == "underscore") {
        df$label <- sub("_.*$", "", df$sample)
      } else {
        df$label <- sub(" .*$", "", df$sample)
      }

      df <- df[nzchar(df$label), ]

      if (nrow(df) < 10) {
        showNotification("Need at least 10 labeled training samples", type = "error")
        return(NULL)
      }

      # Filter out classes with fewer than 2 samples (LDA requirement).
      # Show a warning instead of rejecting the entire dataset.
      class_counts <- table(df$label)
      small_classes <- names(class_counts)[class_counts < 2]
      if (length(small_classes) > 0) {
        showNotification(
          paste("Dropping classes with <2 samples:", paste(small_classes, collapse = ", ")),
          type = "warning"
        )
        df <- df[df$label %in% names(class_counts)[class_counts >= 2], ]
      }

      if (nrow(df) < 10) {
        showNotification("Fewer than 10 samples remain after filtering", type = "error")
        return(NULL)
      }

      df
    }, error = function(e) {
      showNotification(paste("Error parsing training file:", e$message), type = "error")
      NULL
    })
  })

  target_data <- reactive({
    req(input$target_file)
    tryCatch({
      df <- g25_parse_file(input$target_file$datapath)
      valid <- g25_validate(df, min_samples = 1)
      if (!valid$valid) {
        showNotification(valid$message, type = "error")
        return(NULL)
      }
      df
    }, error = function(e) {
      showNotification(paste("Error parsing target file:", e$message), type = "error")
      NULL
    })
  })

  output$status <- renderUI({
    if (is.null(train_data()) || is.null(target_data())) {
      div(class = "alert alert-info",
          icon("info-circle"),
          " Please upload both training and target datasets.")
    } else {
      n_train <- nrow(train_data())
      n_target <- nrow(target_data())
      n_classes <- length(unique(train_data()$label))
      div(class = "alert alert-success",
          icon("check-circle"),
          sprintf(" Training: %d samples, %d classes | Target: %d samples",
                  n_train, n_classes, n_target))
    }
  })

  has_run <- reactiveVal(FALSE)
  run_trigger <- reactiveVal(0)

  observeEvent(input$train_btn, {
    has_run(TRUE)
    run_trigger(run_trigger() + 1)
  })

  output$placeholder <- renderUI({
    if (is.null(train_data()) || is.null(target_data())) return(NULL)
    if (has_run()) return(NULL)
    div(class = "alert alert-secondary",
        icon("play-circle"),
        " Click 'Train & Predict' to begin.")
  })

  # Model result — computed in observeEvent, stored in reactiveVal
  model_result_val <- reactiveVal(NULL)

  observeEvent(run_trigger(), {
    if (is.null(train_data()) || is.null(target_data())) return()

    method_name <- if (input$method == "lda") "LDA" else "kNN"
    withProgress(message = paste("Training", method_name, "model..."), value = 0, {
      result <- tryCatch({
        train_df <- train_data()
        target_df <- target_data()

        incProgress(0.2, detail = "Preparing data...")

        X_train <- g25_to_matrix(train_df)
        X_target <- g25_to_matrix(target_df)
        labels <- train_df$label
        classes <- sort(unique(labels))
        n_classes <- length(classes)

        if (input$method == "lda") {
          # ============================================================
          # LDA (Linear Discriminant Analysis) via MASS
          # ============================================================
          incProgress(0.4, detail = "Fitting LDA model...")

          model <- MASS::lda(x = X_train, grouping = labels)

          incProgress(0.7, detail = "Making predictions...")

          pred <- predict(model, newdata = X_target)
          pred_matrix <- pred$posterior
          colnames(pred_matrix) <- model$lev
          rownames(pred_matrix) <- target_df$sample

        } else {
          # ============================================================
          # kNN Classification
          # For each target, find k nearest training neighbors.
          # Probability = fraction of neighbors in each class.
          # ============================================================
          incProgress(0.4, detail = "Computing nearest neighbors...")

          k <- min(input$knn_k, nrow(X_train))
          combined <- rbind(X_train, X_target)
          nn <- g25_knn(combined, k = min(k + 1, nrow(combined) - 1))

          n_train <- nrow(X_train)
          n_target <- nrow(X_target)
          pred_matrix <- matrix(0, nrow = n_target, ncol = n_classes)
          colnames(pred_matrix) <- classes
          rownames(pred_matrix) <- target_df$sample

          incProgress(0.7, detail = "Computing class probabilities...")

          for (i in seq_len(n_target)) {
            idx <- n_train + i
            neighbor_ids <- nn$id[idx, ]
            neighbor_dists <- nn$dist[idx, ]

            # Keep only training set neighbors (index <= n_train), exclude self
            keep <- neighbor_ids <= n_train & neighbor_dists > 0
            neighbor_ids <- neighbor_ids[keep]
            neighbor_dists <- neighbor_dists[keep]

            if (length(neighbor_ids) == 0) next

            # Take top k
            top_k <- min(k, length(neighbor_ids))
            neighbor_ids <- neighbor_ids[seq_len(top_k)]
            neighbor_dists <- neighbor_dists[seq_len(top_k)]

            # Weight by inverse distance
            weights <- 1 / (neighbor_dists + 1e-10)
            neighbor_labels <- labels[neighbor_ids]

            for (j in seq_along(classes)) {
              cls <- classes[j]
              pred_matrix[i, j] <- sum(weights[neighbor_labels == cls]) / sum(weights)
            }
          }
        }

        incProgress(0.9, detail = "Formatting results...")

        # Convert matrix to long-format data frame
        predictions <- data.frame()
        for (i in seq_len(nrow(pred_matrix))) {
          for (j in seq_len(ncol(pred_matrix))) {
            predictions <- rbind(predictions, data.frame(
              sample = rownames(pred_matrix)[i],
              class = colnames(pred_matrix)[j],
              probability = pred_matrix[i, j],
              stringsAsFactors = FALSE
            ))
          }
        }

        incProgress(1.0, detail = "Done!")

        list(
          predictions = predictions,
          classes = classes,
          method = input$method
        )
      }, error = function(e) {
        showNotification(paste("Training error:", e$message), type = "error")
        NULL
      })
      model_result_val(result)
    })
  })

  # Update sample selector when model results are available
  observe({
    result <- model_result_val()
    if (!is.null(result)) {
      samples <- unique(result$predictions$sample)
      updateSelectInput(session, "selected_sample", choices = samples)
    }
  })

  output$prediction_plot <- renderPlotly({
    run_trigger()
    validate(
      need(has_run(), "Click 'Train & Predict' to begin."),
      need(!is.null(train_data()), "Please upload training data."),
      need(!is.null(target_data()), "Please upload target samples."),
      need(!is.null(input$selected_sample) && input$selected_sample != "",
           "Please select a sample to visualize.")
    )
    result <- model_result_val()
    validate(need(!is.null(result), "Model has not been trained yet, or training failed."))

    g25_plot_predictions(
      result$predictions,
      input$selected_sample,
      theme_name = input$theme,
      top_n = 10
    )
  })

  output$prediction_table <- renderTable({
    run_trigger()
    validate(
      need(has_run(), "Click 'Train & Predict' to begin."),
      need(!is.null(train_data()), "Please upload training data."),
      need(!is.null(target_data()), "Please upload target samples.")
    )
    result <- model_result_val()
    validate(need(!is.null(result), "Model has not been trained yet."))

    preds <- result$predictions

    # Get top prediction for each sample
    samples <- unique(preds$sample)
    df <- data.frame()
    for (s in samples) {
      s_preds <- preds[preds$sample == s, ]
      best <- s_preds[which.max(s_preds$probability), ]
      df <- rbind(df, data.frame(
        Sample = s,
        `Predicted Class` = best$class,
        Probability = sprintf("%.1f%%", best$probability * 100),
        stringsAsFactors = FALSE,
        check.names = FALSE
      ))
    }
    df
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("g25_predictions_", Sys.Date(), ".csv")
    },
    content = function(file) {
      result <- model_result_val()
      req(result)
      write.csv(result$predictions, file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)
