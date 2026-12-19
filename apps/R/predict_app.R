# G25 Predict App - XGBoost Classification

library(shiny)
library(bslib)
library(plotly)
library(xgboost)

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
      h5("XGBoost Parameters"),
      sliderInput("nrounds", "Boosting Rounds",
                  min = 10, max = 200, value = 50),
      sliderInput("max_depth", "Tree Depth",
                  min = 2, max = 10, value = 5),
      sliderInput("eta", "Learning Rate (eta)",
                  min = 0.01, max = 0.5, value = 0.1, step = 0.01),
      sliderInput("subsample", "Subsample Ratio",
                  min = 0.3, max = 1.0, value = 0.7, step = 0.1),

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

    withProgress(message = "Training XGBoost model...", value = 0, {
      result <- tryCatch({
        train_df <- train_data()
        target_df <- target_data()

        incProgress(0.2, detail = "Preparing data...")

        X_train <- g25_to_matrix(train_df)
        labels <- train_df$label

        classes <- sort(unique(labels))
        y_train <- as.numeric(factor(labels, levels = classes)) - 1
        n_classes <- length(classes)

        dtrain <- xgb.DMatrix(data = X_train, label = y_train)

        params <- list(
          objective = "multi:softprob",
          num_class = n_classes,
          max_depth = input$max_depth,
          eta = input$eta,
          subsample = input$subsample,
          colsample_bytree = 0.7,
          eval_metric = "mlogloss"
        )

        incProgress(0.4, detail = "Training model...")

        model <- xgb.train(
          params = params,
          data = dtrain,
          nrounds = input$nrounds,
          verbose = 0
        )

        incProgress(0.7, detail = "Making predictions...")

        X_target <- g25_to_matrix(target_df)
        dtarget <- xgb.DMatrix(data = X_target)

        pred_raw <- predict(model, dtarget)

        pred_matrix <- matrix(pred_raw, ncol = n_classes, byrow = TRUE)
        colnames(pred_matrix) <- classes
        rownames(pred_matrix) <- target_df$sample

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
          model = model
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
