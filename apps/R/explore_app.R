# G25 Explore App - PCA + kNN

library(shiny)
library(bslib)
library(plotly)

# CSS injected INSIDE the shinylive iframe: tooltips + fill height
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

  /* Fill the iframe height — page_fillable + layout_sidebar + content div */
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
    danger = "#e46876",
    base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "Roboto", "sans-serif"),
    code_font = font_collection("SF Mono", "Fira Code", "JetBrains Mono", "Menlo", "Consolas", "monospace")
  ),

  tooltip_css,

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
                "Target Samples (required for kNN)",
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
        selectInput("knn_target", "Target Sample (required)", choices = NULL,
                    selectize = FALSE),
        sliderInput("knn_k", "Number of neighbors", min = 5, max = 50, value = 15)
      ),

      hr(),
      fluidRow(
        column(6, actionButton("run_btn", "Run",
                               icon = icon("play"),
                               class = "btn-primary w-100")),
        column(6, actionButton("refresh_btn", "Refresh",
                               icon = icon("refresh"),
                               class = "btn-secondary w-100"))
      ),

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
      uiOutput("knn_target_msg"),
      uiOutput("placeholder"),

      # PCA outputs — always in DOM, render functions control visibility via req()
      conditionalPanel(
        condition = "input.analysis_type == 'pca'",
        h4("Principal Component Analysis"),
        plotlyOutput("pca_plot", height = "1000px"),
        hr(),
        h5("Variance Explained"),
        plotlyOutput("variance_plot", height = "400px")
      ),

      # kNN outputs — always in DOM
      conditionalPanel(
        condition = "input.analysis_type == 'knn'",
        h4("k-Nearest Neighbors"),
        plotlyOutput("knn_plot", height = "800px"),
        hr(),
        h5("Distance Table"),
        tableOutput("knn_table")
      )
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
      valid <- g25_validate(df, min_samples = 1)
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

  # Populate kNN target dropdown when target data is loaded
  observe({
    if (!is.null(target_data())) {
      choices <- target_data()$sample
      updateSelectInput(session, "knn_target", choices = choices)
    } else {
      updateSelectInput(session, "knn_target", choices = NULL)
    }
  })

  # Also populate when switching to kNN (fallback for hidden panel timing)
  observeEvent(input$analysis_type, {
    if (input$analysis_type == "knn" && !is.null(target_data())) {
      choices <- target_data()$sample
      updateSelectInput(session, "knn_target", choices = choices)
    }
  })

  # Track whether analysis has been run
  has_run <- reactiveVal(FALSE)
  # Single trigger: both Run and Refresh increment this
  run_trigger <- reactiveVal(0)

  observeEvent(input$run_btn, {
    has_run(TRUE)
    run_trigger(run_trigger() + 1)
  })

  observeEvent(input$refresh_btn, {
    has_run(TRUE)
    run_trigger(run_trigger() + 1)
  })

  # Show message when switching to kNN without target file
  output$knn_target_msg <- renderUI({
    if (input$analysis_type != "knn") return(NULL)
    if (!is.null(target_data())) return(NULL)
    div(class = "alert alert-warning",
        icon("exclamation-triangle"),
        " kNN requires a target samples file. Please upload one above.")
  })

  # Placeholder message — shown when data loaded but Run not clicked
  output$placeholder <- renderUI({
    if (is.null(ref_data())) return(NULL)
    if (has_run()) return(NULL)
    div(class = "alert alert-secondary",
        icon("play-circle"),
        " Click 'Run' to generate results.")
  })

  # PCA analysis — computed in observeEvent, stored in reactiveVal.
  # Reading pca_result_val() NEVER triggers computation (unlike eventReactive).
  pca_result_val <- reactiveVal(NULL)
  pca_target_val <- reactiveVal(NULL)

  observeEvent(run_trigger(), {
    if (input$analysis_type != "pca") return()
    if (is.null(ref_data())) return()
    mat <- g25_to_matrix(ref_data())
    result <- tryCatch({
      prcomp(mat, center = TRUE, scale. = TRUE)
    }, error = function(e) {
      showNotification(paste("PCA error:", e$message), type = "error")
      NULL
    })
    pca_result_val(result)

    # Project target samples onto the PCA space
    if (!is.null(result) && !is.null(target_data())) {
      target_mat <- g25_to_matrix(target_data())
      # predict.prcomp handles centering/scaling using the reference parameters
      target_proj <- tryCatch({
        predict(result, newdata = target_mat)
      }, error = function(e) {
        showNotification(paste("Target projection error:", e$message), type = "warning")
        NULL
      })
      pca_target_val(target_proj)
    } else {
      pca_target_val(NULL)
    }
  })

  # kNN analysis — computed in observeEvent, stored in reactiveVal
  knn_result_val <- reactiveVal(NULL)

  observeEvent(run_trigger(), {
    if (input$analysis_type != "knn") return()
    if (is.null(ref_data())) return()
    if (is.null(target_data())) return()
    if (is.null(input$knn_target) || input$knn_target == "") return()

    ref_mat <- g25_to_matrix(ref_data())
    target_mat <- g25_to_matrix(target_data())

    result <- tryCatch({
      combined <- rbind(ref_mat, target_mat)
      # Always compute max neighbors (50) so slider changes take effect
      # without needing to re-run
      max_k <- min(51, nrow(combined) - 1)
      nn <- g25_knn(combined, k = max_k)

      n_ref <- nrow(ref_mat)
      target_indices <- (n_ref + 1):nrow(combined)

      results <- data.frame()
      for (i in seq_along(target_indices)) {
        idx <- target_indices[i]
        neighbors <- nn$id[idx, ]
        distances <- nn$dist[idx, ]

        keep <- distances > 0
        neighbors <- neighbors[keep]
        distances <- distances[keep]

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
    knn_result_val(result)
  })

  # PCA plot
  output$pca_plot <- renderPlotly({
    run_trigger()  # Dependency: re-render when Run/Refresh clicked
    validate(
      need(has_run(), "Click 'Run' to generate results."),
      need(input$analysis_type == "pca", "Select PCA analysis type."),
      need(!is.null(ref_data()), "Please upload a reference dataset.")
    )
    result <- pca_result_val()
    validate(need(!is.null(result), "PCA has not been run yet, or computation failed."))
    g25_plot_pca(
      result,
      ref_data(),
      target_coords = pca_target_val(),
      target_df = target_data(),
      pc_x = input$pc_x,
      pc_y = input$pc_y,
      theme_name = input$theme,
      show_labels = input$show_labels
    )
  })

  # Variance explained plot — fixed PC ordering
  output$variance_plot <- renderPlotly({
    run_trigger()  # Dependency: re-render when Run/Refresh clicked
    validate(
      need(has_run(), "Click 'Run' to generate results."),
      need(input$analysis_type == "pca", "Select PCA analysis type.")
    )
    result <- pca_result_val()
    validate(need(!is.null(result), "PCA has not been run yet."))
    th <- g25_get_theme(input$theme)

    var_exp <- summary(result)$importance[2, 1:10] * 100
    pc_labels <- paste0("PC", 1:10)

    plot_ly(
      x = pc_labels,
      y = var_exp,
      type = "bar",
      marker = list(color = th$colors[5]),
      hovertemplate = paste0("<b>%{x}</b><br>Variance: %{y:.2f}%<extra></extra>")
    ) %>%
      layout(
        xaxis = list(
          title = list(text = "Principal Component", font = list(color = th$fg)),
          tickfont = list(color = th$fg),
          categoryorder = "array",
          categoryarray = pc_labels
        ),
        yaxis = list(
          title = list(text = "Variance Explained (%)", font = list(color = th$fg)),
          tickfont = list(color = th$fg),
          gridcolor = th$bg_alt
        ),
        paper_bgcolor = th$bg,
        plot_bgcolor = th$bg,
        font = list(color = th$fg),
        margin = list(l = 60, r = 30, t = 30, b = 50),
        hoverlabel = list(
          bgcolor = th$bg,
          bordercolor = th$colors[5],
          font = list(color = th$fg, size = 13, family = "monospace")
        )
      )
  })

  # kNN plot
  output$knn_plot <- renderPlotly({
    run_trigger()  # Dependency: re-render when Run/Refresh clicked
    validate(
      need(has_run(), "Click 'Run' to generate results."),
      need(input$analysis_type == "knn", "Select kNN analysis type."),
      need(!is.null(target_data()), "kNN requires a target samples file. Please upload one."),
      need(!is.null(input$knn_target) && input$knn_target != "", "Please select a target sample.")
    )
    result <- knn_result_val()
    validate(need(!is.null(result), "kNN has not been run yet, or computation failed."))
    g25_plot_knn(
      result,
      input$knn_target,
      theme_name = input$theme,
      top_n = input$knn_k
    )
  })

  # kNN table
  output$knn_table <- renderTable({
    run_trigger()  # Dependency: re-render when Run/Refresh clicked
    validate(
      need(has_run(), "Click 'Run' to generate results."),
      need(input$analysis_type == "knn", "Select kNN analysis type."),
      need(!is.null(target_data()), "kNN requires a target samples file."),
      need(!is.null(input$knn_target) && input$knn_target != "", "Please select a target sample.")
    )
    result <- knn_result_val()
    validate(need(!is.null(result), "kNN has not been run yet."))

    df <- result[result$target == input$knn_target, ]
    df <- df[order(df$distance), ]
    df$distance <- round(df$distance, 4)
    head(df, input$knn_k)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui, server)
