# G25 Cluster App - Hierarchical Clustering

library(shiny)
library(bslib)
library(plotly)
library(cluster)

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
      width = 300,

      h5("Data Upload"),
      fileInput("data_file",
                "Reference Dataset",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload reference G25 file"),
      fileInput("target_file",
                "Target Samples (optional)",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload your G25 file"),

      hr(),
      h5("Clustering Parameters"),
      selectInput("method", "Linkage Method",
                  choices = c("Ward's minimum variance" = "ward.D2",
                              "Complete linkage" = "complete",
                              "Single linkage" = "single",
                              "Average linkage (UPGMA)" = "average",
                              "McQuitty" = "mcquitty",
                              "Median" = "median",
                              "Centroid" = "centroid"),
                  selected = "ward.D2",
                  selectize = FALSE),

      selectInput("dist_method", "Distance Metric",
                  choices = c("Euclidean" = "euclidean",
                              "Manhattan" = "manhattan",
                              "Maximum" = "maximum",
                              "Canberra" = "canberra",
                              "Minkowski" = "minkowski"),
                  selected = "euclidean",
                  selectize = FALSE),

      sliderInput("n_clusters", "Highlight Clusters (k)",
                  min = 0, max = 15, value = 5,
                  ticks = FALSE),

      radioButtons("plot_mode", "Plot Orientation",
                   choices = c("Polar (circular)" = "polar",
                               "Linear (horizontal)" = "linear"),
                   selected = "polar"),

      hr(),
      actionButton("run_btn", "Run Clustering",
                   icon = icon("play"),
                   class = "btn-primary w-100"),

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

      h4("Hierarchical Clustering Dendrogram"),
      plotlyOutput("dendro_plot", height = "1000px"),

      conditionalPanel(
        condition = "input.n_clusters > 0",
        hr(),
        h4("Cluster Assignments"),
        tableOutput("cluster_table")
      )
    )
  )
)

server <- function(input, output, session) {

  dataset <- reactive({
    req(input$data_file)
    tryCatch({
      df <- g25_parse_file(input$data_file$datapath)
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
    if (is.null(dataset())) {
      div(class = "alert alert-info",
          icon("info-circle"), " Please upload a reference dataset to begin.")
    } else {
      n_ref <- nrow(dataset())
      n_target <- if (!is.null(target_data())) nrow(target_data()) else 0
      div(class = "alert alert-success",
          icon("check-circle"),
          sprintf(" Loaded %d reference samples", n_ref),
          if (n_target > 0) sprintf(" and %d target samples", n_target) else "")
    }
  })

  has_run <- reactiveVal(FALSE)
  run_trigger <- reactiveVal(0)

  observeEvent(input$run_btn, {
    has_run(TRUE)
    run_trigger(run_trigger() + 1)
  })

  output$placeholder <- renderUI({
    if (is.null(dataset())) return(NULL)
    if (has_run()) return(NULL)
    div(class = "alert alert-secondary",
        icon("play-circle"),
        " Click 'Run Clustering' to generate the dendrogram.")
  })

  # Clustering result — computed in observeEvent, stored in reactiveVal
  hc_result_val <- reactiveVal(NULL)
  # Combined data frame used for clustering (ref + target)
  combined_data_val <- reactiveVal(NULL)
  # Names of target samples (for highlighting)
  target_names_val <- reactiveVal(NULL)

  observeEvent(run_trigger(), {
    if (is.null(dataset())) return()

    # Combine reference + target data
    ref_df <- dataset()
    tgt_df <- target_data()

    if (!is.null(tgt_df)) {
      combined_df <- rbind(ref_df, tgt_df)
      target_names <- tgt_df$sample
    } else {
      combined_df <- ref_df
      target_names <- NULL
    }

    mat <- g25_to_matrix(combined_df)

    result <- tryCatch({
      d <- dist(mat, method = input$dist_method)
      hclust(d, method = input$method)
    }, error = function(e) {
      showNotification(paste("Clustering error:", e$message), type = "error")
      NULL
    })
    hc_result_val(result)
    combined_data_val(combined_df)
    target_names_val(target_names)
  })

  output$dendro_plot <- renderPlotly({
    run_trigger()  # Dependency: re-render when Run clicked
    validate(
      need(has_run(), "Click 'Run Clustering' to generate results."),
      need(!is.null(dataset()), "Please upload a reference dataset.")
    )
    result <- hc_result_val()
    validate(need(!is.null(result), "Clustering has not been run yet, or computation failed."))
    combined_df <- combined_data_val()
    validate(need(!is.null(combined_df), "No data available."))

    g25_plot_dendrogram(
      result,
      combined_df,
      theme_name = input$theme,
      k = input$n_clusters,
      polar = input$plot_mode == "polar",
      target_samples = target_names_val()
    )
  })

  output$cluster_table <- renderTable({
    run_trigger()  # Dependency: re-render when Run clicked
    validate(
      need(has_run(), "Click 'Run Clustering' to generate results."),
      need(!is.null(dataset()), "Please upload a reference dataset."),
      need(input$n_clusters > 0, "Set Highlight Clusters (k) > 0 to see assignments.")
    )
    result <- hc_result_val()
    validate(need(!is.null(result), "Clustering has not been run yet."))
    combined_df <- combined_data_val()
    validate(need(!is.null(combined_df), "No data available."))

    clusters <- cutree(result, k = input$n_clusters)
    assignments <- data.frame(
      sample = names(clusters),
      cluster = as.factor(clusters),
      stringsAsFactors = FALSE
    )

    df <- combined_df
    df$group <- g25_extract_group(df$sample)

    # Mark target samples
    target_names <- target_names_val()
    df$type <- ifelse(df$sample %in% target_names, "TARGET", "Reference")

    merged <- merge(assignments, df[, c("sample", "group", "type")], by = "sample")
    merged <- merged[order(merged$cluster, merged$type, merged$group), ]
    colnames(merged) <- c("Sample", "Cluster", "Population Group", "Type")
    merged
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui, server)
