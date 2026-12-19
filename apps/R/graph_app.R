# G25 Graph App - kNN Network

library(shiny)
library(bslib)
library(plotly)
library(dbscan)
library(igraph)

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
      h5("Network Parameters"),
      sliderInput("k_neighbors", "Neighbors per sample (k)",
                  min = 1, max = 20, value = 5),

      selectInput("layout", "Layout Algorithm",
                  choices = c("Force-directed (Fruchterman-Reingold)" = "fr",
                              "Stress majorization" = "stress",
                              "Kamada-Kawai" = "kk",
                              "Circle" = "circle"),
                  selected = "fr",
                  selectize = FALSE),

      sliderInput("edge_threshold", "Max edge distance",
                  min = 0, max = 1, value = 0.5, step = 0.05),

      hr(),
      actionButton("run_btn", "Build Network",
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

      uiOutput("network_stats"),
      h4("kNN Network Graph"),
      plotlyOutput("network_plot", height = "1200px"),
      hr(),
      h4("Top 10 Nodes by Centrality Score"),
      tableOutput("centrality_table")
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
        " Click 'Build Network' to generate the graph.")
  })

  # Graph data — computed in observeEvent, stored in reactiveVal
  graph_data_val <- reactiveVal(NULL)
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
    n <- nrow(mat)
    k <- min(input$k_neighbors, n - 1)

    result <- tryCatch({
      nn <- g25_knn(mat, k = k)

      edges <- data.frame()
      for (i in seq_len(n)) {
        for (j in seq_len(k)) {
          neighbor_idx <- nn$id[i, j]
          dist <- nn$dist[i, j]

          if (neighbor_idx != i && dist <= input$edge_threshold) {
            edges <- rbind(edges, data.frame(
              from = rownames(mat)[i],
              to = rownames(mat)[neighbor_idx],
              distance = dist,
              stringsAsFactors = FALSE
            ))
          }
        }
      }

      # Remove duplicate edges (undirected)
      if (nrow(edges) > 0) {
        edges$edge_id <- apply(edges[, c("from", "to")], 1, function(x) {
          paste(sort(x), collapse = "|")
        })
        edges <- edges[!duplicated(edges$edge_id), ]
        edges$edge_id <- NULL
      }

      nodes <- data.frame(id = rownames(mat), stringsAsFactors = FALSE)

      # Compute centrality scores
      centrality <- NULL
      if (nrow(edges) > 0) {
        g <- igraph::graph_from_data_frame(edges, directed = FALSE, vertices = nodes)
        deg <- igraph::degree(g, normalized = TRUE)
        bet <- igraph::betweenness(g, normalized = TRUE)
        centrality <- data.frame(
          sample = igraph::V(g)$name,
          degree = as.numeric(deg),
          betweenness = as.numeric(bet),
          stringsAsFactors = FALSE
        )
        # Combined score: average of normalized degree and betweenness
        centrality$score <- (centrality$degree + centrality$betweenness) / 2
        centrality <- centrality[order(-centrality$score), ]
        # Mark targets
        if (!is.null(target_names)) {
          centrality$type <- ifelse(centrality$sample %in% target_names, "TARGET", "Reference")
        } else {
          centrality$type <- "Reference"
        }
      }

      list(edges = edges, nodes = nodes, centrality = centrality)
    }, error = function(e) {
      showNotification(paste("Graph error:", e$message), type = "error")
      NULL
    })
    graph_data_val(result)
    target_names_val(target_names)
  })

  output$network_stats <- renderUI({
    run_trigger()
    validate(need(has_run(), ""))
    gd <- graph_data_val()
    validate(need(!is.null(gd), ""))
    div(class = "alert alert-secondary",
        sprintf("Network: %d nodes, %d edges", nrow(gd$nodes), nrow(gd$edges)))
  })

  output$network_plot <- renderPlotly({
    run_trigger()
    validate(
      need(has_run(), "Click 'Build Network' to generate results."),
      need(!is.null(dataset()), "Please upload a G25 dataset.")
    )
    gd <- graph_data_val()
    validate(need(!is.null(gd), "Network has not been built yet, or computation failed."))

    g25_plot_network(
      edges = gd$edges,
      nodes = gd$nodes,
      theme_name = input$theme,
      layout = input$layout,
      target_samples = target_names_val()
    )
  })

  output$centrality_table <- renderTable({
    run_trigger()
    validate(
      need(has_run(), "Click 'Build Network' to generate results."),
      need(!is.null(dataset()), "Please upload a reference dataset.")
    )
    gd <- graph_data_val()
    validate(need(!is.null(gd), "Network has not been built yet."))
    validate(need(!is.null(gd$centrality), "No edges in network — try increasing Max edge distance."))

    df <- head(gd$centrality, 10)
    df$degree <- round(df$degree, 3)
    df$betweenness <- round(df$betweenness, 3)
    df$score <- round(df$score, 3)
    colnames(df) <- c("Sample", "Degree", "Betweenness", "Score", "Type")
    df
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui, server)
