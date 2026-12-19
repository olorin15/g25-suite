# G25 Graph App - kNN Network

library(shiny)
library(bslib)
library(plotly)
library(dbscan)
library(igraph)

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

  layout_sidebar(
    sidebar = sidebar(
      title = "Settings",
      width = 300,

      h5("Data Upload"),
      fileInput("data_file",
                "G25 Dataset",
                accept = c(".csv", ".txt", ".tsv"),
                placeholder = "Upload G25 coordinates file"),

      hr(),
      h5("Network Parameters"),
      sliderInput("k_neighbors", "Neighbors per sample (k)",
                  min = 1, max = 20, value = 5),

      selectInput("layout", "Layout Algorithm",
                  choices = c("Force-directed (Fruchterman-Reingold)" = "fr",
                              "Stress majorization" = "stress",
                              "Kamada-Kawai" = "kk",
                              "Circle" = "circle"),
                  selected = "fr"),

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
                  selected = "kanagawa")
    ),

    div(
      class = "p-3",
      uiOutput("status"),

      conditionalPanel(
        condition = "output.show_placeholder == true",
        div(class = "alert alert-secondary",
            icon("play-circle"),
            " Click 'Build Network' to generate the graph.")
      ),

      conditionalPanel(
        condition = "output.show_results == true",
        uiOutput("network_stats"),
        h4("kNN Network Graph"),
        plotlyOutput("network_plot", height = "700px"),
        hr(),
        h4("Edge List (Top 20 by distance)"),
        tableOutput("edge_table")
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

  output$status <- renderUI({
    if (is.null(dataset())) {
      div(class = "alert alert-info",
          icon("info-circle"), " Please upload a G25 dataset to begin.")
    } else {
      div(class = "alert alert-success",
          icon("check-circle"),
          sprintf(" Loaded %d samples", nrow(dataset())))
    }
  })

  has_run <- reactiveVal(FALSE)
  observeEvent(input$run_btn, {
    has_run(TRUE)
  })

  output$show_placeholder <- reactive({
    !is.null(dataset()) && !has_run()
  })
  outputOptions(output, "show_placeholder", suspendWhenHidden = FALSE)

  output$show_results <- reactive({
    has_run()
  })
  outputOptions(output, "show_results", suspendWhenHidden = FALSE)

  graph_data <- eventReactive(input$run_btn, {
    req(dataset())

    mat <- g25_to_matrix(dataset())
    n <- nrow(mat)
    k <- min(input$k_neighbors, n - 1)

    tryCatch({
      nn <- dbscan::kNN(mat, k = k)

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
      edges$edge_id <- apply(edges[, c("from", "to")], 1, function(x) {
        paste(sort(x), collapse = "|")
      })
      edges <- edges[!duplicated(edges$edge_id), ]
      edges$edge_id <- NULL

      nodes <- data.frame(id = rownames(mat), stringsAsFactors = FALSE)

      list(edges = edges, nodes = nodes)
    }, error = function(e) {
      showNotification(paste("Graph error:", e$message), type = "error")
      NULL
    })
  })

  output$network_stats <- renderUI({
    req(has_run())
    req(graph_data())
    gd <- graph_data()
    div(class = "alert alert-secondary",
        sprintf("Network: %d nodes, %d edges", nrow(gd$nodes), nrow(gd$edges)))
  })

  output$network_plot <- renderPlotly({
    req(has_run())
    req(graph_data())

    gd <- graph_data()

    g25_plot_network(
      edges = gd$edges,
      nodes = gd$nodes,
      theme_name = input$theme,
      layout = input$layout
    )
  })

  output$edge_table <- renderTable({
    req(has_run())
    req(graph_data())

    edges <- graph_data()$edges
    edges <- edges[order(edges$distance), ]
    edges$distance <- round(edges$distance, 4)
    colnames(edges) <- c("From", "To", "Distance")
    head(edges, 20)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)
}

shinyApp(ui, server)
