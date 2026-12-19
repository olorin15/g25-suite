# G25 Suite - Shared R Utilities
# Color themes, data parsing, and plotting helpers for Shinylive apps

# ============================================================================
# COLOR THEMES
# ============================================================================

g25_themes <- list(
  kanagawa = list(
    name = "Kanagawa",
    bg = "#1f1f28",
    bg_alt = "#2a2a37",
    fg = "#dcd7ba",
    colors = c("#e46876", "#ffa066", "#e6c384", "#98bb6c",
               "#7e9cd8", "#7fb4ca", "#957fb8", "#d27e99")
  ),
  nord = list(
    name = "Nord",
    bg = "#2e3440",
    bg_alt = "#3b4252",
    fg = "#eceff4",
    colors = c("#bf616a", "#d08770", "#ebcb8b", "#a3be8c",
               "#88c0d0", "#81a1c1", "#b48ead", "#8fbcbb")
  ),
  one = list(
    name = "One Dark",
    bg = "#282c34",
    bg_alt = "#21252b",
    fg = "#abb2bf",
    colors = c("#e06c75", "#d19a66", "#e5c07b", "#98c379",
               "#56b6c2", "#61afef", "#c678dd", "#be5046")
  ),
  atom = list(
    name = "Atom One",
    bg = "#282c34",
    bg_alt = "#21252b",
    fg = "#abb2bf",
    colors = c("#e06c75", "#d19a66", "#e5c07b", "#98c379",
               "#56b6c2", "#61afef", "#c678dd", "#be5046")
  ),
  material = list(
    name = "Material",
    bg = "#263238",
    bg_alt = "#1c2529",
    fg = "#eeffff",
    colors = c("#f07178", "#f78c6c", "#ffcb6b", "#c3e88d",
               "#89ddff", "#82aaff", "#c792ea", "#ff5370")
  )
)

#' Get a theme by name
#' @param theme_name One of: kanagawa, nord, one, atom, material
#' @return List with bg, bg_alt, fg, colors
g25_get_theme <- function(theme_name = "kanagawa") {
  theme_name <- tolower(theme_name)
  if (!theme_name %in% names(g25_themes)) {
    theme_name <- "kanagawa"
  }
  g25_themes[[theme_name]]
}

#' Get plotly layout with theme applied
#' @param theme_name Theme name
#' @param title Plot title
#' @return Plotly layout list
g25_plotly_layout <- function(theme_name = "kanagawa", title = "") {
  th <- g25_get_theme(theme_name)
  list(
    paper_bgcolor = th$bg,
    plot_bgcolor = th$bg,
    font = list(color = th$fg, family = "system-ui, sans-serif"),
    title = list(text = title, font = list(color = th$fg, size = 18)),
    xaxis = list(
      gridcolor = th$bg_alt,
      zerolinecolor = th$bg_alt,
      tickfont = list(color = th$fg)
    ),
    yaxis = list(
      gridcolor = th$bg_alt,
      zerolinecolor = th$bg_alt,
      tickfont = list(color = th$fg)
    ),
    legend = list(
      font = list(color = th$fg),
      bgcolor = "rgba(0,0,0,0)"
    ),
    margin = list(l = 60, r = 30, t = 60, b = 50)
  )
}

#' Get color vector for a theme, extended to n colors
#' @param theme_name Theme name
#' @param n Number of colors needed
#' @return Character vector of hex colors
g25_get_colors <- function(theme_name = "kanagawa", n = 8) {
  th <- g25_get_theme(theme_name)
  base_colors <- th$colors
  if (n <= length(base_colors)) {
    return(base_colors[1:n])
  }
  # Interpolate to get more colors
  grDevices::colorRampPalette(base_colors)(n)
}

# ============================================================================
# DATA PARSING UTILITIES
# ============================================================================

#' Parse a G25 data file (CSV or TXT)
#' Handles both comma-separated and whitespace-separated formats
#' Expected format: sample_id, PC1..PC25 (or V2..V26)
#' @param filepath Path to the file
#' @return data.frame with sample column and 25 numeric PC columns
 g25_parse_file <- function(filepath) {
  # Try to detect separator from first line
  first_line <- readLines(filepath, n = 1, warn = FALSE)
  
  if (grepl(",", first_line)) {
    sep <- ","
  } else if (grepl("\\t", first_line)) {
    sep <- "\t"
  } else {
    sep <- " "
  }
  
  # Detect whether the first line is a header or a data row.
  # If fields 2+ are all numeric, it's a data row (no header).
  # read.delim(header=TRUE) silently consumes the first data row
  # as column names for headerless files — this check prevents that.
  first_fields <- trimws(strsplit(first_line, sep)[[1]])
  has_header <- TRUE
  if (length(first_fields) >= 2) {
    pc_fields <- first_fields[-1]
    numeric_check <- suppressWarnings(as.numeric(pc_fields))
    if (length(numeric_check) > 0 && all(!is.na(numeric_check))) {
      has_header <- FALSE
    }
  }
  
  # Read the data with detected header setting
  df <- read.delim(filepath, sep = sep, header = has_header,
                   stringsAsFactors = FALSE, check.names = FALSE, fill = TRUE)
  
  # Standardize column names
  ncols <- ncol(df)
  if (ncols == 26) {
    # Has sample + 25 PCs
    colnames(df)[1] <- "sample"
    colnames(df)[2:26] <- paste0("PC", 1:25)
  } else if (ncols == 25) {
    # No sample column, just 25 PCs - generate sample names
    df <- cbind(sample = paste0("Sample_", seq_len(nrow(df))), df)
    colnames(df)[2:26] <- paste0("PC", 1:25)
  } else if (ncols > 26) {
    # Extra columns - take first 26
    df <- df[, 1:26]
    colnames(df)[1] <- "sample"
    colnames(df)[2:26] <- paste0("PC", 1:25)
  }
  
  # Convert PC columns to numeric
  for (i in 2:26) {
    df[[i]] <- as.numeric(df[[i]])
  }
  
  # Remove rows with NA in PC columns
  df <- df[complete.cases(df[, 2:26]), ]
  
  df
}

#' Extract population/region from sample name
#' Handles formats like "Russian_Smolensk:RUS_Smol304" or "Abazin:KCHE-1032"
#' @param sample_names Character vector of sample names
#' @return Character vector of extracted group names
g25_extract_group <- function(sample_names) {
  # Try pattern: text before colon
  group <- sub(":.*$", "", sample_names)
  
  # If no colon, try text before first underscore
  no_colon <- !grepl(":", sample_names)
  if (any(no_colon)) {
    group[no_colon] <- sub("_.*$", "", sample_names[no_colon])
  }
  
  # If still no underscore, use the whole name
  no_underscore <- !grepl("[_:]", sample_names)
  if (any(no_underscore)) {
    group[no_underscore] <- sample_names[no_underscore]
  }
  
  group
}

#' Extract region/location from sample name (first part before underscore)
#' @param sample_names Character vector of sample names
#' @return Character vector of region names
g25_extract_region <- function(sample_names) {
  region <- sub("_.*$", "", sample_names)
  region <- sub(":.*$", "", region)
  region
}

#' Validate G25 data frame
#' @param df Data frame to validate
#' @param min_samples Minimum number of samples required (default 3 for
#'   reference data, use 1 for target/single-sample files)
#' @return List with valid (logical) and message (character)
g25_validate <- function(df, min_samples = 3) {
  if (is.null(df) || nrow(df) == 0) {
    return(list(valid = FALSE, message = "No data loaded"))
  }
  if (!"sample" %in% colnames(df)) {
    return(list(valid = FALSE, message = "Missing 'sample' column"))
  }
  pc_cols <- paste0("PC", 1:25)
  missing_cols <- setdiff(pc_cols, colnames(df))
  if (length(missing_cols) > 0) {
    return(list(valid = FALSE,
                message = paste("Missing PC columns:", paste(missing_cols, collapse = ", "))))
  }
  if (nrow(df) < min_samples) {
    return(list(valid = FALSE,
                message = paste("Need at least", min_samples, "sample(s)")))
  }
  list(valid = TRUE, message = paste(nrow(df), "samples loaded"))
}

#' Get numeric matrix from G25 data frame (PCs only)
#' @param df G25 data frame
#' @return Numeric matrix with rownames set to sample names
g25_to_matrix <- function(df) {
  mat <- as.matrix(df[, paste0("PC", 1:25)])
  rownames(mat) <- df$sample
  mat
}

#' k-nearest neighbors with dbscan fallback to base R
#' dbscan may not be available as WASM in webR, so fall back to
#' a pure-R implementation using dist() + order()
#' @param mat Numeric matrix (rows = samples, cols = features)
#' @param k Number of neighbors
#' @return List with id (matrix of neighbor indices) and dist (matrix of distances)
g25_knn <- function(mat, k) {
  n <- nrow(mat)
  k <- min(k, n - 1)
  
  # Try dbscan first
  if (requireNamespace("dbscan", quietly = TRUE)) {
    result <- tryCatch({
      dbscan::kNN(mat, k = k)
    }, error = function(e) NULL)
    if (!is.null(result)) return(result)
  }
  
  # Fallback: base R implementation (vectorized with apply)
  d <- as.matrix(dist(mat))
  diag(d) <- Inf  # exclude self
  ids <- t(apply(d, 1, function(row) order(row)[seq_len(k)]))
  dists <- t(apply(d, 1, function(row) sort(row)[seq_len(k)]))
  list(id = ids, dist = dists)
}

# ============================================================================
# PLOTTING HELPERS
# ============================================================================

#' Create an interactive PCA scatter plot with plotly
#' @param pca_result Result from prcomp()
#' @param df Original data frame (for labels/groups)
#' @param target_coords Projected target coordinates (from predict.prcomp), or NULL
#' @param target_df Target data frame (for labels), or NULL
#' @param pc_x PC for x-axis (default 1)
#' @param pc_y PC for y-axis (default 2)
#' @param theme_name Color theme name
#' @param color_by Column name to color by (default: extracted group)
#' @param show_labels Show text labels
#' @return Plotly object
g25_plot_pca <- function(pca_result, df, target_coords = NULL, target_df = NULL,
                          pc_x = 1, pc_y = 2,
                          theme_name = "kanagawa",
                          color_by = NULL, show_labels = FALSE) {
  th <- g25_get_theme(theme_name)
  
  # Get PCA coordinates for reference samples
  coords <- as.data.frame(pca_result$x[, c(pc_x, pc_y)])
  colnames(coords) <- c("x", "y")
  coords$sample <- rownames(coords)
  
  # Variance explained
  var_explained <- summary(pca_result)$importance[2, c(pc_x, pc_y)] * 100
  
  # Add group coloring for reference samples
  if (is.null(color_by)) {
    coords$group <- g25_extract_group(coords$sample)
  } else if (color_by %in% colnames(df)) {
    coords$group <- df[[color_by]][match(coords$sample, df$sample)]
  } else {
    coords$group <- g25_extract_group(coords$sample)
  }
  
  # Get colors
  groups <- unique(coords$group)
  n_groups <- length(groups)
  colors <- g25_get_colors(theme_name, n_groups)
  
  # Build plot — reference samples as circles
  p <- plotly::plot_ly()

  for (i in seq_along(groups)) {
    grp_data <- coords[coords$group == groups[i], ]
    p <- p %>% plotly::add_markers(
      data = grp_data,
      x = ~x, y = ~y,
      name = groups[i],
      text = ~sample,
      hovertemplate = paste0("<b>%{text}</b><br>",
                             "PC", pc_x, ": %{x:.4f}<br>",
                             "PC", pc_y, ": %{y:.4f}<extra></extra>"),
      marker = list(
        color = colors[i],
        size = 8,
        opacity = 0.7,
        symbol = "circle",
        line = list(color = th$bg, width = 1)
      )
    )
  }
  
  # Add target samples as distinct diamonds
  if (!is.null(target_coords) && !is.null(target_df)) {
    target_df_coords <- as.data.frame(target_coords[, c(pc_x, pc_y)])
    colnames(target_df_coords) <- c("x", "y")
    target_df_coords$sample <- rownames(target_df_coords)
    target_df_coords$group <- "Target"
    
    p <- p %>% plotly::add_markers(
      data = target_df_coords,
      x = ~x, y = ~y,
      name = "Target",
      text = ~sample,
      hovertemplate = paste0("<b>%{text}</b> (TARGET)<br>",
                             "PC", pc_x, ": %{x:.4f}<br>",
                             "PC", pc_y, ": %{y:.4f}<extra></extra>"),
      marker = list(
        color = th$colors[2],
        size = 14,
        symbol = "diamond",
        opacity = 1.0,
        line = list(color = th$fg, width = 2)
      )
    )
  }
  
  # Add labels if requested
  if (show_labels) {
    p <- p %>% plotly::add_text(
      data = coords,
      x = ~x, y = ~y,
      text = ~sample,
      textposition = "top center",
      textfont = list(color = th$fg, size = 10),
      showlegend = FALSE,
      hoverinfo = "skip"
    )
    
    if (!is.null(target_coords) && !is.null(target_df)) {
      p <- p %>% plotly::add_text(
        data = target_df_coords,
        x = ~x, y = ~y,
        text = ~sample,
        textposition = "bottom center",
        textfont = list(color = th$colors[2], size = 11),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
  }
  
  # Layout
  p %>% plotly::layout(
    title = list(text = "PCA of G25 Coordinates",
                 font = list(color = th$fg, size = 18)),
    xaxis = list(
      title = list(text = sprintf("PC%d (%.1f%%)", pc_x, var_explained[1]),
                   font = list(color = th$fg)),
      gridcolor = th$bg_alt,
      zerolinecolor = th$bg_alt,
      tickfont = list(color = th$fg)
    ),
    yaxis = list(
      title = list(text = sprintf("PC%d (%.1f%%)", pc_y, var_explained[2]),
                   font = list(color = th$fg)),
      gridcolor = th$bg_alt,
      zerolinecolor = th$bg_alt,
      tickfont = list(color = th$fg)
    ),
    paper_bgcolor = th$bg,
    plot_bgcolor = th$bg,
    font = list(color = th$fg),
    legend = list(
      font = list(color = th$fg, size = 11),
      bgcolor = "rgba(0,0,0,0)",
      orientation = "h",
      y = -0.15
    ),
    margin = list(l = 60, r = 30, t = 60, b = 80),
    hoverlabel = list(
      bgcolor = th$bg,
      bordercolor = th$colors[5],
      font = list(color = th$fg, size = 13, family = "monospace")
    )
  ) %>%
    plotly::config(
      displayModeBar = TRUE,
      modeBarButtonsToRemove = c("lasso2d", "select2d"),
      toImageButtonOptions = list(
        format = "png",
        filename = "g25_pca",
        width = 1200,
        height = 800
      )
    )
}

#' Create an interactive bar chart for kNN results
#' @param knn_result Data frame with columns: target, neighbor, distance
#' @param target_sample Name of the target sample
#' @param theme_name Color theme name
#' @param top_n Number of neighbors to show
#' @return Plotly object
g25_plot_knn <- function(knn_result, target_sample, theme_name = "kanagawa", top_n = 15) {
  th <- g25_get_theme(theme_name)
  
  # Filter and sort
  plot_data <- knn_result[knn_result$target == target_sample, ]
  plot_data <- plot_data[order(plot_data$distance), ]
  plot_data <- head(plot_data, top_n)
  
  # Reverse for horizontal bar chart (closest at top)
  plot_data <- plot_data[nrow(plot_data):1, ]
  
  colors <- g25_get_colors(theme_name, nrow(plot_data))
  
  plotly::plot_ly(
    data = plot_data,
    x = ~distance,
    y = ~reorder(neighbor, distance),
    type = "bar",
    orientation = "h",
    marker = list(
      color = colors,
      line = list(color = th$bg, width = 1)
    ),
    text = ~sprintf("%.4f", distance),
    textposition = "outside",
    textfont = list(color = th$fg),
    hovertemplate = paste0("<b>%{y}</b><br>Distance: %{x:.4f}<extra></extra>")
  ) %>%
    plotly::layout(
      title = list(text = sprintf("Nearest Neighbors of %s", target_sample),
                   font = list(color = th$fg, size = 16)),
      xaxis = list(
        title = list(text = "Euclidean Distance", font = list(color = th$fg)),
        gridcolor = th$bg_alt,
        tickfont = list(color = th$fg)
      ),
      yaxis = list(
        title = "",
        tickfont = list(color = th$fg, size = 11)
      ),
      paper_bgcolor = th$bg,
      plot_bgcolor = th$bg,
      font = list(color = th$fg),
      showlegend = FALSE,
      margin = list(l = 200, r = 50, t = 60, b = 50),
      hoverlabel = list(
        bgcolor = th$bg,
        bordercolor = th$colors[5],
        font = list(color = th$fg, size = 13, family = "monospace")
      )
    ) %>%
    plotly::config(
      displayModeBar = TRUE,
      toImageButtonOptions = list(
        format = "png",
        filename = paste0("g25_knn_", gsub("[^a-zA-Z0-9]", "_", target_sample)),
        width = 1000,
        height = 600
      )
    )
}

#' Create an interactive dendrogram from hierarchical clustering
#' @param hc_result Result from hclust() or cluster::agnes()
#' @param df Original data frame
#' @param theme_name Color theme name
#' @param k Number of clusters to highlight (0 = no highlighting)
#' @param polar If TRUE (default), render as circular/polar dendrogram.
#'   If FALSE, render as horizontal linear dendrogram.
#' @param target_samples Character vector of sample names to highlight as
#'   targets (diamond markers, accent color, bold labels). NULL for none.
#' @return Plotly object
g25_plot_dendrogram <- function(hc_result, df, theme_name = "kanagawa", k = 0,
                                 polar = TRUE, target_samples = NULL) {
  th <- g25_get_theme(theme_name)
  
  # Convert hclust to dendrogram
  dend <- as.dendrogram(hc_result)
  
  # Get dendrogram data
  dend_data <- ggdendro::dendro_data(dend, type = "rectangle")
  
  # Segment data for lines
  segments <- ggdendro::segment(dend_data)
  
  # Label data
  labels <- ggdendro::label(dend_data)
  
  # Identify target samples
  is_target <- if (!is.null(target_samples)) labels$label %in% target_samples else rep(FALSE, nrow(labels))
  
  # If k > 0, cut tree and color clusters
  if (k > 0 && k < nrow(df)) {
    clusters <- cutree(hc_result, k = k)
    labels$cluster <- as.factor(clusters[labels$label])
    colors <- g25_get_colors(theme_name, k)
  } else {
    labels$cluster <- 1
    colors <- th$colors[1]
  }
  
  label_colors <- if (k > 0) colors[as.numeric(labels$cluster)] else rep(th$colors[1], nrow(labels))
  
  # Override target colors — use accent color (th$colors[2]) for targets
  if (any(is_target)) {
    label_colors[is_target] <- th$colors[2]
  }
  
  # Marker sizes: targets are larger
  marker_sizes <- ifelse(is_target, 12, 6)
  # Label text sizes: targets are larger
  label_sizes <- ifelse(is_target, 12, 10)
  
  if (polar) {
    # ================================================================
    # POLAR / CIRCULAR MODE
    # Transform rectangular dendrogram coords to polar:
    #   angle = normalized x position around the circle
    #   radius = max_y - y (leaves at outer edge, root at center)
    # ================================================================
    
    x_min <- min(c(segments$x, segments$xend, labels$x), na.rm = TRUE)
    x_max <- max(c(segments$x, segments$xend, labels$x), na.rm = TRUE)
    y_max <- max(c(segments$y, segments$yend), na.rm = TRUE)
    x_range <- x_max - x_min
    if (x_range == 0) x_range <- 1
    
    # Transform a single (x, y) point to polar Cartesian coords
    to_polar <- function(px, py) {
      angle <- (px - x_min) / x_range * 2 * pi - pi / 2  # start from top
      radius <- y_max - py
      list(
        x = radius * cos(angle),
        y = radius * sin(angle),
        angle = angle,
        radius = radius
      )
    }
    
    # Transform segments
    seg_start <- to_polar(segments$x, segments$y)
    seg_end <- to_polar(segments$xend, segments$yend)
    
    seg_x <- as.vector(rbind(seg_start$x, seg_end$x, NA))
    seg_y <- as.vector(rbind(seg_start$y, seg_end$y, NA))
    
    # Transform label positions — place slightly outside the outer edge
    label_polar <- to_polar(labels$x, labels$y)
    label_radius_pad <- y_max * 0.08
    label_x <- (label_polar$radius + label_radius_pad) * cos(label_polar$angle)
    label_y <- (label_polar$radius + label_radius_pad) * sin(label_polar$angle)
    
    # Text rotation: radial (pointing outward from center)
    # Convert angle to degrees for plotly textangle
    label_angle_deg <- label_polar$angle * 180 / pi
    # Flip text on the left half so it's always readable
    label_angle_deg <- ifelse(label_angle_deg > 90 & label_angle_deg < 270,
                              label_angle_deg + 180,
                              label_angle_deg)
    
    p <- plotly::plot_ly()
    
    # Segments as single trace
    if (nrow(segments) > 0) {
      p <- p %>% plotly::add_lines(
        x = seg_x, y = seg_y,
        line = list(color = th$fg, width = 1.2),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
    
    # Label markers at leaf positions — targets get diamond shape + larger size
    leaf_polar <- to_polar(labels$x, labels$y)
    
    # Reference markers (circles)
    ref_idx <- which(!is_target)
    if (length(ref_idx) > 0) {
      p <- p %>% plotly::add_markers(
        x = leaf_polar$x[ref_idx], y = leaf_polar$y[ref_idx],
        text = labels$label[ref_idx],
        hovertemplate = "<b>%{text}</b><extra></extra>",
        marker = list(
          color = label_colors[ref_idx],
          size = 6,
          symbol = "circle"
        ),
        showlegend = FALSE,
        name = "Reference"
      )
    }
    
    # Target markers (diamonds, larger)
    tgt_idx <- which(is_target)
    if (length(tgt_idx) > 0) {
      p <- p %>% plotly::add_markers(
        x = leaf_polar$x[tgt_idx], y = leaf_polar$y[tgt_idx],
        text = labels$label[tgt_idx],
        hovertemplate = "<b>%{text}</b> (TARGET)<extra></extra>",
        marker = list(
          color = label_colors[tgt_idx],
          size = 14,
          symbol = "diamond",
          line = list(color = th$fg, width = 2)
        ),
        showlegend = FALSE,
        name = "Target"
      )
    }
    
    # Label text — rotated radially, targets are bold and larger
    for (i in seq_len(nrow(labels))) {
      p <- p %>% plotly::add_annotations(
        x = label_x[i], y = label_y[i],
        text = if (is_target[i]) paste0("<b>", labels$label[i], "</b>") else labels$label[i],
        showarrow = FALSE,
        textangle = -label_angle_deg[i],
        font = list(
          color = label_colors[i],
          size = label_sizes[i]
        ),
        xanchor = if (cos(label_polar$angle[i]) >= 0) "left" else "right",
        yanchor = "middle"
      )
    }
    
    # Square aspect ratio for circular plot
    axis_hidden <- list(
      showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE,
      showline = FALSE
    )
    
    p <- p %>% plotly::layout(
      title = list(text = "Hierarchical Clustering (Polar)",
                   font = list(color = th$fg, size = 18)),
      xaxis = axis_hidden,
      yaxis = c(axis_hidden, list(scaleanchor = "x", scaleratio = 1)),
      paper_bgcolor = th$bg,
      plot_bgcolor = th$bg,
      font = list(color = th$fg),
      showlegend = FALSE,
      margin = list(l = 40, r = 40, t = 60, b = 40),
      hoverlabel = list(
        bgcolor = th$bg,
        bordercolor = th$colors[5],
        font = list(color = th$fg, size = 13, family = "monospace")
      )
    )
    
  } else {
    # ================================================================
    # LINEAR HORIZONTAL MODE (coord_flip equivalent)
    # Swap x and y: dendrogram grows left-to-right
    # ================================================================
    
    # Segments: swap x/y
    seg_x <- as.vector(rbind(segments$y, segments$yend, NA))
    seg_y <- as.vector(rbind(segments$x, segments$xend, NA))
    
    p <- plotly::plot_ly()
    
    if (nrow(segments) > 0) {
      p <- p %>% plotly::add_lines(
        x = seg_x, y = seg_y,
        line = list(color = th$fg, width = 1.2),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
    
    # Label markers at leaf positions (swapped) — targets get diamonds
    ref_idx <- which(!is_target)
    if (length(ref_idx) > 0) {
      p <- p %>% plotly::add_markers(
        x = labels$y[ref_idx], y = labels$x[ref_idx],
        text = labels$label[ref_idx],
        hovertemplate = "<b>%{text}</b><extra></extra>",
        marker = list(
          color = label_colors[ref_idx],
          size = 6,
          symbol = "circle"
        ),
        showlegend = FALSE,
        name = "Reference"
      )
    }
    
    tgt_idx <- which(is_target)
    if (length(tgt_idx) > 0) {
      p <- p %>% plotly::add_markers(
        x = labels$y[tgt_idx], y = labels$x[tgt_idx],
        text = labels$label[tgt_idx],
        hovertemplate = "<b>%{text}</b> (TARGET)<extra></extra>",
        marker = list(
          color = label_colors[tgt_idx],
          size = 14,
          symbol = "diamond",
          line = list(color = th$fg, width = 2)
        ),
        showlegend = FALSE,
        name = "Target"
      )
    }
    
    # Label text — reference labels in fg color, targets in accent + bold
    if (length(ref_idx) > 0) {
      p <- p %>% plotly::add_text(
        x = labels$y[ref_idx], y = labels$x[ref_idx],
        text = labels$label[ref_idx],
        textposition = "middle left",
        textfont = list(color = th$fg, size = 9),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
    if (length(tgt_idx) > 0) {
      p <- p %>% plotly::add_text(
        x = labels$y[tgt_idx], y = labels$x[tgt_idx],
        text = paste0("<b>", labels$label[tgt_idx], "</b>"),
        textposition = "middle left",
        textfont = list(color = th$colors[2], size = 12),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
    
    p <- p %>% plotly::layout(
      title = list(text = "Hierarchical Clustering (Linear)",
                   font = list(color = th$fg, size = 18)),
      xaxis = list(
        title = list(text = "Height (Distance)", font = list(color = th$fg)),
        gridcolor = th$bg_alt,
        tickfont = list(color = th$fg)
      ),
      yaxis = list(
        title = "",
        showticklabels = FALSE,
        showgrid = FALSE,
        zeroline = FALSE
      ),
      paper_bgcolor = th$bg,
      plot_bgcolor = th$bg,
      font = list(color = th$fg),
      showlegend = FALSE,
      margin = list(l = 200, r = 30, t = 60, b = 50),
      hoverlabel = list(
        bgcolor = th$bg,
        bordercolor = th$colors[5],
        font = list(color = th$fg, size = 13, family = "monospace")
      )
    )
  }
  
  p %>% plotly::config(
    displayModeBar = TRUE,
    toImageButtonOptions = list(
      format = "png",
      filename = "g25_dendrogram",
      width = 1400,
      height = if (polar) 1400 else 800
    )
  )
}

#' Create an interactive network graph from kNN edges
#' @param edges Data frame with columns: from, to, distance
#' @param nodes Data frame with column: id (node names)
#' @param theme_name Color theme name
#' @param layout Layout algorithm: "stress", "fr", "kk", "circle"
#' @param target_samples Character vector of sample names to highlight as
#'   targets (diamond markers, accent color, larger size). NULL for none.
#' @return Plotly object
g25_plot_network <- function(edges, nodes, theme_name = "kanagawa",
                              layout = "stress", target_samples = NULL) {
  th <- g25_get_theme(theme_name)
  
  # Build igraph object
  g <- igraph::graph_from_data_frame(edges, directed = FALSE, vertices = nodes)
  
  # Compute layout
  set.seed(42)
  if (layout == "stress") {
    coords <- igraph::layout_with_stress(g)
  } else if (layout == "fr") {
    coords <- igraph::layout_with_fr(g)
  } else if (layout == "kk") {
    coords <- igraph::layout_with_kk(g)
  } else {
    coords <- igraph::layout_in_circle(g)
  }
  
  # Node data
  node_df <- data.frame(
    id = igraph::V(g)$name,
    x = coords[, 1],
    y = coords[, 2]
  )
  node_df$group <- g25_extract_group(node_df$id)
  node_df$is_target <- if (!is.null(target_samples)) node_df$id %in% target_samples else FALSE
  
  # Edge data
  edge_list <- igraph::as_edgelist(g)
  edge_df <- data.frame(
    x0 = coords[match(edge_list[, 1], igraph::V(g)$name), 1],
    y0 = coords[match(edge_list[, 1], igraph::V(g)$name), 2],
    x1 = coords[match(edge_list[, 2], igraph::V(g)$name), 1],
    y1 = coords[match(edge_list[, 2], igraph::V(g)$name), 2],
    distance = edges$distance[match(
      paste(edge_list[, 1], edge_list[, 2]),
      paste(edges$from, edges$to)
    )]
  )
  
  # Colors for nodes
  groups <- unique(node_df$group[!node_df$is_target])
  n_groups <- length(groups)
  colors <- g25_get_colors(theme_name, max(n_groups, 1))
  node_df$color <- colors[match(node_df$group, groups)]
  # Target nodes get accent color
  node_df$color[node_df$is_target] <- th$colors[2]
  
  # Build plot
  p <- plotly::plot_ly()
  
  # Add edges grouped into 3 width buckets (one trace per bucket).
  # Looping per-edge is O(n²) — each %>% copies the entire plot object.
  if (nrow(edge_df) > 0) {
    edge_df$width_bucket <- cut(
      edge_df$distance,
      breaks = c(-Inf, 0.25, 0.5, Inf),
      labels = c(2.5, 1.5, 0.5)
    )
    for (bucket in levels(edge_df$width_bucket)) {
      bucket_edges <- edge_df[edge_df$width_bucket == bucket, ]
      if (nrow(bucket_edges) == 0) next
      ex <- as.vector(rbind(bucket_edges$x0, bucket_edges$x1, NA))
      ey <- as.vector(rbind(bucket_edges$y0, bucket_edges$y1, NA))
      p <- p %>% plotly::add_lines(
        x = ex, y = ey,
        line = list(
          color = th$bg_alt,
          width = as.numeric(as.character(bucket))
        ),
        showlegend = FALSE,
        hoverinfo = "skip"
      )
    }
  }
  
  # Add reference nodes (circles, grouped by population)
  ref_nodes <- node_df[!node_df$is_target, ]
  if (nrow(ref_nodes) > 0) {
    ref_groups <- unique(ref_nodes$group)
    for (grp in ref_groups) {
      grp_nodes <- ref_nodes[ref_nodes$group == grp, ]
      p <- p %>% plotly::add_markers(
        data = grp_nodes,
        x = ~x, y = ~y,
        name = grp,
        text = ~id,
        hovertemplate = "<b>%{text}</b><extra></extra>",
        marker = list(
          color = grp_nodes$color[1],
          size = 10,
          symbol = "circle",
          line = list(color = th$bg, width = 2)
        )
      )
    }
  }
  
  # Add target nodes (diamonds, accent color, larger)
  tgt_nodes <- node_df[node_df$is_target, ]
  if (nrow(tgt_nodes) > 0) {
    p <- p %>% plotly::add_markers(
      data = tgt_nodes,
      x = ~x, y = ~y,
      name = "Target",
      text = ~id,
      hovertemplate = "<b>%{text}</b> (TARGET)<extra></extra>",
      marker = list(
        color = th$colors[2],
        size = 18,
        symbol = "diamond",
        line = list(color = th$fg, width = 2)
      )
    )
  }
  
  p %>% plotly::layout(
    title = list(text = "kNN Network Graph",
                 font = list(color = th$fg, size = 18)),
    xaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
    yaxis = list(showgrid = FALSE, zeroline = FALSE, showticklabels = FALSE),
    paper_bgcolor = th$bg,
    plot_bgcolor = th$bg,
    font = list(color = th$fg),
    legend = list(
      font = list(color = th$fg, size = 11),
      bgcolor = "rgba(0,0,0,0)"
    ),
    margin = list(l = 20, r = 20, t = 60, b = 20),
    hoverlabel = list(
      bgcolor = th$bg,
      bordercolor = th$colors[5],
      font = list(color = th$fg, size = 13, family = "monospace")
    )
  ) %>%
    plotly::config(
      displayModeBar = TRUE,
      toImageButtonOptions = list(
        format = "png",
        filename = "g25_network",
        width = 1200,
        height = 1200
      )
    )
}

#' Create an interactive bar chart for ancestry classification predictions
#' @param predictions Data frame with columns: sample, class, probability
#' @param sample_name Name of the sample to plot
#' @param theme_name Color theme name
#' @param top_n Number of top classes to show
#' @return Plotly object
g25_plot_predictions <- function(predictions, sample_name,
                                  theme_name = "kanagawa", top_n = 10) {
  th <- g25_get_theme(theme_name)
  
  # Filter and sort
  plot_data <- predictions[predictions$sample == sample_name, ]
  plot_data <- plot_data[order(-plot_data$probability), ]
  plot_data <- head(plot_data, top_n)
  plot_data <- plot_data[nrow(plot_data):1, ]
  
  colors <- g25_get_colors(theme_name, nrow(plot_data))
  
  plotly::plot_ly(
    data = plot_data,
    x = ~probability,
    y = ~reorder(class, probability),
    type = "bar",
    orientation = "h",
    marker = list(
      color = colors,
      line = list(color = th$bg, width = 1)
    ),
    text = ~sprintf("%.1f%%", probability * 100),
    textposition = "outside",
    textfont = list(color = th$fg),
    hovertemplate = paste0("<b>%{y}</b><br>Probability: %{x:.1%}<extra></extra>")
  ) %>%
    plotly::layout(
      title = list(text = sprintf("Ancestry Prediction: %s", sample_name),
                   font = list(color = th$fg, size = 16)),
      xaxis = list(
        title = list(text = "Probability", font = list(color = th$fg)),
        gridcolor = th$bg_alt,
        tickfont = list(color = th$fg),
        tickformat = ".0%"
      ),
      yaxis = list(
        title = "",
        tickfont = list(color = th$fg, size = 11)
      ),
      paper_bgcolor = th$bg,
      plot_bgcolor = th$bg,
      font = list(color = th$fg),
      showlegend = FALSE,
      margin = list(l = 200, r = 50, t = 60, b = 50),
      hoverlabel = list(
        bgcolor = th$bg,
        bordercolor = th$colors[5],
        font = list(color = th$fg, size = 13, family = "monospace")
      )
    ) %>%
    plotly::config(
      displayModeBar = TRUE,
      toImageButtonOptions = list(
        format = "png",
        filename = paste0("g25_predict_", gsub("[^a-zA-Z0-9]", "_", sample_name)),
        width = 1000,
        height = 600
      )
    )
}

# ============================================================================
# SHINY UI HELPERS
# ============================================================================

#' Create a theme selector input for Shiny
#' @param input_id Input ID
#' @param label Label text
#' @return Shiny selectInput
g25_theme_selector <- function(input_id = "theme", label = "Color Theme") {
  shiny::selectInput(
    input_id,
    label,
    choices = c(
      "Kanagawa" = "kanagawa",
      "Nord" = "nord",
      "One Dark" = "one",
      "Atom One" = "atom",
      "Material" = "material"
    ),
    selected = "kanagawa"
  )
}

#' Create a file input for G25 data upload
#' @param input_id Input ID
#' @param label Label text
#' @return Shiny fileInput
g25_file_input <- function(input_id, label) {
  shiny::fileInput(
    input_id,
    label,
    accept = c(".csv", ".txt", ".tsv"),
    placeholder = "Upload G25 coordinates file (CSV or TXT)"
  )
}
