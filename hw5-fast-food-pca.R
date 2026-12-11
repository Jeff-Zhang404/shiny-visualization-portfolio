# ============================================================
# Fast Food Nutritional Explorer (STAT 436 HW5)
#   - Single-page Shiny app
#   - PCA + k-means clustering on nutritional features
#   - Loading arrows and "Reset to defaults" button
# ============================================================

library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(plotly)
library(grid)   # for arrow() and unit()

# ------------------------------------------------------------
# Global data preparation
#   - Load fastfood.csv
#   - Create ratio / density features
#   - Keep variables used for modeling
# ------------------------------------------------------------

if (!file.exists("fastfood.csv")) {
  stop("fastfood.csv not found in working directory.")
}

fastfood_raw <- read.csv("fastfood.csv", stringsAsFactors = FALSE)

fastfood_raw <- fastfood_raw %>%
  mutate(row_id = dplyr::row_number())

fastfood_nutrition <- fastfood_raw %>%
  select(
    row_id,
    restaurant,
    item,
    calories,
    cal_fat,
    total_fat,
    sat_fat,
    trans_fat,
    cholesterol,
    sodium,
    total_carb
  ) %>%
  mutate(
    across(
      .cols = c(
        calories,
        cal_fat,
        total_fat,
        sat_fat,
        trans_fat,
        cholesterol,
        sodium,
        total_carb
      ),
      .fns = ~ suppressWarnings(as.numeric(.x))
    )
  )

# Ratio / density features:
#   - fat_ratio        = fraction of calories coming from fat
#   - sat_fat_ratio    = fraction of fat that is saturated
#   - trans_fat_ratio  = fraction of fat that is trans fat
#   - sodium_density   = sodium per calorie
#   - carb_density     = carbohydrates per calorie
fastfood_features <- fastfood_nutrition %>%
  mutate(
    fat_ratio = if_else(
      is.finite(cal_fat) & is.finite(calories) & calories > 0,
      cal_fat / calories,
      NA_real_
    ),
    sat_fat_ratio = if_else(
      is.finite(sat_fat) & is.finite(total_fat) & total_fat > 0,
      sat_fat / total_fat,
      NA_real_
    ),
    trans_fat_ratio = if_else(
      is.finite(trans_fat) & is.finite(total_fat) & total_fat > 0,
      trans_fat / total_fat,
      NA_real_
    ),
    sodium_density = if_else(
      is.finite(sodium) & is.finite(calories) & calories > 0,
      sodium / calories,
      NA_real_
    ),
    carb_density = if_else(
      is.finite(total_carb) & is.finite(calories) & calories > 0,
      total_carb / calories,
      NA_real_
    )
  )

model_vars <- c(
  "calories",
  "fat_ratio",
  "sat_fat_ratio",
  "trans_fat_ratio",
  "sodium_density",
  "carb_density"
)

fastfood_model <- fastfood_features %>%
  select(row_id, restaurant, item, all_of(model_vars)) %>%
  tidyr::drop_na()

# Human-readable feature labels used in axis and cluster names
feature_labels <- c(
  calories        = "calories",
  fat_ratio       = "fat calories %",
  sat_fat_ratio   = "saturated-fat %",
  trans_fat_ratio = "trans-fat %",
  sodium_density  = "sodium per calorie",
  carb_density    = "carbs per calorie"
)

# Color palette for up to 4 clusters
cluster_colors <- c(
  "#1D4ED8",
  "#059669",
  "#F97316",
  "#EC4899"
)

# Default values for controls (used in reset button)
default_k <- 3
default_restaurants <- sort(unique(fastfood_model$restaurant))
default_cal_range <- c(300, 900)
default_features <- c(
  "fat_ratio",
  "sat_fat_ratio",
  "trans_fat_ratio",
  "sodium_density",
  "carb_density"
)

# ------------------------------------------------------------
# Helper functions for naming PCs and clusters
# ------------------------------------------------------------

describe_pc_axis <- function(loadings, var_share, feature_labels, prefix) {
  # loadings: numeric vector with names (features)
  # var_share: proportion of variance explained (0-1)
  # prefix: "PC1" or "PC2"
  ord <- order(abs(loadings), decreasing = TRUE)
  top <- names(loadings)[ord][1:2]
  
  s1 <- if (loadings[top[1]] >= 0) "high" else "low"
  s2 <- if (loadings[top[2]] >= 0) "high" else "low"
  
  n1 <- feature_labels[top[1]]
  n2 <- feature_labels[top[2]]
  
  core <- if (s1 == s2) {
    paste(s1, n1, "&", n2)
  } else {
    paste(s1, n1, "&", s2, n2)
  }
  
  pct <- scales::percent(var_share, accuracy = 1)
  paste0(prefix, " (", pct, " variance): dominant-", core)
}

name_cluster_profile <- function(means, feature_labels) {
  # means: named numeric vector of standardized feature means for this cluster
  # Returns a short text label describing high/low features
  thresh <- 0.4
  idx <- which(abs(means) > thresh)
  if (length(idx) == 0) {
    return("mixed profile")
  }
  
  # sort by absolute magnitude
  ord <- order(abs(means[idx]), decreasing = TRUE)
  idx <- idx[ord]
  
  # use at most two features for naming
  idx <- idx[seq_len(min(2, length(idx)))]
  feats <- names(means)[idx]
  
  signs <- ifelse(means[feats] >= 0, "high", "low")
  names(signs) <- feats
  
  if (length(feats) == 1) {
    return(paste(signs[feats[1]], feature_labels[feats[1]]))
  }
  
  f1 <- feats[1]
  f2 <- feats[2]
  s1 <- signs[f1]
  s2 <- signs[f2]
  n1 <- feature_labels[f1]
  n2 <- feature_labels[f2]
  
  if (s1 == s2) {
    paste(s1, n1, "and", n2)
  } else {
    paste(s1, n1, "and", s2, n2)
  }
}

# ------------------------------------------------------------
# Shiny UI
# ------------------------------------------------------------

ui <- fluidPage(
  titlePanel("Fast Food Nutritional Explorer"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Controls"),
      sliderInput(
        "k",
        "Number of clusters (K)",
        min   = 2,
        max   = 4,
        value = default_k,
        step  = 1
      ),
      selectInput(
        "restaurants",
        "Restaurants",
        choices  = sort(unique(fastfood_model$restaurant)),
        selected = default_restaurants,
        multiple = TRUE
      ),
      sliderInput(
        "cal_range",
        "Calories range",
        min   = floor(min(fastfood_model$calories, na.rm = TRUE)),
        max   = ceiling(max(fastfood_model$calories, na.rm = TRUE)),
        value = default_cal_range,
        step  = 50
      ),
      checkboxGroupInput(
        "features",
        "Features used for clustering",
        choices = c(
          "Fat calories %"        = "fat_ratio",
          "Saturated-fat %"       = "sat_fat_ratio",
          "Trans-fat %"           = "trans_fat_ratio",
          "Sodium per calorie"    = "sodium_density",
          "Carbs per calorie"     = "carb_density"
        ),
        selected = default_features
      ),
      actionButton(
        "reset",
        "Reset to defaults"
      ),
      helpText(
        "Use the controls to focus on specific restaurants,",
        "a calorie range, and the nutritional features you care about."
      )
    ),
    mainPanel(
      width = 9,
      plotlyOutput("pcaPlot", height = "550px"),
      br(),
      h4("Cluster profiles"),
      tableOutput("clusterSummary")
    )
  )
)

# ------------------------------------------------------------
# Shiny server
# ------------------------------------------------------------

server <- function(input, output, session) {
  
  # Filter rows based on restaurant and calorie range
  filtered_data <- reactive({
    req(input$restaurants)
    fastfood_model %>%
      filter(
        restaurant %in% input$restaurants,
        calories >= input$cal_range[1],
        calories <= input$cal_range[2]
      )
  })
  
  # Build standardized feature matrix using selected features
  feature_matrix <- reactive({
    dat <- filtered_data()
    req(nrow(dat) > 0)
    # Always include calories + user-selected features
    feats <- unique(c("calories", input$features))
    req(length(feats) >= 2)
    
    mat <- dat %>%
      select(all_of(feats)) %>%
      as.matrix()
    
    scale(mat)
  })
  
  # PCA on standardized features
  pca_res <- reactive({
    mat <- feature_matrix()
    prcomp(mat, center = FALSE, scale. = FALSE)
  })
  
  # Axis labels summarizing which features dominate each PC
  pc_labels <- reactive({
    pca <- pca_res()
    feats <- colnames(feature_matrix())
    
    label_map <- feature_labels[feats]
    
    var_share <- pca$sdev^2 / sum(pca$sdev^2)
    
    x_lab <- describe_pc_axis(
      loadings       = pca$rotation[, 1],
      var_share      = var_share[1],
      feature_labels = label_map,
      prefix         = "PC1"
    )
    
    y_lab <- describe_pc_axis(
      loadings       = pca$rotation[, 2],
      var_share      = var_share[2],
      feature_labels = label_map,
      prefix         = "PC2"
    )
    
    list(x = x_lab, y = y_lab)
  })
  
  # Loading vectors for a few key features (for PC1 and PC2)
  loading_subset <- reactive({
    pca <- pca_res()
    mat <- feature_matrix()
    feats <- colnames(mat)
    
    # Rotation matrix: rows correspond to features
    rot <- pca$rotation[feats, 1:2, drop = FALSE]
    
    df <- as.data.frame(rot)
    df$feature <- rownames(df)
    colnames(df)[1:2] <- c("PC1", "PC2")
    
    df <- df %>%
      mutate(
        magnitude = sqrt(PC1^2 + PC2^2),
        label     = feature_labels[feature]
      ) %>%
      arrange(desc(magnitude)) %>%
      slice(1:3)   # keep at most three arrows
    
    arrow_scale  <- 2.5      # length of arrows
    label_factor <- 1.25     # how far labels are from the arrow tip
    
    df %>%
      mutate(
        xend    = PC1 * arrow_scale,
        yend    = PC2 * arrow_scale,
        label_x = xend * label_factor,
        label_y = yend * label_factor
      )
  })
  
  # k-means clustering on standardized features
  kmeans_res <- reactive({
    mat <- feature_matrix()
    req(nrow(mat) > input$k)
    set.seed(436)
    kmeans(mat, centers = input$k, nstart = 20)
  })
  
  # Cluster-level profile names
  cluster_labels <- reactive({
    km <- kmeans_res()
    mat <- feature_matrix()
    feats <- colnames(mat)
    
    centers <- km$centers
    colnames(centers) <- feats
    
    label_map <- feature_labels[feats]
    
    labels <- apply(
      centers, 1,
      function(means) name_cluster_profile(means, label_map)
    )
    
    tibble(
      cluster = seq_len(nrow(centers)),
      label   = paste("Cluster", cluster, "-", labels)
    )
  })
  
  # Data for PCA scatter plot
  plot_data <- reactive({
    dat <- filtered_data()
    km  <- kmeans_res()
    pca <- pca_res()
    
    scores <- as.data.frame(pca$x[, 1:2])
    colnames(scores) <- c("PC1", "PC2")
    
    dat_plot <- dat %>%
      bind_cols(scores) %>%
      mutate(cluster = km$cluster)
    
    labels_df <- cluster_labels()
    dat_plot <- dat_plot %>%
      left_join(labels_df, by = "cluster") %>%
      mutate(
        cluster_label = factor(label, levels = labels_df$label)
      )
    
    dat_plot
  })
  
  # PCA scatterplot with clusters, hover, and loading arrows
  output$pcaPlot <- renderPlotly({
    dat_plot   <- plot_data()
    labels_df  <- cluster_labels()
    labs_pc    <- pc_labels()
    load_df    <- loading_subset()
    
    # Map colors to cluster labels
    col_vals <- cluster_colors[seq_len(nrow(labels_df))]
    names(col_vals) <- labels_df$label
    
    p <- suppressWarnings(
      ggplot(dat_plot, aes(x = PC1, y = PC2)) +
        geom_point(
          aes(
            color = cluster_label,
            text  = paste0(
              "<b>", restaurant, "</b><br>",
              item, "<br>",
              "Cluster: ", cluster_label, "<br>",
              "Calories: ", round(calories, 0), "<br>",
              "Fat-calorie share: ", round(fat_ratio, 2), "<br>",
              "Sodium per calorie: ", round(sodium_density, 3)
            )
          ),
          alpha = 0.9,
          size  = 2
        ) +
        geom_segment(
          data        = load_df,
          aes(x = 0, y = 0, xend = xend, yend = yend),
          inherit.aes = FALSE,
          color       = "#6B7280",
          arrow       = arrow(length = unit(0.15, "cm"))
        ) +
        geom_text(
          data        = load_df,
          aes(x = label_x, y = label_y, label = label),
          inherit.aes = FALSE,
          color       = "#6B7280",
          size        = 3,
          vjust       = -0.3
        ) +
        scale_color_manual(
          values = col_vals,
          name   = "Cluster profile"
        ) +
        labs(
          x = labs_pc$x,
          y = labs_pc$y,
          title    = "PCA map of fast food items",
          subtitle = "Points show items within the selected restaurants and calorie range"
        ) +
        theme_minimal(base_size = 11) +
        theme(
          panel.grid.minor = element_blank(),
          plot.title       = element_text(face = "bold"),
          plot.subtitle    = element_text(color = "#6B7280"),
          axis.title.x     = element_text(color = "#6B7280"),
          axis.title.y     = element_text(color = "#6B7280")
        )
    )
    
    ggplotly(p, tooltip = "text") %>%
      layout(legend = list(title = list(text = "Cluster profile")))
  })
  
  # Cluster summary table: profile names, counts, mean calories
  output$clusterSummary <- renderTable({
    dat_plot <- plot_data()
    
    dat_plot %>%
      group_by(cluster_label) %>%
      summarise(
        n_items       = n(),
        mean_calories = mean(calories, na.rm = TRUE),
        .groups       = "drop"
      ) %>%
      rename(
        `Cluster profile` = cluster_label,
        `Number of items` = n_items,
        `Mean calories`   = mean_calories
      ) %>%
      arrange(desc(`Number of items`))
  }, striped = TRUE, bordered = TRUE, digits = 1)
  
  # Reset all controls to their default values
  observeEvent(input$reset, {
    updateSliderInput(
      session, "k",
      value = default_k
    )
    updateSelectInput(
      session, "restaurants",
      selected = default_restaurants
    )
    updateSliderInput(
      session, "cal_range",
      value = default_cal_range
    )
    updateCheckboxGroupInput(
      session, "features",
      selected = default_features
    )
  })
}

shinyApp(ui, server)

