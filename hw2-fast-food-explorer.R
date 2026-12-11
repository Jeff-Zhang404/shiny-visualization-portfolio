# ============================================================
# Fast Food Nutrition Explorer (Shiny)
# Sections:
#   - Section 1: Calories & Health
#   - Section 2: Protein & Trade-offs
#   - Section 3: Restaurant Strategies (Top X items + optional color by restaurant)
# Dataset required: fastfood.csv (same folder as this app.R)
# ============================================================

library(shiny)
library(ggplot2)
library(dplyr)
library(ggiraph)
library(scales)

# ---------- Palette ----------
primary_color   <- "#2563EB"  # blue
point_color     <- "#6B7280"  # gray
highlight_color <- "#E4572E"  # orange-red
grid_color      <- "#EFEFEF"
subtle_text     <- "#666666"

# Colors used by composition keys
comp_colors <- c(
  calories    = "#2563EB",
  total_fat   = "#F59E0B",
  trans_fat   = "#E4572E",
  sodium      = "#10B981",
  cholesterol = "#8B5CF6",
  protein     = "#6B7280",
  other_fat   = "#FBBF24"
)

# ---------- Generic helpers ----------
safe_range <- function(x) {
  rng <- range(x, na.rm = TRUE)
  if (any(!is.finite(rng))) c(0, 1) else rng
}

label_for <- function(key) {
  switch(key,
         "total_fat"   = "Total Fat",
         "trans_fat"   = "Trans Fat",
         "other_fat"   = "Other Fat",
         "sodium"      = "Sodium",
         "cholesterol" = "Cholesterol",
         "calories"    = "Calories",
         "protein"     = "Protein",
         key)
}

# ---------- Donut (pie) helper ----------
make_donut <- function(values_named, title = "Composition") {
  if (is.null(values_named)) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No composition to show") + theme_void())
  }
  ok <- is.finite(values_named) & values_named > 0
  values_named <- values_named[ok]
  if (length(values_named) == 0 || sum(values_named) <= 0) {
    return(ggplot() + annotate("text", x = 0, y = 0, label = "No composition to show") + theme_void())
  }
  df <- data.frame(
    key   = unname(names(values_named)),
    value = unname(as.numeric(values_named)),
    stringsAsFactors = FALSE
  )
  df <- df %>% arrange(desc(value))
  df$fill <- factor(df$key, levels = df$key)
  color_vals <- unname(comp_colors[match(levels(df$fill), names(comp_colors))])
  
  ggplot(df, aes(x = "", y = value, fill = fill)) +
    geom_col(width = 1, color = "white") +
    coord_polar("y", start = 0) +
    scale_fill_manual(
      values = color_vals,
      labels = function(x) vapply(x, label_for, character(1))
    ) +
    labs(title = title, fill = NULL) +
    theme_void(base_size = 13) +
    theme(
      legend.position = "right",
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14)
    )
}

# ---------- Scatter builder for ggiraph ----------
make_scatter <- function(df, xvar, yvar, subtitle, selected_id = NULL,
                         trend = c("linear","loess","none"),
                         title_prefix = "", width_svg = 10.5, height_svg = 5.6) {
  trend <- match.arg(trend)
  x_label      <- label_for(xvar)
  target_label <- label_for(yvar)
  
  if (nrow(df) == 0) {
    p_empty <- ggplot() +
      annotate("text", x = 0, y = 0, size = 5,
               label = "No items match your filters.\nTry expanding the range or choosing a different option.") +
      theme_void()
    return(girafe(ggobj = p_empty, width_svg = width_svg, height_svg = height_svg))
  }
  
  to_chr <- function(v) {
    v[!is.finite(v)] <- NA
    v <- ifelse(is.na(v), "NA", v)
    enc2utf8(as.character(v))
  }
  
  plot_df <- df %>%
    mutate(x = .data[[xvar]], y = .data[[yvar]]) %>%
    filter(is.finite(x), is.finite(y)) %>%
    mutate(
      .data_id     = as.character(.data_id),
      tooltip_text = enc2utf8(paste0(
        item, "\n", x_label, ": ", to_chr(x), "\n",
        target_label, ": ", to_chr(y)
      ))
    )
  
  if (nrow(plot_df) == 0) {
    p_empty <- ggplot() +
      annotate("text", x = 0, y = 0, size = 5,
               label = "No items match your filters after removing invalid values.") +
      theme_void()
    return(girafe(ggobj = p_empty, width_svg = width_svg, height_svg = height_svg))
  }
  
  p <- ggplot(plot_df, aes(x = x, y = y)) +
    geom_point_interactive(aes(tooltip = tooltip_text, data_id = .data_id),
                           size = 2.6, alpha = 0.55, color = point_color) +
    labs(title = paste(title_prefix, target_label),
         subtitle = subtitle, x = x_label, y = target_label) +
    theme_minimal(base_size = 14) +
    theme(panel.grid.minor  = element_blank(),
          panel.grid.major  = element_line(color = grid_color),
          plot.subtitle      = element_text(colour = subtle_text))
  
  if (!is.null(selected_id) && selected_id %in% plot_df$.data_id) {
    sel_df <- plot_df[plot_df$.data_id == selected_id, , drop = FALSE]
    p <- p + geom_point(data = sel_df, aes(x = x, y = y),
                        color = highlight_color, fill = highlight_color,
                        size = 3.8, alpha = 0.95, shape = 21, stroke = 1.2)
  }
  
  if (trend == "linear") {
    p <- p + geom_smooth(method = "lm", se = FALSE, linewidth = 1.2, color = primary_color, na.rm = TRUE)
  } else if (trend == "loess") {
    p <- p + geom_smooth(method = "loess", se = FALSE, span = 0.8, linewidth = 1.2, color = primary_color, na.rm = TRUE)
  }
  
  suppressWarnings(girafe(
    ggobj = p, width_svg = width_svg, height_svg = height_svg,
    options = list(
      opts_hover(css = paste0("fill:", primary_color, ";stroke:", primary_color, ";stroke-width:1.5; r:4.5pt;")),
      opts_tooltip(css = "opacity:.98;"),
      opts_zoom(max = 1),
      opts_selection(type = "single", only_shiny = TRUE)
    )
  ))
}

# ---------- Section 3 helpers (Top-X bar) ----------
metric_label <- function(key) {
  switch(key,
         "calories"    = "Calories",
         "protein"     = "Protein",
         "total_fat"   = "Total Fat",
         "trans_fat"   = "Trans Fat",
         "sodium"      = "Sodium",
         "cholesterol" = "Cholesterol",
         key)
}

build_top_items <- function(df, metric, restaurant_choice, top_n = 5, direction = "desc") {
  # scope by restaurant if chosen
  if (!is.null(restaurant_choice) && restaurant_choice != "All restaurants") {
    df <- df %>% dplyr::filter(restaurant == restaurant_choice)
  }
  # keep valid metric rows and build label/value
  df <- df %>%
    dplyr::filter(is.finite(.data[[metric]])) %>%
    dplyr::mutate(
      metric_value = as.numeric(.data[[metric]]),
      item_label   = paste0(item, "  —  ", restaurant)
    )
  if (nrow(df) == 0) {
    return(df[0, c("item_label","metric_value","restaurant"), drop = FALSE])
  }
  
  # simple, explicit ordering to avoid across/if nesting issues
  if (identical(direction, "asc")) {
    df <- dplyr::arrange(df, metric_value)
  } else {
    df <- dplyr::arrange(df, dplyr::desc(metric_value))
  }
  
  df <- utils::head(df, n = min(top_n, nrow(df)))
  df
}

# allow optional fill by a discrete variable (e.g., restaurant); legend at bottom
make_top_bar <- function(df, title_txt, subtitle_txt,
                         fill_var = NULL, width_svg = 10.5, height_svg = 5.6) {
  if (nrow(df) == 0) {
    p_empty <- ggplot() +
      annotate("text", x = 0, y = 0, size = 5,
               label = "No items match your current filters.\nTry a different restaurant or metric.") +
      theme_void()
    return(girafe(ggobj = p_empty, width_svg = width_svg, height_svg = height_svg))
  }
  
  plot_df <- df %>%
    dplyr::mutate(
      item_label = enc2utf8(item_label),
      tooltip    = enc2utf8(paste0(item_label, "\nValue: ", metric_value))
    )
  
  use_legend <- !is.null(fill_var) && fill_var %in% names(plot_df)
  
  aes_base <- aes(x = reorder(item_label, metric_value), y = metric_value)
  
  if (use_legend) {
    p <- ggplot(plot_df, aes_base) +
      geom_col_interactive(aes_string(tooltip = "tooltip", fill = fill_var), alpha = 0.90)
  } else {
    p <- ggplot(plot_df, aes_base) +
      geom_col_interactive(aes(tooltip = tooltip), fill = primary_color, alpha = 0.85)
  }
  
  p <- p +
    coord_flip() +
    theme_minimal(base_size = 14) +
    theme(
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = grid_color),
      axis.title.y     = element_blank(),
      legend.position  = if (use_legend) "bottom" else "none",
      legend.box       = "horizontal",
      legend.margin    = margin(0, 0, 0, 0),
      legend.box.margin= margin(4, 0, 0, 0),
      plot.margin      = margin(5.5, 5.5, 5.5, 5.5)
    ) +
    guides(fill = if (use_legend) guide_legend(nrow = 1, byrow = TRUE, title = NULL) else "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.02))) +
    labs(title = title_txt, subtitle = subtitle_txt, y = "Value")
  
  girafe(
    ggobj = p, width_svg = width_svg, height_svg = height_svg,
    options = list(
      opts_hover(css = paste0("filter:brightness(0.9);stroke:", highlight_color, ";stroke-width:1.0;")),
      opts_tooltip(css = "opacity:.98;"),
      opts_zoom(max = 1),
      opts_selection(type = "none")
    )
  )
}

# ---------- Data ----------
if (!file.exists("fastfood.csv")) {
  stop("fastfood.csv not found in the working directory. Please place the dataset alongside app.R.")
}
fastfood <- read.csv("fastfood.csv", stringsAsFactors = FALSE)
fastfood <- fastfood %>% mutate(global_id = seq_len(n()))

# ============================== UI ===============================
ui <- tagList(
  tags$head(
    tags$style(HTML("
      .hero-wrap, .navbar .container-fluid, .page-wrap {
        max-width: 1200px; margin: 0 auto; padding-left: 12px; padding-right: 12px;
      }
      .hero-wrap { margin-top: 28px; margin-bottom: 10px; }
      .hero-title { font-size: 32px; font-weight: 700; margin: 0 0 6px 0; text-align: left; }
      .hero-sub   { color:#6b7280; margin: 0 0 10px 0; text-align: left; }

      .navbar { background: transparent; border: 0; }
      .navbar:after { content:''; display:block; height:1px; background:#f3f4f6; }
      .navbar-nav > li > a { color:#374151; }
      .navbar-nav > li > a:hover { background:transparent; color:#111827; }
      .navbar-nav > .active > a,
      .navbar-nav > .active > a:focus,
      .navbar-nav > .active > a:hover {
        background: transparent; color:#111827; border-bottom: 2px solid #2563EB;
      }

      .section-h2 { font-size: 22px; font-weight: 600; margin: 16px 0 10px; }

      .page-wrap { margin: 18px auto; }
      .cards-row { display: flex; gap: 18px; align-items: stretch; }
      .card { border: 1px solid #eaeaea; border-radius: 12px; background:#fff; }
      .card.controls { width: 300px; padding: 18px 20px; }
      .card.chart    { flex: 1; padding: 14px 16px; }

      .note { color:#6b7280; font-size:13px; margin-top:6px; }

      .detail-title { font-weight:600; margin:8px 0 4px 0; }
      .detail-row   { display:flex; gap:16px; align-items:flex-start; margin-top:8px; }
      .detail-col   { flex:1; }

      table.clicked-table { font-size:14px; width:100%; }
      table.clicked-table td, table.clicked-table th { padding:6px 8px; border-bottom:1px solid #f1f1f1; }

      .girafe_container_svg svg, .shiny-plot-output { cursor: default !important; }

      .form-group { margin-bottom: 18px; }
      .control-section { padding-top:10px; margin-top:8px; border-top:1px solid #f0f0f0; }

      @media (max-width: 900px) {
        .cards-row { flex-direction: column; }
        .card.controls { width: 100%; }
        .form-group { margin-bottom: 16px; }
        .detail-row { flex-direction: column; }
      }
    "))
  ),
  
  # Dynamic header
  div(class = "hero-wrap",
      h1(class = "hero-title", textOutput("hero_title")),
      p(class = "hero-sub",   textOutput("hero_sub"))
  ),
  
  navbarPage(
    title = NULL, id = "top_nav",
    
    # -------- Section 1 --------
    tabPanel(
      title = "Section 1 · Calories & Health", value = "s1",
      div(class = "page-wrap",
          h2(class = "section-h2", "Section 1 · Calories & Health"),
          div(class = "cards-row",
              
              div(class = "card controls",
                  h4("Controls"),
                  div(
                    selectInput("s1_restaurant", "Restaurant:",
                                choices = c("All restaurants", sort(unique(fastfood$restaurant))),
                                selected = "All restaurants")
                  ),
                  div(class = "control-section",
                      selectInput("s1_y", "Nutrient compared with Calories:",
                                  choices = c("Total Fat"   = "total_fat",
                                              "Trans Fat"   = "trans_fat",
                                              "Sodium"      = "sodium",
                                              "Cholesterol" = "cholesterol"),
                                  selected = "total_fat")
                  ),
                  div(class = "control-section",
                      selectInput("s1_trend", "Trend line:",
                                  choices = c("Linear (OLS)" = "linear",
                                              "LOESS (smooth)" = "loess",
                                              "None" = "none"),
                                  selected = "linear"),
                      sliderInput("s1_cal_range", "Calories range:",
                                  min = safe_range(fastfood$calories)[1],
                                  max = safe_range(fastfood$calories)[2],
                                  value = safe_range(fastfood$calories),
                                  step = 10),
                      actionButton("s1_clear", "Clear", class = "btn btn-outline-secondary")
                  )
              ),
              
              div(class = "card chart",
                  girafeOutput("s1_scatter", width = "100%", height = "520px"),
                  div(class = "note", "Note: changing filters clears the selected item."),
                  uiOutput("s1_detail_table"),
                  uiOutput("s1_detail_donuts")
              )
          )
      )
    ),
    
    # -------- Section 2 --------
    tabPanel(
      title = "Section 2 · Protein & Trade-offs", value = "s2",
      div(class = "page-wrap",
          h2(class = "section-h2", "Section 2 · Protein & Trade-offs"),
          div(class = "cards-row",
              
              div(class = "card controls",
                  h4("Controls"),
                  div(
                    selectInput("s2_restaurant", "Restaurant:",
                                choices = c("All restaurants", sort(unique(fastfood$restaurant))),
                                selected = "All restaurants")
                  ),
                  div(class = "control-section",
                      selectInput("s2_y", "Nutrient compared with Protein:",
                                  choices = c("Total Fat"   = "total_fat",
                                              "Trans Fat"   = "trans_fat",
                                              "Cholesterol" = "cholesterol",
                                              "Calories"    = "calories"),
                                  selected = "total_fat")
                  ),
                  div(class = "control-section",
                      selectInput("s2_trend", "Trend line:",
                                  choices = c("Linear (OLS)" = "linear",
                                              "LOESS (smooth)" = "loess",
                                              "None" = "none"),
                                  selected = "linear"),
                      sliderInput("s2_pro_range", "Protein range:",
                                  min = safe_range(fastfood$protein)[1],
                                  max = safe_range(fastfood$protein)[2],
                                  value = safe_range(fastfood$protein),
                                  step = 1),
                      actionButton("s2_clear", "Clear", class = "btn btn-outline-secondary")
                  )
              ),
              
              div(class = "card chart",
                  girafeOutput("s2_scatter", width = "100%", height = "520px"),
                  div(class = "note", "Note: changing filters clears the selected item."),
                  uiOutput("s2_detail_table"),
                  uiOutput("s2_detail_donuts")
              )
          )
      )
    ),
    
    # -------- Section 3 --------
    tabPanel(
      title = "Section 3 · Restaurant Strategies", value = "s3",
      div(class = "page-wrap",
          h2(class = "section-h2", "Section 3 · Restaurant Strategies"),
          div(class = "cards-row",
              
              div(class = "card controls",
                  h4("Controls"),
                  selectInput("s3_restaurant", "Restaurant:",
                              choices = c("All restaurants", sort(unique(fastfood$restaurant))),
                              selected = "All restaurants"),
                  div(class = "control-section",
                      selectInput("s3_metric", "Metric to rank:",
                                  choices = c("Calories"    = "calories",
                                              "Protein"     = "protein",
                                              "Total Fat"   = "total_fat",
                                              "Trans Fat"   = "trans_fat",
                                              "Sodium"      = "sodium",
                                              "Cholesterol" = "cholesterol"),
                                  selected = "calories")
                  ),
                  div(class = "control-section",
                      selectInput("s3_direction", "Order:",
                                  choices = c("Highest first" = "desc",
                                              "Lowest first"  = "asc"),
                                  selected = "desc"),
                      checkboxInput("s3_color_by_rest", "Color by restaurant (All only)", value = FALSE),
                      sliderInput("s3_topn", "Top X items:", min = 3, max = 20, value = 5, step = 1),
                      actionButton("s3_clear", "Clear", class = "btn btn-outline-secondary")
                  )
              ),
              
              div(class = "card chart",
                  girafeOutput("s3_bar", width = "100%", height = "520px"),
                  div(class = "note",
                      "Tip: When a restaurant is selected, the chart ranks items within that brand; ",
                      "when 'All restaurants' is selected, it ranks across all items.")
              )
          )
      )
    )
  )
)

# ============================= SERVER =============================
server <- function(input, output, session) {
  
  # Dynamic header text
  output$hero_title <- renderText({
    if (identical(input$top_nav, "s2")) "Is Higher-Protein Food Necessarily Healthier?"
    else if (identical(input$top_nav, "s3")) "How Do Restaurants Differ in Nutrition Strategies?"
    else "Is Lower-Calorie Food Truly Healthier?"
  })
  output$hero_sub <- renderText({
    if (identical(input$top_nav, "s2"))
      "Explore how protein relates to total fat, cholesterol, trans fat, and calories for fast-food menu items."
    else if (identical(input$top_nav, "s3"))
      "Rank top items by a chosen metric within a restaurant or across all restaurants."
    else
      "Explore how calories relate to total fat, trans fat, sodium, and cholesterol for fast-food menu items."
  })
  
  # -------- Section 1 --------
  s1_selected <- reactiveVal(NULL)
  
  s1_filtered <- reactive({
    df <- fastfood %>%
      filter(!is.na(calories),
             calories >= input$s1_cal_range[1],
             calories <= input$s1_cal_range[2])
    if (input$s1_restaurant != "All restaurants") df <- df %>% filter(restaurant == input$s1_restaurant)
    df
  })
  
  s1_subtitle <- reactive({
    df <- s1_filtered()
    scope <- if (input$s1_restaurant == "All restaurants") "All restaurants"
    else paste("Restaurant:", input$s1_restaurant)
    if (nrow(df) < 3) paste0(scope, " · n=", nrow(df)) else {
      r <- suppressWarnings(cor(df$calories, df[[input$s1_y]], use = "complete.obs"))
      paste0(scope, " · n=", nrow(df), " · r=", sprintf("%.2f", r))
    }
  })
  
  s1_plot_data <- reactive({
    s1_filtered() %>% mutate(.data_id = as.character(global_id))
  })
  
  observeEvent(input$s1_scatter_selected, {
    sel <- input$s1_scatter_selected
    df  <- s1_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) s1_selected(sel)
  }, ignoreInit = TRUE)
  
  observeEvent(list(input$s1_restaurant, input$s1_y, input$s1_cal_range, input$s1_trend), {
    s1_selected(NULL)
  }, ignoreInit = TRUE)
  
  output$s1_scatter <- renderGirafe({
    df <- s1_plot_data()
    make_scatter(
      df           = df,
      xvar         = "calories",
      yvar         = input$s1_y,
      subtitle     = s1_subtitle(),
      selected_id  = s1_selected(),
      trend        = input$s1_trend,
      title_prefix = "Calories vs "
    )
  })
  
  output$s1_detail_table <- renderUI({
    sel <- s1_selected()
    df  <- s1_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) {
      tagList(
        div(class = "detail-title", "Selected item"),
        tableOutput("s1_selected_table")
      )
    } else {
      tagList(
        div(class = "detail-title", "Average composition"),
        div(class = "note", "Computed over current filters; select a point to see item-specific composition.")
      )
    }
  })
  
  output$s1_selected_table <- renderTable({
    sel <- s1_selected()
    df  <- s1_plot_data()
    if (is.null(sel) || !sel %in% df$.data_id) return(NULL)
    row  <- df[df$.data_id == sel, ]
    ylab <- label_for(input$s1_y)
    out  <- data.frame(
      Item       = row$item,
      Restaurant = row$restaurant,
      Calories   = row$calories,
      check.names = FALSE
    )
    out[[ylab]] <- row[[input$s1_y]]
    out
  }, striped = TRUE, bordered = FALSE, spacing = "xs")
  
  output$s1_detail_donuts <- renderUI({
    div(class = "detail-row",
        div(class = "detail-col", plotOutput("s1_comp_overall", height = "260px")),
        div(class = "detail-col", plotOutput("s1_comp_fat",     height = "260px"))
    )
  })
  
  output$s1_comp_overall <- renderPlot({
    sel <- s1_selected()
    df  <- s1_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) {
      row <- df[df$.data_id == sel, ]
      vals <- c(
        calories  = suppressWarnings(as.numeric(row$calories)),
        total_fat = suppressWarnings(as.numeric(row$total_fat)),
        trans_fat = suppressWarnings(as.numeric(row$trans_fat)),
        sodium    = suppressWarnings(as.numeric(row$sodium)),
        protein   = suppressWarnings(as.numeric(row$protein))
      )
      return(make_donut(vals, title = "Overall composition (selected item)"))
    }
    agg <- df %>% summarise(
      calories  = mean(calories,  na.rm = TRUE),
      total_fat = mean(total_fat,  na.rm = TRUE),
      trans_fat = mean(trans_fat,  na.rm = TRUE),
      sodium    = mean(sodium,     na.rm = TRUE),
      protein   = mean(protein,    na.rm = TRUE)
    )
    vals <- as.numeric(agg[1, ]); names(vals) <- names(agg)
    make_donut(vals, title = "Overall composition (average)")
  })
  
  output$s1_comp_fat <- renderPlot({
    sel <- s1_selected()
    df  <- s1_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) {
      row <- df[df$.data_id == sel, ]
      tf  <- suppressWarnings(as.numeric(row$trans_fat));  if (!is.finite(tf)) tf <- 0
      tfat<- suppressWarnings(as.numeric(row$total_fat));  if (!is.finite(tfat)) tfat <- 0
      other <- max(tfat - tf, 0)
      vals <- c(trans_fat = tf, other_fat = other)
      return(make_donut(vals, title = "Fat breakdown (selected item)"))
    }
    agg <- df %>% summarise(
      trans_fat = mean(trans_fat, na.rm = TRUE),
      total_fat = mean(total_fat, na.rm = TRUE)
    )
    tf   <- as.numeric(agg$trans_fat[1]); if (!is.finite(tf)) tf <- 0
    tfat <- as.numeric(agg$total_fat[1]); if (!is.finite(tfat)) tfat <- 0
    other <- max(tfat - tf, 0)
    vals <- c(trans_fat = tf, other_fat = other)
    make_donut(vals, title = "Fat breakdown (average)")
  })
  
  observeEvent(input$s1_clear, {
    updateSelectInput(session, "s1_restaurant", selected = "All restaurants")
    updateSelectInput(session, "s1_y",          selected = "total_fat")
    updateSelectInput(session, "s1_trend",      selected = "linear")
    updateSliderInput(session, "s1_cal_range",  value = safe_range(fastfood$calories))
    s1_selected(NULL)
  })
  
  # -------- Section 2 --------
  s2_selected <- reactiveVal(NULL)
  
  s2_filtered <- reactive({
    df <- fastfood %>%
      filter(!is.na(protein),
             protein >= input$s2_pro_range[1],
             protein <= input$s2_pro_range[2])
    if (input$s2_restaurant != "All restaurants") df <- df %>% filter(restaurant == input$s2_restaurant)
    df
  })
  
  s2_subtitle <- reactive({
    df <- s2_filtered()
    scope <- if (input$s2_restaurant == "All restaurants") "All restaurants"
    else paste("Restaurant:", input$s2_restaurant)
    if (nrow(df) < 3) paste0(scope, " · n=", nrow(df)) else {
      r <- suppressWarnings(cor(df$protein, df[[input$s2_y]], use = "complete.obs"))
      paste0(scope, " · n=", nrow(df), " · r=", sprintf("%.2f", r))
    }
  })
  
  s2_plot_data <- reactive({
    s2_filtered() %>% mutate(.data_id = as.character(global_id))
  })
  
  observeEvent(input$s2_scatter_selected, {
    sel <- input$s2_scatter_selected
    df  <- s2_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) s2_selected(sel)
  }, ignoreInit = TRUE)
  
  observeEvent(list(input$s2_restaurant, input$s2_y, input$s2_pro_range, input$s2_trend), {
    s2_selected(NULL)
  }, ignoreInit = TRUE)
  
  output$s2_scatter <- renderGirafe({
    df <- s2_plot_data()
    make_scatter(
      df           = df,
      xvar         = "protein",
      yvar         = input$s2_y,
      subtitle     = s2_subtitle(),
      selected_id  = s2_selected(),
      trend        = input$s2_trend,
      title_prefix = "Protein vs "
    )
  })
  
  output$s2_detail_table <- renderUI({
    sel <- s2_selected()
    df  <- s2_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) {
      tagList(
        div(class = "detail-title", "Selected item"),
        tableOutput("s2_selected_table")
      )
    } else {
      tagList(
        div(class = "detail-title", "Average composition"),
        div(class = "note", "Computed over current filters; select a point to see item-specific composition.")
      )
    }
  })
  
  output$s2_selected_table <- renderTable({
    sel <- s2_selected()
    df  <- s2_plot_data()
    if (is.null(sel) || !sel %in% df$.data_id) return(NULL)
    row  <- df[df$.data_id == sel, ]
    ylab <- label_for(input$s2_y)
    out  <- data.frame(
      Item       = row$item,
      Restaurant = row$restaurant,
      Protein    = row$protein,
      check.names = FALSE
    )
    out[[ylab]] <- row[[input$s2_y]]
    out
  }, striped = TRUE, bordered = FALSE, spacing = "xs")
  
  output$s2_detail_donuts <- renderUI({
    div(class = "detail-row",
        div(class = "detail-col", plotOutput("s2_comp_overall", height = "260px")),
        div(class = "detail-col", plotOutput("s2_comp_fat",     height = "260px"))
    )
  })
  
  output$s2_comp_overall <- renderPlot({
    sel <- s2_selected()
    df  <- s2_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) {
      row <- df[df$.data_id == sel, ]
      vals <- c(
        protein     = suppressWarnings(as.numeric(row$protein)),
        total_fat   = suppressWarnings(as.numeric(row$total_fat)),
        cholesterol = suppressWarnings(as.numeric(row$cholesterol)),
        calories    = suppressWarnings(as.numeric(row$calories)),
        trans_fat   = suppressWarnings(as.numeric(row$trans_fat))
      )
      vals <- vals[!is.na(vals)]
      return(make_donut(vals, title = "Overall composition (selected item)"))
    }
    agg <- df %>% summarise(
      protein     = mean(protein,     na.rm = TRUE),
      total_fat   = mean(total_fat,   na.rm = TRUE),
      cholesterol = mean(cholesterol, na.rm = TRUE),
      calories    = mean(calories,    na.rm = TRUE),
      trans_fat   = mean(trans_fat,   na.rm = TRUE)
    )
    vals <- as.numeric(agg[1, ]); names(vals) <- names(agg)
    vals <- vals[is.finite(vals)]
    make_donut(vals, title = "Overall composition (average)")
  })
  
  output$s2_comp_fat <- renderPlot({
    sel <- s2_selected()
    df  <- s2_plot_data()
    if (!is.null(sel) && sel %in% df$.data_id) {
      row <- df[df$.data_id == sel, ]
      tf  <- suppressWarnings(as.numeric(row$trans_fat));  if (!is.finite(tf)) tf <- 0
      tfat<- suppressWarnings(as.numeric(row$total_fat));  if (!is.finite(tfat)) tfat <- 0
      other <- max(tfat - tf, 0)
      vals <- c(trans_fat = tf, other_fat = other)
      return(make_donut(vals, title = "Fat breakdown (selected item)"))
    }
    agg <- df %>% summarise(
      trans_fat = mean(trans_fat, na.rm = TRUE),
      total_fat = mean(total_fat, na.rm = TRUE)
    )
    tf   <- as.numeric(agg$trans_fat[1]); if (!is.finite(tf)) tf <- 0
    tfat <- as.numeric(agg$total_fat[1]); if (!is.finite(tfat)) tfat <- 0
    other <- max(tfat - tf, 0)
    vals <- c(trans_fat = tf, other_fat = other)
    make_donut(vals, title = "Fat breakdown (average)")
  })
  
  observeEvent(input$s2_clear, {
    updateSelectInput(session, "s2_restaurant", selected = "All restaurants")
    updateSelectInput(session, "s2_y",          selected = "total_fat")
    updateSelectInput(session, "s2_trend",      selected = "linear")
    updateSliderInput(session, "s2_pro_range",  value = safe_range(fastfood$protein))
    s2_selected(NULL)
  })
  
  # -------- Section 3 --------
  s3_filtered <- reactive({
    metric <- req(input$s3_metric)
    ff <- fastfood
    ff <- ff[is.finite(suppressWarnings(as.numeric(ff[[metric]]))), , drop = FALSE]
    ff
  })
  
  s3_top_df <- reactive({
    build_top_items(
      df = s3_filtered(),
      metric = req(input$s3_metric),
      restaurant_choice = input$s3_restaurant,
      top_n = input$s3_topn,
      direction = input$s3_direction
    )
  })
  
  s3_subtitle <- reactive({
    scope <- if (input$s3_restaurant == "All restaurants") "All restaurants"
    else paste("Restaurant:", input$s3_restaurant)
    paste0(scope, " · metric: ", metric_label(input$s3_metric))
  })
  
  output$s3_bar <- renderGirafe({
    fill_var <- NULL
    if (isTRUE(input$s3_color_by_rest) && identical(input$s3_restaurant, "All restaurants")) {
      fill_var <- "restaurant"  # color encodes brand only in global scope
    }
    make_top_bar(
      df = s3_top_df(),
      title_txt = paste0("Top ", input$s3_topn, " items by ", metric_label(input$s3_metric)),
      subtitle_txt = s3_subtitle(),
      fill_var = fill_var
    )
  })
  
  observeEvent(input$s3_clear, {
    updateSelectInput(session, "s3_restaurant", selected = "All restaurants")
    updateSelectInput(session, "s3_metric",     selected = "calories")
    updateSelectInput(session, "s3_direction",  selected = "desc")
    updateCheckboxInput(session, "s3_color_by_rest", value = FALSE)
    updateSliderInput(session, "s3_topn",       value = 5)
  })
}

shinyApp(ui = ui, server = server)








