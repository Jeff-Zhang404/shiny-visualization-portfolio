# ------------------------------------------------------------
# Cheese Fat Percentage Explorer (x categories retained)
# ------------------------------------------------------------

library(shiny)
library(readr)
library(dplyr)
library(ggplot2)
library(stringr)
library(tidyr)
library(forcats)
library(scales)
library(plotly)
library(purrr)

# ---------------- Data ----------------
# Load the local copy of the TidyTuesday cheese dataset
cheeses_raw <- readr::read_csv(
  "cheeses.csv",
  show_col_types = FALSE
)

# ---------------- Helpers ----------------
# Parse fat_content column into numeric fat percentage
parse_fat_pct <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x[x %in% c("", "na", "n/a")] <- NA_character_
  out <- rep(NA_real_, length(x))
  idx_mg <- which(!is.na(x) & str_detect(x, "mg\\s*/\\s*100g"))
  if (length(idx_mg)) {
    mg <- suppressWarnings(as.numeric(str_extract(x[idx_mg], "\\d+")))
    out[idx_mg] <- mg / 1000
  }
  idx_range <- which(!is.na(x) & str_detect(x, "\\d+\\s*[-–]\\s*\\d+"))
  if (length(idx_range)) {
    nums <- str_extract_all(x[idx_range], "\\d+")
    safe_mean <- function(v) {
      v <- suppressWarnings(as.numeric(v))
      if (length(v) >= 2 && all(is.finite(v[1:2]))) mean(v[1:2])
      else if (length(v) >= 1 && is.finite(v[1])) v[1]
      else NA_real_
    }
    out[idx_range] <- vapply(nums, safe_mean, numeric(1))
  }
  idx_percent <- which(!is.na(x) & str_detect(x, "\\d+\\s*%"))
  idx_percent <- setdiff(idx_percent, c(idx_mg, idx_range))
  if (length(idx_percent)) {
    out[idx_percent] <- as.numeric(str_extract(x[idx_percent], "\\d+"))
  }
  idx_number <- which(!is.na(x) & str_detect(x, "^\\s*\\d+\\s*$"))
  idx_number <- setdiff(idx_number, c(idx_mg, idx_range, idx_percent))
  if (length(idx_number)) {
    out[idx_number] <- as.numeric(str_extract(x[idx_number], "\\d+"))
  }
  out
}

# Extract first token from comma-/semicolon-separated text
first_token <- function(v) {
  v %>%
    tolower() %>%
    str_replace_all("\\s+", " ") %>%
    str_trim() %>%
    str_replace(";", ",") %>%
    str_split_fixed(",", 2) %>%
    .[, 1] %>%
    str_trim()
}

# Convert text to logical TRUE/FALSE
coerce_logical <- function(v) {
  if (is.logical(v)) return(v)
  lv <- tolower(as.character(v))
  ifelse(lv %in% c("true","t","yes","1"), TRUE,
         ifelse(lv %in% c("false","f","no","0"), FALSE, NA))
}

# Map color text to approximate hex color
map_cheese_hex <- function(colname) {
  cn <- tolower(trimws(as.character(colname)))
  cn <- str_replace_all(cn, "-", " ")
  key <- c(
    "white" = "#f5f5f5",
    "ivory" = "#f2efe5",
    "cream" = "#efe7d1",
    "pale yellow" = "#fff2a8",
    "yellow" = "#ffd84d",
    "orange" = "#ff9f43",
    "blue" = "#6aa7ff",
    "brown" = "#9c744a",
    "gold" = "#e6b800"
  )
  base <- dplyr::case_when(
    str_detect(cn, "pale yellow") ~ "pale yellow",
    str_detect(cn, "ivory") ~ "ivory",
    str_detect(cn, "cream") ~ "cream",
    str_detect(cn, "orange") ~ "orange",
    str_detect(cn, "blue") ~ "blue",
    str_detect(cn, "brown") ~ "brown",
    str_detect(cn, "gold") ~ "gold",
    str_detect(cn, "yellow") ~ "yellow",
    str_detect(cn, "white") ~ "white",
    TRUE ~ NA_character_
  )
  res <- key[base]
  res[is.na(res)] <- "#9aa3a8"
  unname(res)
}

# Add % sign for y-axis labels
pct_lab <- function(x) paste0(x, "%")

# Tokenize comma-/semicolon-separated flavor/aroma lists
tokenize_vec <- function(v) {
  v <- tolower(as.character(v))
  v <- str_replace_all(v, "[/|;]", ",")
  v <- str_replace_all(v, "\\s+", " ")
  v <- str_trim(v)
  purrr::map(strsplit(v, ","), function(x) {
    t <- trimws(x)
    t <- t[t != "" & t != "na"]
    unique(t)
  })
}

# ---------------- Clean ----------------
# Prepare main dataset and derived columns
cheese <- cheeses_raw %>%
  mutate(
    fat_pct       = parse_fat_pct(fat_content),
    type_main     = first_token(type),
    texture_main  = first_token(texture),
    vegetarian    = coerce_logical(vegetarian) %>% tidyr::replace_na(FALSE),
    color_hex     = map_cheese_hex(color),
    flavor_set    = tokenize_vec(flavor),
    aroma_set     = tokenize_vec(aroma)
  )

# Base data with non-missing fat content
cheese_base <- cheese %>% filter(!is.na(fat_pct))

# Bounds used by y-scale and the slider
FAT_MIN <- floor(min(cheese_base$fat_pct, na.rm = TRUE))
Y_MAX   <- ceiling(max(cheese_base$fat_pct, na.rm = TRUE))

# ---------------- X ordering ----------------
# Compute global order for Type and Texture (descending mean fat%)
ord_type <- cheese_base %>%
  filter(!is.na(type_main)) %>%
  group_by(type_main) %>%
  summarise(m = mean(fat_pct, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(m), type_main) %>%
  pull(type_main)

ord_texture <- cheese_base %>%
  filter(!is.na(texture_main)) %>%
  group_by(texture_main) %>%
  summarise(m = mean(fat_pct, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(m), texture_main) %>%
  pull(texture_main)

# Flavor and aroma choices for selectize inputs
flavor_choices <- cheese_base$flavor_set %>% unlist() %>% unique() %>% sort()
aroma_choices  <- cheese_base$aroma_set  %>% unlist() %>% unique() %>% sort()

# ---------------- UI ----------------
ui <- fluidPage(
  titlePanel("Cheese Fat Percentage Explorer"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      radioButtons("xvar", "X axis:",
                   choices = c("Type" = "type", "Texture" = "texture"),
                   selected = "type"),
      checkboxInput("filterVegetarian", "Filter Vegetarian only", value = FALSE),
      selectizeInput("flavorSel", "Filter by Flavor (OR within):",
                     choices = flavor_choices, multiple = TRUE,
                     options = list(placeholder = "Select one or more flavors")),
      selectizeInput("aromaSel", "Filter by Aroma (OR within):",
                     choices = aroma_choices, multiple = TRUE,
                     options = list(placeholder = "Select one or more aromas")),
      sliderInput("fatRange", "Fat % range:",
                  min = FAT_MIN,
                  max = Y_MAX,
                  value = c(0, Y_MAX)),
      actionButton("clearBtn", "Clear filters"),
      helpText("Filters combine as intersection: Vegetarian AND (any Flavor) AND (any Aroma).")
    ),
    mainPanel(
      plotlyOutput("scatter", height = "680px"),
      tags$hr(),
      uiOutput("detailBox")
    )
  )
)

# ---------------- Theme ----------------
bg_theme <- function() {
  theme_minimal(base_size = 13) +
    theme(
      plot.background  = element_rect(fill = "#c2c8d2", color = NA),
      panel.background = element_rect(fill = "#c2c8d2", color = NA),
      panel.grid.major = element_line(color = "#aab3bf"),
      panel.grid.minor = element_blank(),
      axis.text.x = element_text(angle = 15, hjust = 1)
    )
}

# ---------------- Server ----------------
server <- function(input, output, session) {
  selected_key <- reactiveVal(NULL)
  
  # Clear button resets all filters including slider
  observeEvent(input$clearBtn, {
    updateCheckboxInput(session, "filterVegetarian", value = FALSE)
    updateSelectizeInput(session, "flavorSel", selected = character(0))
    updateSelectizeInput(session, "aromaSel",  selected = character(0))
    updateSliderInput(session, "fatRange", value = c(FAT_MIN, Y_MAX))
    selected_key(NULL)
  })
  
  observeEvent(input$xvar, { selected_key(NULL) })
  
  # Apply filters
  filt_data <- reactive({
    dat <- cheese_base %>%
      filter(between(fat_pct, input$fatRange[1], input$fatRange[2]))
    if (input$filterVegetarian) dat <- dat %>% filter(vegetarian)
    if (length(input$flavorSel)) {
      dat <- dat %>% filter(map_lgl(flavor_set, ~ length(intersect(.x, input$flavorSel)) > 0))
    }
    if (length(input$aromaSel)) {
      dat <- dat %>% filter(map_lgl(aroma_set, ~ length(intersect(.x, input$aromaSel)) > 0))
    }
    dat
  })
  
  # Prep plot data (ordered factor + row id)
  plot_data <- reactive({
    dat <- filt_data()
    if (input$xvar == "type") {
      dat <- dat %>% mutate(xcat = factor(first_token(type_main), levels = ord_type))
    } else {
      dat <- dat %>% mutate(xcat = factor(first_token(texture_main), levels = ord_texture))
    }
    dat %>% mutate(row_id = dplyr::row_number())
  })
  
  # Plot
  output$scatter <- renderPlotly({
    dat <- plot_data()
    validate(
      need(nrow(dat) > 0,
           "No cheeses match your current filters. Try clearing Vegetarian/Flavor/Aroma or widening the Fat% range.")
    )
    
    x_label <- if (input$xvar == "type") "Cheese type" else "Texture"
    
    # Tooltip: show chosen x dimension once; show the other dimension separately
    if (input$xvar == "type") {
      chosen_line <- paste0("Type: ", as.character(dat$xcat))
      other_line  <- paste0("Texture: ", dat$texture_main)
    } else {
      chosen_line <- paste0("Texture: ", as.character(dat$xcat))
      other_line  <- paste0("Type: ", dat$type_main)
    }
    
    tooltip <- paste0(
      "Cheese: ", dat$cheese, "<br>",
      chosen_line, "<br>",
      "Fat: ", round(dat$fat_pct, 1), "%", "<br>",
      other_line, "<br>",
      "Flavor: ", ifelse(is.na(dat$flavor), "—", dat$flavor), "<br>",
      "Aroma: ", ifelse(is.na(dat$aroma), "—", dat$aroma),
      ifelse(dat$vegetarian, "<br><b>Vegetarian</b>", "")
    )
    
    p <- ggplot(dat,
                aes(x = xcat, y = fat_pct,
                    fill = I(color_hex),
                    key = row_id,
                    text = tooltip)) +
      geom_jitter(shape = 21, width = 0.25, height = 0,
                  size = 2.8, stroke = 0.6, color = "#445061", alpha = 0.95) +
      labs(x = x_label, y = "Fat content (%)") +
      scale_y_continuous(labels = pct_lab,
                         breaks = pretty_breaks(n = 6),
                         limits = c(0, Y_MAX)) +
      scale_x_discrete(drop = FALSE) +
      bg_theme()
    
    ggplotly(p, tooltip = "text", source = "cheese_src") %>%
      layout(hoverlabel = list(bgcolor = "#6d7786", font = list(color = "white")))
  })
  
  # Click -> details
  observeEvent(event_data("plotly_click", source = "cheese_src"), {
    ed <- event_data("plotly_click", source = "cheese_src")
    if (!is.null(ed$key)) selected_key(ed$key)
  })
  
  # Detail card
  output$detailBox <- renderUI({
    dat <- plot_data()
    if (nrow(dat) == 0) {
      selected_key(NULL)
      return(tags$div(
        style = "color:#445061; font-style:italic;",
        "No result to display. Adjust filters to see details here."
      ))
    }
    key <- selected_key()
    if (is.null(key)) {
      return(tags$div(
        style = "color:#445061; font-style:italic;",
        "Click a point to see details here."
      ))
    }
    row <- dat %>% filter(row_id == key) %>% slice(1)
    if (nrow(row) == 0) return(NULL)
    
    tags$div(
      style = "background:#eef1f5; border:1px solid #aab3bf; border-radius:10px; padding:14px;",
      tags$h4(row$cheese, style = "margin-top:0;"),
      tags$p(tags$b("Fat: "), paste0(round(row$fat_pct,1), "%")),
      tags$p(tags$b("Type: "), row$type_main),
      tags$p(tags$b("Texture: "), row$texture_main),
      tags$p(tags$b("Flavor: "), ifelse(is.na(row$flavor), "—", row$flavor)),
      tags$p(tags$b("Aroma: "), ifelse(is.na(row$aroma), "—", row$aroma)),
      if (isTRUE(row$vegetarian)) tags$p(tags$b("Vegetarian"))
    )
  })
}

# Launch app
shinyApp(ui, server)