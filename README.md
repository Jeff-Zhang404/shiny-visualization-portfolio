# Interactive Data Visualization with R Shiny

Three interactive web apps for exploring food and nutrition data. Built with R Shiny, ggplot2, Plotly, ggiraph, and CSS for UW–Madison’s Statistical Data Visualization course.

## Live demos

| App | What you can explore | Links |
| --- | --- | --- |
| **Fast Food Nutrition Explorer** | Compare calories, protein, and other nutrients across restaurants. Switch between linear and LOESS trends or rank menu items by a selected metric. | [Live demo](https://jeffzhang404.shinyapps.io/JZ_STAT436HW2_FastFood/) · [Source](hw2-fast-food-explorer.R) |
| **Cheese Fat Percentage Explorer** | Compare fat content by cheese type or texture. Filter by fat range, vegetarian status, flavor, and aroma. | [Live demo](https://jeffzhang404.shinyapps.io/436_HW3_Cheese/) · [Source](hw3-cheese-explorer.R) |
| **Fast Food Clustering Explorer** | Choose nutrition features and a cluster count, then inspect how the results change through a PCA plot, loading arrows, and cluster profiles. | [Live demo](https://jeffzhang404.shinyapps.io/JZ_436_HW5_FastFoodExplorerPlus/) · [Source](hw5-fast-food-pca.R) |

## Visualization and Web Development

- **Event handling and UI state.** Chart clicks update the corresponding detail panels. In the Nutrition Explorer, changing a filter clears the selected item and returns the panel to a summary of the current results.
- **Reactive data flow.** The Clustering Explorer separates filtering, feature preparation, PCA, and k-means into reactive steps. Charts, axis labels, and cluster profiles update from the current inputs.
- **Dashboard layout and visual design.** Organized each app around a control panel, a main chart, and details or summaries below the chart. In the Nutrition Explorer, embedded CSS stacks the panels on narrower screens. In the Cheese Explorer, point fills approximate the recorded cheese colors, with outlines that keep pale points visible. In the Clustering Explorer, distinct cluster colors are paired with legend labels that describe each group’s nutritional profile.

## Run locally

Install the dependencies in R, then run one of the following commands from the repository root.

```r
install.packages(c(
  "shiny", "ggplot2", "dplyr", "ggiraph", "scales", "readr",
  "stringr", "tidyr", "forcats", "plotly", "purrr"
))

shiny::runApp("hw2-fast-food-explorer.R")
# shiny::runApp("hw3-cheese-explorer.R")
# shiny::runApp("hw5-fast-food-pca.R")
```

## Data sources

- [fastfood.csv](fastfood.csv) is shared by both fast-food apps. The dataset was obtained from [Fastfood Nutrition by Ulrik Thyge Pedersen](https://www.kaggle.com/datasets/ulrikthygepedersen/fastfood-nutrition), and its 515 records match the corresponding fields in [TidyTuesday’s fast-food dataset](https://github.com/rfordatascience/tidytuesday/blob/main/data/2018/2018-09-04/fastfood_calories.csv).
- [cheeses.csv](cheeses.csv) comes from [TidyTuesday’s June 4, 2024 dataset](https://github.com/rfordatascience/tidytuesday/blob/main/data/2024/2024-06-04/readme.md), sourced from [Cheese.com](https://www.cheese.com/).
