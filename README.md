# Interactive Data Visualization with R Shiny

Three apps built for STAT 436 (Statistical Data Visualization) at the University of Wisconsin–Madison.

| App | Interactive features | Live demo |
| --- | --- | --- |
| [Fast Food Nutrition Explorer (HW2)](hw2-fast-food-explorer.R) | Explore calorie and protein trade-offs with linked plots, OLS and LOESS trends, and top-N menu item rankings. | [Open app](https://jeffzhang404.shinyapps.io/JZ_STAT436HW2_FastFood/) |
| [Cheese Fat Percentage Explorer (HW3)](hw3-cheese-explorer.R) | Compare fat percentage by cheese type or texture and filter by fat range, vegetarian status, flavor, or aroma. | [Open app](https://jeffzhang404.shinyapps.io/436_HW3_Cheese/) |
| [Fast Food PCA and Clustering (HW5)](hw5-fast-food-pca.R) | Select nutrition features, change the number of k-means clusters, and inspect PCA loadings and cluster profiles. | [Open app](https://jeffzhang404.shinyapps.io/JZ_436_HW5_FastFoodExplorerPlus/) |

## Run locally

Install the R packages once, then run an app from the repository root.

```r
install.packages(c(
  "shiny", "ggplot2", "dplyr", "ggiraph", "scales", "readr",
  "stringr", "tidyr", "forcats", "plotly", "purrr"
))

shiny::runApp("hw2-fast-food-explorer.R")
# shiny::runApp("hw3-cheese-explorer.R")
# shiny::runApp("hw5-fast-food-pca.R")
```

## Data

- **HW2 and HW5** use the same [Fastfood Nutrition dataset](https://www.kaggle.com/datasets/ulrikthygepedersen/fastfood-nutrition) by Ulrik Thyge Pedersen. Both read [fastfood.csv](fastfood.csv), whose 515 rows match the data fields in [TidyTuesday's fast-food dataset](https://github.com/rfordatascience/tidytuesday/blob/main/data/2018/2018-09-04/fastfood_calories.csv).
- **HW3** reads [cheeses.csv](cheeses.csv) from [TidyTuesday's June 4, 2024 cheese dataset](https://github.com/rfordatascience/tidytuesday/blob/main/data/2024/2024-06-04/readme.md), sourced from [Cheese.com](https://www.cheese.com/).
