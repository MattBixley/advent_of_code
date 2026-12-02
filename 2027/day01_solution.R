library(tidyverse)
# Optional: library(adventdrob)  # devtools::install_github("dgrtwo/adventdrob")

# -- Input --------------------------------------------------------------------
input <- read_lines("2027/day01_input.txt")

# sample <- read_lines("2027/day01_sample.txt")

# -- Part 1 -------------------------------------------------------------------
top3 <- tibble(x = as.numeric(input)) |>
  count(x) |>
  slice_max(n, n = 3, with_ties = FALSE) |>
  pull(x) |>
  prod()
top3

# -- Part 2 -------------------------------------------------------------------
bot3 <- tibble(x = as.numeric(input)) |>
  count(x) |>
  slice_min(n, n = 3, with_ties = FALSE) |>
  pull(x) |>
  prod()
bot3
