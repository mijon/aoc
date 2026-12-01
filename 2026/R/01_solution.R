library(tidyverse)
INPUT_PATH <- "../input/01_input.txt"

# ---- input reading and parsing ----
input <- readr::read_lines(INPUT_PATH)

parse_input <- function(input) {
  tibble(components = as.numeric(input))
}

# ---- Working ----
part_1 <- function(input) {
  parse_input(input) |>
    count(components, sort = TRUE) |>
    head(n = 3) |>
    pull(components) |>
    prod()
}

part_2 <- function(input) {
  parse_input(input) |>
    count(components, sort = TRUE) |>
    tail(n = 3) |>
    pull(components) |>
    prod()
}

# ---- Results ----
part_1(input) # 26547168
part_2(input) # 44242704