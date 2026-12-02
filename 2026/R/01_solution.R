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

# ---- benchmarking ----
#   expression         min   median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time
# 1 part_1(input)   6.98ms   8.37ms      121.        NA     14.0    52     6      429ms
# 2 part_2(input)   8.12ms   8.54ms      114.        NA     14.3    48     6      419ms

