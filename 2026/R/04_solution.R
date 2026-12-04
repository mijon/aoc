library(tidyverse)
INPUT_PATH <- "../input/04_input.txt"

# ---- input reading and parsing ----
input <- readr::read_lines(INPUT_PATH)

parse_input <- function(input) {
  input |> 
    map(\(x) str_split(x, "") |> first())
}

# ---- Working ----
# This is the core part of the solution. Essentially, what we are doing is
# finding the minimal length piece that fits into the hole as defined by what
# parts of the barcode we *know* already.
#
# First we extract the indices of all the known pieces, then we test
# hypothetical sequence lengths from 1 up to the length of the input. We do this
# by taking the modulus of the indices by each hypothetical sequence length.
# When we have a sequence length that works, the unique values of the known
# indices mod sequence length will be different for different known values.
#
# For example, "??bg?v??":
# we have:
#
# |                 |        mod        |
# | col | known pos | 1 | 2 | 3 | 4 | 5 |
# |-----|-----------|---|---|---|---|---|
# | b   | 2         | 0 | 0 | 2 | 2 | 2 |
# | g   | 3         | 0 | 1 | 0 | 3 | 3 |
# | v   | 6         | 0 | 0 | 0 | 2 | 1 |
# |-----|-----------|---|---|---|---|---|
# |     |           | x | x | x | x | ^ |
#
#
# mod 5 is the first one that results in all rows being different values,
# therefore the minimum sequence length is 5.

min_instructions <- function(v) {
  non_missing_indices <- map(setdiff(unique(v), "?"),
                             \(x) which(x == v))
  
  for (i in 1:length(v)) {
    test <- non_missing_indices |>
      map(\(x) (x %% i) |>
            unique()) |>
      unlist() |>
      table()
    
    if (all(as.vector(test) <= 1)) {
      return(i)
    }
  }
}

part_1 <- function(input) {
  input |>
    parse_input() |>
    map_dbl(min_instructions) |>
    sum()
}

part_2 <- function(input) {
  input |>
    paste(collapse = "") |>
    part_1() 
}

# ---- Results ----
part_1(input) # 8048
part_2(input) # 1846


# ---- Benchmarking ----
#   expression         min   median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time
# 1 part_1(input)    1.01s    1.01s     0.985        NA     7.88     1     8      1.01s
# 2 part_2(input)    1.01s    1.01s     0.992        NA    26.8      1    27      1.01s
