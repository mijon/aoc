library(tidyverse)
INPUT_PATH <- "../input/03_input.txt"

# ---- input reading and parsing ----
input <- readr::read_lines(INPUT_PATH)

parse_input <- function(input) {
  input <- input |>
    map(str_split, "") |>
    map(first) |>
    map(\(x) matrix(x, ncol = length(x))) |>
    matrix()
  do.call(rbind, input)
}

# ---- Working ----
part_1 <- function(input) {
  mat <- parse_input(input)
  
  squares <- 0
  
  for (i in 1:(nrow(mat)-1)) {
    for (j in 1:(ncol(mat)-1)) {
      if (mat[i,j] == "#") {
        o_max <- min(ncol(mat) - j,
                 nrow(mat) - i)
        for (o in 1:o_max) {
          if (mat[i+o, j] == "#" && mat[i,j+o] == "#" && mat[i+o,j+o]=="#") {
            squares <- squares + 1
          }
        }
      }
    }
  }
  squares
}

# For part 2, all we're doing is working through each point in the grid, if it
# is a tree, we set this to our "pivot". Then we take each point which is on the
# same row or below, and on column to the right as our second point. These
# uniquely define a square (assuming we turn right after traversing from pivot
# to the second point). So we test the second point for tree-ness, then generate
# the other two, pruning the branch if p3 or p4 would sit outside the matrix,
# and check them as well.
part_2 <- function(input) {
  mat <- parse_input(input)
  
  squares <- 0
  
  # [i,j] is the location of the pivot about which we will rotate the square candidates
  for (i in 1:(nrow(mat)-1)) {
    for (j in 1:(ncol(mat)-1)) {
      if (mat[i,j] == "#") {
        # now we run through the possible candidates for the second point
        for (i2 in (i):nrow(mat)) {
          for (j2 in (j+1):ncol(mat)) {
            # each pair of the pivot and p2 uniquely define a square
            if (mat[i2,j2] == "#") {
              r_offset <- i2 - i
              c_offset <- j2 - j
              i3 <- i + r_offset + c_offset
              j3 <- j + c_offset - r_offset
              i4 <- i + c_offset
              j4 <- j - r_offset
              
              if (i3 < 1 || i3 > nrow(mat) ||
                  i4 < 1 || i4 > nrow(mat) ||
                  j3 < 1 || j3 > ncol(mat) ||
                  j4 < 1 || j4 > ncol(mat)) {
                next
              }
              
              if(mat[i3,j3] == "#" && mat[i4,j4] == "#") {
                squares <- squares + 1
              }
            }
          }
        }
      }
    }
  }
  squares
}


# ---- Results ----
part_1(input) # 312
part_2(input) # 1417 - It's not particularly fast, see below benchmarks

# ---- Benchmarking ----
#   expression         min   median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time 
# 1 part_1(input)   46.2ms   46.9ms      21.3        NA     31.9     4     6      188ms 
# 2 part_2(input)    3.84s    3.84s     0.260        NA     10.9     1    42      3.84s 
