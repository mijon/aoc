library(tidyverse)
INPUT_PATH <- "../input/02_input.txt"

# ---- input reading and parsing ----
input <- readr::read_lines(INPUT_PATH)

# Calculate the distance between any two waypoints, looping around as needed.
distance <- function(from, to) {
  waypoints <- c("r", "o", "y", "g", "b", "v")
  
  if (from == to) {
    return(length(waypoints))
  }
  
  from <- which(waypoints == from)
  to <- which(waypoints == to)
  
  (to - from) %% length(waypoints)
}

parse_input <- function(input) {
  str_split(input, "")[[1]]
}

# ---- Part 1 ----
# As usual, part 1 can be solved fairly straight forwardly
part_1 <- function(input) {
  input <- parse_input(input)
  input <- c("r", input) # we start on "r" so we need to add it on the beginning
  tibble(from = input |> head(-1),
         to = input |> tail(-1)) |>
    mutate(dist = map2_dbl(from, to, distance)) |>
    pull(dist) |>
    sum()
}

# ---- Part 2 ----
# Since we have a small well defined space of possibilities, we can hard code
# some look ups to make things more efficient.

waypoints <- c("r", "o", "y", "g", "b", "v")

# This list lets us look up any particular waypoint and get back a vector that
# represents the indices of `waypoints` vector in decreasing order of distance.
# For example, the furthest waypoint from an "r" is the next "r", then a "v",
# "b", etc. So the first index we provide is "r" itself (ie. 1), then "v" (6)
# etc.
selector <- list(
  "r" = c(1,6,5,4,3,2),
  "o" = c(2,1,6,5,4,3),
  "y" = c(3,2,1,6,5,4),
  "g" = c(4,3,2,1,6,5),
  "b" = c(5,4,3,2,1,6),
  "v" = c(6,5,4,3,2,1)
)

# We represent the input as a "menu" of waypoints left to be sorted, this is
# represented as a vector of counts, in the order of `waypoints`. As we take a
# waypoint as we reorder, we can decrement the corresponding entry in the menu
# until we've used the lot.
gen_menu <-function(input) {
  c("r" = sum(input == "r"),
    "o" = sum(input == "o"),
    "y" = sum(input == "y"),
    "g" = sum(input == "g"),
    "b" = sum(input == "b"),
    "v" = sum(input == "v")
    )
}

# As the menu is a vector, we can update it simply by adding a vector that is
# zeros in all entries except the index corresponding to the waypoint we've just
# used where it will be -1.
gen_update_vec <- function(waypoint) {
  output <- vector(mode = "numeric", length = 6)
  lookup <- c("r" = 1, "o" = 2, "y" = 3, "g" = 4, "b" = 5, "v" = 6)
  output[lookup[waypoint]] <- -1
  output
}

# We start with a menu of unused waypoints, we use `selector` to get the index
# arrangement of descending distance, then we take the first non-zero entry.
get_furthest <- function(waypoint, menu) {
  sorted_menu <- menu[selector[[waypoint]]]
  first_non_zero_ind <- which(sorted_menu > 0)[1]
  names(first_non_zero_ind)
}

# A for loop is the easiest way to run through the whole process. Each iteration
# we're selecting the furthest away waypoint from the menu, recording this
# selection, and then updating the menu. This reorders the input by furthest
# distance. Then it's just a case of squashing this reordered input into part 1.
part_2 <- function(input) {
  input <- parse_input(input)
  n_waypoints <- length(input)
  menu <- gen_menu(input)
  output <- vector(mode = "character", length = n_waypoints)
  current <- "r"
  
  for (i in 1:n_waypoints) {
    current <- get_furthest(current, menu) # letter
    output[i] <- current
    menu <- menu + gen_update_vec(current)
  }
  
  part_1(paste(output, collapse = ""))
}

# ---- Optimisations ----
# NOTE: this was done after the original solve, and after a quick browse of
# Reddit.
#
# Of course, since we can rearrange all the waypoints into whatever arrangement
# we want, the max overall length is the arrangement which maximises each step.
# Which will be runs of equal waypoints until we run out of a waypoint type,
# then we pick the next furthest one, which is always the previous entry in the
# cycle of 'roygbv', which has a jump length of 5.
#
# In other words:
# - We start on a "r", therefore the furthest away we can get is to the next "r"
# - if we do that for all the "r" then we will have traveled 6 * n_r
# - then we jump to a "v" (5 spaces)
# - then we do all the "v"s (6 * n_v) etc
part_2_2 <- function(input) {
  menu <- input |>
    parse_input() |>
    gen_menu()
  
  # menu <- pmax(0, menu - 1)
  base <- sum(menu) * 6 
  # base assumes all jump lengths are 6 spaces, so we have to deduct for when we jump between different waypoints
  base - sum(menu != 0)
}

# Of course, now we've been staring at our input for long enough.
part_2_3 <- function(input) {
  str_length(input) * 6 - 5
}

# ---- Results ----
part_1(input) # 3769
part_2(input) # 6175
part_2_2(input) # 6175
part_2_3(input) # 6175

# ---- benchmarking ----
#   expression           min   median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time
# 1 part_1(input)     4.87ms   5.76ms      175.        NA     4.21    83     2      475ms
# 2 part_2(input)     8.01ms   8.71ms      114.        NA     6.85    50     3      438ms
# 3 part_2_2(input)   93.4µs   99.5µs     9269.        NA     8.51  4356     4      470ms
# 4 part_2_3(input)   1.34µs   2.03µs   428374.        NA        0 10000     0     23.3ms
