library(tidyverse)

# Part 1:
lines <- read_lines("2026/inputs/input2-test.txt")
moves <- str_split(lines, "")

positions <- c("o", "y", "g", "b", "i", "v", "r")

current_position <- NULL
total_moves <- 0

for (move in moves[[1]]) {
  print(move)
  if (is.null(current_position)) {
    total_moves <- match(move, positions)
  } else if (match(move, positions) == match(current_position, positions)) {
    total_moves <- total_moves + 6
  } else if (match(move, positions) > match(current_position, positions)) {
    total_moves <- total_moves + match(move, positions) - match(current_position, positions)
  } else if (match(move, positions) < match(current_position, positions)) {
    start_to_red <- 7 - match(current_position, positions)
    red_to_end <- match(move, positions)
    if (move == "r") red_to_end <- 6
    total_moves <- total_moves + start_to_end + red_to_end
  }
  current_position <- move
}

total_moves
