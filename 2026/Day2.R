library(tidyverse)

# Part 1:
lines <- read_lines("2026/inputs/input2.txt")
moves <- str_split(lines, "")

positions <- c("o", "y", "g", "b", "v", "r")

current_position <- "r"
total_moves <- 0

for (move in moves[[1]]) {
  prev_moves <- total_moves
  if (current_position == "r") {
    total_moves <- total_moves + match(move, positions)
    #if (move == "r") total_moves <- total_moves - 1
  } else if (match(move, positions) == match(current_position, positions)) {
    total_moves <- total_moves + 6
  } else if (match(move, positions) > match(current_position, positions)) {
    total_moves <- total_moves + match(move, positions) - match(current_position, positions)
  } else if (match(move, positions) < match(current_position, positions)) {
    start_to_red <- 6 - match(current_position, positions)
    red_to_end <- match(move, positions)
    if (move == "r") red_to_end <- 6
    total_moves <- total_moves + start_to_red + red_to_end
  }
  print(paste0(current_position, " -> ", move, ", moved ", total_moves - prev_moves))
  current_position <- move
}

total_moves

# Part 2:
lines <- read_lines("2026/inputs/input2.txt")
moves <- str_split(lines, "")[[1]]

positions <- c("o", "y", "g", "b", "v", "r")
positions_factor <- fct(moves, levels = positions)
moves <- sort(positions_factor, decreasing = TRUE)

current_position <- "r"
total_moves <- 0

for (move in moves) {
  prev_moves <- total_moves
  if (current_position == "r") {
    total_moves <- total_moves + match(move, positions)
    #if (move == "r") total_moves <- total_moves - 1
  } else if (match(move, positions) == match(current_position, positions)) {
    total_moves <- total_moves + 6
  } else if (match(move, positions) > match(current_position, positions)) {
    total_moves <- total_moves + match(move, positions) - match(current_position, positions)
  } else if (match(move, positions) < match(current_position, positions)) {
    start_to_red <- 6 - match(current_position, positions)
    red_to_end <- match(move, positions)
    if (move == "r") red_to_end <- 6
    total_moves <- total_moves + start_to_red + red_to_end
  }
  print(paste0(current_position, " -> ", move, ", moved ", total_moves - prev_moves))
  current_position <- move
}

total_moves
