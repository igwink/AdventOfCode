library(tidyverse)

# Part 1:
lines <- read_lines("2026/inputs/input1.txt")

ids <- tibble(id = as.double(lines))
top_ids <- ids |> 
  count(id) |> 
  arrange(desc(n)) |> 
  slice_head(n = 3) |> 
  select(id)

prod(top_ids)

# Part 2:
lines <- read_lines("2026/inputs/input1.txt")

ids <- tibble(id = as.double(lines))
top_ids <- ids |> 
  count(id) |> 
  arrange(desc(n)) |> 
  slice_tail(n = 3) |> 
  select(id)

prod(top_ids)
