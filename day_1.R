library(tidyverse)

counts <- tibble(value = read_lines("./day1/input.txt")) %>%
  count(value)

# Part 1: 
counts %>%
  slice_max(n, n = 3, with_ties = FALSE) %>%
  pull(value) %>%
  as.numeric() %>%
  prod()

# Part 2: 
counts %>%
  slice_min(n, n = 3, with_ties = FALSE) %>%
  pull(value) %>%
  as.numeric() %>%
  prod()