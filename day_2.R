library(tidyverse)

code <- str_split_1("roygbv", "")

#Part 1
program <- 
  as_tibble(read_lines("./day2/input.txt")) %>%
  separate_rows(value, sep = "") %>%
  filter(value != "") 

program %>%
  mutate(prev = lag(value, default = "r"),
         pos = match(value, code),
         prev_pos = match(prev, code),
         dist = (pos - prev_pos) %% length(code),
         dist = if_else(dist == 0, length(code), dist)) %>%
  pull(dist) %>% 
  sum()

#Part 2
sort_order <- c(code[1], rev(code[-1])) 

rev_program <- program %>%
  mutate(new_arrange = match(value, sort_order)) %>% 
  arrange(new_arrange)

rev_program %>% 
  mutate(prev = lag(value, default = "r"),
         pos = match(value, code),
         prev_pos = match(prev, code),
         dist = (pos - prev_pos) %% length(code),
         dist = if_else(dist == 0, length(code), dist)) %>%
  pull(dist) %>%
  sum()


