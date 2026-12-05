library(tidyverse)

input <- as_tibble(read_lines("./day4/input.txt"))

# For a word, count how often each letter shows up in each "mod group".
mod_counts <- function(word) {
  chars <- tibble(letter = str_split_1(word, ""),
                  spot = seq_along(letter))
  chars %>%
    cross_join(tibble(mod = 1:nrow(chars))) %>%
    mutate(group = (spot - 1) %% mod + 1) %>%
    group_by(mod, group) %>%
    mutate(spots = paste(spot, collapse = ", ")) %>%
    ungroup() %>%
    count(mod, group, spots, letter)
}

## Lowest mod that works for every row --------------------------------------

# One row per (row, letter, spot)
chars <- input %>%
  rowid_to_column() %>%
  mutate(letter = str_split(value, "")) %>%
  unnest(letter) %>%
  group_by(rowid) %>%
  mutate(spot = row_number(), len = n()) %>%
  ungroup()

# Every spot under every mod from 1 up to the word's length
spot_groups <- chars %>%
  cross_join(tibble(mod = 1:max(chars$len))) %>%
  filter(mod <= len) %>%
  mutate(group = (spot - 1) %% mod + 1)

# A mod is out if any group has 2+ different real letters
bad_mods <- spot_groups %>%
  filter(letter != "?") %>%
  distinct(rowid, mod, group, letter) %>%
  count(rowid, mod, group) %>%
  filter(n > 1) %>%
  distinct(rowid, mod)

# Lowest mod left for each row
best_mod <- spot_groups %>%
  distinct(rowid, mod) %>%
  anti_join(bad_mods, by = c("rowid", "mod")) %>%
  group_by(rowid) %>%
  slice_min(mod, n = 1) %>%
  ungroup()

# Build the pattern: per group, take its letter if it has one, else ?
spot_groups %>%
  semi_join(best_mod, by = c("rowid", "mod")) %>%
  arrange(rowid, group, letter == "?") %>%
  distinct(rowid, value, mod, group, .keep_all = TRUE) %>%
  group_by(rowid, value, mod) %>%
  summarise(pattern = paste(letter, collapse = ""), .groups = "drop") %>%
  mutate(length = str_length(pattern)) %>%
  pull(length) %>%
  sum()


## Part 2 ----------------------------------------------------------------------
long_item <- tibble(value = paste(input$value, collapse = ""))

long_chars <- long_item %>%
  rowid_to_column() %>%
  mutate(letter = str_split(value, "")) %>%
  unnest(letter) %>%
  group_by(rowid) %>%
  mutate(spot = row_number(), len = n()) %>%
  ungroup()

# turned part 1 into a function and batched
lowest_good_mod <- function(mods) {
  bad_mods <- long_chars %>%
    filter(letter != "?") %>%
    cross_join(tibble(mod = mods)) %>%
    mutate(group = (spot - 1) %% mod + 1) %>%
    distinct(mod, group, letter) %>%
    count(mod, group) %>%
    filter(n > 1) %>%
    distinct(mod)
  
  good <- setdiff(mods, bad_mods$mod)
  if (length(good) > 0) min(good) else NA
}

start <- 1
repeat {
  best <- lowest_good_mod(start:(start + 249))
  if (!is.na(best)) break
  start <- start + 250
}
best

# Build the pattern: per group, take its letter if it has one, else ?
part_2 <- long_chars %>%
  mutate(mod = best, group = (spot - 1) %% mod + 1) %>%
  arrange(rowid, group, letter == "?") %>%
  distinct(rowid, value, mod, group, .keep_all = TRUE) %>%
  group_by(rowid, value, mod) %>%
  summarise(pattern = paste(letter, collapse = ""), .groups = "drop")

part_2$pattern
str_length(part_2$pattern)
