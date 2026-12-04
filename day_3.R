library(tidyverse)

input <- as_tibble(read_lines("./day3/input.txt"))

create_grid <- function(df){
  
  df %>%
    rowid_to_column() %>%
    separate_rows(value, sep = "", convert = T) %>%
    drop_na(value) %>%
    filter(value != "") %>%
    mutate(rowid = rowid) %>%
    group_by(rowid) %>%
    mutate(colid = row_number()) %>%
    ungroup() %>%
    mutate(key = paste(colid, rowid, sep = ", ")) %>%
    select(value, rowid, colid, key)
}

data <- create_grid(input)

max_col <- max(data$colid)
max_row <- max(data$rowid)

## Right: every cell to the right on the same row
right <- data %>%
  cross_join(tibble(right = 1:max_col)) %>%
  filter(colid + right <= max_col) %>%
  mutate(right_key = paste(colid + right, rowid, sep = ", "))

## Down: every cell below in the same column
down <- data %>%
  cross_join(tibble(down = 1:max_row)) %>%
  filter(rowid + down <= max_row) %>%
  mutate(down_key = paste(colid, rowid + down, sep = ", "))

## Corner: step k right and k down together (the diagonal)
corner <- data %>%
  cross_join(tibble(corner = 1:max_col)) %>%
  filter(colid + corner <= max_col, rowid + corner <= max_row) %>%
  mutate(corner_key = paste(colid + corner, rowid + corner, sep = ", "))

## Combine all three: one row per (cell, direction, distance)
combined <- bind_rows(
  right  = right  %>% rename(distance = right,  key_2 = right_key),
  down   = down   %>% rename(distance = down,   key_2 = down_key),
  corner = corner %>% rename(distance = corner, key_2 = corner_key),
  .id = "direction"
) %>%
  left_join(data %>% select(key_2 = key, value_2 = value), by = "key_2")

## Squares: one group per (start cell, distance) = right + down + corner
squares <- combined %>%
  group_by(key, distance) %>%
  mutate(square = cur_group_id()) %>%
  filter(n() == 3, all(value == "#"), all(value_2 == "#")) %>%
  ungroup()

n_distinct(squares$square)

## Part 2
pounds <- data %>% filter(value != ".")

# Lookup grid: TRUE where there is a #
is_pound <- matrix(FALSE, max_row, max_col)
is_pound[cbind(pounds$rowid, pounds$colid)] <- TRUE

has_pound <- function(r, c) {
  r >= 1 && r <= max_row && c >= 1 && c <= max_col && is_pound[r, c]
}

rows <- pounds$rowid
cols <- pounds$colid
keys <- pounds$key
found <- list()

for (i in seq_along(keys)) {        # corner 1: each # in turn
  for (j in seq_along(keys)) {      # corner 2: every other #
    if (i == j) next
    
    # steps from corner 1 to corner 2, e.g. 2 cols right, 1 row down
    dc <- cols[j] - cols[i]
    dr <- rows[j] - rows[i]
    
    # corner 3: from corner 2, turn 90 degrees (e.g. 2 rows down, 1 col left)
    c3 <- cols[j] - dr
    r3 <- rows[j] + dc
    if (!has_pound(r3, c3)) next
    
    # corner 4: the same turn, from corner 1
    c4 <- cols[i] - dr
    r4 <- rows[i] + dc
    if (!has_pound(r4, c4)) next
    
    found[[length(found) + 1]] <- c(keys[i], keys[j],
                                    paste(c3, r3, sep = ", "),
                                    paste(c4, r4, sep = ", "))
  }
}

squares <- do.call(rbind, found) %>%
  as_tibble(.name_repair = ~ c("corner_1", "corner_2", "corner_3", "corner_4")) %>%
  rowwise() %>%
  mutate(corners = list(c(corner_1, corner_2, corner_3, corner_4)),
         n_unique = n_distinct(corners),
         square = paste(sort(corners), collapse = " | ")) %>%
  ungroup() %>%
  filter(n_unique == 4) %>%
  distinct(square, .keep_all = TRUE) %>%
  select(square, corner_1, corner_2, corner_3, corner_4)

nrow(squares)
