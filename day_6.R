library(tidyverse)
library(igraph)

input <- as_tibble(read_lines("./day6/input.txt"))

expanded <- input %>%
  rowid_to_column() %>%
  separate_wider_delim(value, delim = "-", names = c("left", "right")) %>%
  mutate(left = as.numeric(left),
         right = map(str_split(right, ","), as.numeric)) %>% 
  unnest(right)

## Igraph time
g <- expanded %>%
  select(left, right) %>%
  graph_from_data_frame(directed = FALSE)

graph_center(g)

## Part 2
known <- tibble(node = c("1", "2", "3"), x = c(47, 29, 56), y = c(30, 59, 35))

# Steps from lights 1, 2 and 3 to every node
steps <- distances(g, v = known$node) %>%
  t() %>%
  as_tibble(rownames = "node") %>%
  rename(d1 = `1`, d2 = `2`, d3 = `3`)

# Every spot that could be on the map, with its grid distance to lights 1, 2, 3
r <- max(steps$d1)
spots <- expand_grid(x = (47 - r):(47 + r), y = (30 - r):(30 + r)) %>%
  mutate(d1 = abs(x - 47) + abs(y - 30),
         d2 = abs(x - 29) + abs(y - 59),
         d3 = abs(x - 56) + abs(y - 35))

# Distance method for every node at once: join nodes to spots on matching distances
fits <- steps %>%
  inner_join(spots, by = c("d1", "d2", "d3"), relationship = "many-to-many")

# Nodes that got exactly one spot become extra known lights
solved <- fits %>%
  group_by(node) %>%
  filter(n() == 1) %>%
  ungroup() %>%
  select(node, sx = x, sy = y) %>%
  mutate(steps = distances(g, v = "2026", to = node)[1, ])

# Keep only 2026's spots that fit its distance to every solved light
fits %>%
  filter(node == "2026") %>%
  select(x, y) %>%
  cross_join(solved) %>%
  group_by(x, y) %>%
  filter(all(abs(x - sx) + abs(y - sy) == steps)) %>%
  distinct(x, y)
