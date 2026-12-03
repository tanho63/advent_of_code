---
title: 'Advent Of Code: 2026-03'
author: Tan Ho
date: "2026-12-03"
output:
  github_document:
    preserve_yaml: true
editor_options:
  chunk_output_type: console
---

Advent Of Code: 2026-03
================
Tan Ho
2026-12-03

<https://adventofcode.com/2026/day/3>

``` r
suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(glue)

  knitr::opts_chunk$set(echo = TRUE)
})

options(scipen = 9999999)
```

    ## Warning in options(scipen = 9999999): invalid 'scipen' 9999999, used 9999

``` r
options(dplyr.summarise.inform = FALSE)
```

— Data —

``` r
# tanho63/aoc.elf
aoc.elf::aoc_get(day = 3, year = 2026)
```

``` r
input_raw <- readLines(here::here("2026/day-03-input.txt"))

input_matrix <- input_raw |>
  strsplit("") |>
  do.call(what = rbind)

input_coords <- tidyr::expand_grid(
  row = seq_len(nrow(input_matrix)),
  col = seq_len(ncol(input_matrix))
) |>
  dplyr::mutate(value = input_matrix[cbind(col, row)]) |>
  dplyr::filter(value == "#")

example_matrix <- readLines(here::here("2026/day-03-example-1.txt")) |>
  strsplit("") |>
  do.call(what = rbind)

example_coords <- tidyr::expand_grid(
  row = seq_len(nrow(example_matrix)),
  col = seq_len(ncol(example_matrix))
) |>
  dplyr::mutate(value = example_matrix[cbind(col, row)]) |>
  dplyr::filter(value == "#")
```

— Part 1 —

Count squares. First, identify all potential horizontal edges of
squares, namely where either the row number is held constant and two
points are on the same line. Measure distance between these two points.
For each edge, identify if there is another point the same distance
downwards from each of the two vertexes. If yes, this edge is part of a
square.

``` r
horizontal_edges <- dplyr::left_join(
  input_coords |> dplyr::select(r = row, c1 = col),
  input_coords |> dplyr::select(r = row, c2 = col),
  by = "r"
) |>
  dplyr::filter(c2 > c1)
```

    ## Warning in dplyr::left_join(dplyr::select(input_coords, r = row, c1 = col), : Detected an unexpected many-to-many relationship between `x` and `y`.
    ## ℹ Row 1 of `x` matches multiple rows in `y`.
    ## ℹ Row 1 of `y` matches multiple rows in `x`.
    ## ℹ If a many-to-many relationship is expected, set `relationship = "many-to-many"` to silence this
    ##   warning.

``` r
squares <- horizontal_edges |>
  dplyr::mutate(
    l = c2 - c1,
    r2 = r + l
  ) |>
  dplyr::filter(r2 <= nrow(input_matrix)) |>
  dplyr::mutate(
    p3 = input_matrix[cbind(c1, r2)] == "#",
    p4 = input_matrix[cbind(c2, r2)] == "#"
  ) |>
    dplyr::filter(p3 & p4)
nrow(squares)
```

    ## [1] 371

— Part 2 —

So squares may now be rotated. How do I solve this? Initial inclination
is to start with an expand grid of each coord pair, then get the
horizontal and vertical distance to each other, then check for a
matching pair of points where the vertical distance is subtracted from
the horizontal coordinate (since if there’s a vertical shift in that top
plane it would pivot lower points to the left) and the horizontal
distance is added to the vertical coordinate. To ensure we have the
“top” plane of the square, we need to ensure that we have a
greater-than-zero horizontal distance and a non-negative vertical
distance.

``` r
pt2 <- function(coords, mat) {
  tidyr::expand_grid(
    coords |> dplyr::select(r1 = row, c1 = col),
    coords |> dplyr::select(r2 = row, c2 = col),
  ) |>
    dplyr::filter(!(r1 == r2 & c1 == c2)) |>
    dplyr::mutate(
      horizontal_distance = c2 - c1,
      vertical_distance = r2 - r1
    ) |>
    dplyr::mutate(
      r3 = r1 + horizontal_distance,
      c3 = c1 - vertical_distance,
      r4 = r2 + horizontal_distance,
      c4 = c2 - vertical_distance
    ) |>
    dplyr::filter(
      r3 > 0,
      r4 > 0,
      c3 > 0,
      c4 > 0,
      r3 <= nrow(mat),
      c3 <= ncol(mat),
      r4 <= nrow(mat),
      c4 <= ncol(mat)
    ) |>
    dplyr::mutate(
      v3 = mat[cbind(c3, r3)] == "#",
      v4 = mat[cbind(c4, r4)] == "#"
    ) |>
    dplyr::filter(
      v3 & v4,
      horizontal_distance > 0,
      vertical_distance >= 0
      )
}
pt2(example_coords, example_matrix) |> nrow()
```

    ## [1] 5

``` r
pt2(input_coords, input_matrix) |> nrow()
```

    ## [1] 1907
