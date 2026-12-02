---
title: 'Advent Of Code: 2026-02'
author: Tan Ho
date: "2026-12-02"
output:
  github_document:
    preserve_yaml: true
editor_options:
  chunk_output_type: console
---

Advent Of Code: 2026-02
================
Tan Ho
2026-12-02

<https://adventofcode.com/2026/day/2>

``` r
suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(glue)

  knitr::opts_chunk$set(echo = TRUE)
})

options(scipen = 9999999)
```

    ## Warning in options(scipen = 9999999): invalid 'scipen'
    ## 9999999, used 9999

``` r
options(dplyr.summarise.inform = FALSE)
```

— Data —

``` r
# tanho63/aoc.elf
aoc.elf::aoc_get(day = 2, year = 2026)
```

``` r
input_raw <- readLines(here::here("2026/day-02-input.txt"))
input <- tibble::tibble(
  cur = strsplit(input_raw, "") |> unlist(),
  prev = dplyr::lag(cur, default = "r")
)
lookup <- tidyr::expand_grid(
  tibble::tibble(
    w1 = c("r", "o", "y", "g", "b", "v"),
    p1 = 1:6
  ),
  tibble::tibble(
    w2 = c("r", "o", "y", "g", "b", "v"),
    p2 = 1:6
  )
) |>
  dplyr::mutate(
    d = dplyr::case_when(p2 - p1 == 0 ~ 6, p1 > p2 ~ p2 - p1 + 6, TRUE ~ p2 - p1),
    p1 = NULL,
    p2 = NULL
  )
```

— Part 1 —

``` r
lookup <- tidyr::expand_grid(
  tibble::tibble(
    w1 = c("r", "o", "y", "g", "b", "v"),
    p1 = 1:6
  ),
  tibble::tibble(
    w2 = c("r", "o", "y", "g", "b", "v"),
    p2 = 1:6
  )
) |>
  dplyr::mutate(
    d = dplyr::case_when(
      p2 - p1 == 0 ~ 6,
      p1 > p2 ~ p2 - p1 + 6,
      TRUE ~ p2 - p1
    ),
    p1 = NULL,
    p2 = NULL
  )
input |>
  dplyr::left_join(
    lookup,
    by = c("prev" = "w1", "cur" = "w2")
  ) |>
    dplyr::summarise(d = sum(d))
```

    ## # A tibble: 1 × 1
    ##       d
    ##   <dbl>
    ## 1  3895

— Part 2 —

``` r
ordered_lookup <- lookup |>
  dplyr::filter(w1 == "r") |>
  dplyr::arrange(desc(d))

input |>
  dplyr::select(-prev) |>
  dplyr::mutate(cur = forcats::fct_relevel(cur, ordered_lookup$w2)) |>
  dplyr::arrange(cur) |>
  dplyr::mutate(prev = dplyr::lag(cur, default = "r")) |>
  dplyr::left_join(
    lookup,
    by = c("prev" = "w1", "cur" = "w2")
  ) |>
  dplyr::summarise(d = sum(d))
```

    ## Warning: There was 1 warning in `dplyr::mutate()`.
    ## ℹ In argument: `cur = forcats::fct_relevel(cur,
    ##   ordered_lookup$w2)`.
    ## Caused by warning:
    ## ! 1 unknown level in `f`: g

    ## # A tibble: 1 × 1
    ##       d
    ##   <dbl>
    ## 1  6337
