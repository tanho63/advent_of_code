---
title: 'Advent Of Code: 2026-01'
author: Tan Ho
date: "2026-12-01"
output:
  github_document:
    preserve_yaml: true
editor_options:
  chunk_output_type: console
---

Advent Of Code: 2026-01
================
Tan Ho
2026-12-01

<https://adventofcode.com/2026/day/1>

``` r
suppressPackageStartupMessages({
  library(tidyverse)
  library(here)
  library(glue)

  knitr::opts_chunk$set(echo = TRUE)
})

options(scipen = 9999999)
```

    ## Warning in options(scipen = 9999999): invalid 'scipen' 9999999,
    ## used 9999

``` r
options(dplyr.summarise.inform = FALSE)
```

— Data —

``` r
# tanho63/aoc.elf
aoc.elf::aoc_get(day = 1, year = 2026)
```

``` r
input_raw <- readLines(here::here("2026/day-01-input.txt"))
input <- aoc.elf::aoc_read(day = 1, year = 2026)
```

    ## 
    ## ── Column specification ───────────────────────────────────────────
    ## cols(
    ##   x = col_double()
    ## )

— Part 1 —

``` r
input |>
  dplyr::count(x, sort = TRUE) |>
  dplyr::slice(1:3) |>
  el("x") |>
  prod()
```

    ## [1] 60660620

— Part 2 —

``` r
input |>
  dplyr::count(x, sort = TRUE) |>
  dplyr::slice_tail(n = 3) |>
  el("x") |>
  prod()
```

    ## [1] 506810304
