# Bird observations within Santa Cruz
Incindis
2026-12-09

## Introduction

This notebook plots the number of sightings of birds reported within
Santa Cruz. Bird sighting data is obtained from the Cornell eBird
website, downloaded on 2026/12/09, by downloading bar plot tables for a
year of interest after searching for all observations within Santa Cruz.
This notebook uses [auk](https://cornelllabofornithology.github.io/auk/)
to read in eBird data files

To read: [eBird data best practices
guide](https://ebird.github.io/ebird-best-practices/intro.html)

## Setup

Load libraries

``` r
library("auk")
```

    auk 0.10.0 is designed for EBD files downloaded after 2026-11-27. 
    No EBD data directory set, see ?auk_set_ebd_path to set EBD_PATH 
    eBird taxonomy version:  2026

``` r
library("ggplot2")
library(UpSetR)
```

Read in files and directories

``` r
# find repo root to access data files
repo_root <- rprojroot::find_root(rprojroot::is_git_root)
# data directory
data_dir <- file.path(repo_root, "data")

# files
# data file of bird sightings in santa cruz, 1900-2026
bird_1900_2026_file <- file.path(data_dir, "ebird_US-CA-087__1900_2026_1_12_barchart.txt")
# data file of bird sightings in santa cruz, 2026 only
bird_2026_file <- file.path(data_dir, "ebird_US-CA-087__2026_2026_1_12_barchart.txt")
bird_2020_file <- file.path(data_dir, "ebird_US-CA-087__2020_2020_1_12_barchart.txt")

# read in files
bird_2020_table <- process_barcharts(bird_2020_file)
bird_2026_table <- process_barcharts(bird_2026_file)
```

Define plot palette

``` r
pelican_palette <-
  c(
    "American White Pelican" = "gray",
    "Brown Pelican" = "brown",
    "Pink-backed Pelican" = "salmon"
  )
```

Define functions

``` r
# Filter and manipulate table for plotting
filter_ebird_table <- function(ebird_table) {
  ebird_table |>
    dplyr::select(
      common_name,
      scientific_name,
      month,
      week,
      detection_frequency,
      n_detections) |>
    dplyr::mutate(
      month_number = 
      dplyr::case_when(
        month == "jan" ~ 1,
        month == "feb" ~ 2,
        month == "mar" ~ 3,
        month == "apr" ~ 4,
        month == "may" ~ 5,
        month == "jun" ~ 6,
        month == "jul" ~ 7,
        month == "aug" ~ 8,
        month == "sep" ~ 9,
        month == "oct" ~ 10,
        month == "nov" ~ 11,
        month == "dec" ~ 12
      )
    ) |>
    # label by if bird is pelican or not
    dplyr::mutate(
      pelican = stringr::str_detect(scientific_name, "Pelecanus")
        ) |>
    dplyr::filter(pelican == TRUE)
}  

plot_pelican_observations <- function(
    filtered_table,
    plot_title) {
  ggplot(
  filtered_table, 
  aes(
    x = month_number, 
    y = n_detections, 
    color = common_name
    )
  ) +
  coord_cartesian(ylim = c(0, 160)) +
  scale_color_manual(values = pelican_palette) +
  scale_x_continuous(
    breaks = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  ) +
  geom_line(linewidth = 1) +
  labs(
    title = plot_title,
    x = "Month",
    y = "Number of observations",
    color = "Species (common name)"
  ) +
  theme(
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.box.background = element_rect(fill = "transparent", colour = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
  )
}
```

Filter 2020 and 2026 tables

``` r
filtered_2020 <- filter_ebird_table(bird_2020_table)
filtered_2026 <- filter_ebird_table(bird_2026_table)
```

plot

``` r
# Create the line plot
plot_pelican_observations(filtered_2020, "Monthly Santa Cruz Observations (2020)")
```

<div id="fig-2020_pelican_obs">

<img
src="santa_cruz_birds_files/figure-commonmark/fig-2020_pelican_obs-1.png"
id="fig-2020_pelican_obs" />

Figure 1

</div>

Create line plot for 2026 only

``` r
# remove dec: table was downloaded at beginning of dec, so counts may not be reflective of final december observations
no_dec_2026 <- filtered_2026 |>
  dplyr::filter(month != "dec")

# Create the line plot
plot_pelican_observations(no_dec_2026, "Monthly Santa Cruz Observations (2026)")
```

<div id="fig-2026_pelican_obs">

<img
src="santa_cruz_birds_files/figure-commonmark/fig-2026_pelican_obs-1.png"
id="fig-2026_pelican_obs" />

Figure 2

</div>
