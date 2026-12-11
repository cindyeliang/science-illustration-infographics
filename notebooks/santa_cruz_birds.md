# Bird observations within Santa Cruz
Incindis
2026-12-11

## Introduction

This notebook plots the number of sightings of pelicans reported within
Santa Cruz from 2000-2026. 2026 Bird sighting data is obtained from the
Cornell eBird website, downloaded on 2026/12/09. All other years’ data
was downloaded on 12/11/2026. The data was obtained by downloading the
bar plot tables for each year of interest after searching for all
observations within Santa Cruz. This notebook uses
[auk](https://cornelllabofornithology.github.io/auk/) to read in eBird
data files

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
# define named vector of bird file path names
ebird_files <- c(
  counts_2000 = "ebird_US-CA-087__2000_2000_1_12_barchart.txt",
  counts_2001 = "ebird_US-CA-087__2001_2001_1_12_barchart.txt",
  counts_2002 = "ebird_US-CA-087__2002_2002_1_12_barchart.txt",
  counts_2003 = "ebird_US-CA-087__2003_2003_1_12_barchart.txt",
  counts_2004 = "ebird_US-CA-087__2004_2004_1_12_barchart.txt",
  counts_2005 = "ebird_US-CA-087__2005_2005_1_12_barchart.txt",
  counts_2006 = "ebird_US-CA-087__2006_2006_1_12_barchart.txt",
  counts_2007 = "ebird_US-CA-087__2007_2007_1_12_barchart.txt",
  counts_2008 = "ebird_US-CA-087__2008_2008_1_12_barchart.txt",
  counts_2009 = "ebird_US-CA-087__2009_2009_1_12_barchart.txt",
  counts_2010 = "ebird_US-CA-087__2010_2010_1_12_barchart.txt",
  counts_2011 = "ebird_US-CA-087__2011_2011_1_12_barchart.txt",
  counts_2012 = "ebird_US-CA-087__2012_2012_1_12_barchart.txt",
  counts_2013 = "ebird_US-CA-087__2013_2013_1_12_barchart.txt",
  counts_2014 = "ebird_US-CA-087__2014_2014_1_12_barchart.txt",
  counts_2015 = "ebird_US-CA-087__2015_2015_1_12_barchart.txt",
  counts_2016 = "ebird_US-CA-087__2016_2016_1_12_barchart.txt",
  counts_2017 = "ebird_US-CA-087__2017_2017_1_12_barchart.txt",
  counts_2018 = "ebird_US-CA-087__2018_2018_1_12_barchart.txt",
  counts_2019 = "ebird_US-CA-087__2019_2019_1_12_barchart.txt",
  counts_2020 = "ebird_US-CA-087__2020_2020_1_12_barchart.txt",
  counts_2021 = "ebird_US-CA-087__2021_2021_1_12_barchart.txt",
  counts_2022 = "ebird_US-CA-087__2022_2022_1_12_barchart.txt",
  counts_2023 = "ebird_US-CA-087__2023_2023_1_12_barchart.txt",
  counts_2024 = "ebird_US-CA-087__2024_2024_1_12_barchart.txt",
  counts_2025 = "ebird_US-CA-087__2025_2025_1_12_barchart.txt",
  counts_2026 = "ebird_US-CA-087__2026_2026_1_12_barchart.txt"
)

# construct file paths to each ebird file from 2000-2026
ebird_paths <-file.path(data_dir, ebird_files)
names(ebird_paths) <- names(ebird_files)

# read in files
ebird_results <- ebird_paths |>
  purrr::map(\(path){
    process_barcharts(path) |>
      # select relevant columns for plotting/analysis
      dplyr::select(
        common_name,
        scientific_name,
        month,
        week,
        detection_frequency,
        n_detections) |>
      # each month is split into 4 entries, one per week
      # so sum all observations in a month into one number
      dplyr::summarise(
        .by = c(scientific_name, month, common_name),
        observations_for_month = sum(n_detections)
      ) |>
      # assign months numbers for continuous plotting on x axis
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
      # filter for pelicans only
      dplyr::filter(stringr::str_detect(scientific_name, "Pelecanus"),
                    # remove pink-backed pelicans (only one observation in 2003)
                    common_name != "Pink-backed Pelican" )
  })
```

Define plot palette and plot elements

``` r
# define global size for plots
global_size <- 50
```

Define functions

``` r
plot_multi_year_observations <- function(
    combined_table,
    plot_title
    ) {
  ggplot(
  combined_table, 
  aes(
    x = month_number, 
    y = observations_for_month, 
    color = year,
    group = factor(year),
    alpha(0.5)
    )
  ) +
  scale_x_continuous(
    breaks = c(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12),
    labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
  ) +
    scale_color_continuous(
      palette = "viridis",
      limits = range(combined_table$year),
      breaks = c(unique(combined_table$year))) +
  geom_line(linewidth = 3) +
    facet_wrap(~ common_name, ncol = 1) +
  labs(
    title = plot_title,
    x = "Month",
    y = "Number of observations",
    color = "Year"
  ) +
  theme_bw(base_size = global_size) +
  theme(
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.box.background = element_rect(fill = "transparent", colour = NA),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    legend.title.position = "left",
    legend.title = element_text(margin = margin(r = 100)),
    legend.key.width  = unit(9, "cm"),
    legend.key.height = unit(1, "cm"),
    legend.text = element_text(
      angle = 45, 
      hjust = 1, 
      vjust = 1
    )
  )
}  
```

Combine tables from multiple years so bird observations from the same
species for different years can be plotted in the same graph

``` r
combined_pelicans_table <- purrr::list_rbind(ebird_results, names_to = "year") |>
  # shorten "year" column values to just include year
  dplyr::mutate(
    year = as.numeric(stringr::str_split_i(year, "_", 2))
  )
```

plot

``` r
# Create the line plot
plot_multi_year_observations(combined_pelicans_table, "Monthly Santa Cruz Pelican Observations (2000-2026)")
```

<div id="fig-combined_pelican_obs">

<img
src="santa_cruz_birds_files/figure-commonmark/fig-combined_pelican_obs-1.png"
id="fig-combined_pelican_obs" />

Figure 1

</div>

Save plot as clear png for infographic:

``` r
# Create the line plot
plot <- plot_multi_year_observations(combined_pelicans_table, "Monthly Santa Cruz Pelican Observations (2000-2026)")

ggsave("clear_plot.png", plot = plot, bg = "transparent", height = 36, width = 24, units = "in")
```

Print R session info

``` r
sessionInfo()
```

    R version 4.4.3 (2025-02-28)
    Platform: aarch64-apple-darwin20
    Running under: macOS 27.0.1

    Matrix products: default
    BLAS:   /Library/Frameworks/R.framework/Versions/4.4-arm64/Resources/lib/libRblas.0.dylib 
    LAPACK: /Library/Frameworks/R.framework/Versions/4.4-arm64/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.0

    locale:
    [1] en_US.UTF-8/en_US.UTF-8/en_US.UTF-8/C/en_US.UTF-8/en_US.UTF-8

    time zone: America/Los_Angeles
    tzcode source: internal

    attached base packages:
    [1] stats     graphics  grDevices utils     datasets  methods   base     

    other attached packages:
    [1] UpSetR_1.4.1  ggplot2_4.0.5 auk_0.10.0   

    loaded via a namespace (and not attached):
     [1] generics_0.1.4     tidyr_1.3.2        stringi_1.8.9      hms_1.1.4         
     [5] digest_0.6.39      magrittr_2.0.5     evaluate_1.0.5     grid_4.4.3        
     [9] RColorBrewer_1.1-3 fastmap_1.2.0      rprojroot_2.1.1    plyr_1.8.9        
    [13] jsonlite_2.0.0     gridExtra_2.3.1    purrr_1.2.2        viridisLite_0.4.3 
    [17] scales_1.4.0       textshaping_1.0.4  cli_3.6.6          rlang_1.3.0       
    [21] crayon_1.5.3       bit64_4.8.6        withr_3.0.3        yaml_2.3.12       
    [25] otel_0.2.0         tools_4.4.3        parallel_4.4.3     tzdb_0.5.0        
    [29] dplyr_1.2.1        vctrs_0.7.3        R6_2.6.1           lifecycle_1.0.5   
    [33] stringr_1.6.0      bit_4.6.0          vroom_1.7.1        ragg_1.5.0        
    [37] pkgconfig_2.0.3    pillar_1.11.1      gtable_0.3.6       glue_1.8.1        
    [41] Rcpp_1.1.2         systemfonts_1.3.1  xfun_0.63          tibble_3.3.1      
    [45] tidyselect_1.2.1   rstudioapi_0.18.0  knitr_1.52         farver_2.1.2      
    [49] htmltools_0.5.9    rmarkdown_2.32     labeling_0.4.3     readr_2.2.0       
    [53] compiler_4.4.3     S7_1.0.1          
