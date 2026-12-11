# Generate Comprehensive Multiverse Analysis Report

Creates a detailed text report and violin plots summarizing multiverse
analysis results

## Usage

``` r
generate_multiverse_report(
  results,
  specifications,
  original_data,
  output_format = "markdown",
  include_plots = TRUE,
  plot_output_dir = NULL
)
```

## Arguments

- results:

  Data frame containing multiverse analysis results

- specifications:

  Data frame containing analysis specifications

- original_data:

  Original dataset used for analysis

- output_format:

  Character: "markdown", "html", or "text" for report format

- include_plots:

  Logical: whether to generate violin plots

- plot_output_dir:

  Character: directory to save plots (if NULL, plots returned as list)

## Value

List containing report text and plots (if requested)
