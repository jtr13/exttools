# Determine ggplot2 dependency for a GitHub package

Determine ggplot2 dependency for a GitHub package

## Usage

``` r
which_dep_github(repo_url, date = NULL)
```

## Arguments

- repo_url:

  GitHub repository URL

- date:

  Optional date ("YYYY-MM-DD"). If given, DESCRIPTION is read as of the
  last commit on or before this date instead of its current state.

## Value

One of "depends", "imports", "suggests", or NA
