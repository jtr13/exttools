# Extract ggplot2 grammar components from a GitHub repository

Extract ggplot2 grammar components from a GitHub repository

## Usage

``` r
get_components_github(pkg_name, repo_url, date = NULL)
```

## Arguments

- pkg_name:

  Package name

- repo_url:

  GitHub repository URL (optionally including /tree/branch/path)

- date:

  Optional date ("YYYY-MM-DD"). If given, the repository is read as of
  the last commit on or before this date instead of its current state.

## Value

A data.frame with package, component, and function names
