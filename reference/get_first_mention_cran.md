# Find the first CRAN release mentioning a symbol in `R/`

Downloads (and caches) CRAN source tarballs for a package, scans
versions in chronological order, and returns the earliest CRAN release
whose source code under `R/` contains a mention of `fname`.

## Usage

``` r
get_first_mention_cran(
  package,
  fname,
  date_only = FALSE,
  pattern = NULL,
  repos = "https://cloud.r-project.org",
  cache_dir = getOption("ggext.cran_function_cache", file.path(tempdir(),
    "cran_function_cache"))
)
```

## Arguments

- package:

  Character scalar. CRAN package name (e.g. `"ggplot2"`).

- fname:

  Character scalar. Symbol name to search for (e.g. `"geom_point"`).

- date_only:

  Logical; if `TRUE`, return only the CRAN publication `Date`. Defaults
  to `FALSE`.

- pattern:

  Optional character regex used to search for the symbol. If `NULL`, a
  default pattern is used that matches the symbol name as a standalone
  identifier.

- repos:

  Character scalar. CRAN mirror URL. Defaults to
  `"https://cloud.r-project.org"`.

- cache_dir:

  Directory used to cache parsed CRAN package data. Defaults to
  `getOption("ggext.cran_mention_cache", file.path(tempdir(), "cran_mention_cache"))`.

## Value

If a matching CRAN release is found:

- If `date_only = TRUE`, a `Date`.

- Otherwise, a one-row `data.frame` with columns:

  - `package` — Package name

  - `fname` — Symbol name

  - `version` — CRAN version where the symbol first appears

  - `first_cran` — CRAN publication date (may be `NA` for older
    releases)

  - `url` — Tarball URL for that version

  - `file` — File under `R/` where the first match was found

If not found, returns `NA` when `date_only = TRUE`, otherwise `NULL`.

## Details

This function searches both the current CRAN release and archived
releases under `src/contrib/Archive/<package>/`. Each version is
downloaded only once and parsed results are cached locally to avoid
repeated network access.

Version history is reconstructed by listing source tarballs from CRAN
and the CRAN Archive, then scanning each version in ascending order
using

- the `DESCRIPTION` file to obtain the publication date

- all files under `R/` to search for occurrences of the symbol

The search looks for any occurrence of the symbol name in `R/` files,
rather than requiring a top-level assignment such as

    foo <- function(...)

This approach is more reliable for older packages (including early
versions of ggplot2) where user-facing functions may not be defined with
direct assignments.

When multiple files contain the symbol, files whose filenames contain
all underscore-separated parts of the symbol name are searched first.
For example, for `geom_bar`, files whose names contain both `"geom"` and
`"bar"` are prioritized.

Results are cached on disk so that CRAN tarballs are not downloaded
again in future sessions. By default the cache directory is controlled
by the option `ggext.cran_function_cache`. If this option is not set, a
temporary directory is used and the cache will be lost when the R
session ends.

To make the cache persistent across sessions, add something like the
following to your `.Rprofile`:

    options(
      ggext.git_cache           = "~/ggext_git_cache",
      ggext.cran_cache          = "~/ggext_cran",
      ggext.cran_function_cache = "~/ggext_cran_function_cache"
    )

After restarting R, the same cache will be reused in every session.

## Examples

``` r
if (FALSE) { # \dontrun{
# First CRAN version mentioning geom_point
get_first_mention_cran("ggplot2", "geom_point")

# Date only
get_first_mention_cran("ggplot2", "geom_point", date_only = TRUE)

# Custom pattern
get_first_mention_cran(
  "ggplot2",
  "geom_point",
  pattern = "geom_point"
)
} # }
```
