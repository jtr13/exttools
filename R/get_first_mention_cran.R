#' Find the first CRAN release mentioning a symbol in `R/`
#'
#' Downloads (and caches) CRAN source tarballs for a package, scans versions in
#' chronological order, and returns the earliest CRAN release whose source code
#' under `R/` contains a mention of `fname`.
#'
#' This function searches both the current CRAN release and archived releases
#' under `src/contrib/Archive/<package>/`. Each version is downloaded only once
#' and parsed results are cached locally to avoid repeated network access.
#'
#' @param package Character scalar. CRAN package name (e.g. `"ggplot2"`).
#' @param fname Character scalar. Symbol name to search for
#'   (e.g. `"geom_point"`).
#' @param date_only Logical; if `TRUE`, return only the CRAN publication `Date`.
#'   Defaults to `FALSE`.
#' @param pattern Optional character regex used to search for the symbol.
#'   If `NULL`, a default pattern is used that matches the symbol name as a
#'   standalone identifier.
#' @param repos Character scalar. CRAN mirror URL. Defaults to
#'   `"https://cloud.r-project.org"`.
#' @param cache_dir Directory used to cache parsed CRAN package data.
#'   Defaults to
#'   `getOption("ggext.cran_mention_cache", file.path(tempdir(), "cran_mention_cache"))`.
#'
#' @details
#' Version history is reconstructed by listing source tarballs from CRAN and the
#' CRAN Archive, then scanning each version in ascending order using
#'
#' - the `DESCRIPTION` file to obtain the publication date
#' - all files under `R/` to search for occurrences of the symbol
#'
#' The search looks for any occurrence of the symbol name in `R/` files,
#' rather than requiring a top-level assignment such as
#'
#' ```
#' foo <- function(...)
#' ```
#'
#' This approach is more reliable for older packages (including early versions
#' of ggplot2) where user-facing functions may not be defined with direct
#' assignments.
#'
#' When multiple files contain the symbol, files whose filenames contain all
#' underscore-separated parts of the symbol name are searched first. For
#' example, for `geom_bar`, files whose names contain both `"geom"` and `"bar"`
#' are prioritized.
#'
#' Results are cached on disk so that CRAN tarballs are not downloaded again in
#' future sessions. By default the cache directory is controlled by the option
#' `ggext.cran_function_cache`. If this option is not set, a temporary directory
#' is used and the cache will be lost when the R session ends.
#'
#' To make the cache persistent across sessions, add something like the
#' following to your `.Rprofile`:
#'
#' ```
#' options(
#'   ggext.git_cache           = "~/ggext_git_cache",
#'   ggext.cran_cache          = "~/ggext_cran",
#'   ggext.cran_function_cache = "~/ggext_cran_function_cache"
#' )
#' ```
#'
#' After restarting R, the same cache will be reused in every session.
#'
#' @return
#' If a matching CRAN release is found:
#'
#' - If `date_only = TRUE`, a `Date`.
#' - Otherwise, a one-row `data.frame` with columns:
#'
#'   - `package` — Package name
#'   - `fname` — Symbol name
#'   - `version` — CRAN version where the symbol first appears
#'   - `first_cran` — CRAN publication date (may be `NA` for older releases)
#'   - `url` — Tarball URL for that version
#'   - `file` — File under `R/` where the first match was found
#'
#' If not found, returns `NA` when `date_only = TRUE`, otherwise `NULL`.
#'
#' @examples
#' \dontrun{
#' # First CRAN version mentioning geom_point
#' get_first_mention_cran("ggplot2", "geom_point")
#'
#' # Date only
#' get_first_mention_cran("ggplot2", "geom_point", date_only = TRUE)
#'
#' # Custom pattern
#' get_first_mention_cran(
#'   "ggplot2",
#'   "geom_point",
#'   pattern = "geom_point"
#' )
#' }
#'
#' @export
get_first_mention_cran <- function(
    package, fname,
    date_only = FALSE,
    pattern = NULL,
    repos = "https://cloud.r-project.org",
    cache_dir = getOption(
      "ggext.cran_function_cache",
      file.path(tempdir(), "cran_function_cache")
    )
) {
  message("Processing: ", package, " ", fname)

  if (is.null(pattern)) {
    pattern <- sprintf("(^|[^A-Za-z0-9_.])%s([^A-Za-z0-9_.]|$)", fname)
  }

  pkg_cache <- file.path(cache_dir, package)
  parsed_cache <- file.path(pkg_cache, "parsed")
  dir.create(parsed_cache, recursive = TRUE, showWarnings = FALSE)

  prioritize_r_code <- function(r_code, fname) {
    if (!length(r_code)) return(r_code)

    parts <- strsplit(tolower(fname), "_", fixed = TRUE)[[1]]
    file_norm <- tolower(basename(names(r_code)))

    priority <- vapply(
      file_norm,
      function(x) all(vapply(parts, grepl, logical(1), x, fixed = TRUE)),
      logical(1)
    )

    r_code[c(which(priority), which(!priority))]
  }

  get_version_index <- function() {
    index_path <- file.path(pkg_cache, "index.rds")
    if (file.exists(index_path)) return(readRDS(index_path))

    arch_url <- sprintf("%s/src/contrib/Archive/%s/", repos, package)
    arch_lines <- tryCatch(readLines(arch_url, warn = FALSE), error = function(e) NULL)

    arch_files <- character()
    if (!is.null(arch_lines)) {
      m <- regmatches(
        arch_lines,
        gregexpr(sprintf("%s_.*?\\.tar\\.gz", package), arch_lines)
      )
      arch_files <- unique(unlist(m))
    }

    ap <- tryCatch(
      utils::available.packages(repos = repos, type = "source"),
      error = function(e) NULL
    )

    curr_file <- if (!is.null(ap) && package %in% rownames(ap)) {
      sprintf("%s_%s.tar.gz", package, ap[package, "Version"])
    } else {
      character()
    }

    all_files <- unique(c(arch_files, curr_file))
    if (!length(all_files)) return(NULL)

    df <- data.frame(
      version = sub(
        paste0("^", package, "_"),
        "",
        sub("\\.tar\\.gz$", "", all_files)
      ),
      url = ifelse(
        all_files %in% arch_files,
        paste0(arch_url, all_files),
        sprintf("%s/src/contrib/%s", repos, all_files)
      )
    )

    df <- df[order(numeric_version(df$version)), ]
    saveRDS(df, index_path)
    df
  }

  parse_version <- function(url, version) {
    cache_path <- file.path(parsed_cache, paste0(version, ".rds"))
    if (file.exists(cache_path)) return(readRDS(cache_path))

    tmp_tar <- tempfile(fileext = ".tar.gz")
    tmp_dir <- tempfile()
    dir.create(tmp_dir)

    on.exit(unlink(c(tmp_tar, tmp_dir), recursive = TRUE), add = TRUE)

    ok <- tryCatch(
      utils::download.file(url, tmp_tar, quiet = TRUE, mode = "wb"),
      error = function(e) 1
    )
    if (ok != 0) return(NULL)

    members <- tryCatch(
      utils::untar(tmp_tar, list = TRUE),
      error = function(e) character()
    )

    r_targets <- members[grepl(sprintf("^(\\./)?%s/R/.+\\.[Rr]$", package), members)]
    desc_target <- members[grepl(sprintf("^(\\./)?%s/DESCRIPTION$", package), members)]

    if (!length(desc_target)) return(NULL)

    utils::untar(tmp_tar, files = c(r_targets, desc_target), exdir = tmp_dir)

    desc_file <- list.files(
      tmp_dir,
      pattern = "^DESCRIPTION$",
      recursive = TRUE,
      full.names = TRUE
    )[1]

    desc <- read.dcf(desc_file)

    date_str <- if ("Date/Publication" %in% colnames(desc)) {
      desc[1, "Date/Publication"]
    } else if ("Date" %in% colnames(desc)) {
      desc[1, "Date"]
    } else {
      NA_character_
    }

    r_files <- list.files(
      tmp_dir,
      pattern = "\\.[Rr]$",
      recursive = TRUE,
      full.names = TRUE
    )

    r_files <- r_files[
      grepl(sprintf("(^|/)%s/R/", package), gsub("\\\\", "/", r_files))
    ]

    r_code <- vapply(
      r_files,
      function(path) paste(readLines(path, warn = FALSE), collapse = "\n"),
      character(1)
    )

    names(r_code) <- sub(
      sprintf("^.*?%s/", package),
      "",
      gsub("\\\\", "/", r_files)
    )

    out <- list(
      version = version,
      date = suppressWarnings(as.Date(as.character(date_str))),
      r_code = r_code
    )

    saveRDS(out, cache_path)
    out
  }

  versions <- get_version_index()
  if (is.null(versions)) return(if (date_only) as.Date(NA) else NULL)

  for (i in seq_len(nrow(versions))) {
    info <- parse_version(versions$url[i], versions$version[i])
    if (is.null(info) || !length(info$r_code)) next

    r_code <- prioritize_r_code(info$r_code, fname)
    hits <- grepl(pattern, r_code, perl = TRUE)

    if (any(hits)) {
      if (date_only) return(info$date)

      return(data.frame(
        package = package,
        fname = fname,
        version = info$version,
        first_cran = info$date,
        url = versions$url[i],
        file = names(r_code)[which(hits)[1]]
      ))
    }
  }

  if (date_only) as.Date(NA) else NULL
}
