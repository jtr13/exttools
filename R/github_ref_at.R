# ---- internal helper (not exported) ----

#' Commit of a GitHub repository as of a date
#'
#' Returns the SHA of the last commit on or before `date` on the default
#' branch (or on the branch named in a `/tree/<branch>/...` URL). Uses a
#' blobless clone, so it needs git but no GitHub API calls.
#'
#' @param repo_url GitHub repository URL (optionally including /tree/branch/path)
#' @param date Date or "YYYY-MM-DD" string
#' @return Commit SHA, or NA if the repository or a commit by that date is not found
#' @keywords internal
github_ref_at <- function(repo_url, date) {
  m <- regexec("^https://github\\.com/[^/]+/[^/]+/tree/([^/]+)", repo_url)
  branch <- regmatches(repo_url, m)[[1]][2]
  remote <- paste0(sub("/tree/.*$", "", repo_url), ".git")

  repo_dir <- tempfile("ref_at_")
  on.exit(unlink(repo_dir, recursive = TRUE, force = TRUE), add = TRUE)

  git <- function(args) {
    processx::run("git", args = args, error_on_status = FALSE,
                  env = c("GIT_TERMINAL_PROMPT" = "0"))
  }

  res <- git(c("clone", "--filter=blob:none", "--no-checkout", "--quiet", remote, repo_dir))
  if (res$status != 0L) return(NA_character_)

  ref <- if (is.na(branch)) "HEAD" else paste0("origin/", branch)
  res <- git(c("-C", repo_dir, "rev-list", "-1",
               paste0("--before=", as.Date(date), " 23:59:59"), ref))
  sha <- trimws(res$stdout)
  if (res$status != 0L || !nzchar(sha)) NA_character_ else sha
}
