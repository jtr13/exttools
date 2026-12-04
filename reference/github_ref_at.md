# Commit of a GitHub repository as of a date

Returns the SHA of the last commit on or before `date` on the default
branch (or on the branch named in a `/tree/<branch>/...` URL). Uses a
blobless clone, so it needs git but no GitHub API calls.

## Usage

``` r
github_ref_at(repo_url, date)
```

## Arguments

- repo_url:

  GitHub repository URL (optionally including /tree/branch/path)

- date:

  Date or "YYYY-MM-DD" string

## Value

Commit SHA, or NA if the repository or a commit by that date is not
found
