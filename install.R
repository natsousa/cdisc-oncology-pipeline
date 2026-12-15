pkgs <- c(
  "admiral", "admiralonco", "pharmaversesdtm", "sdtmchecks",
  "dplyr", "haven", "readr", "openxlsx", "survival", "testthat", "withr",
  "xportr", "defineR", "tern", "rtables", "formatters", "r2rtf", "quarto"
)
missing <- setdiff(pkgs, rownames(installed.packages()))
repos <- c(
  pharmaverse = "https://pharmaverse.r-universe.dev",
  CRAN = "https://cloud.r-project.org"
)
if (length(missing)) install.packages(missing, repos = repos)

still_missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(still_missing)) {
  stop(
    "Failed to install required R packages: ",
    paste(still_missing, collapse = ", "),
    call. = FALSE
  )
}
