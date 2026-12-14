pkgs <- c(
  "admiral", "admiralonco", "pharmaversesdtm", "sdtmchecks",
  "dplyr", "haven", "readr", "openxlsx", "survival", "testthat", "withr",
  "xportr", "defineR", "tern", "rtables", "formatters", "r2rtf", "quarto"
)
missing <- setdiff(pkgs, rownames(installed.packages()))
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
