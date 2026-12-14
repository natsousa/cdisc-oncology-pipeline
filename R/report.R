# HTML report and GitHub Pages artifacts --------------------------------------

render_pipeline_report <- function(output_dir, sdtm_source) {
  target_dir <- if (identical(sdtm_source, "pharmaversesdtm")) {
    "docs"
  } else {
    file.path(output_dir, "report")
  }
  artifact_dir <- file.path(target_dir, "artifacts")
  dir.create(artifact_dir, recursive = TRUE, showWarnings = FALSE)

  files <- c(
    file.path(output_dir, "sdtm_checks_summary.csv"),
    file.path(output_dir, "sdtm_checks_report.xlsx"),
    file.path(output_dir, "tables", c(
      "bor_by_arm.csv", "orr_by_arm.csv", "tte_medians.csv",
      "km_os.png", "km_pfs.png"
    )),
    file.path(output_dir, "define", c("define.adam.xml", "define.adam.html", "check.adam.html"))
  )
  files <- c(files, list.files(
    file.path(output_dir, "tlf"),
    pattern = "\\.rtf$",
    full.names = TRUE
  ))
  files <- files[file.exists(files)]
  if (!length(files)) {
    stop("No report artifacts found in ", output_dir, call. = FALSE)
  }
  copied <- file.copy(
    files,
    file.path(artifact_dir, basename(files)),
    overwrite = TRUE
  )
  if (!all(copied)) {
    stop("Failed to copy one or more report artifacts.", call. = FALSE)
  }
  if (!file.copy("ADRG.md", file.path(artifact_dir, "ADRG.md"), overwrite = TRUE)) {
    stop("Failed to copy ADRG.md to the report artifacts.", call. = FALSE)
  }

  if (!requireNamespace("quarto", quietly = TRUE)) {
    stop("The quarto R package is required to render the HTML report.", call. = FALSE)
  }
  quarto::quarto_render(
    input = normalizePath("report/report.qmd"),
    output_file = "index.html",
    execute_dir = normalizePath(target_dir, mustWork = FALSE),
    execute_params = list(artifact_dir = normalizePath(artifact_dir)),
    quarto_args = c("--output-dir", normalizePath(target_dir, mustWork = FALSE)),
    quiet = FALSE
  )
  invisible(file.path(target_dir, "index.html"))
}
