# SDTM input / ADaM output helpers ---------------------------------------------

sdtm_domains <- c("dm", "ds", "ex", "ae", "lb", "cm", "mh", "vs", "rs", "tu", "tr")

# Mapping from SDTM domain to the pharmaversesdtm example dataset.
# RS/TU/TR use the RECIST 1.1 oncology cohort linked to the CDISC pilot DM.
example_datasets <- c(
  dm = "dm", ds = "ds", ex = "ex", ae = "ae", lb = "lb", cm = "cm",
  mh = "mh", vs = "vs", rs = "rs_onco", tu = "tu_onco", tr = "tr_onco"
)

read_sdtm_file <- function(dir, domain) {
  candidates <- file.path(dir, paste0(domain, c(".xpt", ".sas7bdat", ".csv")))
  path <- candidates[file.exists(candidates)][1]
  if (is.na(path)) {
    return(NULL)
  }
  switch(tools::file_ext(path),
    xpt = haven::read_xpt(path),
    sas7bdat = haven::read_sas(path),
    csv = readr::read_csv(path, show_col_types = FALSE, guess_max = 1e5)
  )
}

load_sdtm <- function(source = c("pharmaversesdtm", "files"),
                      dir = "data/sdtm",
                      domains = sdtm_domains) {
  source <- match.arg(source)
  sdtm <- lapply(stats::setNames(domains, domains), function(d) {
    if (source == "pharmaversesdtm") {
      getExportedValue("pharmaversesdtm", example_datasets[[d]])
    } else {
      read_sdtm_file(dir, d)
    }
  })
  sdtm <- Filter(Negate(is.null), sdtm)

  required <- c("dm", "ds", "ex", "rs", "tu")
  missing <- setdiff(required, names(sdtm))
  if (length(missing) > 0) {
    stop("Required SDTM domain(s) not found: ", paste(missing, collapse = ", "))
  }
  # SAS/CSV blanks -> NA, as expected by admiral
  lapply(sdtm, admiral::convert_blanks_to_na)
}

write_adam <- function(data, name, dir, spec_path = "specs/adam_spec.xlsx") {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(data, file.path(dir, paste0(name, ".rds")))
  spec <- read_adam_spec(spec_path)
  xpt_data <- apply_adam_spec(data, name, spec)
  dataset_metadata <- spec$datasets[spec$datasets$dataset == toupper(name), , drop = FALSE]
  xportr::xportr_write(
    xpt_data,
    file.path(dir, paste0(name, ".xpt")),
    metadata = dataset_metadata,
    domain = toupper(name),
    strict_checks = TRUE
  )
  invisible(data)
}
