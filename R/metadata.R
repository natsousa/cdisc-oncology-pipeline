# ADaM metadata and XPT/define.xml outputs ------------------------------------

adam_dataset_labels <- c(
  ADSL = "Subject Level Analysis Dataset",
  ADRS = "Oncology Response Analysis Dataset",
  ADTTE = "Time-to-Event Analysis Dataset"
)

adam_dataset_structure <- c(
  ADSL = "ADSL - One record per subject",
  ADRS = "ADRS - One record per subject per response parameter and analysis sequence",
  ADTTE = "ADTTE - One record per subject per time-to-event parameter"
)

adam_variable_labels <- c(
  STUDYID = "Study Identifier",
  DOMAIN = "Domain Abbreviation",
  USUBJID = "Unique Subject Identifier",
  SUBJID = "Subject Identifier for the Study",
  SITEID = "Study Site Identifier",
  AGE = "Age",
  AGEU = "Age Units",
  AGEGR1 = "Pooled Age Group 1",
  SEX = "Sex",
  RACE = "Race",
  ETHNIC = "Ethnicity",
  COUNTRY = "Country",
  ARMCD = "Planned Arm Code",
  ARM = "Description of Planned Arm",
  ACTARMCD = "Actual Arm Code",
  ACTARM = "Description of Actual Arm",
  TRT01P = "Description of Planned Arm",
  TRT01A = "Description of Actual Arm",
  TRTSDT = "Date of First Exposure to Treatment",
  TRTEDT = "Date of Last Exposure to Treatment",
  TRTSDTM = "Datetime of First Exposure to Treatment",
  TRTEDTM = "Datetime of Last Exposure to Treatment",
  TRTDURD = "Total Treatment Duration in Days",
  RANDDT = "Date of Randomization",
  DTHDT = "Date of Death",
  DTHFL = "Subject Death Flag",
  LSTALVDT = "Date Last Known Alive",
  EOSDT = "End of Study Date",
  EOSSTT = "End of Study Status",
  SAFFL = "Safety Population Flag",
  ITTFL = "Intent-to-Treat Population Flag",
  PARAMCD = "Parameter Code",
  PARAM = "Parameter",
  PARCAT1 = "Parameter Category 1",
  PARCAT2 = "Parameter Category 2",
  PARCAT3 = "Parameter Category 3",
  ADT = "Analysis Date",
  ADTF = "Analysis Date Imputation Flag",
  AVAL = "Analysis Value",
  AVALC = "Analysis Value Character",
  AVALU = "Analysis Value Unit",
  ANL01FL = "Analysis Record Flag 01",
  ANL02FL = "Analysis Record Flag 02",
  ASEQ = "Analysis Sequence Number",
  RSSEQ = "Source Response Sequence Number",
  RSLNKGRP = "Response Link Group",
  RSTESTCD = "Response Test Short Name",
  RSTEST = "Response Test Name",
  RSCAT = "Category of Response",
  RSORRES = "Result or Finding in Original Units",
  RSSTRESC = "Character Result or Finding in Standard Format",
  RSSTAT = "Completion Status",
  RSREASND = "Reason Result or Finding Not Done",
  RSEVAL = "Evaluator",
  RSEVALID = "Evaluator Identifier",
  RSACPTFL = "Accepted Record Flag",
  VISITNUM = "Visit Number",
  VISIT = "Visit Name",
  RSDTC = "Date/Time of Response Collection",
  RSDY = "Study Day of Response Collection",
  RANDDT = "Date of Randomization",
  CNSR = "Censoring Indicator",
  CNSDTDSC = "Censoring Date Description",
  STARTDT = "Time-to-Event Analysis Start Date",
  EVNTDESC = "Event Description",
  SRCDOM = "Source Domain",
  SRCVAR = "Source Variable",
  SRCSEQ = "Source Sequence Number"
)

adam_variable_label <- function(data, variable) {
  label <- unname(adam_variable_labels[variable])
  if (!is.na(label) && nzchar(label)) {
    return(label)
  }
  source_label <- attr(data[[variable]], "label", exact = TRUE)
  if (!is.null(source_label) && nzchar(source_label)) {
    return(substr(source_label, 1, 40))
  }
  paste("Variable", variable)
}

adam_value_level_metadata <- function(data, dataset) {
  if (!dataset %in% c("ADRS", "ADTTE") || !"PARAMCD" %in% names(data)) {
    return(NULL)
  }
  value_variables <- intersect(
    if (dataset == "ADRS") c("AVAL", "AVALC", "AVALU") else c("AVAL", "AVALU"),
    names(data)
  )
  parameter_codes <- unique(data$PARAMCD[!is.na(data$PARAMCD)])
  rows <- lapply(value_variables, function(variable) {
    lapply(seq_along(parameter_codes), function(order_number) {
      parameter_code <- parameter_codes[[order_number]]
      subset <- data[data$PARAMCD == parameter_code, , drop = FALSE]
      values <- subset[[variable]]
      value_type <- if (inherits(values, "POSIXt")) {
        "datetime"
      } else if (inherits(values, "Date")) {
        "date"
      } else if (is.integer(values)) {
        "integer"
      } else if (is.numeric(values)) {
        "float"
      } else {
        "text"
      }
      observed <- if (is.character(values)) nchar(values[!is.na(values)]) else numeric()
      value_length <- if (length(observed)) max(1, max(observed)) else 8
      param_label <- unique(data$PARAM[data$PARAMCD == parameter_code])
      label <- if (length(param_label) && !is.na(param_label[[1]])) {
        paste(variable, "for", param_label[[1]])
      } else {
        paste(variable, "for", parameter_code)
      }
      data.frame(
        DOMAIN = dataset,
        VARIABLE = variable,
        WHERECLAUSEOID = NA_character_,
        VALUEVAR = "PARAMCD",
        VARNUM = order_number,
        VALUENAME = parameter_code,
        TYPE = value_type,
        LENGTH = value_length,
        LABEL = label,
        SIGNIFICANTDIGITS = NA_integer_,
        ORIGIN = "Derived",
        COMMENTOID = NA_character_,
        DISPLAYFORMAT = NA_character_,
        COMPUTATIONMETHODOID = paste0("METHOD_", dataset),
        CODELISTNAME = NA_character_,
        MANDATORY = "No",
        ROLE = NA_character_,
        ROLECODELIST = NA_character_,
        stringsAsFactors = FALSE
      )
    })
  })
  do.call(rbind, unlist(rows, recursive = FALSE))
}

read_adam_spec <- function(path = "specs/adam_spec.xlsx") {
  if (!file.exists(path)) {
    stop("ADaM metadata specification not found: ", path, call. = FALSE)
  }

  variables <- openxlsx::read.xlsx(path, sheet = "VARIABLE_METADATA")
  datasets <- openxlsx::read.xlsx(path, sheet = "TOC_METADATA")
  required_variables <- c("DOMAIN", "VARNUM", "VARIABLE", "TYPE", "LENGTH", "LABEL")
  required_datasets <- c("OID", "LABEL")
  if (!all(required_variables %in% names(variables))) {
    stop("VARIABLE_METADATA is missing required columns.", call. = FALSE)
  }
  if (!all(required_datasets %in% names(datasets))) {
    stop("TOC_METADATA is missing required columns.", call. = FALSE)
  }

  list(
    variables = variables,
    datasets = data.frame(
      dataset = as.character(datasets$OID),
      label = as.character(datasets$LABEL),
      stringsAsFactors = FALSE
    )
  )
}

create_adam_spec <- function(adam, path = "specs/adam_spec.xlsx", overwrite = FALSE) {
  if (file.exists(path) && !overwrite) {
    stop("ADaM metadata specification already exists: ", path, call. = FALSE)
  }
  if (!length(adam) || is.null(names(adam))) {
    stop("Provide a named list of ADaM data frames.", call. = FALSE)
  }

  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  temp_dir <- tempfile("adam-spec-")
  dir.create(temp_dir)
  on.exit(unlink(temp_dir, recursive = TRUE), add = TRUE)

  for (name in names(adam)) {
    haven::write_xpt(adam[[name]], file.path(temp_dir, paste0(toupper(name), ".xpt")))
  }
  template <- defineR::write_metadata(
    temp_dir,
    type = "adam",
    src_dir = temp_dir,
    check = FALSE
  )
  sheet_names <- names(openxlsx::loadWorkbook(template))
  sheets <- stats::setNames(lapply(sheet_names, function(sheet) {
    openxlsx::read.xlsx(template, sheet = sheet)
  }), sheet_names)

  header <- sheets$DEFINE_HEADER_METADATA
  study_id <- if ("STUDYID" %in% names(adam$adsl)) {
    as.character(adam$adsl$STUDYID[[1]])
  } else {
    "DEMO"
  }
  header[1, ] <- list(
    FILEOID = "DEFINE_ADAM",
    STUDYOID = study_id,
    STUDYNAME = "CDISC Pilot with Oncology Example Domains",
    STUDYDESCRIPTION = paste(
      "Illustrative ADaM data derived from public CDISC pilot data and",
      "pharmaversesdtm oncology response domains; not a cancer efficacy study."
    ),
    PROTOCOLNAME = "CDISC-PILOT01-DEMO",
    STANDARD = "ADaM-IG",
    VERSION = "1.3",
    SCHEMALOCATION = "http://www.cdisc.org/ns/odm/v1.2",
    STYLESHEET = "define2-0-0.xsl"
  )
  sheets$DEFINE_HEADER_METADATA <- header

  toc <- sheets$TOC_METADATA
  toc$OID <- toupper(names(adam))
  toc$NAME <- toupper(names(adam))
  toc$DATASETORDER <- seq_along(adam)
  toc$REPEATING <- ifelse(toupper(names(adam)) == "ADSL", "No", "Yes")
  toc$ISREFERENCEDATA <- "No"
  toc$PURPOSE <- "Analysis"
  toc$LABEL <- unname(adam_dataset_labels[toupper(names(adam))])
  toc$STRUCTURE <- unname(adam_dataset_structure[toupper(names(adam))])
  toc$DOMAINKEYS <- vapply(toupper(names(adam)), function(dataset) {
    if (dataset == "ADSL") "STUDYID, USUBJID" else "STUDYID, USUBJID, PARAMCD, ASEQ"
  }, character(1))
  toc$CLASS <- ifelse(
    toupper(names(adam)) == "ADSL",
    "Subject level analysis dataset",
    "Basic data structure"
  )
  toc$ARCHIVELOCATIONID <- tolower(names(adam))
  toc$COMMENTOID <- paste0(toupper(names(adam)), "_NOTE")
  sheets$TOC_METADATA <- toc
  comments <- data.frame(
    COMMENTOID = toc$COMMENTOID,
    COMMENT = paste(
      "Demonstration dataset derived by the example R pipeline;",
      "review study-specific assumptions before reuse."
    ),
    stringsAsFactors = FALSE
  )
  sheets$COMMENTS <- comments

  variables <- sheets$VARIABLE_METADATA
  variable_rows <- lapply(names(adam), function(name) {
    data <- adam[[name]]
    dataset <- toupper(name)
    rows <- variables[variables$DOMAIN == dataset, , drop = FALSE]
    rows <- rows[match(toupper(names(data)), rows$VARIABLE), , drop = FALSE]
    rows$DOMAIN <- dataset
    rows$VARNUM <- seq_along(data)
    rows$VARIABLE <- toupper(names(data))
    rows$TYPE <- vapply(data, function(x) {
      if (inherits(x, "POSIXt")) return("datetime")
      if (inherits(x, "Date")) return("date")
      if (is.integer(x)) return("integer")
      if (is.numeric(x)) return("float")
      "text"
    }, character(1))
    rows$LENGTH <- vapply(data, function(x) {
      if (!is.character(x)) return(8)
      lengths <- nchar(x[!is.na(x)])
      if (!length(lengths)) return(1)
      max(1, min(200, max(lengths)))
    }, numeric(1))
    rows$LABEL <- vapply(names(data), function(variable) {
      substr(adam_variable_label(data, variable), 1, 40)
    }, character(1))
    rows$ORIGIN <- ifelse(rows$VARIABLE %in% c("STUDYID", "USUBJID"), "DM", "Derived")
    rows$KEYSEQUENCE <- NA_integer_
    key_variables <- switch(
      dataset,
      ADSL = c("STUDYID", "USUBJID"),
      ADRS = c("STUDYID", "USUBJID", "PARAMCD", "ASEQ"),
      ADTTE = c("STUDYID", "USUBJID", "PARAMCD", "ASEQ"),
      character()
    )
    rows$KEYSEQUENCE[match(key_variables, rows$VARIABLE, nomatch = 0L)] <-
      seq_along(key_variables)
    rows$MANDATORY <- ifelse(rows$VARIABLE %in% key_variables, "Yes", "No")
    rows$COMPUTATIONMETHODOID <- ifelse(
      rows$ORIGIN == "Derived",
      paste0("METHOD_", dataset),
      NA_character_
    )
    rows$DISPLAYFORMAT <- ifelse(
      vapply(data, inherits, logical(1), what = "POSIXt"),
      "DATETIME20.",
      ifelse(vapply(data, inherits, logical(1), what = "Date"), "DATE9.", NA_character_)
    )
    rows
  })
  variables <- do.call(rbind, variable_rows)
  variables$KEYSEQUENCE[variables$KEYSEQUENCE == 0] <- NA_integer_
  sheets$VARIABLE_METADATA <- variables
  value_level_rows <- lapply(names(adam), function(name) {
    adam_value_level_metadata(adam[[name]], toupper(name))
  })
  value_level_rows <- Filter(Negate(is.null), value_level_rows)
  if (length(value_level_rows)) {
    sheets$VALUELEVEL_METADATA <- do.call(rbind, value_level_rows)
  } else {
    sheets$VALUELEVEL_METADATA <- sheets$VALUELEVEL_METADATA[0, , drop = FALSE]
  }

  methods <- data.frame(
    COMPUTATIONMETHODOID = paste0("METHOD_", toupper(names(adam))),
    LABEL = paste(unname(adam_dataset_labels[toupper(names(adam))]), "derivations"),
    TYPE = "Computation",
    COMPUTATIONMETHOD = paste0(
      "Derived by the documented R pipeline in R/",
      tolower(names(adam)),
      ".R. Review the study-specific assumptions in README.md."
    ),
    stringsAsFactors = FALSE
  )
  sheets$COMPUTATION_METHOD <- methods
  for (sheet in c("WHERE_CLAUSES", "CODELISTS", "ANALYSIS_RESULTS", "EXTERNAL_LINKS")) {
    sheets[[sheet]] <- sheets[[sheet]][0, , drop = FALSE]
  }
  workbook <- openxlsx::createWorkbook()
  for (sheet in names(sheets)) {
    openxlsx::addWorksheet(workbook, sheet)
    openxlsx::writeData(workbook, sheet, sheets[[sheet]], rowNames = FALSE)
  }
  openxlsx::saveWorkbook(workbook, path, overwrite = TRUE)
  invisible(path)
}

apply_adam_spec <- function(data, dataset, spec) {
  dataset <- toupper(dataset)
  variables <- spec$variables[spec$variables$DOMAIN == dataset, , drop = FALSE]
  if (!nrow(variables)) {
    stop("No variable metadata found for ", dataset, ".", call. = FALSE)
  }
  missing <- setdiff(toupper(names(data)), variables$VARIABLE)
  if (length(missing)) {
    stop(
      "ADaM variables missing from the specification for ", dataset, ": ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  char_vars <- names(data)[vapply(data, is.character, logical(1))]
  for (variable in char_vars) {
    observed_lengths <- nchar(data[[variable]][!is.na(data[[variable]])])
    max_length <- if (length(observed_lengths)) max(observed_lengths) else 0
    spec_length <- variables$LENGTH[match(toupper(variable), variables$VARIABLE)]
    if (is.finite(max_length) && max_length > spec_length) {
      stop(
        dataset, ".", toupper(variable), " contains ", max_length,
        " characters but the specification allows ", spec_length,
        ". Update specs/adam_spec.xlsx before exporting.",
        call. = FALSE
      )
    }
  }

  xportr_metadata <- data.frame(
    dataset = variables$DOMAIN,
    variable = variables$VARIABLE,
    type = ifelse(variables$TYPE %in% c("text", "string"), "character", "numeric"),
    length = as.numeric(variables$LENGTH),
    order = as.numeric(variables$VARNUM),
    label = variables$LABEL,
    format = variables$DISPLAYFORMAT,
    stringsAsFactors = FALSE
  )
  data <- xportr::xportr_type(data, xportr_metadata, domain = dataset, verbose = "stop")
  data <- xportr::xportr_length(data, xportr_metadata, domain = dataset, verbose = "stop")
  data <- xportr::xportr_order(data, xportr_metadata, domain = dataset, verbose = "stop")
  data <- xportr::xportr_label(data, xportr_metadata, domain = dataset, verbose = "stop")
  if (any(!is.na(xportr_metadata$format) & nzchar(xportr_metadata$format))) {
    data <- xportr::xportr_format(data, xportr_metadata, domain = dataset, verbose = "stop")
  }
  data
}

write_define_xml <- function(spec_path = "specs/adam_spec.xlsx", output_dir = "output/define") {
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  xml_path <- file.path(output_dir, "define.adam.xml")
  html_path <- file.path(output_dir, "define.adam.html")
  check_path <- file.path(output_dir, "check.adam.html")
  if (utils::packageVersion("defineR") == "0.0.6") {
    metadata <- defineR:::import_metadata(spec_path)
    messages <- defineR:::check_metadata(metadata, "2.0.0", FALSE, character())

    # defineR 0.0.6 omits a required variable-metadata argument in its ADaM path.
    xml <- create_adam_xml_compat(metadata)
    if (file.exists(xml_path)) file.remove(xml_path)
    if (file.exists(html_path)) file.remove(html_path)
    if (file.exists(check_path)) file.remove(check_path)
    defineR:::write_markup(xml, xml_path)
    messages <- defineR:::check_xsd(xml_path, "2.0.0", messages)
    messages <- defineR:::write_HTML(xml_path, html_path, "2.0.0", messages)
    defineR:::write_check_report(check_path, messages, rtype = "HTML", viewer = FALSE)
  } else {
    messages <- defineR::write_define(
      path = spec_path,
      dir = output_dir,
      type = "adam",
      ver = "2.0.0",
      check = TRUE,
      html = TRUE,
      view = FALSE,
      report_type = "HTML"
    )
  }
  if (!file.exists(xml_path) || !file.exists(html_path) || !file.exists(check_path)) {
    stop("defineR did not create all expected define.xml outputs.", call. = FALSE)
  }
  if (length(messages)) {
    warning(
      "defineR reported metadata or schema issues:\n",
      paste(messages, collapse = "\n"),
      call. = FALSE
    )
  }
  xml2::read_xml(xml_path)
  invisible(xml_path)
}

create_adam_xml_compat <- function(metadata) {
  get_metadata <- function(sheet) metadata[[sheet]]
  header <- defineR:::get_header_adam(get_metadata("DEFINE_HEADER_METADATA"))
  groups <- defineR:::get_item_groups_adam(
    get_metadata("TOC_METADATA"),
    get_metadata("VARIABLE_METADATA")
  )
  definitions <- defineR:::get_item_defs_adam(
    get_metadata("TOC_METADATA"),
    get_metadata("VARIABLE_METADATA"),
    get_metadata("VALUELEVEL_METADATA")
  )
  value_levels <- defineR:::get_value_level(
    get_metadata("VALUELEVEL_METADATA"),
    get_metadata("WHERE_CLAUSES"),
    get_metadata("VARIABLE_METADATA")
  )
  codelists <- defineR:::get_code_lists_adam(get_metadata("CODELISTS"))
  methods <- defineR:::get_computations(get_metadata("COMPUTATION_METHOD"))
  where_clauses <- defineR:::get_where(
    get_metadata("WHERE_CLAUSES"),
    get_metadata("VALUELEVEL_METADATA")
  )
  comments <- defineR:::get_comments(get_metadata("COMMENTS"))
  external_links <- get_metadata("EXTERNAL_LINKS")
  links <- if (nrow(external_links)) defineR:::get_external_links(external_links) else character()
  leaves <- if (nrow(external_links)) defineR:::get_leaf_definitions(external_links) else character()
  analysis_results <- get_metadata("ANALYSIS_RESULTS")
  analyses <- if (nrow(analysis_results)) {
    defineR:::get_analysis_results(analysis_results, external_links)
  } else {
    character()
  }
  footer <- defineR:::get_footer()
  c(
    header, links, value_levels, where_clauses, groups, definitions,
    codelists, methods, comments, leaves, analyses, footer
  )
}
