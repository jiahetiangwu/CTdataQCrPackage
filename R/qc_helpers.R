is_sdtm_missing <- function(values) {
  missing <- is.na(values)
  if (is.character(values) || is.factor(values)) {
    missing <- missing | grepl("^[\\h\\v]*$", as.character(values), perl = TRUE)
  } else if (typeof(values) %in% c("double", "complex")) {
    # Keep NaN available for the finite-numeric check.
    missing <- missing & !is.nan(values)
  }
  missing
}

validate_sdtm_column_names <- function(data) {
  columns <- names(data)
  if (any(is_sdtm_missing(columns))) {
    stop("Column names cannot be empty or whitespace-only.", call. = FALSE)
  }
  duplicate <- anyDuplicated(columns)
  if (duplicate) {
    stop("Duplicate column name: ", columns[duplicate], call. = FALSE)
  }
}

read_qc_metadata <- local({
  cache <- new.env(parent = emptyenv())
  function(file) {
    path <- system.file("extdata", file, package = "CTdataQCrPackage",
                        mustWork = TRUE)
    stamp <- file.info(path)[c("size", "mtime")]
    entry <- cache[[path]]
    if (!is.null(entry) && identical(entry$stamp, stamp)) {
      return(entry$data)
    }
    data <- utils::read.csv(path, colClasses = "character",
                            na.strings = character(), check.names = FALSE,
                            fileEncoding = "UTF-8")
    cache[[path]] <- list(stamp = stamp, data = data)
    data
  }
})

qc_domains <- c("DM", "AE", "LB")

validate_qc_input <- function(data, domain) {
  if (!is.data.frame(data)) {
    stop("data must be a data frame or tibble.", call. = FALSE)
  }
  if (!is.character(domain) || length(domain) != 1L || !domain %in% qc_domains) {
    stop('domain must be one of "DM", "AE", or "LB".', call. = FALSE)
  }
  validate_sdtm_column_names(data)
  invisible(data)
}

validate_qc_datasets <- function(datasets) {
  if (!is.list(datasets) || is.data.frame(datasets) || !length(datasets)) {
    stop("datasets must be a nonempty named list of SDTM data frames.",
         call. = FALSE)
  }
  domains <- names(datasets)
  if (is.null(domains) || any(!domains %in% qc_domains) ||
      anyDuplicated(domains)) {
    stop('Name each dataset once using "DM", "AE", or "LB".', call. = FALSE)
  }
  for (domain in domains) validate_qc_input(datasets[[domain]], domain)
  invisible(datasets)
}

qc_metadata <- function(domain) {
  metadata <- read_qc_metadata("domain_metadata.csv")
  metadata[metadata$domain %in% domain, , drop = FALSE]
}

qc_rule <- function(rule_id) {
  metadata <- read_qc_metadata("qc_rules.csv")
  rule <- metadata[metadata$rule_id == rule_id, , drop = FALSE]
  if (nrow(rule) != 1L) {
    stop("Expected one metadata row for ", rule_id, ".", call. = FALSE)
  }
  rule
}

qc_params <- function(rule_id) {
  jsonlite::fromJSON(qc_rule(rule_id)$parameters_json)
}

qc_ct <- function(codelist) {
  metadata <- read_qc_metadata("controlled_terminology.csv")
  metadata[metadata$codelist_submission_value %in% codelist, , drop = FALSE]
}

qc_number <- function(values) {
  result <- rep(NA_real_, length(values))
  if (is.character(values)) {
    pattern <- "\\A[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?\\z"
    plain <- grepl(pattern, values, perl = TRUE)
    result[plain] <- suppressWarnings(as.numeric(values[plain]))
  } else if (is.numeric(values) && !is.complex(values) &&
             !inherits(values, c("Date", "POSIXt", "difftime")) &&
             is.null(dim(values))) {
    result <- as.numeric(values)
  }
  result[!is.finite(result)] <- NA_real_
  result
}

is_sdtm_scalar_column <- function(column) {
  (is.atomic(column) || inherits(column, "POSIXlt")) && is.null(dim(column))
}

qc_identifier <- function(data, variable, rows) {
  if (length(variable) != 1L || is.na(variable)) {
    return(rep(NA_character_, length(rows)))
  }
  values <- data[[variable]]
  if (is.null(values) || !is_sdtm_scalar_column(values)) {
    return(rep(NA_character_, length(rows)))
  }
  values <- values[rows]
  ids <- as.character(values)
  ids[is_sdtm_missing(values)] <- NA_character_
  ids
}

qc_issues <- function(rule_id = character(), domain = character(),
                      study_id = character(), subject_id = character(),
                      row_id = integer(), record_id = character(),
                      variable = character(), issue_type = character(),
                      observed_value = character(),
                      expected_value = character(), severity = character(),
                      message = character()) {
  n <- length(row_id)
  data.frame(
    issue_id = rep(NA_character_, n),
    rule_id = rep_len(as.character(rule_id), n),
    domain = rep_len(as.character(domain), n),
    study_id = as.character(study_id),
    subject_id = as.character(subject_id),
    row_id = as.integer(row_id),
    record_id = as.character(record_id),
    variable = rep_len(as.character(variable), n),
    issue_type = rep_len(as.character(issue_type), n),
    observed_value = as.character(observed_value),
    expected_value = rep_len(as.character(expected_value), n),
    severity = rep_len(as.character(severity), n),
    message = rep_len(as.character(message), n),
    stringsAsFactors = FALSE
  )
}

qc_issue <- function(data, domain, rule_id, variable = NA_character_,
                     rows = NA_integer_, observed = NA_character_,
                     expected = NA_character_, severity = NULL,
                     issue_type = NULL, message = NULL) {
  n <- length(rows)
  if (!n) return(qc_issues())
  rule <- qc_rule(rule_id)
  if (is.null(severity)) severity <- rule$severity
  if (is.null(issue_type)) issue_type <- rule$issue_type
  if (is.null(message)) message <- rule$rule_name
  if (any(!severity %in% c("ERROR", "WARNING"))) {
    stop("Resolve conditional severity before reporting ", rule_id, ".",
         call. = FALSE)
  }
  id <- c(DM = "USUBJID", AE = "AESEQ", LB = "LBSEQ")[domain]
  qc_issues(rule_id, domain,
            qc_identifier(data, "STUDYID", rows),
            qc_identifier(data, "USUBJID", rows),
            rows, qc_identifier(data, id, rows),
            variable, issue_type, rep_len(as.character(observed), n),
            expected, severity, message)
}

qc_check <- function(rule_id = character(), domain = character(),
                     variable = NA_character_, status = character(),
                     n_evaluated = NA_integer_, n_issues = NA_integer_,
                     reason = NA_character_) {
  n <- length(rule_id)
  data.frame(
    rule_id = as.character(rule_id),
    domain = rep_len(as.character(domain), n),
    variable = rep_len(as.character(variable), n),
    status = rep_len(as.character(status), n),
    n_evaluated = rep_len(as.integer(n_evaluated), n),
    n_issues = rep_len(as.integer(n_issues), n),
    reason = rep_len(as.character(reason), n),
    stringsAsFactors = FALSE
  )
}

qc_status <- function(rule_id, domain, variable, n_evaluated, n_issues,
                      reason = NA_character_) {
  if (is.na(n_evaluated)) {
    status <- if (n_issues > 0L) "FAIL" else "PASS"
  } else if (n_evaluated == 0L) {
    status <- "NOT_APPLICABLE"
    n_issues <- NA_integer_
    if (is.na(reason)) reason <- "No eligible records."
  } else {
    status <- if (n_issues > 0L) "FAIL" else "PASS"
  }
  qc_check(rule_id, domain, variable, status, n_evaluated, n_issues, reason)
}

qc_result <- function(issues = qc_issues(), checks = qc_check()) {
  rownames(issues) <- NULL
  rownames(checks) <- NULL
  list(issues = issues, checks = checks)
}

bind_qc <- function(...) {
  items <- list(...)
  if (!length(items)) return(qc_result())
  qc_result(
    do.call(rbind, lapply(items, "[[", "issues")),
    do.call(rbind, lapply(items, "[[", "checks"))
  )
}
