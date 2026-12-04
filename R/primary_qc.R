#' Check the structure of an SDTM domain
#'
#' Apply GEN01 for selected Required and Expected columns, GEN02 for types,
#' and GEN03 for the exact domain identifier.
#'
#' @param data A data frame or tibble containing one domain.
#' @param domain The domain code, one of \code{"DM"}, \code{"AE"}, or \code{"LB"}.
#' @return A named list containing the \code{issues} and \code{checks} data frames.
#' @export
check_structure <- function(data, domain) {
  validate_qc_input(data, domain)
  metadata <- qc_metadata(domain)
  metadata <- metadata[metadata$selected_for_qc == "TRUE", , drop = FALSE]

  presence <- metadata[metadata$effective_core %in% c("Required", "Expected"), ,
                       drop = FALSE]
  presence_results <- lapply(seq_len(nrow(presence)), function(i) {
    variable <- presence$variable[i]
    core <- presence$effective_core[i]
    if (variable %in% names(data)) {
      return(qc_result(checks = qc_check("GEN01", domain, variable, "PASS",
                                         n_issues = 0L)))
    }
    severity <- if (core == "Required") "ERROR" else "WARNING"
    qc_result(
      issues = qc_issue(data, domain, "GEN01", variable,
                        observed = "Column absent",
                        expected = paste(core, "column present"),
                        severity = severity,
                        message = paste(core, "column", variable, "is absent.")),
      checks = qc_check("GEN01", domain, variable, "FAIL", n_issues = 1L)
    )
  })

  type_results <- lapply(seq_len(nrow(metadata)), function(i) {
    variable <- metadata$variable[i]
    expected <- metadata$sdtm_type[i]
    if (!expected %in% c("character", "numeric")) {
      return(primary_skip("GEN02", domain, variable, "Expected type unavailable."))
    }
    values <- data[[variable]]
    if (is.null(values)) {
      return(primary_skip("GEN02", domain, variable, "Column absent."))
    }
    if (!is_sdtm_scalar_column(values)) {
      return(qc_result(
        issues = qc_issue(data, domain, "GEN02", variable,
                          observed = paste(class(values), collapse = ", "),
                          expected = paste("Scalar", expected, "values"),
                          message = paste(variable, "is not a one-value-per-row column.")),
        checks = qc_check("GEN02", domain, variable, "FAIL", n_issues = 1L)
      ))
    }

    eligible <- !is_sdtm_missing(values)
    compatible <- if (expected == "numeric") {
      !is.na(qc_number(values))
    } else {
      rep(is.character(values) || is.factor(values), length(values))
    }
    primary_record_result(data, domain, "GEN02", variable, eligible,
                          which(eligible & !compatible),
                          as.character(values[eligible & !compatible]),
                          if (expected == "numeric") "Finite numeric value" else "Character value")
  })

  required <- primary_unavailable(data, "DOMAIN")
  if (length(required)) {
    domain_result <- primary_skip("GEN03", domain, "DOMAIN", primary_unavailable_reason(required))
  } else {
    values <- data[["DOMAIN"]]
    eligible <- !is_sdtm_missing(values)
    rows <- which(eligible & as.character(values) != domain)
    domain_result <- primary_record_result(data, domain, "GEN03", "DOMAIN",
                                           eligible, rows, as.character(values[rows]),
                                           domain)
  }

  do.call(bind_qc, c(presence_results, type_results, list(domain_result)))
}

#' Detect duplicate SDTM records and keys
#'
#' Apply GEN05 to all original columns and GEN06 to complete domain keys.
#' Every record in a duplicate group is reported.
#'
#' @inheritParams check_structure
#' @return A named list containing the \code{issues} and \code{checks} data frames.
#' @export
check_duplicates <- function(data, domain) {
  validate_qc_input(data, domain)
  metadata <- qc_metadata(domain)
  keys <- metadata$variable[metadata$record_key == "TRUE"]
  key_label <- paste(keys, collapse = ", ")

  if (ncol(data) == 0L) {
    exact_result <- qc_result(checks = qc_status(
      "GEN05", domain, NA_character_, 0L, 0L, "Dataset has no original columns."
    ))
  } else {
    comparable <- as.data.frame(data)
    for (name in names(comparable)) {
      x <- comparable[[name]]
      if (is_sdtm_scalar_column(x) && (is.character(x) || is.factor(x))) {
        x[is_sdtm_missing(x)] <- NA
        comparable[[name]] <- x
      }
    }
    rows <- which(primary_duplicates(comparable))
    exact_result <- primary_record_result(
      data, domain, "GEN05", NA_character_, rep(TRUE, nrow(data)),
      rows, "Exact duplicate record", "Distinct across original columns"
    )
  }

  unavailable <- primary_unavailable(data, keys)
  if (length(unavailable)) {
    key_result <- primary_skip("GEN06", domain, key_label,
                               primary_unavailable_reason(unavailable))
  } else {
    comparable <- as.data.frame(data[keys])
    for (name in keys) {
      values <- comparable[[name]]
      if (metadata$sdtm_type[match(name, metadata$variable)] == "numeric") {
        comparable[[name]] <- qc_number(values)
      } else if (is.character(values) || is.factor(values)) {
        comparable[[name]] <- as.character(values)
        comparable[[name]][is_sdtm_missing(values)] <- NA_character_
      } else {
        comparable[[name]] <- rep(NA_character_, length(values))
      }
    }
    eligible <- stats::complete.cases(comparable)
    rows <- which(eligible)[primary_duplicates(comparable[eligible, , drop = FALSE])]
    key_result <- primary_record_result(
      data, domain, "GEN06", key_label, eligible, rows,
      primary_row_values(data, keys, rows), "Unique complete record key",
      reason = primary_excluded_reason(nrow(data) - sum(eligible), "missing or unusable keys")
    )
  }
  bind_qc(exact_result, key_result)
}

#' Check selected SDTM controlled terminology
#'
#' Apply GEN07 using package codelists and variable-specific restrictions.
#' Matching is exact and case-sensitive.
#'
#' @inheritParams check_structure
#' @return A named list containing the \code{issues} and \code{checks} data frames.
#' @export
check_terminology <- function(data, domain) {
  validate_qc_input(data, domain)
  metadata <- qc_metadata(domain)
  metadata <- metadata[metadata$selected_for_qc == "TRUE" &
                         metadata$ct_validation_enabled == "TRUE", , drop = FALSE]

  results <- lapply(seq_len(nrow(metadata)), function(i) {
    variable <- metadata$variable[i]
    unavailable <- primary_unavailable(data, variable)
    if (length(unavailable)) {
      return(primary_skip("GEN07", domain, variable,
                          primary_unavailable_reason(unavailable)))
    }
    raw_values <- data[[variable]]
    if (!is.character(raw_values) && !is.factor(raw_values)) {
      return(primary_skip("GEN07", domain, variable, "Values are not character."))
    }

    list_name <- metadata$ct_codelist_submission_value[i]
    terms <- qc_ct(list_name)
    if (!nrow(terms)) {
      return(primary_skip("GEN07", domain, variable,
                          "The pinned codelist is not available."))
    }
    standard <- terms$term_submission_value
    restriction <- metadata$ct_allowed_values[i]
    has_restriction <- !is.na(restriction) && nzchar(restriction)
    allowed <- if (has_restriction) {
      intersect(standard, strsplit(restriction, "|", fixed = TRUE)[[1L]])
    } else {
      standard
    }
    raw <- as.character(raw_values)
    eligible <- !is_sdtm_missing(raw_values)
    rows <- which(eligible & !raw %in% allowed)
    variants <- primary_normalize_ct(raw[rows]) %in% primary_normalize_ct(standard)
    extensions <- !has_restriction & toupper(terms$extensible[1L]) %in% c("TRUE", "YES") &
      !variants
    severity <- ifelse(extensions, "WARNING", "ERROR")
    expected <- if (has_restriction) paste(allowed, collapse = ", ") else paste("Exact", list_name, "submission value")
    message <- ifelse(
      extensions, paste(variable, "has an unrecognized extensible codelist value."),
      paste(variable, "does not exactly match an allowed submission value.")
    )
    primary_record_result(data, domain, "GEN07", variable, eligible, rows,
                          raw[rows], expected, severity = severity, message = message)
  })
  do.call(bind_qc, results)
}

#' Check sequence number ranges
#'
#' Apply GEN08 to the sequence variable in AE or LB. Eligible finite sequence
#' numbers must be positive integers and need not be consecutive.
#'
#' @inheritParams check_structure
#' @return A named list containing the \code{issues} and \code{checks} data frames.
#' @export
check_range <- function(data, domain) {
  validate_qc_input(data, domain)
  if (domain == "DM") {
    return(qc_result(checks = qc_status(
      "GEN08", domain, NA_character_, 0L, 0L, "DM has no sequence variable."
    )))
  }
  variable <- paste0(domain, "SEQ")
  unavailable <- primary_unavailable(data, variable)
  if (length(unavailable)) {
    return(primary_skip("GEN08", domain, variable,
                        primary_unavailable_reason(unavailable)))
  }
  raw <- data[[variable]]
  numbers <- qc_number(raw)
  eligible <- !is.na(numbers)
  rows <- which(eligible & (numbers <= 0 | numbers != trunc(numbers)))
  primary_record_result(data, domain, "GEN08", variable, eligible, rows,
                        as.character(raw[rows]), "Positive integer",
                        reason = primary_excluded_reason(nrow(data) - sum(eligible),
                                                         "missing or nonfinite sequence numbers"))
}

primary_record_result <- function(data, domain, rule_id, variable, eligible,
                                  rows, observed, expected, severity = NULL,
                                  message = NULL, reason = NA_character_) {
  result <- qc_issues()
  if (length(rows)) {
    result <- qc_issue(data, domain, rule_id, variable, rows, observed, expected,
                       severity = severity, message = message)
  }
  n_evaluated <- sum(eligible)
  if (n_evaluated == 0L && is.na(reason)) reason <- "No eligible records."
  qc_result(result, qc_status(rule_id, domain, variable, n_evaluated, length(rows), reason))
}

primary_skip <- function(rule_id, domain, variable, reason) {
  qc_result(checks = qc_check(rule_id, domain, variable, "SKIPPED", reason = reason))
}

primary_unavailable <- function(data, variables) {
  variables[!vapply(variables, function(variable) {
    x <- data[[variable]]
    !is.null(x) && is_sdtm_scalar_column(x)
  }, logical(1))]
}

primary_unavailable_reason <- function(variables) {
  paste("Missing or unsupported columns:", paste(variables, collapse = ", "))
}

primary_excluded_reason <- function(n, reason) {
  if (n > 0L) sprintf("Excluded %d record(s) with %s.", n, reason) else NA_character_
}

primary_duplicates <- function(values) {
  duplicated(values) | duplicated(values, fromLast = TRUE)
}

primary_row_values <- function(data, variables, rows) {
  if (!length(rows)) return(character())
  columns <- lapply(variables, function(x) paste0(x, "=", as.character(data[[x]][rows])))
  do.call(paste, c(columns, sep = "; "))
}

primary_normalize_ct <- function(x) {
  toupper(gsub("[\\h\\v]+", "", x, perl = TRUE))
}
