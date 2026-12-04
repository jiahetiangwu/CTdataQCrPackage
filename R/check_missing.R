#' Check selected required SDTM values
#'
#' Run rule GEN04 against the selected required variables listed in the
#' package metadata. R missing values, empty strings, and whitespace-only
#' strings are flagged. Each missing record-variable pair has its own issue
#' with the original input row number.
#'
#' @param data A data frame or tibble containing one domain.
#' @param domain The exact uppercase identifier: "DM", "AE", or "LB".
#' @return A list with \code{issues} and \code{checks} data frames.
#'   The check table has one row per selected required variable. A missing
#'   column or unsupported column shape is skipped. A present column in a
#'   zero-row dataset is not applicable.
#' @export
check_missing <- function(data, domain) {
  validate_qc_input(data, domain)
  metadata <- qc_metadata(domain)
  variables <- metadata$variable[metadata$selected_for_qc == "TRUE" &
                                 metadata$required_value_check == "TRUE"]
  rule <- qc_rule("GEN04")

  issue_rows <- list(qc_issues())
  check_rows <- vector("list", length(variables))
  for (i in seq_along(variables)) {
    variable <- variables[i]
    column <- data[[variable]]
    note <- NA_character_
    evaluated <- NA_integer_
    n_issues <- NA_integer_
    rows <- integer()

    if (is.null(column)) {
      status <- "SKIPPED"
      note <- "Required column is absent. Column presence is checked by GEN01."
    } else if (!is_sdtm_scalar_column(column)) {
      status <- "SKIPPED"
      note <- "Column must contain one scalar value per row."
    } else if (!nrow(data)) {
      status <- "NOT_APPLICABLE"
      evaluated <- 0L
      note <- "Dataset has no records."
    } else {
      evaluated <- nrow(data)
      rows <- which(is_sdtm_missing(column))
      n_issues <- length(rows)
      status <- if (n_issues) "FAIL" else "PASS"
    }

    if (length(rows)) {
      issue_rows[[length(issue_rows) + 1L]] <- qc_issue(
        data, domain, rule$rule_id, variable, rows,
        observed = as.character(column[rows]),
        expected = rule$expected_value_template,
        message = sub("{variable}", variable, rule$message_template, fixed = TRUE)
      )
    }
    check_rows[[i]] <- qc_check(rule$rule_id, domain, variable, status,
                                evaluated, n_issues, note)
  }

  qc_result(do.call(rbind, issue_rows), do.call(rbind, check_rows))
}
