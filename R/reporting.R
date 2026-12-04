#' Retrieve a QC summary
#'
#' @param qc_results The integrated QC result returned by [run_qc()].
#' @param group_by One of `"overall"`, `"domain"`, `"issue_type"`,
#'   `"rule_id"`, `"severity"`, or `"check_status"`.
#' @return The requested summary data frame.
#' @export
summarize_qc <- function(qc_results, group_by = "overall") {
  validate_qc_results(qc_results)
  groups <- c(
    overall = "overall", domain = "by_domain", issue_type = "by_issue_type",
    rule_id = "by_rule", severity = "by_severity", check_status = "by_check_status"
  )
  if (!is.character(group_by) || length(group_by) != 1L ||
      !group_by %in% names(groups)) {
    stop("group_by must be one of: ", paste(names(groups), collapse = ", "),
         ".", call. = FALSE)
  }
  qc_results$summary[[groups[[group_by]]]]
}

#' Export QC results to CSV or Excel
#'
#' CSV contains the consolidated issues. The Excel report also contains
#' summaries, check status, selected views of issues, the rule dictionary, and
#' execution metadata. The Excel format uses the optional writexl package.
#'
#' @param qc_results The integrated QC result returned by [run_qc()].
#' @param format One of `"csv"` or `"xlsx"`.
#' @param file File path to write.
#' @return The absolute path to the generated report.
#' @export
generate_qc_report <- function(qc_results, format = "xlsx", file) {
  validate_qc_results(qc_results)
  format <- match.arg(format, c("xlsx", "csv"))
  if (missing(file) || !is.character(file) || length(file) != 1L ||
      is.na(file) || !nzchar(file)) {
    stop("file must be one output path.", call. = FALSE)
  }
  file <- path.expand(file)
  if (!dir.exists(dirname(file)) || dir.exists(file)) {
    stop("The report path must identify a file in an existing directory.",
         call. = FALSE)
  }

  temporary <- tempfile(".ctdataqc-report-", tmpdir = dirname(file),
                        fileext = paste0(".", format))
  on.exit(unlink(temporary), add = TRUE)
  if (format == "csv") {
    utils::write.csv(qc_results$issues, temporary, na = "", row.names = FALSE,
                     fileEncoding = "UTF-8")
  } else {
    if (!requireNamespace("writexl", quietly = TRUE)) {
      stop("Excel export requires the writexl package. Install writexl or choose CSV.",
           call. = FALSE)
    }
    writexl::write_xlsx(qc_report_sheets(qc_results), path = temporary)
  }
  if (!file.rename(temporary, file)) {
    stop("Could not save the report at: ", file, call. = FALSE)
  }
  normalizePath(file, winslash = "/", mustWork = TRUE)
}

validate_qc_results <- function(value) {
  summaries <- c("overall", "by_domain", "by_issue_type", "by_rule",
                 "by_severity", "by_check_status")
  valid <- is.list(value) && is.data.frame(value$issues) &&
    is.data.frame(value$checks) && is.list(value$metadata) &&
    is.list(value$summary) && all(summaries %in% names(value$summary)) &&
    all(vapply(value$summary[summaries], is.data.frame, logical(1))) &&
    is.data.frame(value$metadata$dataset_info)
  if (!valid) {
    stop("qc_results must be an integrated result from run_qc().", call. = FALSE)
  }
  invisible(value)
}

qc_report_sheets <- function(qc_results) {
  issues <- qc_results$issues
  metadata <- qc_results$metadata
  summary <- qc_results$summary
  domain_sheets <- lapply(metadata$domains, function(domain) {
    issues[which(issues$domain == domain), , drop = FALSE]
  })
  names(domain_sheets) <- paste(metadata$domains, "Issues")
  run_fields <- c("qc_timestamp", "package_version", "rule_version",
                  "runtime_seconds")
  c(
    list(
      "Overview" = summary$overall,
      "Domain Summary" = summary$by_domain,
      "All Issues" = issues
    ),
    domain_sheets,
    list(
      "Cross-Domain Issues" =
        issues[which(issues$issue_type == "CROSS_DOMAIN"), , drop = FALSE],
      "Issue Type Summary" = summary$by_issue_type,
      "Rule Summary" = summary$by_rule,
      "Severity Summary" = summary$by_severity,
      "Check Status" = qc_results$checks,
      "Check Status Summary" = summary$by_check_status,
      "Dataset Info" = metadata$dataset_info,
      "Run Metadata" = as.data.frame(metadata[run_fields]),
      "Rule Dictionary" = read_qc_metadata("qc_rules.csv")
    )
  )
}
