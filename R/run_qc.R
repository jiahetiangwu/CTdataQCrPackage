#' Run all applicable SDTM QC checks
#'
#' Execute domain and cross-domain checks and assign issue identifiers within
#' this run. All included checks use the package's rule dictionary and preserve
#' the input rows and values.
#'
#' @param datasets A nonempty named list of data frames. Use `DM`, `AE`,
#'   and/or `LB` as list names.
#' @return A list containing `issues`, `summary`, `checks`, and `metadata`.
#' @export
run_qc <- function(datasets) {
  started <- proc.time()[["elapsed"]]
  timestamp <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  validate_qc_datasets(datasets)

  domains <- names(datasets)
  check_domain <- list(DM = check_dm, AE = check_ae, LB = check_lb)
  domain_results <- lapply(domains, function(domain) {
    check_domain[[domain]](datasets[[domain]])
  })
  consolidated <- do.call(bind_qc, c(domain_results,
                                    list(check_cross_domain(datasets))))
  issues <- consolidated$issues
  checks <- consolidated$checks
  issues$issue_id <- sprintf("ISSUE%06d", seq_len(nrow(issues)))

  dataset_info <- data.frame(
    domain = domains,
    n_records = vapply(datasets, nrow, integer(1), USE.NAMES = FALSE),
    n_variables = vapply(datasets, ncol, integer(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
  summary <- qc_summary_tables(issues, checks, dataset_info)
  metadata <- list(
    qc_timestamp = timestamp,
    package_version = as.character(getNamespaceVersion("CTdataQCrPackage")),
    rule_version = "1.0",
    domains = domains,
    dataset_info = dataset_info,
    runtime_seconds = proc.time()[["elapsed"]] - started
  )
  list(issues = issues, summary = summary, checks = checks, metadata = metadata)
}

qc_summary_tables <- function(issues, checks, dataset_info) {
  issue_types <- c(
    "STRUCTURE", "MISSING", "DUPLICATE", "TERMINOLOGY", "RANGE", "DATE",
    "CONSISTENCY", "CROSS_DOMAIN"
  )
  severities <- c("ERROR", "WARNING")
  statuses <- c("PASS", "FAIL", "SKIPPED", "NOT_APPLICABLE")
  rules <- read_qc_metadata("qc_rules.csv")
  if ("enabled" %in% names(rules)) {
    rules <- rules[as.logical(rules$enabled) %in% TRUE, , drop = FALSE]
  }
  count <- function(values, levels) {
    tabulate(match(values, levels), nbins = length(levels))
  }

  overall <- qc_issue_metrics(issues, sum(dataset_info$n_records))
  counts <- count(checks$status, statuses)
  overall <- data.frame(
    n_domains = nrow(dataset_info), overall,
    n_checks = nrow(checks),
    n_checks_passed = counts[1L],
    n_checks_failed = counts[2L],
    n_checks_skipped = counts[3L],
    n_checks_not_applicable = counts[4L]
  )

  by_domain <- do.call(rbind, lapply(seq_len(nrow(dataset_info)), function(i) {
    domain <- dataset_info$domain[i]
    domain_issues <- issues[which(issues$domain == domain), , drop = FALSE]
    data.frame(domain = domain,
               qc_issue_metrics(domain_issues, dataset_info$n_records[i]))
  }))
  list(
    overall = overall,
    by_domain = by_domain,
    by_issue_type = data.frame(issue_type = issue_types,
                               n_issues = count(issues$issue_type, issue_types)),
    by_rule = data.frame(rule_id = rules$rule_id,
                         n_issues = count(issues$rule_id, rules$rule_id)),
    by_severity = data.frame(severity = severities,
                             n_issues = count(issues$severity, severities)),
    by_check_status = data.frame(status = statuses, n_checks = counts)
  )
}

qc_issue_metrics <- function(issues, n_records) {
  record_keys <- issues[!is.na(issues$row_id) & !is.na(issues$domain),
                        c("domain", "row_id"), drop = FALSE]
  identifiable <- !is_sdtm_missing(issues$study_id) &
    !is_sdtm_missing(issues$subject_id)
  subject_keys <- issues[identifiable, c("study_id", "subject_id"), drop = FALSE]
  n_affected <- nrow(unique(record_keys))
  data.frame(
    n_records = as.integer(n_records),
    n_issues = nrow(issues),
    n_errors = as.integer(sum(issues$severity == "ERROR", na.rm = TRUE)),
    n_warnings = as.integer(sum(issues$severity == "WARNING", na.rm = TRUE)),
    n_affected_records = n_affected,
    n_affected_subjects = nrow(unique(subject_keys)),
    affected_record_rate = if (n_records > 0L) n_affected / n_records else NA_real_
  )
}
