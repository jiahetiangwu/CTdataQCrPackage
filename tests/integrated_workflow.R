library(CTdataQCrPackage)

dm <- data.frame(STUDYID = "TEST", DOMAIN = "DM", USUBJID = "001",
                 SUBJID = "001", SITEID = "A", SEX = "F", AGE = 200,
                 AGEU = "YEARS", RFSTDTC = "2025-01", RFENDTC = "2025-03")
ae <- data.frame(STUDYID = "TEST", DOMAIN = "AE", USUBJID = "002",
                 AESEQ = 1, AETERM = "Headache", AEDECOD = "Headache",
                 AESTDTC = "2025-02-01", AEENDTC = "2025-02-02")

results <- run_qc(list(DM = dm, AE = ae))
overall <- summarize_qc(results)
domains <- summarize_qc(results, "domain")
statuses <- summarize_qc(results, "check_status")
stopifnot(
  identical(names(results), c("issues", "summary", "checks", "metadata")),
  identical(names(results$checks),
            c("rule_id", "domain", "variable", "status", "n_evaluated",
              "n_issues", "reason")),
  identical(results$issues$issue_id,
            sprintf("ISSUE%06d", seq_len(nrow(results$issues)))),
  all(c("DM02", "CD01") %in% results$issues$rule_id),
  nrow(summarize_qc(results, "rule_id")) == 27L,
  nrow(summarize_qc(results, "issue_type")) == 8L,
  identical(domains$domain, c("DM", "AE")),
  overall$n_records == 2L,
  overall$n_issues == nrow(results$issues),
  overall$n_issues == overall$n_errors + overall$n_warnings,
  overall$n_checks == sum(statuses$n_checks),
  overall$n_affected_records == 2L,
  overall$n_affected_subjects == 2L,
  identical(overall$affected_record_rate, 1)
)

empty <- run_qc(list(DM = dm[0, , drop = FALSE]))
stopifnot(is.na(empty$summary$overall$affected_record_rate))

csv <- tempfile(fileext = ".csv")
saved <- generate_qc_report(results, "csv", csv)
exported <- utils::read.csv(saved, check.names = FALSE,
                            colClasses = "character")
stopifnot(identical(names(exported), names(results$issues)),
          identical(exported$issue_id, results$issues$issue_id))

if (requireNamespace("writexl", quietly = TRUE)) {
  xlsx <- generate_qc_report(results, "xlsx", tempfile(fileext = ".xlsx"))
  extraction <- tempfile("qc-workbook-")
  dir.create(extraction)
  workbook_path <- utils::unzip(xlsx, files = "xl/workbook.xml",
                               exdir = extraction, junkpaths = TRUE)
  workbook <- paste(readLines(workbook_path, warn = FALSE), collapse = "")
  sheets <- c("Overview", "Domain Summary", "All Issues", "DM Issues",
              "AE Issues", "Cross-Domain Issues", "Issue Type Summary",
              "Rule Summary", "Severity Summary", "Check Status",
              "Check Status Summary", "Dataset Info", "Run Metadata",
              "Rule Dictionary")
  stopifnot(all(vapply(sheets, function(sheet) {
    grepl(paste0('name="', sheet, '"'), workbook, fixed = TRUE)
  }, logical(1))))
  stopifnot(!grepl('name="LB Issues"', workbook, fixed = TRUE))
}

dashboard_packages <- c("shiny", "bslib", "DT", "ggplot2")
if (all(vapply(dashboard_packages, requireNamespace, logical(1), quietly = TRUE))) {
  app <- launch_app(launch = FALSE)
  stopifnot(inherits(app, "shiny.appobj"))
  uploaded_csv <- tempfile()
  utils::write.csv(dm, uploaded_csv, row.names = FALSE)
  upload <- data.frame(name = "dm.csv", size = file.size(uploaded_csv),
                       type = "text/csv", datapath = uploaded_csv)
  shiny::testServer(app, {
    session$setInputs(dm = upload, run = 1L)
    stopifnot(identical(results()$metadata$domains, "DM"),
              results()$summary$overall$n_records == 1L,
              "DM02" %in% results()$issues$rule_id)
    session$setInputs(dm = NULL)
    stale <- tryCatch(results(), error = identity)
    stopifnot(inherits(stale, "error"),
              grepl("Run QC again", conditionMessage(stale), fixed = TRUE))
  })
}
