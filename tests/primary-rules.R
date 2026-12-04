library(CTdataQCrPackage)

select_issues <- function(result, rule_id) {
  result$issues[result$issues$rule_id == rule_id, , drop = FALSE]
}

dm <- data.frame(
  STUDYID = c("S", "S", "S", "S", "S"),
  DOMAIN = c("DM", "dm", "DM", "DM ", ""),
  USUBJID = c("001", "002", "003", "004", "005"),
  AGE = c("1.5", "-2e1", "Inf", "not a number", NA),
  AGEU = c("YEARS", "YEARS", "YEARS", "YEARS", "YEARS")
)
original <- dm
structure <- check_structure(dm, "DM")
stopifnot(
  identical(dm, original),
  identical(select_issues(structure, "GEN02")$row_id, c(3L, 4L)),
  identical(select_issues(structure, "GEN03")$row_id, c(2L, 4L)),
  "ERROR" %in% select_issues(structure, "GEN01")$severity,
  "WARNING" %in% select_issues(structure, "GEN01")$severity
)
native <- data.frame(USUBJID = c(123L, NA_integer_),
                     AGE = c(NA_real_, NaN))
native$STUDYID <- list("S", "S")
native_issues <- select_issues(check_structure(native, "DM"), "GEN02")
stopifnot(
  identical(native_issues$row_id[native_issues$variable == "AGE"], 2L),
  identical(native_issues$row_id[native_issues$variable == "USUBJID"], 1L),
  is.na(native_issues$row_id[native_issues$variable == "STUDYID"])
)

ae <- data.frame(
  STUDYID = rep("S", 8),
  USUBJID = c("001", "001", "002", "002", "003", "003", "", ""),
  AESEQ = c("01", "1", "2", "2", "bad", "bad", "3", "3"),
  AETERM = c("Headache", "Head pain", "Pain", "Pain", "Pain", "Pain", "Pain", "Pain"),
  EXTRA = c("", "", NA, "  ", "first", "second", "first", "second")
)
duplicates <- check_duplicates(ae, "AE")
stopifnot(
  identical(select_issues(duplicates, "GEN05")$row_id, c(3L, 4L)),
  identical(select_issues(duplicates, "GEN06")$row_id, 1:4),
  identical(select_issues(duplicates, "GEN06")$record_id, ae$AESEQ[1:4])
)

term_lb <- data.frame(
  LBTESTCD = c("GLUC", "gluc", "LOCAL01", "GLUC"),
  LBSTRESU = c("mg/dL", "mg /dL", "units-per-widget", ""),
  LBDRVFL = c("Y", "N", "", NA),
  LBSTAT = c(NA, "NOT DONE", NA, NA)
)
term_issues <- select_issues(check_terminology(term_lb, "LB"), "GEN07")
stopifnot(
  identical(term_issues$severity[term_issues$variable == "LBTESTCD"],
            c("ERROR", "WARNING")),
  identical(term_issues$severity[term_issues$variable == "LBSTRESU"],
            c("ERROR", "WARNING")),
  identical(term_issues$row_id[term_issues$variable == "LBDRVFL"], 2L)
)

sequence <- check_range(data.frame(LBSEQ = c("1", "1e2", "0", "-1", "1.5", "Inf", NA)), "LB")
stopifnot(
  identical(select_issues(sequence, "GEN08")$row_id, 3:5),
  identical(sequence$checks$n_evaluated, 5L),
  identical(check_range(dm, "DM")$checks$status, "NOT_APPLICABLE")
)

date_data <- data.frame(
  RFSTDTC = c("2025-03-15", "2025-04-01", "2025-01-01", "2025-02-29",
              "2003---15", "2025-01-01T09:30:00+02:00",
              "2025-01-01T00:00:00.0000000002", "2025-01-01T09:30:00Z",
              "2024-02-29", "2025-01-01"),
  RFENDTC = c("2025-03", "2025-02", "2025-01-01", "2025-03-01",
              "2003-12-20", "2025-01-01T08:00:00Z",
              "2025-01-01T00:00:00.0000000001", "2025-01-01T09:00:00",
              "2024-03-01", "2025-02-01/2025-02-28")
)
date_results <- check_dates(date_data, "DM")
stopifnot(
  identical(select_issues(date_results, "GEN09")$row_id, 4L),
  identical(select_issues(date_results, "GEN10")$row_id, c(2L, 7L)),
  identical(date_results$checks$n_evaluated[date_results$checks$rule_id == "GEN10"], 4L),
  grepl("indeterminate", date_results$checks$reason[date_results$checks$rule_id == "GEN10"])
)
