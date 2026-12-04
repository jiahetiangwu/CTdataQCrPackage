library(CTdataQCrPackage)

rule_rows <- function(result, id) {
  result$issues[result$issues$rule_id == id, , drop = FALSE]
}

rule_checks <- function(result, id) {
  result$checks[result$checks$rule_id == id, , drop = FALSE]
}

dm <- data.frame(
  STUDYID = c("S1", "S1", "S2", "S2"), DOMAIN = "DM",
  USUBJID = c("0001", "0002", "0003", "0004"),
  AGE = c("121", "45", "180", "120"), AGEU = c("YEARS", NA, "DAYS", "YEARS"),
  ARMCD = "A", ARM = c("Placebo", "Active Treatment", "Placebo", "Placebo")
)
result <- check_dm(dm)
stopifnot(
  identical(rule_rows(result, "DM01")$row_id, 2L),
  identical(rule_rows(result, "DM02")$row_id, 1L),
  identical(rule_rows(result, "DM03")$row_id, c(1L, 2L))
)

ae <- data.frame(
  STUDYID = "S1", DOMAIN = "AE", USUBJID = "0001",
  AESEQ = c("1", "2", "3", "4", "5", "05"),
  AETERM = c("Overdose", "Headache", "Headache", "Headache", "Rash", "Rash"),
  AEOUT = c("FATAL", "RECOVERED/RESOLVED", "UNKNOWN", "UNKNOWN", "UNKNOWN", "UNKNOWN"),
  AESER = c("N", "Y", "N", "N", "N", "N"), AESHOSP = c("Y", "N", "N", "N", "N", "N"),
  AESTDTC = c("2025-01-01", "2025-01", "2025-01", "invalid", "2025-02", "2025-02"),
  AEENDTC = NA_character_, AEDECOD = c("Overdose", NA, "Headache", "Headache", "Rash", "Rash")
)
result <- check_ae(ae)
stopifnot(
  identical(rule_rows(result, "AE01")$row_id, 1L),
  grepl("AEOUT=FATAL", rule_rows(result, "AE01")$message, fixed = TRUE),
  grepl("AESHOSP=Y", rule_rows(result, "AE01")$message, fixed = TRUE),
  identical(rule_rows(result, "AE02")$row_id, 2L),
  identical(rule_rows(result, "AE03")$row_id, 2L),
  identical(rule_rows(result, "AE03")$severity, "WARNING"),
  identical(rule_rows(result, "AE04")$row_id, c(2L, 3L))
)

lb <- data.frame(
  STUDYID = "S1", DOMAIN = "LB", USUBJID = "0001", LBSEQ = seq_len(9L),
  LBTESTCD = c("GLUC", "ZZZ_EXT", "ZZZ_EXT", rep("GLUC", 6L)),
  LBTEST = c("Albumin", "Extension A", "Extension B", rep("Glucose", 6L)),
  LBSTAT = c(rep(NA_character_, 3L), "NOT DONE", rep(NA_character_, 5L)),
  LBDRVFL = c(rep(NA_character_, 4L), "Y", rep(NA_character_, 4L)),
  LBORRES = c(rep("80", 4L), NA, NA, rep("80", 3L)),
  LBSTRESC = c(rep("80", 6L), "90", "80", "80"), LBSTRESN = 80,
  LBSTNRLO = c(rep(70, 7L), 100, 70), LBSTNRHI = c(rep(100, 7L), 70, 100),
  LBNRIND = c(rep("NORMAL", 6L), "HIGH", "NORMAL", "HIGH"),
  LBSTRESU = c(rep("mg/dL", 3L), NA, rep("mg/dL", 4L), NA)
)
result <- check_lb(lb)
stopifnot(
  identical(rule_rows(result, "LB01")$row_id, c(1L, 2L, 3L)),
  identical(rule_rows(result, "LB01")$severity, c("ERROR", "WARNING", "WARNING")),
  identical(rule_rows(result, "LB02")$row_id, 4L),
  identical(rule_rows(result, "LB03")$row_id, 6L),
  identical(rule_rows(result, "LB04")$row_id, 7L),
  identical(rule_rows(result, "LB05")$row_id, 8L),
  identical(rule_rows(result, "LB06")$row_id, 9L),
  identical(rule_rows(result, "LB07")$row_id, 9L)
)

dm <- data.frame(STUDYID = "S1", USUBJID = "0001")
ae <- data.frame(STUDYID = c("S2", "S1", "S1"), USUBJID = c("9999", "0003", NA))
result <- check_cross_domain(list(DM = dm, AE = ae))
stopifnot(
  identical(rule_rows(result, "CD03")$row_id, 1L),
  identical(rule_rows(result, "CD01")$row_id, 2L),
  identical(rule_checks(result, "CD02")$status, "NOT_APPLICABLE")
)

result <- check_cross_domain(list(AE = ae[1L, ], LB = lb[1L, ]))
stopifnot(
  identical(rule_rows(result, "CD03")$domain, c("AE", "LB")),
  all(is.na(rule_rows(result, "CD03")$row_id)),
  identical(rule_checks(result, "CD01")$status, "SKIPPED"),
  identical(rule_checks(result, "CD02")$status, "SKIPPED")
)
