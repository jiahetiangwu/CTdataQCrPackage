library(CTdataQCrPackage)

fixture <- function(contents) {
  file <- tempfile(fileext = ".csv")
  writeBin(charToRaw(enc2utf8(contents)), file)
  file
}

expect_error <- function(expr, pattern) {
  err <- tryCatch(force(expr), error = identity)
  stopifnot(inherits(err, "error"),
            grepl(pattern, conditionMessage(err), fixed = TRUE))
}

file <- fixture(paste0(
  "\ufeffSTUDYID,DOMAIN,USUBJID,AESEQ,AETERM,AEDECOD\r\n",
  "S1,AE,001,007,\"line 1, \"\"term\"\"\nline 2\", Reported \r\n",
  "S1,AE,002,008,NA,Retained\r\n",
  "S1,AE,003,009,\"   \",NULL\r\n",
  "S1,AE,004,010,,.\r\n"
))
ae <- import_sdtm(file)
stopifnot(
  inherits(ae, "tbl_df"),
  all(vapply(ae, is.character, logical(1))),
  identical(ae$USUBJID, c("001", "002", "003", "004")),
  identical(ae$AESEQ, c("007", "008", "009", "010")),
  identical(ae$AETERM, c('line 1, "term"\nline 2', "NA", "   ", NA_character_)),
  identical(ae$AEDECOD, c(" Reported ", "Retained", "NULL", "."))
)

# Reader recovery must not silently repair quotes, rename headers, or
# discard any rows from imported clinical data.
expect_error(import_sdtm(fixture("A,B\n1,\"unfinished")), "Malformed CSV")
expect_error(import_sdtm(fixture("A,B\n1,\"x\"junk\n")), "Malformed CSV")
expect_error(import_sdtm(fixture("A,B\n1,ab\"c\n")), "Malformed CSV")
expect_error(import_sdtm(fixture("A,B\n1,\n2,3,4\n")), "Malformed CSV")
expect_error(import_sdtm(fixture("A,B\n1\n")), "Malformed CSV")
expect_error(import_sdtm(fixture("A,A\n1,2\n")), "Duplicate column")
expect_error(import_sdtm(fixture("A, \n1,2\n")), "Column names")
expect_error(import_sdtm(fixture("")), "header row")
expect_error(import_sdtm("https://example.org/file.csv"), "does not exist")
stopifnot(nrow(import_sdtm(fixture("A,B"))) == 0L)
stopifnot(is.na(import_sdtm(fixture("A,B\n1,\"\""))$B))

result <- check_missing(ae, "AE")
issues <- result$issues
stopifnot(
  identical(names(result), c("issues", "checks")),
  identical(names(issues), c(
    "issue_id", "rule_id", "domain", "study_id", "subject_id", "row_id",
    "record_id", "variable", "issue_type", "observed_value",
    "expected_value", "severity", "message"
  )),
  identical(issues$row_id, c(3L, 4L)),
  identical(issues$subject_id, c("003", "004")),
  identical(issues$record_id, c("009", "010")),
  identical(issues$observed_value, c("   ", NA_character_)),
  all(is.na(issues$issue_id)),
  all(issues$rule_id == "GEN04" & issues$severity == "ERROR"),
  result$checks$status[result$checks$variable == "AETERM"] == "FAIL",
  all(result$checks$status[result$checks$variable != "AETERM"] == "PASS")
)

native <- data.frame(USUBJID = c("0001", "0002"), LBSEQ = c(NA_real_, NaN),
                     LBTEST = c("   ", "NA"), VISITNUM = c(NA, NA))
before <- native
result <- check_missing(native, "LB")
stopifnot(
  identical(native, before),
  identical(result$issues$variable, c("LBSEQ", "LBTEST")),
  identical(result$issues$row_id, c(1L, 1L)),
  all(result$checks$status[result$checks$variable %in% c("STUDYID", "LBTESTCD")]
      == "SKIPPED"),
  !"VISITNUM" %in% result$checks$variable
)

result <- check_missing(data.frame(USUBJID = character()), "DM")
stopifnot(
  nrow(result$issues) == 0L,
  is.integer(result$issues$row_id),
  is.character(result$issues$study_id),
  result$checks$status[result$checks$variable == "USUBJID"] == "NOT_APPLICABLE"
)
