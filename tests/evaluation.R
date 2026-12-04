library(CTdataQCrPackage)

source_ae <- data.frame(
  STUDYID = "TEST", DOMAIN = "AE", USUBJID = c("001", "002", "003"),
  AESEQ = 1L, AETERM = c("Cough", "Headache", "Nausea"),
  AEDECOD = c("Cough", "Headache", "Nausea")
)
plan <- data.frame(
  domain = "AE",
  operation = c("drop_row", "set_value", "duplicate_row", "drop_column"),
  row_id = c(1L, 3L, 2L, NA_integer_),
  variable = c(NA, "AETERM", NA, "AEDECOD")
)
plan$value <- list(NULL, NA_character_, NULL, NULL)

# The expected violations are specified independently of the QC engine.
truth <- data.frame(
  rule_id = c("GEN04", "GEN05", "GEN05", "GEN01", "GEN02"),
  domain = "AE",
  variable = c("AETERM", NA, NA, "AEDECOD", "AESEQ"),
  row_id = rep(NA_integer_, 5),
  stable_record_id = c("AE:000003", "AE:000002", "AE:000002:dup3",
                       NA, "AE:000002:dup3")
)
injected <- inject_errors(list(AE = source_ae), plan, truth)
stopifnot(
  identical(injected$ground_truth, truth),
  identical(injected$datasets$AE$USUBJID, c("002", "003", "002")),
  identical(injected$datasets$AE$AETERM, c("Headache", NA, "Headache")),
  "AEDECOD" %in% names(source_ae),
  !"AEDECOD" %in% names(injected$datasets$AE),
  identical(source_ae$AETERM, c("Cough", "Headache", "Nausea")),
  identical(injected$row_mapping$corrupted_row_id, c(NA_integer_, 1L, 2L, 3L)),
  identical(injected$injection_log$corrupted_row_id, c(NA_integer_, 2L, 3L, NA_integer_))
)

detection <- data.frame(
  issue_id = paste0("RUN", 1:6),
  rule_id = c("GEN04", "GEN05", "GEN05", "GEN01", "GEN04", "GEN07"),
  domain = "AE",
  variable = c("AETERM", NA, NA, "AEDECOD", "AETERM", "AESEV"),
  row_id = c(2L, 1L, 3L, NA_integer_, 2L, 1L)
)
baseline <- data.frame(rule_id = "GEN07", domain = "AE", variable = "AESEV",
                       stable_record_id = "AE:000002")
scored <- evaluate_qc(list(issues = detection), injected, baseline = baseline)
stopifnot(
  identical(scored$matched$detected_index, 1:4),
  identical(scored$false_positives$issue_id, "RUN5"),
  identical(scored$false_negatives$rule_id, "GEN02"),
  identical(scored$baseline_detections$issue_id, "RUN6"),
  scored$overall$n_true_positive == 4L,
  scored$overall$n_false_positive == 1L,
  scored$overall$n_false_negative == 1L,
  identical(scored$overall$precision, 0.8),
  identical(scored$overall$recall, 0.8),
  identical(scored$overall$f1, 0.8)
)

empty <- detection[0L, , drop = FALSE]
zero <- evaluate_qc(empty, empty)
stopifnot(all(is.na(zero$overall[c("precision", "recall", "f1")])))

baseline_run <- inject_errors(list(AE = source_ae),
                              data.frame(domain = character(), operation = character()))
stopifnot(identical(baseline_run$datasets$AE, source_ae),
          nrow(baseline_run$injection_log) == 0L)
