#!/usr/bin/env Rscript
# Run the existing package without editing its source. Stop on the first error.
args <- commandArgs(trailingOnly = TRUE)
if(length(args)<2L)stop("Provide the two runtime paths; prefer RUN_ALL.R.",call.=FALSE)
this <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
here <- if (!is.na(this)) dirname(normalizePath(this)) else getwd()
input <- if (length(args)) args[1] else file.path(dirname(here), "injection_10pct_v3_nonoverlap")
out <- if (length(args) > 1L) args[2] else here
dir.create(out, recursive = TRUE, showWarnings = FALSE)
stage <- "load_package"
withCallingHandlers({
  library(CTdataQCrPackage)
  stopifnot(as.character(packageVersion("CTdataQCrPackage")) == "0.0.0.9000")
  expected <- read.csv(file.path(input, "file_checksums.csv"), stringsAsFactors = FALSE)
  stopifnot(all(unname(tools::md5sum(file.path(input, expected$file))) == expected$md5))
  domains <- c("DM", "AE", "LB")
  imported <- function(folder) setNames(lapply(tolower(domains), function(d) {
    import_sdtm(file.path(input, folder, paste0(d, ".csv")))
  }), domains)
  stage <- "import_corrupted_csvs"
  corrupted <- imported("corrupted")
  before <- serialize(corrupted, NULL, version = 2)
  stage <- "run_qc_corrupted"
  cat("START: run_qc() on corrupted DM, AE and LB.\n"); flush.console()
  qc <- run_qc(corrupted)
  stopifnot(identical(before, serialize(corrupted, NULL, version = 2)))
  saveRDS(qc, file.path(out, "qc_corrupted.rds"), version = 2)
  cat("DONE: corrupted QC:", nrow(qc$issues), "issues.\n"); flush.console()
  stage <- "export_corrupted_reports"
  generate_qc_report(qc, "csv", file.path(out, "QC_Detailed_Issues.csv"))
  generate_qc_report(qc, "xlsx", file.path(out, "QC_Report.xlsx"))
  for (group in c("overall", "domain", "issue_type", "rule_id", "severity", "check_status")) {
    write.csv(summarize_qc(qc, group), file.path(out, paste0("QC_Summary_", group, ".csv")),
              row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  write.csv(qc$checks, file.path(out, "QC_Check_Status.csv"), row.names = FALSE, na = "")
  cat("DONE: detailed CSV, Excel report, six summaries and check status.\n"); flush.console()
  stage <- "run_qc_reference"
  reference <- imported("reference")
  before <- serialize(reference, NULL, version = 2)
  cat("START: run_qc() on original reference DM, AE and LB.\n"); flush.console()
  reference_qc <- run_qc(reference)
  stopifnot(identical(before, serialize(reference, NULL, version = 2)))
  saveRDS(reference_qc, file.path(out, "qc_reference.rds"), version = 2)
  generate_qc_report(reference_qc, "csv", file.path(out, "Reference_Data_Flags.csv"))
  write.csv(reference_qc$summary$overall, file.path(out, "Reference_Summary.csv"), row.names = FALSE, na = "")
  cat("DONE: original reference QC:", nrow(reference_qc$issues), "issues.\n")
  print(qc$summary$overall)
  print(reference_qc$summary$overall)
  writeLines(c("QC execution and export completed without R errors.",
               "Original input values and row order were preserved in both runs.",
               "No automatic repair is implemented or performed.",
               paste("Corrupted issues:", nrow(qc$issues)),
               paste("Reference issues:", nrow(reference_qc$issues))),
             file.path(out, "01_run_status.txt"))
  capture.output(sessionInfo(), file = file.path(out, "sessionInfo.txt"))
}, error = function(e) {
  report <- c(paste("Stopped at stage:", stage), paste("Error:", conditionMessage(e)),
              paste("Call:", paste(deparse(conditionCall(e)), collapse = " ")),
              "Call stack:", vapply(sys.calls(), function(x) paste(deparse(x), collapse = " "), character(1)))
  writeLines(report, file.path(out, "ERROR.txt"))
  cat(paste(report[1:3], collapse = "\n"), "\n", file = stderr())
})
