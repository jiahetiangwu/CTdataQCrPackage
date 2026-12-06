#!/usr/bin/env Rscript
# Source-grounded rule tests. Stop at the first failed assertion; no dashboard.
args <- commandArgs(trailingOnly = TRUE)
if(length(args)<2L)stop("Provide the runtime output directory and external original-package source; prefer RUN_ALL.R.",call.=FALSE)
this <- sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])
out <- if (length(args)) args[1] else dirname(normalizePath(this))
source_package <- args[2]
library(CTdataQCrPackage)
stage <- "initialize"
results <- list()
record <- function(id, kind, note = "") {
  results[[length(results) + 1L]] <<- data.frame(test_id = id, case_type = kind, status = "PASS", note = note)
  write.csv(do.call(rbind, results), file.path(out, "Unit_And_Integration_Test_Results.csv"), row.names = FALSE)
}
withCallingHandlers({
  # Four existing scripts are executed verbatim. The fifth contains dashboard work
  # and is replaced below by focused console/report integration tests.
  for (file in c("import-and-missing.R", "primary-rules.R", "domain-rules.R", "evaluation.R")) {
    stage <- paste("existing", file)
    source(file.path(source_package, "tests", file), local = new.env(parent = globalenv()))
    record(paste0("EXISTING_", file), "existing_package_tests")
  }
  dm <- data.frame(STUDYID = "S", DOMAIN = "DM", USUBJID = c("001", "002"), SUBJID = c("001", "002"),
    AGE = "45", AGEU = "YEARS", SEX = "F", RACE = "WHITE", RFSTDTC = "2025-01-01",
    RFENDTC = "2025-01-02", ARMCD = "PBO", ARM = "Placebo", stringsAsFactors = FALSE)
  ae <- data.frame(STUDYID = "S", DOMAIN = "AE", USUBJID = c("001", "002"), AESEQ = "1",
    AETERM = "Cough", AEDECOD = "Cough", AESEV = "MILD", AESER = "N", AEOUT = "RECOVERED/RESOLVED",
    AESDTH = "N", AESLIFE = "N", AESHOSP = "N", AESDISAB = "N", AESCONG = "N", AESMIE = "N",
    AESTDTC = "2025-01-01", AEENDTC = "2025-01-02", stringsAsFactors = FALSE)
  lb <- data.frame(STUDYID = "S", DOMAIN = "LB", USUBJID = c("001", "002"), LBSEQ = "1",
    LBTESTCD = "GLUC", LBTEST = "Glucose", LBORRES = "80", LBSTRESC = "80", LBSTRESN = "80",
    LBSTRESU = "mg/dL", LBSTNRLO = "70", LBSTNRHI = "100", LBNRIND = "NORMAL",
    LBSTAT = NA_character_, LBDRVFL = NA_character_, VISITNUM = "1", LBDTC = "2025-01-01",
    stringsAsFactors = FALSE)
  datasets <- list(DM = dm, AE = ae, LB = lb)
  alter <- function(d, values, row = 1L) { for (v in names(values)) d[[v]][row] <- values[[v]]; d }
  drop <- function(d, vars) d[setdiff(names(d), vars)]
  cross_change <- function(domain, values) { x <- datasets; x[[domain]] <- alter(x[[domain]], values); x }
  schema_issues <- c("issue_id", "rule_id", "domain", "study_id", "subject_id", "row_id", "record_id",
    "variable", "issue_type", "observed_value", "expected_value", "severity", "message")
  schema_checks <- c("rule_id", "domain", "variable", "status", "n_evaluated", "n_issues", "reason")
  run_case <- function(id, kind, fun, input, domain, variable, type, rows = integer(),
                       severity = "ERROR", status = if (length(rows)) "FAIL" else "PASS") {
    stage <<- paste(id, kind)
    before <- serialize(input, NULL, version = 2)
    x <- fun(input)
    stopifnot(identical(before, serialize(input, NULL, version = 2)),
      identical(names(x), c("issues", "checks")), identical(names(x$issues), schema_issues),
      identical(names(x$checks), schema_checks), is.integer(x$issues$row_id),
      is.integer(x$checks$n_evaluated), is.integer(x$checks$n_issues))
    keep <- function(table) table$rule_id == id & table$domain == domain &
      if (is.na(variable)) is.na(table$variable) else !is.na(table$variable) & table$variable == variable
    issues <- x$issues[which(keep(x$issues)), , drop = FALSE]
    checks <- x$checks[which(keep(x$checks)), , drop = FALSE]
    stopifnot(identical(issues$row_id, as.integer(rows)), nrow(checks) == 1L, checks$status == status)
    if (length(rows)) stopifnot(all(issues$severity == severity), all(issues$issue_type == type))
    if (status %in% c("SKIPPED", "NOT_APPLICABLE")) stopifnot(is.na(checks$n_issues), !is.na(checks$reason))
    if (status %in% c("PASS", "FAIL")) stopifnot(checks$n_issues == length(rows))
    record(paste(id, kind, sep = "_"), kind)
  }
  S <- function(id, fun, domain, variable, type, valid, invalid, absent, rows = 1L, severity = "ERROR", absent_status = "SKIPPED") {
    list(id=id, fun=fun, domain=domain, variable=variable, type=type, valid=valid, invalid=invalid,
      absent=absent, rows=rows, severity=severity, absent_status=absent_status)
  }
  primary <- function(fn, domain) function(d) fn(d, domain)
  both_dm <- alter(dm, list(USUBJID = "001"), 2L)
  duplicate_event <- alter(ae, list(USUBJID = "001", AESEQ = "2"), 2L)
  lb_not_done <- alter(lb, list(LBSTAT = "NOT DONE", LBORRES = NA_character_, LBSTRESC = NA_character_, LBSTRESN = NA_character_))
  specs <- list(
    S("GEN01", primary(check_structure,"DM"),"DM","SUBJID","STRUCTURE",dm,drop(dm,"SUBJID"),dm[0,],NA_integer_,absent_status="PASS"),
    S("GEN02", primary(check_structure,"DM"),"DM","AGE","STRUCTURE",dm,alter(dm,list(AGE="ABC")),drop(dm,"AGE")),
    S("GEN03", primary(check_structure,"DM"),"DM","DOMAIN","STRUCTURE",dm,alter(dm,list(DOMAIN="dm")),drop(dm,"DOMAIN")),
    S("GEN04", primary(check_missing,"DM"),"DM","USUBJID","MISSING",dm,alter(dm,list(USUBJID=NA_character_)),drop(dm,"USUBJID")),
    S("GEN05", primary(check_duplicates,"DM"),"DM",NA_character_,"DUPLICATE",dm,rbind(dm,dm[1,]),dm[0,],c(1L,3L),absent_status="NOT_APPLICABLE"),
    S("GEN06", primary(check_duplicates,"DM"),"DM","STUDYID, USUBJID","DUPLICATE",dm,both_dm,drop(dm,"USUBJID"),1:2),
    S("GEN07", primary(check_terminology,"DM"),"DM","SEX","TERMINOLOGY",dm,alter(dm,list(SEX="f")),drop(dm,"SEX")),
    S("GEN08", primary(check_range,"AE"),"AE","AESEQ","RANGE",ae,alter(ae,list(AESEQ="0")),drop(ae,"AESEQ")),
    S("GEN09", primary(check_dates,"DM"),"DM","RFSTDTC","DATE",dm,alter(dm,list(RFSTDTC="13/40/1973")),drop(dm,"RFSTDTC")),
    S("GEN10", primary(check_dates,"DM"),"DM","RFSTDTC, RFENDTC","DATE",dm,alter(dm,list(RFSTDTC="2025-01-03")),drop(dm,"RFSTDTC")),
    S("DM01",check_dm,"DM","AGE, AGEU","MISSING",dm,alter(dm,list(AGEU=NA_character_)),drop(dm,"AGEU"),severity="WARNING"),
    S("DM02",check_dm,"DM","AGE, AGEU","RANGE",dm,alter(dm,list(AGE="200")),drop(dm,"AGEU"),severity="WARNING"),
    S("DM03",check_dm,"DM","STUDYID, ARMCD, ARM","CONSISTENCY",dm,alter(dm,list(ARM="Active")),drop(dm,"ARM"),1:2,"WARNING"),
    S("AE01",check_ae,"AE","AESER, AEOUT, AESDTH, AESLIFE, AESHOSP, AESDISAB, AESCONG, AESMIE","CONSISTENCY",ae,alter(ae,list(AEOUT="FATAL",AESHOSP="Y")),drop(ae,"AESER")),
    S("AE02",check_ae,"AE","AEOUT, AEENDTC","MISSING",ae,alter(ae,list(AEENDTC=NA_character_)),drop(ae,"AEENDTC"),severity="WARNING"),
    S("AE03",check_ae,"AE","AETERM, AEDECOD","MISSING",ae,alter(ae,list(AEDECOD=NA_character_)),drop(ae,"AEDECOD"),severity="WARNING"),
    S("AE04",check_ae,"AE","STUDYID, USUBJID, AESEQ, AETERM, AESTDTC, AEENDTC","DUPLICATE",ae,duplicate_event,drop(ae,"AESTDTC"),1:2,"WARNING"),
    S("LB01",check_lb,"LB","LBTESTCD, LBTEST","CONSISTENCY",lb,alter(lb,list(LBTEST="Albumin")),drop(lb,"LBTEST")),
    S("LB02",check_lb,"LB","LBSTAT, LBORRES, LBSTRESC, LBSTRESN","CONSISTENCY",lb_not_done,alter(lb,list(LBSTAT="NOT DONE")),drop(lb,"LBSTAT")),
    S("LB03",check_lb,"LB","LBSTAT, LBDRVFL, LBORRES, LBSTRESC, LBSTRESN","MISSING",lb,alter(lb,list(LBORRES=NA_character_)),drop(lb,c("LBORRES","LBSTRESC","LBSTRESN")),severity="WARNING"),
    S("LB04",check_lb,"LB","LBSTRESC, LBSTRESN","CONSISTENCY",lb,alter(lb,list(LBSTRESN="150")),drop(lb,"LBSTRESN")),
    S("LB05",check_lb,"LB","LBSTNRLO, LBSTNRHI","CONSISTENCY",lb,alter(lb,list(LBSTNRLO="120")),drop(lb,"LBSTNRLO")),
    S("LB06",check_lb,"LB","LBSTRESN, LBSTNRLO, LBSTNRHI, LBNRIND","CONSISTENCY",lb,alter(lb,list(LBNRIND="HIGH")),drop(lb,"LBNRIND"),severity="WARNING"),
    S("LB07",check_lb,"LB","LBTESTCD, LBSTRESN, LBSTRESU","MISSING",lb,alter(lb,list(LBSTRESU=NA_character_)),drop(lb,"LBSTRESU"),severity="WARNING"),
    S("CD01",check_cross_domain,"AE","STUDYID, USUBJID","CROSS_DOMAIN",datasets,cross_change("AE",list(USUBJID="999")),datasets[c("AE","LB")]),
    S("CD02",check_cross_domain,"LB","STUDYID, USUBJID","CROSS_DOMAIN",datasets,cross_change("LB",list(USUBJID="999")),datasets[c("AE","LB")]),
    S("CD03",check_cross_domain,"LB","STUDYID","CROSS_DOMAIN",datasets,cross_change("LB",list(STUDYID="OTHER")),
      list(DM=dm,AE=ae,LB=drop(lb,"STUDYID")))
  )
  for (s in specs) {
    run_case(s$id,"valid",s$fun,s$valid,s$domain,s$variable,s$type)
    run_case(s$id,"invalid",s$fun,s$invalid,s$domain,s$variable,s$type,s$rows,s$severity)
    run_case(s$id,"missing_prerequisite_or_empty",s$fun,s$absent,s$domain,s$variable,s$type,status=s$absent_status)
  }
  # Boundary/special cases use explicit expected behavior from outline Section 8.
  boundary <- function(id, label, d, rows=integer(), severity="ERROR", status=if(length(rows)) "FAIL" else "PASS") {
    s <- specs[[match(id, vapply(specs, `[[`, character(1), "id"))]]
    run_case(id,label,s$fun,d,s$domain,s$variable,s$type,rows,severity,status)
  }
  for (unit in c("YEARS","MONTHS","WEEKS","DAYS")) {
    upper <- c(YEARS=120,MONTHS=1440,WEEKS=6262,DAYS=43830)[unit]
    d <- dm; d$AGE <- c("0",as.character(upper)); d$AGEU <- unit
    boundary("DM02",paste0("inclusive_bounds_",unit),d)
    boundary("DM02",paste0("above_bound_",unit),alter(d,list(AGE=as.character(upper+1))),1L,"WARNING")
  }
  boundary("DM02","invalid_unit_excluded",alter(dm,list(AGEU="INVALID_UNIT")))
  boundary("GEN02","finite_scientific_notation",alter(dm,list(AGE="4.5e1")))
  boundary("GEN02","infinity_rejected",alter(dm,list(AGE="Inf")),1L)
  boundary("GEN04","literal_NA_is_not_missing",alter(dm,list(USUBJID="NA")))
  boundary("GEN04","whitespace_is_missing",alter(dm,list(USUBJID="  ")),1L)
  boundary("GEN05","all_three_duplicates",dm[c(1L,1L,1L),],1:3)
  boundary("GEN06","incomplete_key_excluded",alter(dm,list(USUBJID=NA_character_)))
  boundary("GEN07","no_trimming",alter(dm,list(SEX="F ")),1L)
  boundary("GEN08","nonconsecutive_sequences_allowed",alter(ae,list(AESEQ="100")))
  boundary("GEN08","noninteger_sequence",alter(ae,list(AESEQ="1.5")),1L)
  boundary("GEN08","nonnumeric_sequence_excluded",alter(ae,list(AESEQ="ABC")))
  boundary("GEN09","partial_year_allowed",alter(dm,list(RFSTDTC="2025")))
  boundary("GEN09","partial_month_allowed",alter(dm,list(RFSTDTC="2025-01")))
  boundary("GEN09","leap_day_allowed",alter(dm,list(RFSTDTC="2024-02-29")))
  boundary("GEN09","invalid_leap_day",alter(dm,list(RFSTDTC="2025-02-29")),1L)
  boundary("GEN10","definite_partial_date_reversal",alter(dm,list(RFSTDTC="2025-04-01",RFENDTC="2025-02")),1L)
  d <- dm; d$RFSTDTC <- "2025-03-15"; d$RFENDTC <- "2025-03"
  boundary("GEN10","all_partial_orderings_indeterminate",d,status="NOT_APPLICABLE")
  boundary("AE01","severity_does_not_imply_seriousness",alter(ae,list(AESEV="SEVERE")))
  boundary("AE01","missing_optional_criteria_allowed",drop(ae,c("AESDTH","AESLIFE","AESHOSP","AESDISAB","AESCONG","AESMIE")))
  boundary("AE02","partial_end_date_is_populated",alter(ae,list(AEENDTC="2025-01")))
  d <- duplicate_event; d$AESEQ <- "1"
  boundary("AE04","duplicate_keys_excluded",d,status="NOT_APPLICABLE")
  boundary("LB03","derived_result_allows_missing_original",alter(lb,list(LBDRVFL="Y",LBORRES=NA_character_)))
  boundary("LB04","within_numeric_tolerance",alter(lb,list(LBSTRESC="0.3",LBSTRESN="0.30000000000000004")))
  boundary("LB04","numeric_character_missing_numeric",alter(lb,list(LBSTRESN=NA_character_)),1L,"WARNING")
  boundary("LB04","qualitative_not_numeric_equality",alter(lb,list(LBSTRESC="POSITIVE",LBSTRESN=NA_character_)))
  boundary("LB05","equal_limits_allowed",alter(lb,list(LBSTNRLO="70",LBSTNRHI="70")))
  boundary("LB06","lower_limit_inclusive",alter(lb,list(LBSTRESC="70",LBSTRESN="70")))
  boundary("LB06","bad_limits_excluded",alter(lb,list(LBSTNRLO="120")))
  boundary("LB06","inconsistent_results_excluded",alter(lb,list(LBSTRESN="150")))
  boundary("LB07","nonmissing_invalid_unit_not_missing",alter(lb,list(LBSTRESU="mg /dL")))
  d <- datasets; d$LB$STUDYID[1] <- "OTHER"
  boundary("CD02","study_mismatch_not_repeated_as_orphan",d)
  d <- list(AE=ae,LB=lb); d$LB$STUDYID <- "OTHER"
  boundary("CD03","no_DM_reference_dataset_issue",d,NA_integer_)
  # Verify all seven supported domain configurations and integration relationships.
  bad <- list(DM=alter(dm,list(AGE="200")), AE=alter(ae,list(AESEV="EXTREME")), LB=alter(lb,list(LBSTRESN="150")))
  for (mask in 1:7) {
    names_used <- c("DM","AE","LB")[as.logical(intToBits(mask)[1:3])]
    stage <- paste("integration",paste(names_used,collapse="+"))
    input_data <- bad[names_used]; original <- serialize(input_data,NULL,version=2)
    x <- run_qc(input_data)
    expected_rules <- c(DM="DM02",AE="GEN07",LB="LB04")[names_used]
    stopifnot(identical(original,serialize(input_data,NULL,version=2)),
      identical(names(x),c("issues","summary","checks","metadata")),
      identical(names(x$issues),schema_issues), identical(names(x$checks),schema_checks),
      identical(sort(x$issues$rule_id),sort(unname(expected_rules))),
      identical(x$issues$issue_id,sprintf("ISSUE%06d",seq_len(nrow(x$issues)))),
      x$summary$overall$n_issues == nrow(x$issues),
      x$summary$overall$n_issues == x$summary$overall$n_errors+x$summary$overall$n_warnings,
      x$summary$overall$n_checks == sum(x$summary$by_check_status$n_checks),
      sum(x$summary$by_domain$n_issues)==nrow(x$issues))
    record(paste0("INTEGRATION_",paste(names_used,collapse="_")),"integration")
  }
  stage <- "report_content_validation"
  actual <- readRDS(file.path(out,"qc_corrupted.rds"))
  csv <- read.csv(file.path(out,"QC_Detailed_Issues.csv"),colClasses="character",check.names=FALSE,na.strings="")
  stopifnot(identical(names(csv),names(actual$issues)),nrow(csv)==nrow(actual$issues),
    identical(csv$issue_id,actual$issues$issue_id))
  stopifnot(requireNamespace("readxl",quietly=TRUE))
  xlsx <- as.data.frame(readxl::read_excel(file.path(out,"QC_Report.xlsx"),sheet="All Issues",col_types="text"))
  stopifnot(identical(names(xlsx),names(actual$issues)),identical(xlsx$issue_id,actual$issues$issue_id))
  overall <- readxl::read_excel(file.path(out,"QC_Report.xlsx"),sheet="Overview")
  stopifnot(overall$n_issues==nrow(actual$issues), overall$n_errors==actual$summary$overall$n_errors)
  checks <- readxl::read_excel(file.path(out,"QC_Report.xlsx"),sheet="Check Status")
  stopifnot(nrow(checks)==nrow(actual$checks),identical(checks$status,actual$checks$status))
  record("CSV_XLSX_CONTENTS","report_integration")
  coverage <- do.call(rbind,lapply(specs,function(s) data.frame(rule_id=s$id,
    valid=TRUE,invalid=TRUE,missing_prerequisite_or_empty=TRUE,
    supplemental_cases=sum(vapply(results,function(r) grepl(paste0("^",s$id,"_"),r$test_id),logical(1)))-3L)))
  write.csv(coverage,file.path(out,"Rule_Test_Coverage.csv"),row.names=FALSE)
  writeLines(paste("PASS:",length(results),"test cases/groups; all 27 rules covered; no dashboard tests run."),file.path(out,"03_tests_status.txt"))
  cat("PASS:",length(results),"test cases/groups, all 27 rules covered.\n")
},error=function(e){
  report <- c(paste("Stopped at stage:",stage),paste("Error:",conditionMessage(e)),
    paste("Call:",paste(deparse(conditionCall(e)),collapse=" ")))
  writeLines(report,file.path(out,"ERROR.txt"))
  cat(paste(report,collapse="\n"),"\n",file=stderr())
})
