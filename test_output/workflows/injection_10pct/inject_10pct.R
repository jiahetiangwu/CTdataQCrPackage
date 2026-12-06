#!/usr/bin/env Rscript
# Reproduce the third, nonoverlapping 10% main injection experiment. No QC findings define expectations.
# Usage: Rscript inject_10pct.R [output_directory]
# Requires CTdataQCrPackage, readr and jsonlite; uses the bundled frozen native reference.
args <- commandArgs(trailingOnly = TRUE)
script_arg <- grep("^--file=", commandArgs(), value = TRUE)
script_dir <- if (length(script_arg)) dirname(normalizePath(sub("^--file=", "", script_arg[1]))) else getwd()
out <- if (length(args)) args[1] else stop("Provide a runtime output directory; prefer RUN_ALL.R.", call.=FALSE)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
for (folder in c("reference", "corrupted")) dir.create(file.path(out, folder), showWarnings = FALSE)
stage <- "initialize"
withCallingHandlers({
stopifnot(requireNamespace("CTdataQCrPackage", quietly = TRUE),
          requireNamespace("jsonlite", quietly = TRUE))
seed <- 2026120510L
RNGkind("Mersenne-Twister", "Inversion", "Rejection")
set.seed(seed)
rate <- 0.10
domains <- c("DM", "AE", "LB")
snapshot <- file.path(dirname(dirname(script_dir)), "01_data", "reference_native.rds")
stopifnot(file.exists(snapshot))
native <- readRDS(snapshot)
stopifnot(file.copy(snapshot,file.path(out,"reference_native.rds"),overwrite=TRUE))
native_before <- serialize(native, NULL, version = 2)
reference <- setNames(lapply(domains, function(d) {
  f <- file.path(out, "reference", paste0(tolower(d), ".csv"))
  utils::write.csv(native[[d]], f, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  as.data.frame(CTdataQCrPackage::import_sdtm(f), stringsAsFactors = FALSE)
}), domains)
reference_before <- serialize(reference, NULL, version = 2)
saveRDS(reference, file.path(out, "reference_character.rds"), version = 2)
missing <- function(x) is.na(x) | trimws(x) == ""
number <- function(x) suppressWarnings(as.numeric(x))
finite <- function(x) !is.na(number(x)) & is.finite(number(x))
valid_day <- function(x) {
  date <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  !is.na(x) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) & !is.na(date) &
    !is.na(format(date, "%Y-%m-%d")) & format(date, "%Y-%m-%d") == x
}
target <- vapply(reference, function(x) as.integer(floor(nrow(x) * rate + 0.5)), integer(1))
stage <- "reference_baseline_and_eligibility"
source(file.path(script_dir, "ground_truth_helpers.R"))
baseline <- CTdataQCrPackage::run_qc(reference)
saveRDS(baseline, file.path(out, "baseline_reference_qc.rds"), version = 2)
utils::write.csv(baseline$issues, file.path(out, "original_baseline_findings.csv"), row.names = FALSE, na = "")
clean <- setNames(lapply(domains, function(d) {
  bad <- baseline$issues$row_id[baseline$issues$domain == d & !is.na(baseline$issues$row_id)]
  !(seq_len(nrow(reference[[d]])) %in% bad)
}), domains)
pool <- data.frame(domain = domains, original_records = vapply(reference,nrow,integer(1)),
  baseline_issue_free_records = vapply(clean,sum,integer(1)), selected_record_target = unname(target))
utils::write.csv(pool, file.path(out,"eligibility_pool.csv"), row.names=FALSE)
stopifnot(all(pool$baseline_issue_free_records >= pool$selected_record_target))
anchor <- "01-701-1015"
stopifnot(all(vapply(reference, function(x) anchor %in% x$USUBJID, logical(1))))
selected <- setNames(lapply(reference, function(x) rep(FALSE, nrow(x))), domains)
edit_rows <- list()
case_rows <- list()
expect_rows <- list()
case_number <- 0L
new_case <- function(domain, row, scenario, title, edits, expected) {
  stopifnot(!selected[[domain]][row], clean[[domain]][row])
  case_number <<- case_number + 1L
  id <- sprintf("CASE%05d", case_number)
  selected[[domain]][row] <<- TRUE
  first_edit <- length(edit_rows) + 1L
  for (variable in names(edits)) {
    stopifnot(variable %in% names(reference[[domain]]))
    old <- reference[[domain]][[variable]][row]
    value <- as.character(edits[[variable]])
    stopifnot(length(value) == 1L)
    if (identical(old, value)) next
    edit_rows[[length(edit_rows) + 1L]] <<- list(
      domain = domain, operation = "set_value", row_id = as.integer(row),
      variable = variable, value = value, case_id = id, scenario_id = scenario,
      scenario = title, original_value = old,
      original_subject_id = reference[[domain]]$USUBJID[row])
  }
  stopifnot(length(edit_rows) >= first_edit)
  case_rows[[length(case_rows) + 1L]] <<- data.frame(
    case_id = id, scenario_id = scenario, scenario = title, domain = domain,
    row_id = as.integer(row), stable_record_id = sprintf("%s:%06d", domain, row),
    original_subject_id = reference[[domain]]$USUBJID[row],
    n_cell_edits = length(edit_rows) - first_edit + 1L)
  for (expectation in expected) {
    affected_row <- if (length(expectation) >= 5L) as.integer(expectation[5]) else row
    expect_rows[[length(expect_rows) + 1L]] <<- data.frame(
      case_id = id, scenario_id = scenario, rule_id = expectation[1], domain = domain,
      stable_record_id = sprintf("%s:%06d", domain, affected_row), row_id = as.integer(affected_row),
      original_subject_id = reference[[domain]]$USUBJID[affected_row], variable = expectation[2],
      issue_type = expectation[3], severity = expectation[4], expected_status = "FAIL",
      basis = "Outline rule applied to the designed modification; not derived from QC output")
  }
}
E <- function(rule, variable, type, severity = "ERROR", row = NULL) c(rule, variable, type, severity, row)
pick <- function(d, mask = rep(TRUE, nrow(reference[[d]])), unique_subjects = NULL) {
  mask[is.na(mask)] <- FALSE
  pool <- which(mask & clean[[d]] & !selected[[d]] & reference[[d]]$USUBJID != anchor)
  if (!is.null(unique_subjects)) pool <- pool[!reference[[d]]$USUBJID[pool] %in% unique_subjects]
  stopifnot(length(pool) > 0L)
  pool[sample.int(length(pool), 1L)]
}
# One public example subject has multiple errors in each domain.
dm <- reference$DM
ar <- match(anchor, dm$USUBJID)
stopifnot(clean$DM[ar], valid_day(dm$RFSTDTC[ar]))
new_case("DM", ar, "PATIENT_MULTIPLE_ERRORS", "Several errors in the same patient across DM, AE and LB",
  list(AGE = "200", SEX = "INVALID_SEX", RFSTDTC = "13/40/1973"),
  list(E("DM02", "AGE, AGEU", "RANGE", "WARNING"), E("GEN07", "SEX", "TERMINOLOGY"),
       E("GEN09", "RFSTDTC", "DATE")))
dm_recipes <- c(rep("age_200", 3), "missing_age_unit", "invalid_sex", "race_case",
                "age_text", "wrong_domain", rep("invalid_date", 2),
                rep("chronology", 2), "invalid_end_date", "negative_age", "arm_mapping",
                rep(c("age_200","invalid_sex","invalid_date","chronology","age_text","missing_age_unit"),
                    length.out=target["DM"]-16L))
for (recipe in dm_recipes) {
  mask <- finite(dm$AGE) & dm$AGEU %in% "YEARS"
  if (recipe == "invalid_date") mask <- mask & valid_day(dm$RFSTDTC)
  if (recipe == "invalid_end_date") mask <- mask & valid_day(dm$RFENDTC)
  if (recipe == "chronology") mask <- mask & valid_day(dm$RFSTDTC) & valid_day(dm$RFENDTC) & dm$RFSTDTC <= dm$RFENDTC
  if (recipe == "race_case") mask <- mask & !missing(dm$RACE)
  if (recipe == "arm_mapping") mask <- mask & !missing(dm$ARMCD) & !missing(dm$ARM) &
    (duplicated(paste(dm$STUDYID,dm$ARMCD)) | duplicated(paste(dm$STUDYID,dm$ARMCD),fromLast=TRUE))
  r <- pick("DM", mask)
  a <- switch(recipe,
    age_200 = list(list(AGE = "200"), list(E("DM02", "AGE, AGEU", "RANGE", "WARNING"))),
    missing_age_unit = list(list(AGEU = NA_character_), list(E("DM01", "AGE, AGEU", "MISSING", "WARNING"))),
    invalid_sex = list(list(SEX = "INVALID_SEX"), list(E("GEN07", "SEX", "TERMINOLOGY"))),
    race_case = list(list(RACE = "white"), list(E("GEN07", "RACE", "TERMINOLOGY"))),
    age_text = list(list(AGE = "AGE_TEXT"), list(E("GEN02", "AGE", "STRUCTURE"))),
    wrong_domain = list(list(DOMAIN = "AE"), list(E("GEN03", "DOMAIN", "STRUCTURE"))),
    invalid_date = list(list(RFSTDTC = "13/40/1973"), list(E("GEN09", "RFSTDTC", "DATE"))),
    chronology = list(list(RFSTDTC = "2050-06-15", RFENDTC = "2050-06-14"), list(E("GEN10", "RFSTDTC, RFENDTC", "DATE"))),
    invalid_end_date = list(list(RFENDTC = "1973-13-40"), list(E("GEN09", "RFENDTC", "DATE"))),
    negative_age = list(list(AGE = "-5"), list(E("DM02", "AGE, AGEU", "RANGE", "WARNING"))),
    arm_mapping = {
      group <- which(dm$STUDYID==dm$STUDYID[r] & dm$ARMCD==dm$ARMCD[r] & !missing(dm$ARM))
      list(list(ARM="INJECTED_ARM_DESCRIPTION"),
        lapply(group,function(row) E("DM03","STUDYID, ARMCD, ARM","CONSISTENCY","WARNING",row)))
    })
  new_case("DM", r, paste0("DM_", recipe), gsub("_", " ", recipe), a[[1]], a[[2]])
}
ae <- reference$AE
clean_ae_subject_counts <- table(ae$USUBJID[clean$AE])
full_date_pair <- clean$AE & valid_day(ae$AESTDTC) & valid_day(ae$AEENDTC) & ae$AESTDTC<=ae$AEENDTC
full_date_pair[is.na(full_date_pair)] <- FALSE
full_date_subject_counts <- table(ae$USUBJID[full_date_pair])
event_prefix <- paste(ae$STUDYID,ae$USUBJID,ae$AETERM,ae$AESTDTC,sep="\034")
missing_end_prefixes <- unique(event_prefix[missing(ae$AEENDTC)])
ar <- which(ae$USUBJID == anchor & clean$AE & !missing(ae$AETERM) &
  !missing(ae$AESEV) & valid_day(ae$AESTDTC))[1]
new_case("AE", ar, "PATIENT_MULTIPLE_ERRORS", "Several errors in the same patient across DM, AE and LB",
  list(AETERM = NA_character_, AESEV = "EXTREME", AESTDTC = "13/40/1973"),
  list(E("GEN04", "AETERM", "MISSING"), E("GEN07", "AESEV", "TERMINOLOGY"), E("GEN09", "AESTDTC", "DATE")))
ae_recipes <- c(rep("invalid_date", 9), rep(c("missing_term", "invalid_severity", "invalid_seriousness",
  "missing_coding", "invalid_outcome", "chronology", "orphan_subject", "wrong_study",
  "invalid_sequence", "duplicate_sequence", "resolved_without_end", "seriousness_contradiction",
  "potential_duplicate_event", "exact_duplicate_row"), length.out = target["AE"] - 10L))
for (recipe in ae_recipes) {
  mask <- !missing(ae$AETERM)
  if (recipe == "missing_coding") mask <- mask & !missing(ae$AEDECOD)
  if (recipe %in% c("duplicate_sequence","exact_duplicate_row")) mask <- mask & as.integer(clean_ae_subject_counts[ae$USUBJID]) >= 2L
  if (recipe == "potential_duplicate_event") mask <- mask & full_date_pair & as.integer(full_date_subject_counts[ae$USUBJID]) >= 2L
  if (recipe == "seriousness_contradiction") mask <- mask & ae$AESER %in% "N" & ae$AESHOSP %in% "N" & !missing(ae$AEOUT) & !ae$AEOUT %in% "FATAL"
  if (recipe == "invalid_date") mask <- mask & valid_day(ae$AESTDTC)
  if (recipe == "chronology") mask <- mask & valid_day(ae$AESTDTC) & valid_day(ae$AEENDTC) & ae$AESTDTC <= ae$AEENDTC
  if (recipe == "resolved_without_end") mask <- mask & ae$AEOUT %in% "RECOVERED/RESOLVED" & valid_day(ae$AEENDTC) & !event_prefix %in% missing_end_prefixes
  if (recipe == "invalid_severity") mask <- mask & !missing(ae$AESEV)
  if (recipe == "invalid_outcome") mask <- mask & !missing(ae$AEOUT)
  used_subjects <- ae$USUBJID[selected$AE]
  r <- pick("AE", mask, used_subjects)
  donor <- if(recipe %in% c("duplicate_sequence","exact_duplicate_row","potential_duplicate_event")) {
    donor_mask <- ae$USUBJID==ae$USUBJID[r] & clean$AE & seq_len(nrow(ae))!=r
    if(recipe=="potential_duplicate_event") donor_mask <- donor_mask & full_date_pair
    which(donor_mask)[1]
  } else NA_integer_
  a <- switch(recipe,
    invalid_date = list(list(AESTDTC = "13/40/1973"), list(E("GEN09", "AESTDTC", "DATE"))),
    missing_term = list(list(AETERM = NA_character_), list(E("GEN04", "AETERM", "MISSING"))),
    invalid_severity = list(list(AESEV = "EXTREME"), list(E("GEN07", "AESEV", "TERMINOLOGY"))),
    invalid_seriousness = list(list(AESER = "MAYBE"), list(E("GEN07", "AESER", "TERMINOLOGY"))),
    missing_coding = list(list(AEDECOD = NA_character_), list(E("GEN04", "AEDECOD", "MISSING"), E("AE03", "AETERM, AEDECOD", "MISSING", "WARNING"))),
    invalid_outcome = list(list(AEOUT = "INVALID_OUTCOME"), list(E("GEN07", "AEOUT", "TERMINOLOGY"))),
    chronology = list(list(AESTDTC = "2050-06-15", AEENDTC = "2050-06-14"), list(E("GEN10", "AESTDTC, AEENDTC", "DATE"))),
    orphan_subject = list(list(USUBJID = sprintf("INJECTED-NO-DM-%06d", r)), list(E("CD01", "STUDYID, USUBJID", "CROSS_DOMAIN"))),
    wrong_study = list(list(STUDYID = "INJECTED_WRONG_STUDY"), list(E("CD03", "STUDYID", "CROSS_DOMAIN"))),
    invalid_sequence = list(list(AESEQ = "0"), list(E("GEN08", "AESEQ", "RANGE"))),
    duplicate_sequence = list(list(AESEQ = ae$AESEQ[donor]), list(
      E("GEN06", "STUDYID, USUBJID, AESEQ", "DUPLICATE"),
      E("GEN06", "STUDYID, USUBJID, AESEQ", "DUPLICATE", row = donor))),
    resolved_without_end = list(list(AEOUT = "RECOVERED/RESOLVED", AEENDTC = NA_character_),
      list(E("AE02", "AEOUT, AEENDTC", "MISSING", "WARNING"))),
    seriousness_contradiction = list(list(AESHOSP="Y"),
      list(E("AE01","AESER, AEOUT, AESDTH, AESLIFE, AESHOSP, AESDISAB, AESCONG, AESMIE","CONSISTENCY"))),
    potential_duplicate_event = {
      variables<-c("AETERM","AESTDTC","AEENDTC")
      list(as.list(ae[donor,variables]), list(
        E("AE04","STUDYID, USUBJID, AESEQ, AETERM, AESTDTC, AEENDTC","DUPLICATE","WARNING"),
        E("AE04","STUDYID, USUBJID, AESEQ, AETERM, AESTDTC, AEENDTC","DUPLICATE","WARNING",donor)))
    },
    exact_duplicate_row = list(as.list(ae[donor,]), list(E("GEN05",NA_character_,"DUPLICATE"),
      E("GEN05",NA_character_,"DUPLICATE",row=donor), E("GEN06","STUDYID, USUBJID, AESEQ","DUPLICATE"),
      E("GEN06","STUDYID, USUBJID, AESEQ","DUPLICATE",row=donor))))
  if (recipe == "duplicate_sequence") {
    after <- ae[r, ]; after$AESEQ <- ae$AESEQ[donor]
    stopifnot(!identical(unname(as.list(after)), unname(as.list(ae[donor, ]))))
  }
  new_case("AE", r, paste0("AE_", recipe), gsub("_", " ", recipe), a[[1]], a[[2]])
}
lb <- reference$LB
ar <- which(lb$USUBJID == anchor & clean$LB & lb$LBTESTCD == "GLUC" & finite(lb$LBSTRESN) & !missing(lb$LBSTRESU))[1]
new_case("LB", ar, "PATIENT_MULTIPLE_ERRORS", "Several errors in the same patient across DM, AE and LB",
  list(LBSTRESC = "100", LBSTRESN = "150", LBSTNRLO = "200", LBSTNRHI = "100",
       LBSTRESU = NA_character_, LBDTC = "13/40/1973"),
  list(E("LB04", "LBSTRESC, LBSTRESN", "CONSISTENCY"), E("LB05", "LBSTNRLO, LBSTNRHI", "CONSISTENCY"),
       E("LB07", "LBTESTCD, LBSTRESN, LBSTRESU", "MISSING", "WARNING"), E("GEN09", "LBDTC", "DATE")))
numeric_result <- finite(lb$LBSTRESC) & finite(lb$LBSTRESN)
consistent <- numeric_result & abs(number(lb$LBSTRESC) - number(lb$LBSTRESN)) <=
  1e-8 * pmax(1, abs(number(lb$LBSTRESC)), abs(number(lb$LBSTRESN)), na.rm = TRUE)
limits <- finite(lb$LBSTNRLO) & finite(lb$LBSTNRHI) & number(lb$LBSTNRLO) <= number(lb$LBSTNRHI)
indicator <- ifelse(number(lb$LBSTRESN) < number(lb$LBSTNRLO), "LOW",
                    ifelse(number(lb$LBSTRESN) > number(lb$LBSTNRHI), "HIGH", "NORMAL"))
lb_recipe_names <- c("invalid_date", "missing_test_code", "missing_test_name", "test_code_case",
 "invalid_sequence", "nonnumeric_result", "standard_mismatch", "range_reversed", "indicator_mismatch",
 "missing_unit", "unit_format", "orphan_subject", "wrong_study", "mapping_mismatch", "missing_results", "visit_text")
lb_recipes <- rep(lb_recipe_names, length.out = target["LB"] - 1L)
for (recipe in lb_recipes) {
  mask <- switch(recipe,
    invalid_date = valid_day(substr(lb$LBDTC, 1, 10)),
    unit_format = !missing(lb$LBSTRESU),
    visit_text = finite(lb$VISITNUM),
    missing_test_code = !missing(lb$LBTESTCD), missing_test_name = !missing(lb$LBTEST),
    test_code_case = lb$LBTESTCD == "GLUC", nonnumeric_result = numeric_result,
    standard_mismatch = consistent, range_reversed = limits,
    indicator_mismatch = consistent & limits & lb$LBNRIND %in% c("LOW", "NORMAL", "HIGH") & lb$LBNRIND == indicator,
    missing_unit = lb$LBTESTCD == "GLUC" & finite(lb$LBSTRESN) & !missing(lb$LBSTRESU),
    mapping_mismatch = (lb$LBTESTCD == "GLUC" & lb$LBTEST == "Glucose") | (lb$LBTESTCD == "ALB" & lb$LBTEST == "Albumin"),
    missing_results = !missing(lb$LBORRES) & !missing(lb$LBSTRESC) & finite(lb$LBSTRESN),
    rep(TRUE, nrow(lb)))
  r <- pick("LB", mask)
  a <- switch(recipe,
    invalid_date = list(list(LBDTC = "13/40/1973"), list(E("GEN09", "LBDTC", "DATE"))),
    missing_test_code = list(list(LBTESTCD = NA_character_), list(E("GEN04", "LBTESTCD", "MISSING"))),
    missing_test_name = list(list(LBTEST = NA_character_), list(E("GEN04", "LBTEST", "MISSING"))),
    test_code_case = list(list(LBTESTCD = "gluc"), list(E("GEN07", "LBTESTCD", "TERMINOLOGY"))),
    invalid_sequence = list(list(LBSEQ = "0"), list(E("GEN08", "LBSEQ", "RANGE"))),
    nonnumeric_result = list(list(LBSTRESN = "NOT_NUMERIC"), list(E("GEN02", "LBSTRESN", "STRUCTURE"))),
    standard_mismatch = list(list(LBSTRESN = as.character(number(lb$LBSTRESC[r]) + max(100, abs(number(lb$LBSTRESC[r]))))),
      list(E("LB04", "LBSTRESC, LBSTRESN", "CONSISTENCY"))),
    range_reversed = list(list(LBSTNRLO = as.character(number(lb$LBSTNRHI[r]) + 1), LBSTNRHI = lb$LBSTNRLO[r]),
      list(E("LB05", "LBSTNRLO, LBSTNRHI", "CONSISTENCY"))),
    indicator_mismatch = list(list(LBNRIND = if (indicator[r] == "HIGH") "LOW" else "HIGH"),
      list(E("LB06", "LBSTRESN, LBSTNRLO, LBSTNRHI, LBNRIND", "CONSISTENCY", "WARNING"))),
    missing_unit = list(list(LBSTRESU = NA_character_), list(E("LB07", "LBTESTCD, LBSTRESN, LBSTRESU", "MISSING", "WARNING"))),
    unit_format = list(list(LBSTRESU = "mg /dL"), list(E("GEN07", "LBSTRESU", "TERMINOLOGY"))),
    orphan_subject = list(list(USUBJID = sprintf("INJECTED-NO-DM-%06d", r)), list(E("CD02", "STUDYID, USUBJID", "CROSS_DOMAIN"))),
    wrong_study = list(list(STUDYID = "INJECTED_WRONG_STUDY"), list(E("CD03", "STUDYID", "CROSS_DOMAIN"))),
    mapping_mismatch = list(list(LBTEST = if (lb$LBTESTCD[r] == "GLUC") "Albumin" else "Glucose"),
      list(E("LB01", "LBTESTCD, LBTEST", "CONSISTENCY"))),
    missing_results = list(list(LBORRES = NA_character_, LBSTRESC = NA_character_, LBSTRESN = NA_character_),
      list(E("LB03", "LBSTAT, LBDRVFL, LBORRES, LBSTRESC, LBSTRESN", "MISSING", "WARNING"))),
    visit_text = list(list(VISITNUM = "VISIT_TEXT"), list(E("GEN02", "VISITNUM", "STRUCTURE"))))
  new_case("LB", r, paste0("LB_", recipe), gsub("_", " ", recipe), a[[1]], a[[2]])
}
stopifnot(identical(vapply(selected, sum, integer(1)), target))
edits <- do.call(rbind, lapply(edit_rows, function(x) as.data.frame(x, stringsAsFactors = FALSE)))
cases <- do.call(rbind, case_rows)
expectations <- do.call(rbind, expect_rows)
stage <- "apply_injection_plan"
injected <- CTdataQCrPackage::inject_errors(reference, edits)
changed <- injected$datasets
stage <- "independent_truth_and_zero_overlap_gate"
truth <- complete_injected_truth(reference, changed, expectations)
preconditions <- reference_prerequisite_audit(reference, truth, baseline)
stopifnot(length(intersect(finding_keys(truth), finding_keys(baseline$issues))) == 0L,
  all(preconditions$record_prerequisites_and_original_condition_pass),
  all(preconditions$original_row_issue_count == 0L),
  !any(preconditions$original_matching_finding))
saveRDS(changed, file.path(out, "corrupted_character.rds"), version = 2)
log <- data.frame(
  change_id = injected$injection_log$error_id, case_id = edits$case_id, scenario_id = edits$scenario_id,
  domain = edits$domain, original_subject_id = edits$original_subject_id,
  row_id = as.integer(edits$row_id), stable_record_id = injected$injection_log$stable_record_id,
  variable = edits$variable, original_value = edits$original_value,
  injected_value = edits$value, original_is_missing = is.na(edits$original_value),
  injected_is_missing = is.na(edits$value), stringsAsFactors = FALSE)
display <- function(x) ifelse(is.na(x), "<MISSING>", paste0('"', x, '"'))
log$description <- sprintf('For patient %s, %s row %d, I changed %s from %s to %s.',
  log$original_subject_id, log$domain, log$row_id, log$variable,
  display(log$original_value), display(log$injected_value))
log$description[log$variable == "AGE" & log$injected_value %in% "200"] <- sprintf(
  'For patient %s, DM row %d, I changed AGE from %s to 200 years old. AGEU remains YEARS.',
  log$original_subject_id[log$variable == "AGE" & log$injected_value %in% "200"],
  log$row_id[log$variable == "AGE" & log$injected_value %in% "200"],
  display(log$original_value[log$variable == "AGE" & log$injected_value %in% "200"]))
log$reason <- edits$scenario
write_csv <- function(x, name) utils::write.csv(x, file.path(out, name), row.names = FALSE, na = "", fileEncoding = "UTF-8")
write_csv(edits[, c("domain", "operation", "row_id", "variable", "value", "case_id", "scenario_id")], "injection_plan.csv")
write_csv(log, "change_log.csv")
write_csv(cases, "selected_records.csv")
write_csv(expectations, "expected_target_findings.csv")
write_csv(truth, "ground_truth_injected.csv")
write_csv(preconditions, "reference_prerequisite_audit.csv")
write_csv(data.frame(check = c("all_selected_original_rows_issue_free", "all_expected_locations_originally_issue_free",
  "all_target_prerequisites_and_original_conditions_pass", "expected_and_baseline_finding_key_overlap"),
  result = c("TRUE", "TRUE", "TRUE", "0")), "nonoverlap_checks.csv")
write_csv(injected$row_mapping, "row_mapping.csv")
summary <- do.call(rbind, lapply(domains, function(d) {
  data.frame(domain = d, original_records = nrow(reference[[d]]), target_rate = rate,
    modified_records = sum(selected[[d]]), actual_rate = sum(selected[[d]]) / nrow(reference[[d]]),
    cell_edits = sum(log$domain == d),
    modified_patients = length(unique(cases$original_subject_id[cases$domain == d])))
}))
write_csv(summary, "injection_summary.csv")
scenario_summary <- do.call(rbind, lapply(unique(cases$scenario_id), function(s) {
  x <- cases[cases$scenario_id == s, ]
  data.frame(scenario_id = s, domain = paste(unique(x$domain), collapse = ", "),
    modified_records = nrow(x), distinct_patients = length(unique(x$original_subject_id)),
    cell_edits = sum(x$n_cell_edits))
}))
write_csv(scenario_summary, "scenario_summary.csv")
stage <- "full_data_difference_and_csv_roundtrip_checks"
# Independently reconcile the entire source-versus-corrupted cell difference.
verification <- list()
for (d in domains) {
  old <- reference[[d]]; new <- changed[[d]]
  stopifnot(identical(names(old), names(new)), identical(dim(old), dim(new)))
  found <- list()
  for (v in names(old)) {
    same <- (is.na(old[[v]]) & is.na(new[[v]])) |
      (!is.na(old[[v]]) & !is.na(new[[v]]) & old[[v]] == new[[v]])
    rows <- which(!same)
    if (length(rows)) found[[v]] <- paste(d, rows, v, sep = ":")
  }
  keys <- unlist(found, use.names = FALSE)
  expected_keys <- with(log[log$domain == d, ], paste(domain, row_id, variable, sep = ":"))
  stopifnot(!anyDuplicated(expected_keys), identical(sort(keys), sort(expected_keys)))
  stopifnot(identical(sort(unique(log$row_id[log$domain == d])), which(selected[[d]])))
  for (i in which(log$domain == d)) {
    stopifnot(identical(old[[log$variable[i]]][log$row_id[i]], log$original_value[i]),
              identical(new[[log$variable[i]]][log$row_id[i]], log$injected_value[i]))
  }
  f <- file.path(out, "corrupted", paste0(tolower(d), ".csv"))
  utils::write.csv(new, f, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  reread <- as.data.frame(CTdataQCrPackage::import_sdtm(f), stringsAsFactors = FALSE)
  stopifnot(identical(new, reread))
  verification[[d]] <- data.frame(domain = d, changed_cells = length(keys),
    changed_rows = length(unique(log$row_id[log$domain == d])),
    all_differences_logged = TRUE, csv_roundtrip_preserved = TRUE,
    row_count_unchanged = TRUE, columns_unchanged = TRUE)
}
stopifnot(identical(native_before, serialize(native, NULL, version = 2)),
          identical(reference_before, serialize(reference, NULL, version = 2)))
verification <- do.call(rbind, verification)
write_csv(verification, "verification.csv")
saveRDS(list(reference = reference, injection = injected, changes = log,
             cases = cases, expected_target_findings = expectations, ground_truth = truth, baseline = baseline, prerequisite_audit = preconditions, summary = summary),
        file.path(out, "injection_bundle.rds"), version = 2)
jsonlite::write_json(list(summary = summary, changes = log, cases = cases,
  scenarios = scenario_summary, expected = expectations, verification = verification,
  anchor_patient = anchor, seed = seed, nonoverlap = TRUE, baseline_issues = nrow(baseline$issues)), file.path(out, "audit_data.json"),
  dataframe = "rows", auto_unbox = TRUE, na = "null", pretty = FALSE, digits = NA)
capture.output(sessionInfo(), file = file.path(out, "sessionInfo.txt"))
text <- c(
  "10% NONOVERLAPPING MAIN ERROR INJECTION CHANGE RECORD (V3)", "",
  "Source: pharmaversesdtm 1.6.0, public CDISCPILOT01 example DM, AE and LB data.",
  "The package DESCRIPTION records Apache License (>= 2.0). Subject IDs identify public example records.",
  sprintf("Seed: %d. Selection is stratified by predefined error scenario, with random eligible rows.", seed),
  "Rate = distinct deliberately edited original rows / original rows, separately by domain.",
  "Targets use nearest whole rows (half rounded upward). Multiple cell edits on one row count once.",
  "This is a scenario-balanced injection experiment, not a model of natural error prevalence.",
  "All source columns and row positions are retained. No rows or columns were added, deleted or reordered.",
  "The native RDS preserves the original source types and attributes. Reference CSVs use the agreed character-based import.",
  "Empty CSV fields become missing values during reference import. No trimming or other cleanup is performed.",
  "The 10% describes deliberate new modifications, not total pre-existing errors, affected patients, cells or findings.",
  "Original baseline flags are used for eligibility filtering; all edited rows and expected affected rows are initially issue-free.",
  "Every target has independently checked original applicability and passing conditions. Ground-truth finding keys have zero overlap with baseline flags.",
  "Performance results are in the accompanying validation_10pct_v3_nonoverlap directory.",
  "ground_truth_injected.csv completes the scenario targets with independent required-missing and duplicate checks before corrupted-data QC is run.",
  "Duplicating an AE key also targets its unedited donor row. That extra affected row is not an additional deliberately edited row.",
  "LBSTAT, LBDRVFL and LBREASND are absent from the source LB data. They were not added for this run.",
  "The main 10% row-level injection targets 25 rules. Source-derived GEN01 and LB02 scenarios are evaluated separately to complete 27-rule injection coverage.",
  "The deliberately invalid dates include 13/40/1973 (invalid format and impossible components) and 1973-13-40 (impossible ISO date).", "",
  "COUNTS", capture.output(print(summary, row.names = FALSE)), "",
  sprintf("PATIENT WITH MULTIPLE ERRORS: %s", anchor),
  log$description[log$scenario_id == "PATIENT_MULTIPLE_ERRORS"], "",
  "SAME ERROR ACROSS MULTIPLE PATIENTS",
  "DM AGE=200 occurs across multiple patients; see scenario_summary.csv and the exact records below.",
  "AE invalid start date occurs in nine other patients, in addition to the anchor patient.",
  "LB scenario_summary.csv records distinct patient counts for each repeated error type.", "",
  "EVERY DELIBERATE CELL CHANGE, GROUPED BY CASE")
for (case in cases$case_id) {
  rows <- which(log$case_id == case)
  text <- c(text, "", sprintf("%s | %s", case, log$scenario_id[rows[1]]),
            paste0(log$change_id[rows], ": ", log$description[rows]))
}
writeLines(text, file.path(out, "EXACT_CHANGES.txt"), useBytes = TRUE)
files <- c("reference_native.rds", "reference_character.rds", "corrupted_character.rds",
           file.path("reference", paste0(tolower(domains), ".csv")),
           file.path("corrupted", paste0(tolower(domains), ".csv")),
           "change_log.csv", "selected_records.csv", "injection_plan.csv", "expected_target_findings.csv",
           "row_mapping.csv", "injection_summary.csv", "scenario_summary.csv", "verification.csv",
           "ground_truth_injected.csv", "reference_prerequisite_audit.csv", "nonoverlap_checks.csv", "eligibility_pool.csv", "original_baseline_findings.csv")
write_csv(data.frame(file = files, md5 = unname(tools::md5sum(file.path(out, files)))), "file_checksums.csv")
print(summary, row.names = FALSE)
cat("Cell changes:", nrow(log), "\nAnchor patient:", anchor, "\nAll change-log and CSV roundtrip checks passed.\n")

}, error = function(e) {
  report <- c(paste("Stopped at stage:", stage), paste("Error:", conditionMessage(e)),
    paste("Call:", paste(deparse(conditionCall(e)), collapse = " ")))
  writeLines(report, file.path(out, "ERROR.txt"))
  cat(paste(report, collapse = "\n"), "\n", file = stderr())
})
