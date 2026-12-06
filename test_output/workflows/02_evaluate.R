#!/usr/bin/env Rscript
# V2: score newly introduced violations only after enforcing nonoverlap.
args <- commandArgs(trailingOnly=TRUE)
if(length(args)<2L)stop("Provide the two runtime paths; prefer RUN_ALL.R.",call.=FALSE)
this <- sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
out <- if(length(args)) args[1] else dirname(normalizePath(this))
input <- if(length(args)>1L) args[2] else file.path(dirname(out),"injection_10pct_v3_nonoverlap")
stage <- "load_frozen_truth_and_inputs"
withCallingHandlers({
  library(CTdataQCrPackage)
  source(file.path(input,"ground_truth_helpers.R"))
  bundle <- readRDS(file.path(input,"injection_bundle.rds"))
  reference <- bundle$reference
  changed <- bundle$injection$datasets
  log <- bundle$changes
  truth <- bundle$ground_truth
  qc <- readRDS(file.path(out,"qc_corrupted.rds"))
  ref_qc <- readRDS(file.path(out,"qc_reference.rds"))
  baseline <- bundle$baseline
  mapping <- bundle$injection$row_mapping
  write_csv <- function(x,name) write.csv(x,file.path(out,name),row.names=FALSE,na="",fileEncoding="UTF-8")
  stage <- "independent_truth_and_nonoverlap_gates"
  repeated_truth <- complete_injected_truth(reference,changed,bundle$expected_target_findings)
  stopifnot(identical(truth,repeated_truth),identical(baseline$issues,ref_qc$issues))
  key <- finding_keys
  truth_keys <- key(truth); old_keys <- key(ref_qc$issues); all_keys <- key(qc$issues)
  stopifnot(!anyDuplicated(truth_keys),!anyDuplicated(old_keys),!anyDuplicated(all_keys),
    length(intersect(truth_keys,old_keys))==0L)
  preconditions <- bundle$prerequisite_audit
  stopifnot(all(preconditions$record_prerequisites_and_original_condition_pass),
    all(preconditions$original_row_issue_count==0L),!any(preconditions$original_matching_finding))
  cases <- bundle$cases
  old_rows <- paste(ref_qc$issues$domain,ref_qc$issues$row_id,sep=":")
  stopifnot(!any(paste(cases$domain,cases$row_id,sep=":")%in%old_rows))
  # Baseline findings must remain unchanged, not merely share the same keys.
  old_positions <- match(old_keys,all_keys)
  stopifnot(!anyNA(old_positions))
  payload <- setdiff(names(qc$issues),"issue_id")
  old_payload <- ref_qc$issues[payload]
  retained_payload <- qc$issues[old_positions,payload,drop=FALSE]
  rownames(old_payload)<-NULL;rownames(retained_payload)<-NULL
  stopifnot(identical(old_payload,retained_payload))
  write_csv(truth,"Ground_Truth_Injected_Findings.csv")
  additions <- truth[!truth_keys%in%key(bundle$expected_target_findings),,drop=FALSE]
  write_csv(additions,"Ground_Truth_Additional_Interactions.csv")
  write_csv(preconditions,"Reference_Prerequisite_Audit.csv")
  cat("Frozen independent expectations:",nrow(truth),"; baseline overlap: 0.\n")
  stage <- "validate_evaluator_with_disjoint_handworked_examples"
  expected <- data.frame(rule_id=c("GEN09","GEN07","DM02"),domain="DM",
    variable=c("RFSTDTC","SEX","AGE, AGEU"),row_id=c(1L,2L,3L))
  pred <- rbind(expected[1:2,],data.frame(rule_id="GEN04",domain="DM",variable="SEX",row_id=4L))
  prior <- data.frame(rule_id="GEN07",domain="DM",variable="RACE",row_id=10L)
  scored <- evaluate_qc(rbind(pred,prior),expected,baseline=prior)
  stopifnot(scored$overall$n_true_positive==2L,scored$overall$n_false_positive==1L,
    scored$overall$n_false_negative==1L,nrow(scored$baseline_detections)==1L,
    abs(scored$overall$precision-2/3)<1e-12,abs(scored$overall$recall-2/3)<1e-12,
    abs(scored$overall$f1-2/3)<1e-12)
  duplicates <- evaluate_qc(rbind(expected[1,],expected[1,]),expected[1,])
  stopifnot(duplicates$overall$n_true_positive==1L,duplicates$overall$n_false_positive==1L)
  reordered<-expected[3,];reordered$variable<-"AGEU, AGE"
  stopifnot(evaluate_qc(reordered,expected[3,])$overall$n_true_positive==1L)
  empty<-evaluate_qc(expected[0,],expected[0,])
  stopifnot(all(is.na(empty$overall[c("precision","recall","f1")])))
  writeLines("PASS: independent TP/FP/FN example with disjoint baseline; duplicate one-to-one matching; variable order; undefined metrics.",
    file.path(out,"Evaluator_Tests.txt"))
  stage <- "evaluate_new_injected_violations"
  evaluation <- evaluate_qc(qc,truth,row_mapping=mapping,baseline=ref_qc$issues)
  stopifnot(nrow(evaluation$baseline_detections)==nrow(ref_qc$issues),
    length(intersect(key(evaluation$baseline_detections),truth_keys))==0L)
  # Independently verify matching, counts and metrics, without the package helpers.
  candidate_positions <- which(!all_keys%in%old_keys)
  independent_matches <- match(all_keys[candidate_positions],truth_keys)
  tp <- sum(!is.na(independent_matches));fp<-sum(is.na(independent_matches))
  fn <- nrow(truth)-length(unique(independent_matches[!is.na(independent_matches)]))
  stopifnot(evaluation$overall$n_true_positive==tp,evaluation$overall$n_false_positive==fp,
    evaluation$overall$n_false_negative==fn)
  ratio<-function(a,b)if(b==0)NA_real_ else a/b
  stopifnot(isTRUE(all.equal(evaluation$overall$precision,ratio(tp,tp+fp))),
    isTRUE(all.equal(evaluation$overall$recall,ratio(tp,tp+fn))),
    isTRUE(all.equal(evaluation$overall$f1,ratio(2*tp,2*tp+fp+fn))))
  for(component in c("overall","by_domain","by_rule","matched","false_positives","false_negatives","baseline_detections"))
    write_csv(evaluation[[component]],paste0("Evaluation_",component,".csv"))
  by_type <- do.call(rbind,lapply(unique(truth$issue_type),function(type){
    scored <- evaluate_qc(qc$issues[qc$issues$issue_type==type,],truth[truth$issue_type==type,],
      row_mapping=mapping,baseline=ref_qc$issues[ref_qc$issues$issue_type==type,])
    data.frame(issue_type=type,scored$overall)
  }))
  write_csv(by_type,"Evaluation_By_Error_Type.csv")
  positions<-match(truth_keys,all_keys)
  detection<-truth
  detection$detected<-!is.na(positions)
  detection$actual_issue_id<-qc$issues$issue_id[positions]
  detection$actual_severity<-qc$issues$severity[positions]
  detection$actual_issue_type<-qc$issues$issue_type[positions]
  detected_positions<-which(!is.na(positions))
  stopifnot(all(detection$actual_severity[detected_positions]==truth$severity[detected_positions]),
    all(detection$actual_issue_type[detected_positions]==truth$issue_type[detected_positions]))
  write_csv(detection,"Expected_Findings_And_Detection.csv")
  classified<-qc$issues
  classified$evaluation_class<-ifelse(all_keys%in%old_keys,"PRE_EXISTING_UNCHANGED",
    ifelse(all_keys%in%truth_keys,"INJECTED_EXPECTED_MATCH","NEW_UNMATCHED_FOR_REVIEW"))
  write_csv(classified,"Classified_QC_Findings.csv")
  summary<-do.call(rbind,lapply(c("DM","AE","LB"),function(d){
    data.frame(domain=d,reference_flags=sum(ref_qc$issues$domain==d),
      corrupted_flags=sum(qc$issues$domain==d),new_flags=sum(classified$domain==d&classified$evaluation_class!="PRE_EXISTING_UNCHANGED"),
      expected_injected_findings=sum(truth$domain==d))
  }))
  write_csv(summary,"Baseline_And_New_Findings_Summary.csv")
  checks<-data.frame(check=c("selected_original_rows_with_any_baseline_finding",
    "expected_finding_keys_overlapping_baseline","expected_original_prerequisites_failed",
    "expected_original_rows_with_baseline_findings","baseline_findings_not_retained",
    "retained_baseline_payload_changes","injected_targets_excluded_by_baseline"),
    observed=c(0L,0L,0L,0L,0L,0L,0L),expected=0L,status="PASS")
  write_csv(checks,"Nonoverlap_Validation.csv")
  stage <- "link_all_edits_to_actual_findings"
  variables<-lapply(qc$issues$variable,function(v)if(is.na(v))character()else trimws(strsplit(v,",",fixed=TRUE)[[1]]))
  issue_rows<-split(seq_len(nrow(qc$issues)),paste(qc$issues$domain,qc$issues$row_id,sep=":"))
  log$n_linked_findings<-integer(nrow(log));log$linked_rules<-character(nrow(log))
  for(i in seq_len(nrow(log))){
    choices<-issue_rows[[paste(log$domain[i],log$row_id[i],sep=":")]]
    matches<-choices[vapply(variables[choices],function(v)log$variable[i]%in%v,logical(1))]
    log$n_linked_findings[i]<-length(matches)
    log$linked_rules[i]<-paste(unique(qc$issues$rule_id[matches]),collapse=", ")
  }
  log$linked_to_finding<-log$n_linked_findings>0L
  write_csv(log,"Every_Edit_And_QC_Detection.csv")
  coverage<-do.call(rbind,lapply(c("DM","AE","LB"),function(d){
    x<-log[log$domain==d,]
    data.frame(domain=d,changed_cells=nrow(x),cells_linked_to_findings=sum(x$linked_to_finding),
      edit_linkage_rate=mean(x$linked_to_finding),changed_rows=length(unique(x$row_id)),
      changed_rows_with_findings=length(unique(x$row_id[x$linked_to_finding])),
      original_value_restoration_implemented=FALSE)
  }))
  write_csv(coverage,"Manual_Edit_Detection_Coverage.csv")
  saveRDS(list(evaluation=evaluation,truth=truth,nonoverlap_checks=checks,classified_issues=classified,
    edit_coverage=coverage),file.path(out,"evaluation_results.rds"),version=2)
  groups<-aggregate(list(n_issues=rep(1L,nrow(ref_qc$issues))),
    ref_qc$issues[c("domain","rule_id","variable","severity")],sum)
  write_csv(groups,"Reference_Flags_By_Rule.csv")
  write_csv(data.frame(dataset=c("reference","corrupted"),
    runtime_seconds=c(ref_qc$metadata$runtime_seconds,qc$metadata$runtime_seconds),
    n_issues=c(nrow(ref_qc$issues),nrow(qc$issues))),"Execution_Runtime.csv")
  writeLines(c("PASS: zero overlap between every expected injected finding and original baseline flags.",
    "All selected and indirectly affected original records were issue-free; target applicability and passing conditions were checked independently.",
    "All original baseline findings remain unchanged; only those retained findings are excluded from the new-injection experiment.",
    "Main metrics concern the fixed, nonoverlapping 10% main injection scenario, not global SDTM validation or all real-world errors.",
    "Reference flags are not claimed to be confirmed true errors or independently adjudicated false positives.",
    "Multi-variable finding linkage does not identify a correction or restore original values.",
    "The package's behavior for overlapping baseline findings was not modified by this experiment."),
    file.path(out,"02_evaluation_status.txt"))
  print(evaluation$overall);print(coverage);print(summary)
},error=function(e){
  report<-c(paste("Stopped at stage:",stage),paste("Error:",conditionMessage(e)),
    paste("Call:",paste(deparse(conditionCall(e)),collapse=" ")))
  writeLines(report,file.path(out,"ERROR.txt"));cat(paste(report,collapse="\n"),"\n",file=stderr())
})
