#!/usr/bin/env Rscript
# Full source-derived scenarios for GEN01, LB02, and a valid-value negative control.
# These are explicitly outside the main 10% row-rate denominator.
args<-commandArgs(trailingOnly=TRUE)
if(length(args)<2L)stop("Provide the two runtime paths; prefer RUN_ALL.R.",call.=FALSE)
this<-sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
out<-if(length(args))args[1]else dirname(normalizePath(this))
input<-if(length(args)>1L)args[2]else file.path(dirname(out),"injection_10pct_v3_nonoverlap")
stage<-"load_supplementary_reference"
withCallingHandlers({
  library(CTdataQCrPackage)
  source(file.path(input,"ground_truth_helpers.R"))
  original<-readRDS(file.path(input,"reference_character.rds"))
  original_bytes<-serialize(original,NULL,version=2)
  original_qc<-readRDS(file.path(out,"qc_reference.rds"))
  root<-file.path(out,"supplementary_scenarios")
  dir.create(root,recursive=TRUE,showWarnings=FALSE)
  evaluations<-list();truths<-list();verification<-list()
  empty_truth<-data.frame(rule_id=character(),domain=character(),variable=character(),row_id=integer(),
    issue_type=character(),severity=character(),stable_record_id=character())
  run_scenario<-function(id,before,edits,truth,preparation,required_rule,required_variable){
    stage<<-paste(id,"control_baseline")
    folder<-file.path(root,id);dir.create(folder,showWarnings=FALSE)
    for(sub in c("reference","corrupted"))dir.create(file.path(folder,sub),showWarnings=FALSE)
    write_csv<-function(x,name)write.csv(x,file.path(folder,name),row.names=FALSE,na="",fileEncoding="UTF-8")
    before_bytes<-serialize(before,NULL,version=2)
    baseline<-run_qc(before)
    stopifnot(identical(before_bytes,serialize(before,NULL,version=2)))
    oldkey<-finding_keys(baseline$issues);sourcekey<-finding_keys(original_qc$issues)
    stopifnot(identical(oldkey,sourcekey))
    # Preparation is not allowed to introduce or remove any old findings.
    payload<-setdiff(names(baseline$issues),"issue_id")
    a<-baseline$issues[payload];b<-original_qc$issues[payload];rownames(a)<-NULL;rownames(b)<-NULL
    stopifnot(identical(a,b))
    instance<-baseline$checks[baseline$checks$rule_id==required_rule&
      baseline$checks$variable==required_variable,,drop=FALSE]
    stopifnot(nrow(instance)==1L,instance$status=="PASS")
    write_csv(truth,"Ground_Truth.csv")
    write_csv(preparation,"Control_Preparation_Log.csv")
    write_csv(edits,"Injection_Plan.csv")
    stage<<-paste(id,"inject_and_run_QC")
    injected<-inject_errors(before,edits,ground_truth=truth)
    after<-injected$datasets;after_bytes<-serialize(after,NULL,version=2)
    actual<-run_qc(after)
    stopifnot(identical(after_bytes,serialize(after,NULL,version=2)),
      identical(before_bytes,serialize(before,NULL,version=2)))
    expectedkey<-finding_keys(truth);actualkey<-finding_keys(actual$issues)
    stopifnot(length(intersect(oldkey,expectedkey))==0L)
    positions<-match(oldkey,actualkey);stopifnot(!anyNA(positions))
    retained<-actual$issues[positions,payload,drop=FALSE];rownames(retained)<-NULL
    stopifnot(identical(retained,a))
    result<-evaluate_qc(actual,truth,row_mapping=injected$row_mapping,baseline=baseline$issues)
    stopifnot(result$overall$n_true_positive==nrow(truth),result$overall$n_false_positive==0L,
      result$overall$n_false_negative==0L,nrow(result$baseline_detections)==nrow(baseline$issues))
    matched<-match(expectedkey,actualkey)
    if(nrow(truth))stopifnot(all(actual$issues$severity[matched]==truth$severity),
      all(actual$issues$issue_type[matched]==truth$issue_type))
    for(domain in names(before)){
      ref_file<-file.path(folder,"reference",paste0(tolower(domain),".csv"))
      bad_file<-file.path(folder,"corrupted",paste0(tolower(domain),".csv"))
      write.csv(before[[domain]],ref_file,row.names=FALSE,na="",fileEncoding="UTF-8")
      write.csv(after[[domain]],bad_file,row.names=FALSE,na="",fileEncoding="UTF-8")
      imported_ref<-as.data.frame(import_sdtm(ref_file));imported_bad<-as.data.frame(import_sdtm(bad_file))
      stopifnot(identical(dim(imported_ref),dim(before[[domain]])),
        identical(dim(imported_bad),dim(after[[domain]])),
        identical(as.list(imported_ref),as.list(before[[domain]])),
        identical(as.list(imported_bad),as.list(after[[domain]])))
    }
    generate_qc_report(actual,"csv",file.path(folder,"QC_Detailed_Issues.csv"))
    generate_qc_report(actual,"xlsx",file.path(folder,"QC_Report.xlsx"))
    write_csv(baseline$issues,"Baseline_Findings.csv")
    for(group in c("overall","domain","rule_id","issue_type","severity","check_status"))
      write_csv(summarize_qc(actual,group),paste0("QC_Summary_",group,".csv"))
    for(component in c("overall","by_rule","by_domain","false_positives","false_negatives","matched"))
      write_csv(result[[component]],paste0("Evaluation_",component,".csv"))
    saveRDS(list(reference=before,injection=injected,qc=actual,baseline=baseline,evaluation=result),
      file.path(folder,"Scenario_Bundle.rds"),version=2)
    change_log<-injected$injection_log
    saveRDS(change_log,file.path(folder,"Exact_Injection_Log.rds"),version=2)
    display<-function(x)if(length(x)==1L)ifelse(is.na(x),"<MISSING>",as.character(x))else paste0("Column with ",length(x)," preserved reference values")
    readable<-data.frame(change_id=change_log$error_id,domain=change_log$domain,
      operation=change_log$operation,row_id=change_log$reference_row_id,variable=change_log$variable,
      original_value=vapply(change_log$previous_value,display,character(1)),
      injected_value=vapply(change_log$new_value,function(x)if(is.null(x))"<COLUMN REMOVED>"else display(x),character(1)))
    readable$description<-ifelse(readable$operation=="drop_column",
      paste("I removed the",readable$variable,"column from",readable$domain,"for this supplementary column-level scenario."),
      paste("For",readable$domain,"original row",readable$row_id,"I changed",readable$variable,"from",readable$original_value,"to",readable$injected_value))
    write_csv(readable,"EXACT_CHANGES.csv")
    writeLines(c(id,"",readable$description,"",paste("Expected new findings:",nrow(truth)),
      paste("TP:",result$overall$n_true_positive,"FP:",result$overall$n_false_positive,"FN:",result$overall$n_false_negative),
      "This source-derived scenario is separate from the main 10% row injection.",
      "Baseline preparation is recorded separately and never alters the frozen source data."),file.path(folder,"README.txt"))
    stage<<-paste(id,"repeat_QC")
    repeated<-run_qc(after)
    stopifnot(identical(actual$issues,repeated$issues),identical(actual$checks,repeated$checks),
      identical(actual$summary,repeated$summary))
    evalrow<-data.frame(scenario_id=id,reporting_unit=if(id=="GEN01_DROP_REQUIRED_COLUMN")"column"else"record",
      expected_findings=nrow(truth),result$overall,baseline_overlap=0L,baseline_findings=nrow(baseline$issues))
    evaluations[[id]]<<-evalrow
    truth$scenario_id<-rep(id,nrow(truth));truths[[id]]<<-truth
    verification[[id]]<<-data.frame(scenario_id=id,control_target_check="PASS",expected_baseline_overlap=0L,
      original_flags_unchanged=TRUE,input_values_preserved=TRUE,csv_roundtrip=TRUE,repeat_identical=TRUE,status="PASS")
    cat("PASS:",id,"TP",result$overall$n_true_positive,"FP",result$overall$n_false_positive,"FN",result$overall$n_false_negative,"\n")
  }
  empty_preparation<-data.frame(operation=character(),domain=character(),row_id=integer(),variable=character(),original_value=character(),prepared_value=character(),purpose=character())
  # GEN01: no changes to the source baseline; remove one Required column.
  gen01<-data.frame(rule_id="GEN01",domain="DM",variable="SUBJID",row_id=NA_integer_,
    issue_type="STRUCTURE",severity="ERROR",stable_record_id=NA_character_)
  run_scenario("GEN01_DROP_REQUIRED_COLUMN",original,
    data.frame(domain="DM",operation="drop_column",variable="SUBJID"),gen01,empty_preparation,"GEN01","SUBJID")
  # LB02: explicit valid positive-applicability control, derived from the full source data.
  prepared<-original
  r<-which(original$LB$USUBJID=="01-701-1015" & original$LB$LBTESTCD=="GLUC")[1]
  restored_original_result<-original$LB$LBORRES[r]
  prepared$LB$LBSTAT<-rep(NA_character_,nrow(prepared$LB))
  prepared$LB$LBSTAT[r]<-"NOT DONE"
  for(v in c("LBORRES","LBSTRESC","LBSTRESN"))prepared$LB[[v]][r]<-NA_character_
  preparation<-data.frame(operation=c("add_optional_column",rep("set_control_value",4)),domain="LB",
    row_id=c(NA_integer_,r,r,r,r),variable=c("LBSTAT","LBSTAT","LBORRES","LBSTRESC","LBSTRESN"),
    original_value=c("<COLUMN ABSENT>","<MISSING>",original$LB$LBORRES[r],original$LB$LBSTRESC[r],original$LB$LBSTRESN[r]),
    prepared_value=c("Default missing for all rows","NOT DONE",rep("<MISSING>",3)),
    purpose="Create an explicit applicable, passing NOT DONE control; excluded from main 10% denominator")
  lb02<-data.frame(rule_id="LB02",domain="LB",variable="LBSTAT, LBORRES, LBSTRESC, LBSTRESN",row_id=as.integer(r),
    issue_type="CONSISTENCY",severity="ERROR",stable_record_id=sprintf("LB:%06d",r))
  run_scenario("LB02_NOT_DONE_WITH_RESULT",prepared,
    data.frame(domain="LB",operation="set_value",row_id=as.integer(r),variable="LBORRES",value=restored_original_result),
    lb02,preparation,"LB02","LBSTAT, LBORRES, LBSTRESC, LBSTRESN")
  # A value may be deliberately changed yet remain valid under all selected rules.
  negative<-data.frame(domain="DM",operation="set_value",row_id=1L,variable="AGE",
    value=as.character(as.numeric(original$DM$AGE[1])+1))
  run_scenario("VALID_AGE_CHANGE_NEGATIVE_CONTROL",original,negative,empty_truth,empty_preparation,"DM02","AGE, AGEU")
  stopifnot(identical(original_bytes,serialize(original,NULL,version=2)))
  write.csv(do.call(rbind,evaluations),file.path(out,"Supplementary_Scenario_Results.csv"),row.names=FALSE,na="")
  write.csv(do.call(rbind,verification),file.path(out,"Supplementary_Scenario_Verification.csv"),row.names=FALSE)
  write.csv(do.call(rbind,truths),file.path(out,"Supplementary_Ground_Truth.csv"),row.names=FALSE,na="")
  # Actual injection coverage, not only unit-test coverage.
  main<-read.csv(file.path(out,"Ground_Truth_Injected_Findings.csv"),stringsAsFactors=FALSE)
  all_supp<-do.call(rbind,truths)
  inventory<-read.csv(system.file("extdata","qc_rules.csv",package="CTdataQCrPackage"),stringsAsFactors=FALSE)
  actual_main<-read.csv(file.path(out,"Expected_Findings_And_Detection.csv"),stringsAsFactors=FALSE)
  coverage<-do.call(rbind,lapply(inventory$rule_id,function(rule){
    m<-sum(main$rule_id==rule);s<-sum(all_supp$rule_id==rule)
    data.frame(rule_id=rule,rule_name=inventory$rule_name[match(rule,inventory$rule_id)],
      main_10pct_expected=m,supplementary_expected=s,
      covered_by=if(m>0)"10% source-data row injection"else"Source-derived supplementary injection",
      main_detected=sum(actual_main$rule_id==rule & actual_main$detected),
      supplementary_detected=s,injection_coverage=(m+s>0) &&
        (sum(actual_main$rule_id==rule & actual_main$detected)+s>0))
  }))
  stopifnot(nrow(coverage)==27L,all(coverage$injection_coverage),
    setequal(main$rule_id,setdiff(inventory$rule_id,c("GEN01","LB02"))))
  write.csv(coverage,file.path(out,"Rule_Injection_Coverage_27.csv"),row.names=FALSE)
  writeLines(c("PASS: 25 rules covered by main 10% injection; GEN01 and LB02 covered by explicit full-source-derived supplementary scenarios.",
    "All 27 rule templates have independently expected and actually detected injected findings.",
    "The valid-value negative control produced zero new findings; undefined precision/recall/F1 remain NA.",
    "Supplementary scenarios are excluded from the main 10% original-row modification rate."),
    file.path(out,"05_supplementary_status.txt"))
},error=function(e){
  report<-c(paste("Stopped at stage:",stage),paste("Error:",conditionMessage(e)),
    paste("Call:",paste(deparse(conditionCall(e)),collapse=" ")))
  writeLines(report,file.path(out,"ERROR.txt"));cat(paste(report,collapse="\n"),"\n",file=stderr())
})
