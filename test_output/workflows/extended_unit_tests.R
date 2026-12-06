#!/usr/bin/env Rscript
# Section 14.1: public non-dashboard interfaces, independently specified cases.
args <- commandArgs(trailingOnly=TRUE)
this <- sub('^--file=', '', grep('^--file=',commandArgs(),value=TRUE)[1])
out <- if(length(args)) args[1] else dirname(normalizePath(this))
dir.create(out,recursive=TRUE,showWarnings=FALSE)
library(CTdataQCrPackage)
stage <- 'prepare_contract_tests'
tests <- list(); results <- list(); exports <- file.path(out,'test_exports')
dir.create(exports,showWarnings=FALSE)
issue_cols <- c('issue_id','rule_id','domain','study_id','subject_id','row_id','record_id','variable','issue_type','observed_value','expected_value','severity','message')
check_cols <- c('rule_id','domain','variable','status','n_evaluated','n_issues','reason')
add <- function(id,fn,categories,expected,code) {
  tests[[length(tests)+1L]] <<- list(id=id,fn=fn,categories=categories,expected=expected,expr=substitute(code),env=parent.frame())
}
must_error <- function(code,pattern) {
  # These explicitly expected input-rejection errors are successful test outcomes.
  e <- tryCatch(force(code),error=identity)
  stopifnot(inherits(e,'error'),grepl(pattern,conditionMessage(e),ignore.case=TRUE))
}
contract <- function(x,integrated=FALSE) {
  stopifnot(identical(names(x),if(integrated)c('issues','summary','checks','metadata')else c('issues','checks')),
    identical(names(x$issues),issue_cols),identical(names(x$checks),check_cols),
    is.integer(x$issues$row_id),is.integer(x$checks$n_evaluated),is.integer(x$checks$n_issues),
    all(vapply(x$issues[setdiff(issue_cols,'row_id')],is.character,logical(1))),
    all(x$checks$status %in% c('PASS','FAIL','SKIPPED','NOT_APPLICABLE')))
  inactive <- x$checks$status %in% c('SKIPPED','NOT_APPLICABLE')
  stopifnot(all(is.na(x$checks$n_issues[inactive])),all(!is.na(x$checks$reason[inactive])))
  if(integrated)stopifnot(identical(x$issues$issue_id,sprintf('ISSUE%06d',seq_len(nrow(x$issues)))),
    x$summary$overall$n_issues==nrow(x$issues),
    x$summary$overall$n_issues==x$summary$overall$n_errors+x$summary$overall$n_warnings,
    x$summary$overall$n_checks==nrow(x$checks))
  invisible(x)
}
checked <- function(fn,input,domain=NULL,integrated=FALSE) {
  original <- serialize(input,NULL,version=2)
  x <- if(is.null(domain))fn(input)else fn(input,domain)
  stopifnot(identical(original,serialize(input,NULL,version=2)))
  contract(x,integrated)
}
expect <- function(x,rules=character(),rows=integer(),severity=rep('ERROR',length(rules))) {
  stopifnot(nrow(x$issues)==length(rules))
  observed <- paste(x$issues$rule_id,x$issues$row_id,x$issues$severity,sep='|')
  expected <- paste(rules,rows,severity,sep='|')
  stopifnot(identical(sort(observed),sort(expected)))
}
change <- function(x,values,row=1L){for(v in names(values))x[[v]][row]<-values[[v]];x}
dm <- data.frame(STUDYID='S',DOMAIN='DM',USUBJID=c('001','002'),SUBJID=c('001','002'),AGE='45',AGEU='YEARS',SEX='F',RACE='WHITE',RFSTDTC='2025-01-01',RFENDTC='2025-01-02',ARMCD='PBO',ARM='Placebo',stringsAsFactors=FALSE)
ae <- data.frame(STUDYID='S',DOMAIN='AE',USUBJID=c('001','002'),AESEQ='1',AETERM='Cough',AEDECOD='Cough',AESEV='MILD',AESER='N',AEOUT='RECOVERED/RESOLVED',AESDTH='N',AESLIFE='N',AESHOSP='N',AESDISAB='N',AESCONG='N',AESMIE='N',AESTDTC='2025-01-01',AEENDTC='2025-01-02',stringsAsFactors=FALSE)
lb <- data.frame(STUDYID='S',DOMAIN='LB',USUBJID=c('001','002'),LBSEQ='1',LBTESTCD='GLUC',LBTEST='Glucose',LBORRES='80',LBSTRESC='80',LBSTRESN='80',LBSTRESU='mg/dL',LBSTNRLO='70',LBSTNRHI='100',LBNRIND='NORMAL',LBSTAT=NA_character_,LBDRVFL=NA_character_,VISITNUM='1',LBDTC='2025-01-01',stringsAsFactors=FALSE)
datasets <- list(DM=dm,AE=ae,LB=lb)
primary_names <- c('check_structure','check_missing','check_duplicates','check_terminology','check_range','check_dates')
for(name in primary_names)local({
  name <- name; fn <- get(name,asNamespace('CTdataQCrPackage')); domain <- if(name=='check_range')'AE'else'DM';base <- datasets[[domain]]
  bad <- switch(name,check_structure=change(base,list(AGE='ABC')),check_missing=change(base,list(USUBJID=' ')),
    check_duplicates=rbind(base[1,],base[1,]),check_terminology=change(base,list(SEX='f')),
    check_range=change(base,list(AESEQ='0')),check_dates=change(base,list(RFSTDTC='2025-02-29')))
  expected_bad <- switch(name,check_structure=c('GEN02'),check_missing='GEN04',check_duplicates=c('GEN05','GEN05','GEN06','GEN06'),check_terminology='GEN07',check_range='GEN08',check_dates='GEN09')
  bad_rows <- if(name=='check_duplicates')c(1L,2L,1L,2L)else 1L
  add(paste0(name,'_valid'),name,c('valid','output_structure'),'Zero issues; fixed issue/check schemas and preserved input.',{expect(checked(fn,base,domain))})
  add(paste0(name,'_known_issue'),name,'known_issues','Explicit rule IDs, severity and original positions.',{expect(checked(fn,bad,domain),expected_bad,bad_rows)})
  add(paste0(name,'_missing_data_argument'),name,'invalid_arguments','Reject omitted required data argument.',{must_error(do.call(fn,list(domain=domain)),'missing')})
  add(paste0(name,'_wrong_data_type'),name,'invalid_arguments','Reject non-data-frame input.',{must_error(fn(list(),domain),'data frame')})
  add(paste0(name,'_missing_domain_argument'),name,'invalid_arguments','Reject omitted domain.',{must_error(fn(base),'missing')})
  add(paste0(name,'_invalid_domain'),name,'invalid_arguments','Reject unsupported domain code.',{must_error(fn(base,'ADSL'),'domain must')})
  add(paste0(name,'_empty'),name,'empty','Zero-row typed domain: no data issues; stable schemas.',{expect(checked(fn,base[0,,drop=FALSE],domain))})
  multiple <- switch(name,
    check_structure=change(change(base,list(AGE='ABC')),list(DOMAIN='AE'),2L),
    check_missing=change(change(base,list(USUBJID='')),list(STUDYID=NA_character_),2L),
    check_duplicates=base[c(1L,1L,1L,2L,2L),],
    check_terminology=change(change(base,list(SEX='f')),list(SEX='UNKNOWN'),2L),
    check_range=change(change(base,list(AESEQ='0')),list(AESEQ='-1'),2L),
    check_dates=change(change(base,list(RFSTDTC='2025-02-29')),list(RFENDTC='2024-12-31'),2L))
  multiple_rules <- switch(name,check_structure=c('GEN02','GEN03'),check_missing=rep('GEN04',2),check_duplicates=c(rep('GEN05',5),rep('GEN06',5)),check_terminology=rep('GEN07',2),check_range=rep('GEN08',2),check_dates=c('GEN09','GEN10'))
  multiple_rows <- if(name=='check_duplicates')rep(1:5,2)else 1:2
  add(paste0(name,'_multiple'),name,'multiple_issues','All independently expected affected rows reported.',{expect(checked(fn,multiple,domain),multiple_rules,multiple_rows)})
  if(name=='check_structure')add(paste0(name,'_factor_character'),name,'edge','Factor-valued character field remains valid and unchanged.',{d<-base;d$SEX<-factor(d$SEX);expect(checked(fn,d,domain))})
  if(name=='check_missing')add(paste0(name,'_literal_NA'),name,'edge','Literal NA text is not a missing identifier.',{expect(checked(fn,change(base,list(USUBJID='NA')),domain))})
  if(name=='check_duplicates')add(paste0(name,'_incomplete_keys'),name,'edge','Incomplete keys excluded; differing original SUBJID prevents exact duplicates.',{d<-base;d$USUBJID<-NA_character_;expect(checked(fn,d,domain))})
  if(name=='check_terminology')add(paste0(name,'_extensible_unit'),name,'edge','Unknown extension of extensible UNIT is a WARNING.',{expect(checked(fn,change(lb,list(LBSTRESU='ZX_CUSTOM_UNIT')),'LB'),'GEN07',1L,'WARNING')})
  if(name=='check_range')add(paste0(name,'_sequence_gaps'),name,'edge','Nonconsecutive positive sequence numbers are allowed.',{d<-base;d$AESEQ<-c('10','20');expect(checked(fn,d,domain))})
  if(name=='check_dates')add(paste0(name,'_partial_overlap'),name,'edge','Overlapping partial dates yield no reversal and NOT_APPLICABLE chronology.',{d<-base;d$RFSTDTC<-'2025-03-15';d$RFENDTC<-'2025-03';x<-checked(fn,d,domain);expect(x);stopifnot(x$checks$status[x$checks$rule_id=='GEN10']=='NOT_APPLICABLE')})
})
for(domain in c('DM','AE','LB'))local({
  domain<-domain; name<-c(DM='check_dm',AE='check_ae',LB='check_lb')[[domain]];fn<-get(name,asNamespace('CTdataQCrPackage'));base<-datasets[[domain]]
  bad<-switch(domain,DM=change(base,list(AGE='200')),AE=change(base,list(AESEV='EXTREME')),LB=change(base,list(LBSTRESN='150')))
  bad_rule<-c(DM='DM02',AE='GEN07',LB='LB04')[[domain]];bad_severity<-if(domain=='DM')'WARNING'else'ERROR'
  add(paste0(name,'_valid'),name,c('valid','output_structure'),'Complete valid domain, no issues, typed output and preserved input.',{expect(checked(fn,base))})
  add(paste0(name,'_known_issue'),name,'known_issues','Known domain issue has expected rule, row and severity.',{expect(checked(fn,bad),bad_rule,1L,bad_severity)})
  add(paste0(name,'_missing_argument'),name,'invalid_arguments','Reject missing required data argument.',{must_error(fn(),'missing')})
  add(paste0(name,'_wrong_type'),name,'invalid_arguments','Reject non-data-frame domain object.',{must_error(fn(NULL),'data frame')})
  add(paste0(name,'_empty'),name,'empty','Typed zero-row domain produces no row-level issues.',{expect(checked(fn,base[0,,drop=FALSE]))})
  multiple<-switch(domain,DM=change(bad,list(SEX='INVALID_SEX'),2L),AE=change(change(base,list(AEDECOD=NA_character_)),list(AEENDTC=NA_character_),2L),LB=change(bad,list(LBSTRESU=NA_character_),2L))
  mr<-switch(domain,DM=c('DM02','GEN07'),AE=c('GEN04','AE03','AE02'),LB=c('LB04','LB07'))
  mrows<-if(domain=='AE')c(1L,1L,2L)else 1:2
  ms<-switch(domain,DM=c('WARNING','ERROR'),AE=c('ERROR','WARNING','WARNING'),LB=c('ERROR','WARNING'))
  add(paste0(name,'_multiple'),name,'multiple_issues','Primary and domain-specific findings coexist without extra downstream failures.',{expect(checked(fn,multiple),mr,mrows,ms)})
  if(domain=='DM')add(paste0(name,'_missing_age_unit_column'),name,'edge','Missing AGEU column reported, dependent age rules SKIPPED.',{d<-base;d$AGEU<-NULL;x<-checked(fn,d);stopifnot(all(x$checks$status[x$checks$rule_id %in% c('DM01','DM02')]=='SKIPPED'),any(x$issues$rule_id=='GEN01'&x$issues$variable=='AGEU'))})
  if(domain=='AE')add(paste0(name,'_severity_seriousness'),name,'edge','SEVERE intensity alone does not imply serious event.',{d<-base;d$AESEV<-'SEVERE';expect(checked(fn,d))})
  if(domain=='LB')add(paste0(name,'_equal_bounds'),name,'edge','Equal lower/upper limits with equal result and NORMAL is valid.',{d<-base;for(v in c('LBSTNRLO','LBSTNRHI','LBSTRESN','LBSTRESC'))d[[v]]<-'70';expect(checked(fn,d))})
})
empty_datasets<-lapply(datasets,function(d)d[0,,drop=FALSE])
bad_datasets<-datasets;bad_datasets$DM$AGE[1]<-'200'
multi_datasets<-bad_datasets;multi_datasets$AE$AESEV[1]<-'EXTREME';multi_datasets$LB$LBSTRESN[1]<-'150'
for(name in c('check_cross_domain','run_qc'))local({
  name<-name;fn<-get(name,asNamespace('CTdataQCrPackage'));integrated<-name=='run_qc'
  bad<-if(integrated)bad_datasets else {d<-datasets;d$AE$USUBJID[1]<-'999';d}
  multi<-if(integrated)multi_datasets else {d<-bad;d$LB$USUBJID[1]<-'888';d}
  er<-if(integrated)'DM02'else'CD01';es<-if(integrated)'WARNING'else'ERROR'
  mr<-if(integrated)c('DM02','GEN07','LB04')else c('CD01','CD02');ms<-if(integrated)c('WARNING','ERROR','ERROR')else rep('ERROR',2)
  add(paste0(name,'_valid'),name,c('valid','output_structure'),'Valid three-domain list and stable schema.',{expect(checked(fn,datasets,integrated=integrated))})
  add(paste0(name,'_known_issue'),name,'known_issues','Known independently specified finding.',{expect(checked(fn,bad,integrated=integrated),er,1L,es)})
  add(paste0(name,'_missing_argument'),name,'invalid_arguments','Reject missing datasets argument.',{must_error(fn(),'missing')})
  add(paste0(name,'_empty_list_rejected'),name,'invalid_arguments','Empty submitted list is invalid, distinct from zero-row datasets.',{must_error(fn(list()),'nonempty named list')})
  add(paste0(name,'_wrong_member'),name,'invalid_arguments','Reject non-data-frame member.',{must_error(fn(list(DM=1)),'data frame')})
  add(paste0(name,'_unsupported_domain'),name,'invalid_arguments','Reject unsupported domain name.',{must_error(fn(list(ADSL=dm)),'Name each dataset')})
  add(paste0(name,'_duplicate_domain_names'),name,'invalid_arguments','Reject duplicate domain names.',{must_error(fn(setNames(list(dm,dm),c('DM','DM'))),'Name each dataset')})
  add(paste0(name,'_empty_datasets'),name,'empty','Submitted zero-row domains accepted; no affected records; undefined rates NA.',{x<-checked(fn,empty_datasets,integrated=integrated);expect(x);if(integrated)stopifnot(x$summary$overall$n_records==0L,is.na(x$summary$overall$affected_record_rate))})
  add(paste0(name,'_multiple'),name,'multiple_issues','All specified domain/cross-domain findings retained.',{expect(checked(fn,multi,integrated=integrated),mr,rep(1L,length(mr)),ms)})
  add(paste0(name,'_study_mismatch_dependency'),name,'edge','Wrong STUDYID reported only as CD03, not duplicated as CD01.',{d<-datasets;d$AE$STUDYID[1]<-'OTHER';x<-checked(fn,d,integrated=integrated);expect(x,'CD03',1L)})
})
fixture<-function(text,name){p<-file.path(exports,name);writeBin(charToRaw(enc2utf8(text)),p);p}
add('import_sdtm_valid','import_sdtm',c('valid','output_structure'),'Character tibble, leading-zero IDs, original column order.',{p<-fixture('STUDYID,DOMAIN,USUBJID\nS,DM,001\n','valid.csv');x<-import_sdtm(p);stopifnot(inherits(x,'tbl_df'),identical(x$USUBJID,'001'),all(vapply(x,is.character,logical(1))))})
add('import_sdtm_known_issue_preserved','import_sdtm','known_issues','Import retains AGE=200; importer does not correct QC violations.',{p<-fixture('STUDYID,DOMAIN,USUBJID,AGE\nS,DM,001,200\n','known_issues.csv');stopifnot(identical(import_sdtm(p)$AGE,'200'))})
add('import_sdtm_missing_argument','import_sdtm','invalid_arguments','Reject missing file argument.',{must_error(import_sdtm(),'missing')})
add('import_sdtm_invalid_path_argument','import_sdtm','invalid_arguments','Reject NULL path.',{must_error(import_sdtm(NULL),'one path')})
add('import_sdtm_bad_csv','import_sdtm','invalid_arguments','Reject malformed quotes; no silent parser recovery.',{p<-fixture('A,B\n1,"unterminated','malformed.csv');must_error(import_sdtm(p),'Malformed CSV')})
add('import_sdtm_header_only','import_sdtm','empty','Header-only CSV yields zero rows and character columns.',{p<-fixture('STUDYID,DOMAIN,USUBJID\n','header_only.csv');x<-import_sdtm(p);stopifnot(nrow(x)==0L,identical(names(x),c('STUDYID','DOMAIN','USUBJID')),all(vapply(x,is.character,logical(1))))})
add('import_sdtm_multiple_issues','import_sdtm','multiple_issues','Importer preserves multiple invalid data values for QC.',{p<-fixture('AGE,SEX\n200,INVALID\nABC,unknown\n','multiple_issues.csv');x<-import_sdtm(p);stopifnot(identical(x$AGE,c('200','ABC')),identical(x$SEX,c('INVALID','unknown')))})
add('import_sdtm_quoted_UTF8','import_sdtm','edge','UTF-8, quotes, commas and embedded newlines round-trip unchanged.',{p<-fixture('ID,TERM\n001,"患者, ""quoted""\nsecond line"\n','utf8.csv');x<-import_sdtm(p);stopifnot(identical(x$ID,'001'),identical(x$TERM,'患者, "quoted"\nsecond line'))})
# Consumer tests use the same valid and independently corrupted fixture definitions.
add('summarize_qc_valid','summarize_qc',c('valid','output_structure'),'Overall summary fields and zero issue count.',{q<-run_qc(datasets);before<-serialize(q,NULL,version=2);x<-summarize_qc(q);stopifnot(is.data.frame(x),nrow(x)==1L,x$n_issues==0L,identical(before,serialize(q,NULL,version=2)))})
add('summarize_qc_known_issue','summarize_qc','known_issues','One WARNING from known DM02 violation.',{x<-summarize_qc(run_qc(bad_datasets));stopifnot(x$n_issues==1L,x$n_warnings==1L,x$n_errors==0L)})
add('summarize_qc_missing_argument','summarize_qc','invalid_arguments','Reject omitted QC result.',{must_error(summarize_qc(),'missing')})
add('summarize_qc_invalid_result','summarize_qc','invalid_arguments','Reject malformed integrated result.',{must_error(summarize_qc(list()),'integrated result')})
add('summarize_qc_invalid_group','summarize_qc','invalid_arguments','Reject unsupported summary group.',{must_error(summarize_qc(run_qc(datasets),'patient'),'group_by must')})
add('summarize_qc_empty','summarize_qc','empty','Zero records, zero issues, undefined affected-record rate.',{x<-summarize_qc(run_qc(empty_datasets));stopifnot(x$n_records==0L,x$n_issues==0L,is.na(x$affected_record_rate))})
add('summarize_qc_multiple','summarize_qc','multiple_issues','Three findings: two ERROR, one WARNING; one affected row per domain.',{q<-run_qc(multi_datasets);x<-summarize_qc(q);stopifnot(x$n_issues==3L,x$n_errors==2L,x$n_warnings==1L,x$n_affected_records==3L,all(summarize_qc(q,'domain')$n_issues==1L))})
add('summarize_qc_all_groups','summarize_qc','edge','Six supported groups return expected first key columns, no mutation.',{q<-run_qc(multi_datasets);b<-serialize(q,NULL,version=2);keys<-c(overall='n_domains',domain='domain',issue_type='issue_type',rule_id='rule_id',severity='severity',check_status='status');for(g in names(keys)){x<-summarize_qc(q,g);stopifnot(is.data.frame(x),names(x)[1]==keys[[g]])};stopifnot(identical(b,serialize(q,NULL,version=2)))})
report<-function(q,name,format='csv'){
  b<-serialize(q,NULL,version=2);p<-file.path(exports,paste0(name,'.',format));saved<-generate_qc_report(q,format,p)
  stopifnot(file.exists(saved),saved==normalizePath(p),identical(b,serialize(q,NULL,version=2)))
  if(format=='csv'){
    x<-read.csv(saved,colClasses='character',check.names=FALSE,na.strings='');stopifnot(identical(names(x),issue_cols),nrow(x)==nrow(q$issues))
    expected<-lapply(q$issues,as.character);actual<-as.list(x);stopifnot(identical(actual,expected))
  }else{
    stopifnot(requireNamespace('readxl',quietly=TRUE));x<-as.data.frame(readxl::read_excel(saved,sheet='All Issues',col_types='text'))
    stopifnot(identical(names(x),issue_cols),identical(as.list(x),lapply(q$issues,as.character)))
  }
  invisible(saved)
}
add('generate_qc_report_valid','generate_qc_report',c('valid','output_structure'),'Header-only issues CSV with exact 13 columns; absolute output path.',{report(run_qc(datasets),'valid_report')})
add('generate_qc_report_known_issue','generate_qc_report','known_issues','Known WARNING exported without loss.',{report(run_qc(bad_datasets),'known_issue_report')})
add('generate_qc_report_missing_file','generate_qc_report','invalid_arguments','Reject omitted output file.',{must_error(generate_qc_report(run_qc(datasets),format='csv'),'file must')})
add('generate_qc_report_invalid_result','generate_qc_report','invalid_arguments','Reject invalid QC result.',{must_error(generate_qc_report(list(),format='csv',file=file.path(exports,'invalid.csv')),'integrated result')})
add('generate_qc_report_invalid_format','generate_qc_report','invalid_arguments','Reject unsupported output format.',{must_error(generate_qc_report(run_qc(datasets),'html',file.path(exports,'invalid.html')),'should be one of')})
add('generate_qc_report_invalid_file','generate_qc_report','invalid_arguments','Reject missing-value file argument.',{must_error(generate_qc_report(run_qc(datasets),'csv',NA_character_),'file must')})
add('generate_qc_report_nonexistent_directory','generate_qc_report','invalid_arguments','Reject nonexistent output directory.',{must_error(generate_qc_report(run_qc(datasets),'csv',file.path(exports,'not_created','report.csv')),'existing directory')})
add('generate_qc_report_empty','generate_qc_report','empty','Zero-record QC exports valid CSV and Excel without fabricated rows.',{q<-run_qc(empty_datasets);report(q,'empty_report');report(q,'empty_report','xlsx')})
add('generate_qc_report_multiple','generate_qc_report','multiple_issues','All three expected issues and original fields survive CSV and Excel export.',{q<-run_qc(multi_datasets);report(q,'multi_report');report(q,'multi_report','xlsx')})
add('generate_qc_report_quoted_UTF8','generate_qc_report','edge','Quoted UTF-8 and newline observations survive export; path contains spaces.',{d<-datasets;d$DM$SEX[1]<-'患者, "quoted"\nsecond line';report(run_qc(d),'quoted report');report(run_qc(d),'quoted report','xlsx')})
# Supplementary helpers are also covered; they are separate from the 14 core interfaces.
empty_plan<-data.frame(domain=character(),operation=character())
empty_truth<-data.frame(rule_id=character(),domain=character(),variable=character(),row_id=integer())
edit<-data.frame(domain='DM',operation='set_value',row_id=1L,variable='AGE');edit$value<-list('200')
truth<-data.frame(rule_id='DM02',domain='DM',variable='AGE, AGEU',row_id=1L)
add('inject_errors_valid_no_edits','inject_errors',c('valid','output_structure'),'Empty edit plan preserves datasets and returns four documented components.',{b<-serialize(datasets,NULL,version=2);x<-inject_errors(datasets,empty_plan,empty_truth);stopifnot(identical(names(x),c('datasets','injection_log','row_mapping','ground_truth')),identical(x$datasets,datasets),nrow(x$injection_log)==0L,identical(b,serialize(datasets,NULL,version=2)))})
add('inject_errors_known_issue','inject_errors','known_issues','Explicit AGE change and previous/new values recorded; supplied truth preserved.',{x<-inject_errors(datasets,edit,truth);stopifnot(x$datasets$DM$AGE[1]=='200',x$injection_log$previous_value[[1]]=='45',x$injection_log$new_value[[1]]=='200',identical(x$ground_truth,truth),datasets$DM$AGE[1]=='45')})
add('inject_errors_invalid_plan','inject_errors','invalid_arguments','Reject missing plan columns.',{must_error(inject_errors(datasets,data.frame()),'domain and operation')})
add('inject_errors_missing_plan','inject_errors','invalid_arguments','Reject omitted edit plan.',{must_error(inject_errors(datasets),'missing')})
add('inject_errors_invalid_row','inject_errors','invalid_arguments','Reject non-existing original row.',{e<-edit;e$row_id<-99L;must_error(inject_errors(datasets,e),'original record')})
add('inject_errors_empty_datasets','inject_errors','empty','Zero-row submitted datasets and zero edits retain empty mapping.',{x<-inject_errors(empty_datasets,empty_plan,empty_truth);stopifnot(identical(x$datasets,empty_datasets),nrow(x$row_mapping)==0L)})
add('inject_errors_multiple','inject_errors','multiple_issues','Two changes retained in independent log; original dataset unchanged.',{e<-rbind(edit,edit);e$variable[2]<-'SEX';e$value[[2]]<-'INVALID_SEX';x<-inject_errors(datasets,e);stopifnot(nrow(x$injection_log)==2L,x$datasets$DM$AGE[1]=='200',x$datasets$DM$SEX[1]=='INVALID_SEX',datasets$DM$SEX[1]=='F')})
add('inject_errors_factor_new_level','inject_errors','edge','Changing a factor to an unseen value retains original factor input.',{d<-datasets;d$DM$SEX<-factor(d$DM$SEX);e<-edit;e$variable<-'SEX';e$value<-list('INVALID_SEX');x<-inject_errors(d,e);stopifnot(x$datasets$DM$SEX[1]=='INVALID_SEX',is.factor(d$DM$SEX),as.character(d$DM$SEX[1])=='F')})
add('evaluate_qc_valid','evaluate_qc',c('valid','output_structure'),'No detections or expected violations: all counts zero, metrics undefined.',{x<-evaluate_qc(empty_truth,empty_truth);stopifnot(identical(names(x),c('overall','by_rule','by_domain','matched','false_positives','false_negatives','baseline_detections')),x$overall$n_true_positive==0,x$overall$n_false_positive==0,x$overall$n_false_negative==0,all(is.na(x$overall[c('precision','recall','f1')])) )})
add('evaluate_qc_known_issue','evaluate_qc','known_issues','Known AGE violation matched one-to-one: TP1, FP0, FN0.',{x<-evaluate_qc(run_qc(bad_datasets),truth);stopifnot(x$overall$n_true_positive==1,x$overall$n_false_positive==0,x$overall$n_false_negative==0,x$overall$precision==1,x$overall$recall==1)})
add('evaluate_qc_missing_truth','evaluate_qc','invalid_arguments','Reject omitted ground-truth argument.',{must_error(evaluate_qc(empty_truth),'missing')})
add('evaluate_qc_invalid_truth','evaluate_qc','invalid_arguments','Reject malformed ground truth.',{must_error(evaluate_qc(empty_truth,data.frame()),'rule_id, domain, and variable')})
add('evaluate_qc_invalid_row','evaluate_qc','invalid_arguments','Reject zero row index.',{t<-truth;t$row_id<-0L;must_error(evaluate_qc(empty_truth,t),'positive integers')})
add('evaluate_qc_empty_run','evaluate_qc','empty','Integrated empty-domain QC with empty truth retains undefined metrics.',{x<-evaluate_qc(run_qc(empty_datasets),empty_truth);stopifnot(x$overall$n_true_positive==0,x$overall$n_false_positive==0,x$overall$n_false_negative==0,all(is.na(x$overall[c('precision','recall','f1')])) )})
add('evaluate_qc_multiple','evaluate_qc','multiple_issues','Independent hand example: TP2, FP1, FN1, precision/recall/F1 each 2/3.',{d<-data.frame(rule_id=c('GEN07','DM02','GEN09'),domain='DM',variable=c('SEX','AGE, AGEU','RFSTDTC'),row_id=c(1L,2L,1L));t<-d;t$rule_id[3]<-'GEN04';t$variable[3]<-'SUBJID';x<-evaluate_qc(d,t);stopifnot(x$overall$n_true_positive==2,x$overall$n_false_positive==1,x$overall$n_false_negative==1,abs(x$overall$precision-2/3)<1e-12,abs(x$overall$recall-2/3)<1e-12,abs(x$overall$f1-2/3)<1e-12)})
add('evaluate_qc_variable_order','evaluate_qc','edge','Variable order normalized without altering truth or detections.',{d<-truth;d$variable<-'AGEU, AGE';before<-serialize(list(d,truth),NULL,version=2);x<-evaluate_qc(d,truth);stopifnot(x$overall$n_true_positive==1,x$overall$n_false_negative==0,identical(before,serialize(list(d,truth),NULL,version=2)))})
plan<-do.call(rbind,lapply(tests,function(t)data.frame(test_id=t$id,function_name=t$fn,categories=paste(t$categories,collapse='|'),expected=t$expected)))
write.csv(plan,file.path(out,'Extended_Unit_Test_Plan.csv'),row.names=FALSE,na='',fileEncoding='UTF-8')
withCallingHandlers({
  for(case_index in seq_along(tests)){
    current_case<-tests[[case_index]]
    stage<-current_case$id;start<-proc.time()[['elapsed']]
    # Each case can read its fixture environment but writes only to its own
    # child environment. A case-local t <- truth cannot replace runner state.
    case_environment<-new.env(parent=current_case$env)
    eval(current_case$expr,envir=case_environment)
    stopifnot(identical(current_case,tests[[case_index]]))
    results[[length(results)+1L]]<-data.frame(test_id=current_case$id,function_name=current_case$fn,categories=paste(current_case$categories,collapse='|'),status='PASS',runtime_seconds=proc.time()[['elapsed']]-start,expected=current_case$expected)
    write.csv(do.call(rbind,results),file.path(out,'Extended_Unit_Test_Results.csv'),row.names=FALSE,na='',fileEncoding='UTF-8')
    cat('PASS',current_case$id,'\n')
  }
  stage<-'coverage_matrix'
  functions<-c('import_sdtm',primary_names,'check_dm','check_ae','check_lb','check_cross_domain','run_qc','summarize_qc','generate_qc_report','inject_errors','evaluate_qc')
  categories<-c('valid','known_issues','invalid_arguments','empty','multiple_issues','edge','output_structure')
  matrix<-do.call(rbind,lapply(functions,function(fn)do.call(rbind,lapply(categories,function(category){
    matched<-vapply(tests,function(t)t$fn==fn&&category %in% t$categories,logical(1))
    data.frame(function_name=fn,scope=if(fn %in% c('inject_errors','evaluate_qc'))'supplementary helper'else'core console interface',category=category,status=if(any(matched))'PASS'else'NOT_COVERED',test_ids=paste(vapply(tests[matched],`[[`,character(1),'id'),collapse='|'))
  }))))
  stopifnot(nrow(matrix)==112L,all(matrix$status=='PASS'))
  write.csv(matrix,file.path(out,'Function_By_Category_Coverage.csv'),row.names=FALSE,na='',fileEncoding='UTF-8')
  capture.output(sessionInfo(),file=file.path(out,'sessionInfo.txt'))
  writeLines(c(paste('PASS:',length(tests),'new independently specified test cases.'),'14 core non-dashboard interfaces and 2 supplementary helpers each cover all seven relevant categories.','112 function/category coverage cells PASS.','Expected input-rejection errors were explicitly caught and verified; no unexpected errors or assertion failures.','No package source or existing injection data were modified. Dashboard excluded by user.'),file.path(out,'14_1_status.txt'))
  if(file.exists(file.path(out,'ERROR.txt')))unlink(file.path(out,'ERROR.txt'))
  cat('COMPLETE:',length(tests),'tests;',nrow(matrix),'coverage cells PASS.\n')
},error=function(e){
  writeLines(c(paste('STOPPED at',stage),paste('Error:',conditionMessage(e)),paste('Call:',paste(deparse(conditionCall(e)),collapse=' ')),'No later tests were run. No package fix was attempted.'),file.path(out,'ERROR.txt'))
  writeLines(c('STOPPED',paste('Stage:',stage),paste('Error:',conditionMessage(e)),'The suite is incomplete. See ERROR.txt and the saved results.'),file.path(out,'14_1_status.txt'))
  cat('STOPPED at',stage,':',conditionMessage(e),'\n',file=stderr())
})
