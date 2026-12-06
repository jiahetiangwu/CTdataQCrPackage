#!/usr/bin/env Rscript
# Reproduce the slim deliverables into a separate, empty runtime directory.
args <- commandArgs(trailingOnly=TRUE)
source_argument <- ''
source_flag <- which(args=='--package-source')
if(length(source_flag)){
  if(length(source_flag)!=1L || source_flag==length(args) || startsWith(args[source_flag+1L],'--'))stop('Use --package-source followed by the original package source directory.',call.=FALSE)
  source_argument <- args[source_flag+1L]
  args <- args[-c(source_flag,source_flag+1L)]
}
this <- sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])
root <- dirname(normalizePath(this,mustWork=TRUE))
check_only <- '--check-only' %in% args
audit_standards <- '--standards' %in% args
paths <- args[!args %in% c('--check-only','--standards')]
if(length(paths)>1L)stop('Usage: Rscript RUN_ALL.R [new_runtime_directory] --package-source /path/to/CTdataQCrPackage [--standards] [--check-only]',call.=FALSE)
manifest_file <- file.path(root,'MANIFEST.csv')
if(!file.exists(manifest_file))stop('The bundle MANIFEST.csv is required.',call.=FALSE)
manifest <- read.csv(manifest_file,colClasses='character',check.names=FALSE,fileEncoding='UTF-8-BOM',na.strings=character())
input_files <- file.path(root,manifest$path)
stopifnot(all(file.exists(input_files)),all(file.info(input_files)$size==as.numeric(manifest$bytes)),
  identical(unname(tools::md5sum(input_files)),manifest$md5))
scripts <- c(file.path(root,'RUN_ALL.R'),list.files(file.path(root,'workflows'),pattern='\\.R$',recursive=TRUE,full.names=TRUE))
for(script in scripts)invisible(parse(file=script))
cat('PASS: bundle integrity and all R syntax checks.\n');flush.console()
if(check_only)quit(save='no',status=0L)
if(!nzchar(source_argument))stop('Provide the external original package source with --package-source /path/to/CTdataQCrPackage.',call.=FALSE)
external_source <- normalizePath(source_argument,mustWork=TRUE)
if(!dir.exists(external_source))stop('--package-source must be a directory.',call.=FALSE)
runtime <- if(length(paths))paths[1]else tempfile('ctqc-reproduction-')
if(dir.exists(runtime) && length(list.files(runtime,all.files=TRUE,no..=TRUE)))stop('Use a new or empty runtime directory.',call.=FALSE)
dir.create(runtime,recursive=TRUE,showWarnings=FALSE)
runtime <- normalizePath(runtime,mustWork=TRUE)
if(runtime==root || startsWith(runtime,paste0(root,.Platform$file.sep)))stop('Runtime directory must be outside this delivery bundle.',call.=FALSE)
dir.create(file.path(runtime,'logs'),showWarnings=FALSE)
stage <- 'initialize'
stage_records <- list()
read_table <- function(p)read.csv(p,colClasses='character',check.names=FALSE,na.strings=character(),fileEncoding='UTF-8-BOM')
step <- function(label,command,arguments) {
  stage <<- label
  cat('START:',label,'\n');flush.console()
  log <- file.path(runtime,'logs',paste0(label,'.log'))
  err <- file.path(runtime,'logs',paste0(label,'.stderr'))
  started <- proc.time()[['elapsed']]
  result <- system2(command,shQuote(arguments),stdout=log,stderr=err)
  if(result!=0L){
    cat(paste(tail(readLines(log,warn=FALSE),15L),collapse='\n'),'\n')
    cat(paste(tail(readLines(err,warn=FALSE),15L),collapse='\n'),'\n')
    stop('Stopped at ',label,'; exit status ',result,'. See logs in ',runtime,call.=FALSE)
  }
  stage_records[[length(stage_records)+1L]] <<- data.frame(stage=label,status='PASS',runtime_seconds=proc.time()[['elapsed']]-started)
  write.csv(do.call(rbind,stage_records),file.path(runtime,'Stage_Results.csv'),row.names=FALSE,na='')
  cat('PASS:',label,'\n');flush.console()
}
withCallingHandlers({
  for(dependency in c('readr','jsonlite','writexl','readxl')){
    if(!requireNamespace(dependency,quietly=TRUE))stop('Install required dependency: ',dependency,call.=FALSE)
  }
  dependency_record <- jsonlite::fromJSON(file.path(root,'00_summary','package_dependency.json'))
  expected_source_hashes <- unlist(dependency_record$files_md5,use.names=TRUE)
  source_files <- file.path(external_source,names(expected_source_hashes))
  if(!all(file.exists(source_files)) || !identical(unname(tools::md5sum(source_files)),unname(expected_source_hashes)))stop('External package source differs from the pinned dependency. Use the complete recorded source checkout.',call.=FALSE)
  cat('PASS: external original-package dependency checksums.\n');flush.console()
  private_library <- file.path(runtime,'library');dir.create(private_library)
  step('install_external_package',file.path(R.home('bin'),'R'),c('CMD','INSTALL','--no-multiarch',paste0('--library=',private_library),external_source))
  .libPaths(c(private_library,.libPaths()))
  Sys.setenv(R_LIBS=paste(.libPaths(),collapse=.Platform$path.sep))
  rscript <- file.path(R.home('bin'),'Rscript')
  if(audit_standards){
    python <- Sys.which('python3')
    if(!nzchar(python))stop('python3 is required for --standards.',call.=FALSE)
    step('verify_pinned_standards',python,c(file.path(root,'workflows','verify_metadata.py'),file.path(runtime,'standards'),external_source))
  }
  for(rate in c('5','10')){
    injection_dir <- file.path(runtime,paste0('injection_',rate,'pct'))
    result_dir <- file.path(runtime,paste0('validation_',rate,'pct'))
    dir.create(injection_dir);dir.create(result_dir)
    helper <- file.path(root,'workflows',paste0('injection_',rate,'pct'),'ground_truth_helpers.R')
    stopifnot(file.copy(helper,file.path(injection_dir,'ground_truth_helpers.R')))
    step(paste0(rate,'pct_inject'),rscript,c('--vanilla',file.path(root,'workflows',paste0('injection_',rate,'pct'),paste0('inject_',rate,'pct.R')),injection_dir))
    step(paste0(rate,'pct_qc_and_reports'),rscript,c('--vanilla',file.path(root,'workflows','01_run_qc.R'),injection_dir,result_dir))
    step(paste0(rate,'pct_evaluate'),rscript,c('--vanilla',file.path(root,'workflows','02_evaluate.R'),result_dir,injection_dir))
    step(paste0(rate,'pct_rule_and_integration_tests'),rscript,c('--vanilla',file.path(root,'workflows','03_rule_tests.R'),result_dir,external_source))
    step(paste0(rate,'pct_repeat_qc'),rscript,c('--vanilla',file.path(root,'workflows','04_reproducibility.R'),result_dir,injection_dir))
    if(rate=='10')step('supplementary_scenarios',rscript,c('--vanilla',file.path(root,'workflows','05_supplementary_scenarios.R'),result_dir,injection_dir))
  }
  extended_out <- file.path(runtime,'extended_tests');dir.create(extended_out)
  step('extended_interface_tests',rscript,c('--vanilla',file.path(root,'workflows','extended_unit_tests.R'),extended_out))
  stage <- 'compare_packaged_evidence'
  comparisons <- read_table(file.path(root,'workflows','expected_outputs.csv'))
  if(!audit_standards)comparisons <- comparisons[!startsWith(comparisons$runtime_path,'standards/'),,drop=FALSE]
  comparison_records <- list()
  finding_key <- function(d)paste(d$rule_id,d$domain,d$variable,d$row_id,sep='\034')
  baseline <- read_table(file.path(root,'01_data','baseline_findings.csv'))
  for(comparison_index in seq_len(nrow(comparisons))){
    record <- comparisons[comparison_index,,drop=FALSE]
    expected <- read_table(file.path(root,record$packaged_path))
    observed <- read_table(file.path(runtime,record$runtime_path))
    if(record$mode=='csv_columns'){
      columns <- strsplit(record$columns,'|',fixed=TRUE)[[1]]
      expected <- expected[columns];observed <- observed[columns]
    }
    if(record$mode=='new_findings')observed <- observed[!finding_key(observed) %in% finding_key(baseline),,drop=FALSE]
    rownames(expected)<-NULL;rownames(observed)<-NULL
    if(!identical(expected,observed))stop('Saved evidence differs: ',record$packaged_path,' versus ',record$runtime_path,call.=FALSE)
    comparison_records[[length(comparison_records)+1L]] <- data.frame(packaged_path=record$packaged_path,runtime_path=record$runtime_path,status='PASS')
  }
  write.csv(do.call(rbind,comparison_records),file.path(runtime,'Evidence_Comparison_Results.csv'),row.names=FALSE,na='')
  for(rate in c('5','10')){
    result_dir <- file.path(runtime,paste0('validation_',rate,'pct'))
    performance <- read_table(file.path(result_dir,'Evaluation_overall.csv'))
    stopifnot(as.numeric(performance$n_true_positive)==if(rate=='5')3170 else 6538,
      performance$n_false_positive=='0',performance$n_false_negative=='0')
    cases <- read_table(file.path(result_dir,'Unit_And_Integration_Test_Results.csv'))
    stopifnot(nrow(cases)==133L,all(cases$status=='PASS'))
  }
  extra <- read_table(file.path(extended_out,'Extended_Unit_Test_Results.csv'))
  matrix <- read_table(file.path(extended_out,'Function_By_Category_Coverage.csv'))
  injected <- read_table(file.path(runtime,'validation_10pct','Rule_Injection_Coverage_27.csv'))
  stopifnot(nrow(extra)==137L,all(extra$status=='PASS'),nrow(matrix)==112L,all(matrix$status=='PASS'),
    nrow(injected)==27L,all(injected$injection_coverage=='TRUE'))
  stopifnot(identical(unname(tools::md5sum(input_files)),manifest$md5))
  stopifnot(identical(unname(tools::md5sum(source_files)),unname(expected_source_hashes)))
  capture.output(sessionInfo(),file=file.path(runtime,'sessionInfo.txt'))
  writeLines(c('PASS: all slim-bundle reproduction stages completed.',
    '5% TP3170 FP0 FN0;10% main TP6538 FP0 FN0; main and supplementary injection suite covers27/27 rules.',
    'Both original133-case/group suites and all137 extended cases passed;112 interface/category cells passed.',
    paste(nrow(comparisons),'packaged evidence tables reproduced exactly, excluding runtime-dependent columns where declared.'),
    if(audit_standards)'Pinned official standards audit rerun and retained tables matched.'else'Existing standards evidence retained; use --standards to rerun official-source verification.',
    'All bundled input file checksums unchanged; generated files remain in this separate runtime directory.'),file.path(runtime,'REPRODUCTION_STATUS.txt'))
  cat('COMPLETE:',nrow(comparisons),'evidence comparisons PASS. Results:',runtime,'\n')
},error=function(e){
  writeLines(c(paste('STOPPED at stage:',stage),paste('Error:',conditionMessage(e)),
    paste('Call:',paste(deparse(conditionCall(e)),collapse=' ')),
    'No later stages were executed; see per-stage logs. No package source fix was attempted.'),file.path(runtime,'ERROR.txt'))
  cat('STOPPED:',conditionMessage(e),'\n',file=stderr())
})
