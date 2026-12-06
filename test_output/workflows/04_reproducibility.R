#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly=TRUE)
if(length(args)<2L)stop("Provide the two runtime paths; prefer RUN_ALL.R.",call.=FALSE)
this <- sub("^--file=","",grep("^--file=",commandArgs(),value=TRUE)[1])
out <- if(length(args)) args[1] else dirname(normalizePath(this))
input <- if(length(args)>1L) args[2] else file.path(dirname(out),"injection_10pct_v3_nonoverlap")
stage <- "repeat_corrupted_QC"
withCallingHandlers({
  library(CTdataQCrPackage)
  original <- readRDS(file.path(out,"qc_corrupted.rds"))
  data <- readRDS(file.path(input,"corrupted_character.rds"))
  before <- serialize(data,NULL,version=2)
  repeated <- run_qc(data)
  stopifnot(identical(data,unserialize(before)), identical(original$issues,repeated$issues),
    identical(original$checks,repeated$checks), identical(original$summary,repeated$summary),
    identical(original$metadata$dataset_info,repeated$metadata$dataset_info))
  write.csv(data.frame(run=c("first","repeat"),runtime_seconds=c(original$metadata$runtime_seconds,
    repeated$metadata$runtime_seconds),n_issues=c(nrow(original$issues),nrow(repeated$issues))),
    file.path(out,"QC_Reproducibility_Runs.csv"),row.names=FALSE)
  coverage <- read.csv(file.path(out,"Rule_Test_Coverage.csv"),stringsAsFactors=FALSE)
  coverage$outline_section <- vapply(coverage$rule_id,function(id){
    n <- as.integer(sub("^[A-Z]+","",id))
    if(startsWith(id,"GEN")) paste0("8.4.",n+1L)
    else paste0(c(DM="8.6.",AE="8.7.",LB="8.8.",CD="8.9.")[sub("[0-9]+$","",id)],n)
  },character(1))
  write.csv(coverage,file.path(out,"Rule_Test_Coverage.csv"),row.names=FALSE)
  writeLines(c("PASS: complete repeated QC run.",
    "Detailed issues, check status, all six summaries and dataset information match the first run exactly.",
    "Timestamps and runtime are intentionally excluded from equality checks.",
    "The input datasets remain unchanged."),file.path(out,"04_reproducibility_status.txt"))
  cat("PASS: repeated full QC results are identical.\n")
},error=function(e){
  report<-c(paste("Stopped at stage:",stage),paste("Error:",conditionMessage(e)),
    paste("Call:",paste(deparse(conditionCall(e)),collapse=" ")))
  writeLines(report,file.path(out,"ERROR.txt"));cat(paste(report,collapse="\n"),"\n",file=stderr())
})
