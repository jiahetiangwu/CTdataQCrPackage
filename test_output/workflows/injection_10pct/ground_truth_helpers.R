# Independent expectations from the outline. These functions do not inspect
# corrupted-data QC findings and do not call any QC validation functions.
finding_keys <- function(x) {
  variables <- vapply(as.character(x$variable), function(v) {
    if (is.na(v) || v == "") return("<DATASET>")
    paste(sort(trimws(strsplit(v, ",", fixed = TRUE)[[1]])), collapse = ", ")
  }, character(1))
  paste(x$domain, x$rule_id, variables, ifelse(is.na(x$row_id), "<COLUMN>", x$row_id), sep = "\034")
}

independent_missing_and_duplicates <- function(datasets) {
  required <- list(DM=c("STUDYID","DOMAIN","USUBJID","SUBJID","SEX"),
    AE=c("STUDYID","DOMAIN","USUBJID","AESEQ","AETERM","AEDECOD"),
    LB=c("STUDYID","DOMAIN","USUBJID","LBSEQ","LBTESTCD","LBTEST"))
  missing <- function(x) is.na(x) | trimws(x)==""
  parts <- list()
  add <- function(domain,rule,variable,rows,type) {
    if(length(rows)) parts[[length(parts)+1L]] <<- data.frame(domain=domain,rule_id=rule,
      variable=variable,row_id=as.integer(rows),issue_type=type,severity="ERROR")
  }
  for(domain in names(datasets)) {
    d <- datasets[[domain]]
    for(v in required[[domain]]) add(domain,"GEN04",v,which(missing(d[[v]])),"MISSING")
    add(domain,"GEN05",NA_character_,which(duplicated(d)|duplicated(d,fromLast=TRUE)),"DUPLICATE")
    cols <- c("STUDYID","USUBJID",if(domain!="DM") paste0(domain,"SEQ"))
    keys <- d[cols]
    eligible <- !missing(keys$STUDYID)&!missing(keys$USUBJID)
    if(domain!="DM") {
      v <- paste0(domain,"SEQ")
      values <- suppressWarnings(as.numeric(keys[[v]]))
      eligible <- eligible & is.finite(values)
      keys[[v]] <- values
    }
    eligible_rows <- which(eligible)
    duplicated_key <- duplicated(keys[eligible,,drop=FALSE]) |
      duplicated(keys[eligible,,drop=FALSE],fromLast=TRUE)
    add(domain,"GEN06",paste(cols,collapse=", "),eligible_rows[duplicated_key],"DUPLICATE")
  }
  if(!length(parts)) return(data.frame(domain=character(),rule_id=character(),variable=character(),
    row_id=integer(),issue_type=character(),severity=character()))
  do.call(rbind,parts)
}

complete_injected_truth <- function(reference, changed, planned) {
  before <- independent_missing_and_duplicates(reference)
  after <- independent_missing_and_duplicates(changed)
  introduced <- after[!finding_keys(after)%in%finding_keys(before),,drop=FALSE]
  fields <- c("domain","rule_id","variable","row_id","issue_type","severity")
  truth <- rbind(planned[fields],introduced[fields])
  truth <- truth[!duplicated(finding_keys(truth)),,drop=FALSE]
  truth <- truth[order(match(truth$domain,c("DM","AE","LB")),truth$row_id,truth$rule_id,truth$variable),]
  truth$expected_id <- sprintf("EXPECTED%06d",seq_len(nrow(truth)))
  truth$stable_record_id <- sprintf("%s:%06d",truth$domain,truth$row_id)
  truth$original_subject_id <- mapply(function(d,r) reference[[d]]$USUBJID[r],truth$domain,truth$row_id)
  truth$basis <- ifelse(finding_keys(truth)%in%finding_keys(planned),
    "Outline-defined planned violation", "Independent required-missing / duplicate scan after combined edits")
  rownames(truth)<-NULL
  truth
}

reference_prerequisite_audit <- function(reference, truth, baseline) {
  missing <- function(x) is.na(x)|trimws(x)==""
  num <- function(x) suppressWarnings(as.numeric(x))
  finite <- function(x) !is.na(num(x))&is.finite(num(x))
  day <- function(x) {
    date <- suppressWarnings(as.Date(x,format="%Y-%m-%d"))
    !is.na(x)&grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",x)&!is.na(date)&format(date,"%Y-%m-%d")==x
  }
  ct <- read.csv(system.file("extdata","controlled_terminology.csv",package="CTdataQCrPackage"),
    colClasses="character",na.strings=character(),check.names=FALSE)
  meta <- read.csv(system.file("extdata","domain_metadata.csv",package="CTdataQCrPackage"),
    colClasses="character",na.strings=character(),check.names=FALSE)
  baseline_keys <- finding_keys(baseline$issues)
  row_counts <- table(paste(baseline$issues$domain,baseline$issues$row_id,sep=":"))
  result <- lapply(seq_len(nrow(truth)),function(i) {
    t <- truth[i,]; d <- reference[[t$domain]]; r <- t$row_id; row <- d[r,]
    v <- trimws(strsplit(t$variable,",",fixed=TRUE)[[1]])
    if(is.na(t$variable)) v <- names(d)
    x <- function(name) row[[name]]
    n <- function(name) num(x(name))
    populated <- function(names) all(vapply(names,function(z) !missing(x(z)),logical(1)))
    numeric_pair <- if(all(c("LBSTRESC","LBSTRESN")%in%names(row)))
      finite(x("LBSTRESC"))&&finite(x("LBSTRESN")) else FALSE
    consistent <- if(all(c("LBSTRESC","LBSTRESN")%in%names(row))) numeric_pair &&
      abs(n("LBSTRESC")-n("LBSTRESN"))<=1e-8*max(1,abs(n("LBSTRESC")),abs(n("LBSTRESN"))) else FALSE
    ordered_limits <- if(all(c("LBSTNRLO","LBSTNRHI")%in%names(row)))
      finite(x("LBSTNRLO"))&&finite(x("LBSTNRHI"))&&n("LBSTNRLO")<=n("LBSTNRHI") else FALSE
    good <- switch(t$rule_id,
      GEN02=all(vapply(v,function(z) finite(x(z)),logical(1))),
      GEN03=x("DOMAIN")==t$domain,
      GEN04=populated(v),
      GEN05=!(duplicated(d)|duplicated(d,fromLast=TRUE))[r],
      GEN06={keys<-d[v];if(t$domain!="DM") keys[[paste0(t$domain,"SEQ")]]<-num(keys[[paste0(t$domain,"SEQ")]])
        populated(v)&&all(complete.cases(keys[r,,drop=FALSE]))&&!(duplicated(keys)|duplicated(keys,fromLast=TRUE))[r]},
      GEN07={m<-meta[meta$domain==t$domain&meta$variable==t$variable,,drop=FALSE]
        terms<-ct$term_submission_value[ct$codelist_submission_value==m$ct_codelist_submission_value]
        if(nzchar(m$ct_allowed_values)) terms<-intersect(terms,strsplit(m$ct_allowed_values,"|",fixed=TRUE)[[1]])
        populated(v)&&x(t$variable)%in%terms},
      GEN08=finite(x(paste0(t$domain,"SEQ")))&&n(paste0(t$domain,"SEQ"))>0&&
        n(paste0(t$domain,"SEQ"))==floor(n(paste0(t$domain,"SEQ"))),
      GEN09=day(substr(x(t$variable),1,10)),
      GEN10=all(vapply(v,function(z) day(x(z)),logical(1)))&&as.Date(x(v[2]))>=as.Date(x(v[1])),
      DM01=finite(x("AGE"))&&!missing(x("AGEU")),
      DM02={bounds<-c(YEARS=120,MONTHS=1440,WEEKS=6262,DAYS=43830)
        finite(x("AGE"))&&x("AGEU")%in%names(bounds)&&n("AGE")>=0&&n("AGE")<=bounds[x("AGEU")]},
      DM03={group<-d$STUDYID==x("STUDYID") & d$ARMCD==x("ARMCD") & !missing(d$ARM)
        populated(c("STUDYID","ARMCD","ARM")) && length(unique(d$ARM[group & !is.na(group)]))==1L},
      AE01=x("AESER")=="N" && x("AESHOSP")=="N" && !missing(x("AEOUT")) && x("AEOUT")!="FATAL",
      AE04={seqs<-num(d$AESEQ); ends<-ifelse(missing(d$AEENDTC),"<MISSING>",d$AEENDTC)
        same<-d$STUDYID==x("STUDYID") & d$USUBJID==x("USUBJID") & d$AETERM==x("AETERM") &
          d$AESTDTC==x("AESTDTC") & ends==ifelse(missing(x("AEENDTC")),"<MISSING>",x("AEENDTC"))
        populated(c("STUDYID","USUBJID","AESEQ","AETERM","AESTDTC")) && finite(x("AESEQ")) &&
          n("AESEQ")>0 && n("AESEQ")==floor(n("AESEQ")) && day(x("AESTDTC")) &&
          (missing(x("AEENDTC"))||day(x("AEENDTC"))) && length(unique(seqs[which(same)]))==1L},
      AE02=x("AEOUT")=="RECOVERED/RESOLVED"&&!missing(x("AEENDTC")),
      AE03=populated(c("AETERM","AEDECOD")),
      LB01=(x("LBTESTCD")=="GLUC"&&x("LBTEST")=="Glucose")||
        (x("LBTESTCD")=="ALB"&&x("LBTEST")=="Albumin"),
      LB03=!missing(x("LBORRES")),
      LB04=consistent,
      LB05=ordered_limits,
      LB06={expected<-if(n("LBSTRESN")<n("LBSTNRLO")) "LOW" else if(n("LBSTRESN")>n("LBSTNRHI")) "HIGH" else "NORMAL"
        consistent&&ordered_limits&&!missing(x("LBNRIND"))&&x("LBNRIND")==expected},
      LB07=x("LBTESTCD")=="GLUC"&&finite(x("LBSTRESN"))&&!missing(x("LBSTRESU")),
      CD01=any(reference$DM$STUDYID==x("STUDYID")&reference$DM$USUBJID==x("USUBJID")),
      CD02=any(reference$DM$STUDYID==x("STUDYID")&reference$DM$USUBJID==x("USUBJID")),
      CD03=x("STUDYID")%in%unique(reference$DM$STUDYID),
      stop("No independent precondition is defined for ",t$rule_id,call.=FALSE))
    count <- unname(row_counts[paste(t$domain,r,sep=":")])
    any_issues <- if(is.na(count)) 0L else as.integer(count)
    data.frame(expected_id=t$expected_id,domain=t$domain,row_id=r,rule_id=t$rule_id,variable=t$variable,
      record_prerequisites_and_original_condition_pass=isTRUE(good),original_row_issue_count=any_issues,
      original_matching_finding=finding_keys(t)%in%baseline_keys)
  })
  do.call(rbind,result)
}
