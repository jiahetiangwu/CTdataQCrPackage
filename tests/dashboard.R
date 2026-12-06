library(CTdataQCrPackage)

dashboard_packages <- c("shiny", "bslib", "DT", "ggplot2")
if (all(vapply(dashboard_packages, requireNamespace, logical(1), quietly = TRUE))) {
  demo_dir <- tempfile("demo-")
  dir.create(demo_dir)
  dm <- data.frame(STUDYID = "TEST", DOMAIN = "DM", USUBJID = c("001", "003"),
                   SUBJID = c("001", "003"), SITEID = "A", SEX = "F",
                   AGE = c(200, 40), AGEU = "YEARS")
  ae <- data.frame(STUDYID = "TEST", DOMAIN = "AE", USUBJID = "002", AESEQ = 1,
                   AETERM = "Headache", AEDECOD = "Headache")
  utils::write.csv(dm, file.path(demo_dir, "dm.csv"), row.names = FALSE)
  utils::write.csv(ae, file.path(demo_dir, "ae.csv"), row.names = FALSE)

  app <- launch_app(launch = FALSE, demo_dir = demo_dir)
  shiny::testServer(app, {
    stopifnot(identical(output$qc_state, "waiting"))
    session$setInputs(load_demo = 1L)
    qc <- run_qc(list(DM = import_sdtm(file.path(demo_dir, "dm.csv")),
                      AE = import_sdtm(file.path(demo_dir, "ae.csv"))))
    stopifnot(
      identical(output$qc_state, "ready"),
      identical(results()$issues, qc$issues),
      identical(results()$summary, qc$summary),
      identical(output[["DM-state"]], "ready"),
      identical(output[["LB-state"]], "absent"),
      output[["DM-n_errors"]] == as.character(qc$summary$by_domain$n_errors[1]),
      output[["AE-n_warnings"]] == as.character(qc$summary$by_domain$n_warnings[2])
    )

    total <- sum(qc$issues$domain == "DM")
    hidden <- sum(qc$issues$domain == "DM" & qc$issues$rule_id == "DM02")
    stopifnot(hidden > 0L)
    session$setInputs(`DM-hide_rules` = "DM02")
    stopifnot(output[["DM-filter_info"]] ==
                sprintf("Charts and issue table show %d of %d issues.",
                        total - hidden, total))

    exported <- utils::read.csv(output[["CROSS-download"]], colClasses = "character")
    stopifnot(identical(exported$issue_id,
                        qc$issues$issue_id[qc$issues$issue_type == "CROSS_DOMAIN"]))

    session$setInputs(flagged_domain = "DM")
    flagged <- utils::read.csv(output$download_flagged)
    expected <- sort(unique(stats::na.omit(qc$issues$row_id[qc$issues$domain == "DM"])))
    stopifnot(identical(flagged$QC_ROW, expected))
  })
}
