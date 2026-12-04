#' Check relationships among SDTM domains
#'
#' Check the single-study assumption (CD03) and compare AE and LB subject
#' keys with DM (CD01 and CD02). A submitted AE or LB dataset can be checked
#' independently when DM is unavailable.
#'
#' @param datasets A nonempty named list of DM, AE, or LB data frames or tibbles.
#' @return A list with \code{issues} and \code{checks} data frames.
#' @export
check_cross_domain <- function(datasets) {
  validate_qc_datasets(datasets)
  study <- check_single_study(datasets)
  bind_qc(
    study$result,
    check_subject_reference(datasets, "AE", "CD01", study$excluded$AE),
    check_subject_reference(datasets, "LB", "CD02", study$excluded$LB)
  )
}

check_single_study <- function(datasets) {
  ids <- lapply(datasets, domain_char, name = "STUDYID")
  available <- lapply(ids, domain_populated)
  distinct <- Map(function(values, eligible) unique(values[eligible]), ids, available)
  dm_ids <- distinct[["DM"]]
  reference <- if (length(dm_ids) == 1L) dm_ids else NULL
  comparable <- distinct[lengths(distinct) > 0L]
  cross_mismatch <- character()
  if (is.null(reference) && length(comparable) > 1L) {
    # With no unique DM reference, only disjoint study-ID sets prove a
    # cross-dataset discrepancy. A mixed dataset also gets its own check.
    for (domain in names(comparable)) {
      other <- comparable[setdiff(names(comparable), domain)]
      disjoint <- vapply(other, function(ids) {
        !any(comparable[[domain]] %in% ids)
      }, logical(1))
      if (any(disjoint)) cross_mismatch <- c(cross_mismatch, domain)
    }
  }
  results <- list()
  excluded <- list(AE = integer(), LB = integer())

  for (domain in names(datasets)) {
    data <- datasets[[domain]]
    if (!domain_has_column(data, "STUDYID")) {
      results[[domain]] <- qc_result(checks = qc_check(
        "CD03", domain, "STUDYID", "SKIPPED",
        reason = "STUDYID is absent or is not a scalar column."
      ))
      next
    }

    values <- ids[[domain]]
    n_evaluated <- sum(available[[domain]])
    distinct_ids <- distinct[[domain]]
    issues <- qc_issues()
    if (!is.null(reference)) {
      wrong <- which(available[[domain]] & values != reference)
      if (domain %in% names(excluded)) excluded[[domain]] <- wrong
      if (length(wrong)) {
        issues <- qc_issue(data, domain, "CD03", "STUDYID", wrong,
                           observed = values[wrong], expected = reference,
                           message = "STUDYID differs from the unique value in DM.")
      }
    } else if (length(distinct_ids) > 1L) {
      issues <- qc_issue(
        data, domain, "CD03", "STUDYID",
        observed = paste(distinct_ids, collapse = " | "),
        expected = "One STUDYID per submitted dataset.",
        message = "This dataset contains more than one non-missing STUDYID."
      )
    } else if (domain %in% cross_mismatch) {
      values_by_domain <- vapply(comparable, paste, character(1), collapse = " | ")
      observed <- paste(paste(names(values_by_domain), values_by_domain, sep = "="),
                        collapse = "; ")
      issues <- qc_issue(
        data, domain, "CD03", "STUDYID", observed = observed,
        expected = "A consistent STUDYID across submitted datasets.",
        message = "The submitted datasets disagree on STUDYID and no unique DM reference is available."
      )
    }

    reason <- if (n_evaluated == 0L) {
      "No usable non-missing STUDYID values."
    } else if (n_evaluated < length(values)) {
      sprintf("%d records had no usable STUDYID.", length(values) - n_evaluated)
    } else {
      NA_character_
    }
    results[[domain]] <- qc_result(
      issues, qc_status("CD03", domain, "STUDYID", n_evaluated, nrow(issues), reason)
    )
  }

  list(result = do.call(bind_qc, unname(results)), excluded = excluded)
}

check_subject_reference <- function(datasets, domain, rule_id, excluded_rows) {
  key_names <- c("STUDYID", "USUBJID")
  variable <- paste(key_names, collapse = ", ")
  target <- datasets[[domain]]
  dm <- datasets[["DM"]]
  if (is.null(target)) {
    return(qc_result(checks = qc_check(
      rule_id, domain, variable, "NOT_APPLICABLE", n_evaluated = 0L,
      reason = paste(domain, "was not submitted.")
    )))
  }
  if (is.null(dm)) {
    return(qc_result(checks = qc_check(rule_id, domain, variable, "SKIPPED",
                                       reason = "DM was not submitted.")))
  }
  dm_usable <- vapply(key_names, function(name) domain_has_column(dm, name), logical(1))
  dm_study <- domain_char(dm, "STUDYID")
  dm_subject <- domain_char(dm, "USUBJID")
  dm_eligible <- domain_populated(dm_study) & domain_populated(dm_subject)

  if (any(!dm_usable)) {
    reason <- paste("Missing or unusable DM key columns:",
                    paste(key_names[!dm_usable], collapse = ", "))
  } else {
    reason <- "DM contains no usable subject keys."
  }
  domain_rule(target, domain, rule_id, key_names, function() {
    study <- domain_char(target, "STUDYID")
    subject <- domain_char(target, "USUBJID")
    dm_keys <- domain_key(dm_study[dm_eligible], dm_subject[dm_eligible])
    eligible <- domain_populated(study) & domain_populated(subject) &
      !(seq_len(nrow(target)) %in% excluded_rows)
    note <- if (length(excluded_rows)) {
      "Records with a confirmed study identifier mismatch under CD03 were excluded."
    } else {
      NA_character_
    }
    list(eligible = eligible,
         violation = !(domain_key(study, subject) %in% dm_keys),
         reason = note, expected = "A matching STUDYID and USUBJID in DM.",
         message = paste(domain, "subject key was not found in DM."))
  }, unavailable = !any(dm_eligible), reason = reason)
}
