#' Check demographics data
#'
#' Run the primary QC checks and DM01--DM03.
#' @param data A DM data frame or tibble.
#' @return A list with \code{issues} and \code{checks} data frames.
#' @export
check_dm <- function(data) {
  check_single_domain(data, "DM")
}

#' Check adverse events data
#'
#' Run the primary QC checks and AE01--AE04.
#' @param data An AE data frame or tibble.
#' @return A list with \code{issues} and \code{checks} data frames.
#' @export
check_ae <- function(data) {
  check_single_domain(data, "AE")
}

#' Check laboratory test results
#'
#' Run the primary QC checks and LB01--LB07.
#' @param data An LB data frame or tibble.
#' @return A list with \code{issues} and \code{checks} data frames.
#' @export
check_lb <- function(data) {
  check_single_domain(data, "LB")
}

check_single_domain <- function(data, domain) {
  validate_qc_input(data, domain)
  primary <- bind_qc(
    check_structure(data, domain),
    check_missing(data, domain),
    check_duplicates(data, domain),
    check_terminology(data, domain),
    check_range(data, domain),
    check_dates(data, domain)
  )
  bind_qc(primary, domain_specific_checks(data, domain, primary))
}

domain_specific_checks <- function(data, domain, primary) {
  switch(domain,
         DM = dm_specific_checks(data),
         AE = ae_specific_checks(data, primary),
         LB = lb_specific_checks(data, primary))
}

domain_has_column <- function(data, name) {
  !is.null(data[[name]]) && is_sdtm_scalar_column(data[[name]])
}

domain_value <- function(data, name) {
  if (domain_has_column(data, name)) data[[name]] else rep(NA_character_, nrow(data))
}

domain_char <- function(data, name) {
  current <- domain_value(data, name)
  if (is.character(current) || is.factor(current)) {
    as.character(current)
  } else {
    rep(NA_character_, nrow(data))
  }
}

domain_populated <- function(values) {
  !is_sdtm_missing(values)
}

# Prefix length and null state before combining fields to avoid delimiter collisions.
domain_key <- function(...) {
  encoded <- lapply(list(...), function(values) {
    values <- enc2utf8(as.character(values))
    ifelse(is.na(values), "-:", paste0(nchar(values, type = "bytes"), ":", values))
  })
  do.call(paste0, encoded)
}

domain_mapping_conflict <- function(group, value) {
  distinct <- !duplicated(domain_key(group, value))
  first_groups <- group[distinct]
  group %in% first_groups[duplicated(first_groups)]
}

domain_observed <- function(data, variables, rows) {
  fields <- lapply(variables, function(name) {
    values <- as.character(domain_value(data, name)[rows])
    paste0(name, "=", ifelse(is.na(values), "<missing>", values))
  })
  do.call(paste, c(fields, sep = "; "))
}

domain_issue_rows <- function(result, rule_id, severity = NULL, variable = NULL) {
  issues <- result$issues
  matches <- issues$rule_id == rule_id
  if (!is.null(severity)) {
    matches <- matches & issues$severity == severity
  }
  if (!is.null(variable)) {
    matches <- matches & issues$variable %in% variable
  }
  unique(issues$row_id[matches & !is.na(issues$row_id)])
}

domain_rule <- function(data, domain, rule_id, variables, evaluate,
                        required = variables, unavailable = FALSE,
                        reason = NA_character_) {
  variable <- paste(variables, collapse = ", ")
  present <- vapply(required, function(name) domain_has_column(data, name), logical(1))
  if (any(!present) || unavailable) {
    missing <- required[!present]
    note <- if (length(missing)) {
      paste("Missing or unusable prerequisite columns:", paste(missing, collapse = ", "))
    } else {
      reason
    }
    return(qc_result(checks = qc_check(rule_id, domain, variable, "SKIPPED",
                                       reason = note)))
  }

  assessment <- evaluate()
  n_evaluated <- sum(assessment$eligible)
  rows <- which(assessment$eligible & assessment$violation)
  n_issues <- length(rows)
  note <- assessment$reason
  if (is.null(note) || is.na(note)) {
    if (n_evaluated == 0L) {
      note <- "No eligible records."
    } else if (n_evaluated < nrow(data)) {
      note <- sprintf("%d records were not eligible for this comparison.",
                      nrow(data) - n_evaluated)
    } else {
      note <- NA_character_
    }
  }

  issues <- qc_issues()
  if (n_issues) {
    observed <- if (is.null(assessment$observed)) {
      domain_observed(data, variables, rows)
    } else {
      assessment$observed[rows]
    }
    severity <- assessment$severity
    expected <- assessment$expected
    message <- assessment$message
    if (length(severity) > 1L) severity <- severity[rows]
    if (length(expected) > 1L) expected <- expected[rows]
    if (length(message) > 1L) message <- message[rows]
    if (is.null(expected)) expected <- qc_rule(rule_id)$expected_value_template
    issues <- qc_issue(data, domain, rule_id, variable, rows,
                       observed = observed, expected = expected,
                       severity = severity, message = message)
  }
  checks <- qc_status(rule_id, domain, variable, n_evaluated, n_issues,
                      reason = note)
  qc_result(issues, checks)
}

dm_specific_checks <- function(data) {
  variables <- c("AGE", "AGEU")
  age <- qc_number(domain_value(data, "AGE"))
  unit <- domain_char(data, "AGEU")
  limits <- unlist(qc_params("DM02")$upper_bounds, use.names = TRUE)
  age_limit <- unname(limits[unit])
  valid_age <- !is.na(age)
  arm_variables <- c("STUDYID", "ARMCD", "ARM")

  bind_qc(
    domain_rule(data, "DM", "DM01", variables, function() {
      list(eligible = valid_age,
           violation = is_sdtm_missing(domain_value(data, "AGEU")),
           expected = "AGEU populated for a valid AGE.",
           message = "AGEU is missing for a valid AGE.")
    }),
    domain_rule(data, "DM", "DM02", variables, function() {
      list(eligible = valid_age & !is.na(age_limit),
           violation = age < 0 | age > age_limit,
           expected = paste0("0 to ", age_limit, " ", unit, " (inclusive)."),
           message = "AGE is outside the project-defined range for AGEU.")
    }),
    domain_rule(data, "DM", "DM03", arm_variables, function() {
      study <- domain_char(data, "STUDYID")
      code <- domain_char(data, "ARMCD")
      arm <- domain_char(data, "ARM")
      eligible <- domain_populated(study) & domain_populated(code) & domain_populated(arm)
      violations <- rep(FALSE, nrow(data))
      violations[eligible] <- domain_mapping_conflict(
        domain_key(study[eligible], code[eligible]), arm[eligible]
      )
      list(eligible = eligible, violation = violations,
           expected = "One planned arm description for each code within a study.",
           message = "The planned arm code has more than one description in this study.")
    })
  )
}

ae_specific_checks <- function(data, primary) {
  criteria <- c("AESDTH", "AESLIFE", "AESHOSP", "AESDISAB", "AESCONG", "AESMIE")
  serious_variables <- c("AESER", "AEOUT", criteria)
  serious_support <- serious_variables[-1L]
  available_support <- any(vapply(serious_support, function(name) {
    domain_has_column(data, name)
  }, logical(1)))
  end_variables <- c("AEOUT", "AEENDTC")
  coding_variables <- c("AETERM", "AEDECOD")
  event_variables <- c("STUDYID", "USUBJID", "AESEQ", "AETERM", "AESTDTC", "AEENDTC")
  aeout <- domain_char(data, "AEOUT")
  outcome_terms <- qc_ct("OUT")$term_submission_value

  bind_qc(
    domain_rule(data, "AE", "AE01", serious_variables, function() {
      aeser <- domain_char(data, "AESER")
      triggers <- lapply(criteria, function(name) domain_char(data, name) %in% "Y")
      names(triggers) <- criteria
      triggers <- c(list(FATAL = aeout %in% "FATAL"), triggers)
      valid_support <- Reduce("|", c(list(aeout %in% outcome_terms),
                                    lapply(criteria, function(name) {
                                      domain_char(data, name) %in% c("Y", "N")
                                    })))
      fired <- Reduce("|", triggers)
      messages <- rep("AESER=N conflicts with", nrow(data))
      for (test in names(triggers)) {
        label <- if (test == "FATAL") "AEOUT=FATAL" else paste0(test, "=Y")
        active <- triggers[[test]]
        messages[active] <- paste0(messages[active], " ", label, ",")
      }
      list(eligible = aeser %in% c("Y", "N") & (aeser %in% "Y" | valid_support),
           violation = aeser %in% "N" & fired,
           expected = "AESER=Y when the outcome is FATAL or a seriousness criterion is met.",
           message = paste0(sub(",$", "", messages), "."))
    }, required = "AESER", unavailable = !available_support,
    reason = "AEOUT and the seriousness criterion columns are unavailable."),
    domain_rule(data, "AE", "AE02", end_variables, function() {
      list(eligible = aeout %in% "RECOVERED/RESOLVED",
           violation = is_sdtm_missing(domain_value(data, "AEENDTC")),
           expected = "AEENDTC populated for a recovered or resolved event.",
           message = "A recovered or resolved event is missing AEENDTC.")
    }),
    domain_rule(data, "AE", "AE03", coding_variables, function() {
      eligible <- domain_populated(domain_char(data, "AETERM"))
      missing_code <- is_sdtm_missing(domain_value(data, "AEDECOD"))
      list(eligible = eligible, violation = missing_code,
           expected = "AEDECOD populated when AETERM is available.",
           message = "AEDECOD is missing for a reported adverse event term.")
    }),
    domain_rule(data, "AE", "AE04", event_variables, function() {
      study <- domain_char(data, "STUDYID")
      subject <- domain_char(data, "USUBJID")
      sequence <- qc_number(domain_value(data, "AESEQ"))
      term <- domain_char(data, "AETERM")
      start <- domain_char(data, "AESTDTC")
      end <- domain_char(data, "AEENDTC")
      end_missing <- is_sdtm_missing(domain_value(data, "AEENDTC"))
      end[end_missing] <- NA_character_
      valid_key <- !(seq_len(nrow(data)) %in% domain_issue_rows(primary, "GEN06"))
      eligible <- domain_populated(study) & domain_populated(subject) &
        !is.na(sequence) & sequence > 0 & sequence == floor(sequence) &
        valid_key & domain_populated(term) &
        sdtm_date_parse(start)$status %in% "valid" &
        (end_missing | sdtm_date_parse(end)$status %in% "valid")
      group <- domain_key(study[eligible], subject[eligible], term[eligible],
                          start[eligible], end[eligible])
      violations <- rep(FALSE, nrow(data))
      violations[eligible] <- domain_mapping_conflict(group, sequence[eligible])
      observed <- if (domain_has_column(data, "AEGRPID")) {
        domain_observed(data, c(event_variables, "AEGRPID"), seq_len(nrow(data)))
      } else {
        NULL
      }
      list(eligible = eligible, violation = violations,
           observed = observed,
           expected = "Review repeated event characteristics across distinct AESEQ values.",
           message = "Potential duplicate adverse event with a distinct sequence number.")
    })
  )
}

lb_specific_checks <- function(data, primary) {
  results <- c("LBORRES", "LBSTRESC", "LBSTRESN")
  available_results <- vapply(results, function(name) {
    domain_has_column(data, name)
  }, logical(1))
  status <- domain_char(data, "LBSTAT")
  derived <- domain_char(data, "LBDRVFL")
  usable_status <- is_sdtm_missing(domain_value(data, "LBSTAT")) |
    status %in% "NOT DONE"
  usable_derivation <- is_sdtm_missing(domain_value(data, "LBDRVFL")) |
    derived %in% "Y"
  completed <- usable_status & !(status %in% "NOT DONE")
  derived_check_available <- any(available_results[-1L]) &&
    any(completed & derived %in% "Y")
  original_check_unavailable <- !available_results[1L] &&
    any(completed & usable_derivation & !(derived %in% "Y")) &&
    !derived_check_available
  original <- domain_value(data, "LBORRES")
  standard_c_raw <- domain_value(data, "LBSTRESC")
  standard_n_raw <- domain_value(data, "LBSTRESN")
  standard_c <- qc_number(domain_char(data, "LBSTRESC"))
  standard_n <- qc_number(standard_n_raw)
  lower <- qc_number(domain_value(data, "LBSTNRLO"))
  upper <- qc_number(domain_value(data, "LBSTNRHI"))
  reference_columns <- c("LBSTNRLO", "LBSTNRHI")
  eligible_range <- !is.na(lower) & !is.na(upper)

  standard_consistency <- domain_rule(data, "LB", "LB04", c("LBSTRESC", "LBSTRESN"),
    function() {
      both_numeric <- !is.na(standard_c) & !is.na(standard_n)
      missing_numeric <- !is.na(standard_c) & is_sdtm_missing(standard_n_raw)
      missing_character <- !is.na(standard_n) & is_sdtm_missing(standard_c_raw)
      tolerance <- qc_params("LB04")$relative_tolerance
      mismatch <- both_numeric & abs(standard_c - standard_n) >
        tolerance * pmax(1, abs(standard_c), abs(standard_n), na.rm = TRUE)
      mismatch[is.na(mismatch)] <- FALSE
      list(eligible = completed & (both_numeric | missing_numeric | missing_character),
           violation = mismatch | missing_numeric | missing_character,
           expected = "Both numeric result representations present and within tolerance.",
           severity = ifelse(mismatch, "ERROR", "WARNING"),
           message = ifelse(mismatch,
                            "The standardized numeric results disagree beyond tolerance.",
                            "One standardized result representation is missing."))
    })

  bind_qc(
    lb_mapping_check(data, primary),
    domain_rule(data, "LB", "LB02", c("LBSTAT", results), function() {
      populated <- Reduce("|", lapply(results[available_results], function(name) {
        domain_populated(domain_value(data, name))
      }))
      list(eligible = status %in% "NOT DONE", violation = populated,
           expected = "No results populated for a test marked NOT DONE.",
           message = "A test marked NOT DONE contains one or more laboratory results.")
    }, required = "LBSTAT", unavailable = !any(available_results),
    reason = "No laboratory result columns are available."),
    domain_rule(data, "LB", "LB03", c("LBSTAT", "LBDRVFL", results), function() {
      is_derived <- derived %in% "Y"
      missing_original <- is_sdtm_missing(original)
      no_standard_result <- is_sdtm_missing(standard_c_raw) & is.na(standard_n)
      eligible <- completed & usable_derivation &
        (available_results[1L] | (is_derived & any(available_results[-1L])))
      list(eligible = eligible,
           violation = missing_original & (!is_derived | no_standard_result),
           expected = "Original result, or an original or standardized result for a derived test.",
           message = ifelse(is_derived,
             "No original or standardized result is available for a derived test.",
             "An original result is missing for a laboratory test not marked NOT DONE."))
    }, required = character(),
    unavailable = !any(available_results) || original_check_unavailable,
    reason = "No usable original-result column or derived-result comparison is available."),
    standard_consistency,
    domain_rule(data, "LB", "LB05", reference_columns, function() {
      list(eligible = eligible_range, violation = lower > upper,
           expected = "The lower reference limit is at or below the upper limit.",
           message = "The standard lower reference limit exceeds the upper limit.")
    }),
    domain_rule(data, "LB", "LB06", c("LBSTRESN", reference_columns, "LBNRIND"),
    function() {
      indicator <- domain_char(data, "LBNRIND")
      inconsistent_pair <- seq_len(nrow(data)) %in%
        domain_issue_rows(standard_consistency, "LB04")
      qualitative <- domain_populated(standard_c_raw) & is.na(standard_c)
      eligible <- completed & !is.na(standard_n) & eligible_range &
        lower <= upper & indicator %in% c("LOW", "NORMAL", "HIGH") &
        !inconsistent_pair & !qualitative
      expected <- ifelse(standard_n < lower, "LOW",
                         ifelse(standard_n > upper, "HIGH", "NORMAL"))
      list(eligible = eligible, violation = indicator != expected,
           expected = expected,
           message = "LBNRIND disagrees with the two-sided standardized reference range.")
    }),
    domain_rule(data, "LB", "LB07", c("LBTESTCD", "LBSTRESN", "LBSTRESU"),
    function() {
      unit_required <- unlist(qc_params("LB07")$unit_required_tests)
      list(eligible = completed & !is.na(standard_n) &
             domain_char(data, "LBTESTCD") %in% unit_required,
           violation = is_sdtm_missing(domain_value(data, "LBSTRESU")),
           expected = "Standard units populated for the selected numeric test result.",
           message = "LBSTRESU is missing for a selected test requiring standard units.")
    })
  )
}

lb_mapping_check <- function(data, primary) {
  domain_rule(data, "LB", "LB01", c("LBTESTCD", "LBTEST"), function() {
    code <- domain_char(data, "LBTESTCD")
    name <- domain_char(data, "LBTEST")
    study <- domain_char(data, "STUDYID")
    codes <- qc_ct("LBTESTCD")
    official_names <- qc_ct("LBTEST")
    official <- code %in% codes$term_submission_value
    usable <- !(seq_len(nrow(data)) %in% domain_issue_rows(
      primary, "GEN07", severity = "ERROR", variable = "LBTESTCD"
    ))
    complete <- usable & domain_populated(code) & domain_populated(name)
    eligible_standard <- complete & official
    eligible_extension <- complete & !official & domain_populated(study)
    expected_by_code <- split(official_names$term_submission_value,
                              official_names$term_nci_code)
    code_by_value <- stats::setNames(codes$term_nci_code, codes$term_submission_value)
    allowed <- expected_by_code[unname(code_by_value[code[eligible_standard]])]
    observed_standard <- name[eligible_standard]
    names_match <- vapply(seq_along(allowed), function(i) {
      observed_standard[i] %in% allowed[[i]]
    }, logical(1))
    expected <- rep("One laboratory test name per extension code within a study.",
                    nrow(data))
    expected[eligible_standard] <- vapply(allowed, paste, character(1), collapse = " | ")
    violations <- rep(FALSE, nrow(data))
    violations[eligible_standard] <- !names_match
    violations[eligible_extension] <- domain_mapping_conflict(
      domain_key(study[eligible_extension], code[eligible_extension]), name[eligible_extension]
    )
    list(eligible = eligible_standard | eligible_extension, violation = violations,
         expected = expected, severity = ifelse(official, "ERROR", "WARNING"),
         message = ifelse(official,
           "The test name does not match the official mapping for this laboratory test code.",
           "The extension code has more than one test name within this study."))
  })
}
