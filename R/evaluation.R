#' Apply a reproducible SDTM error injection plan
#'
#' Apply explicit modifications to copies of the datasets. The plan records
#' changes independently of expected violations; no QC rules create truth.
#'
#' @param datasets A named list of reference DM, AE, or LB data frames.
#' @param edits A data frame with domain and operation columns and, where
#'   needed, row_id, variable, and value. Operations are set_value,
#'   duplicate_row, drop_row, and drop_column. Row IDs always refer to the
#'   original dataset. Duplicate rows are appended. Use a list column for
#'   mixed replacement types and NA to inject a missing value.
#' @param ground_truth Optional independent expected violations. See
#'   [evaluate_qc()] for the required columns.
#' @return A list with datasets, injection_log, row_mapping, and ground_truth.
#'   Row mapping retains original provenance for duplicate and removed rows.
#' @export
inject_errors <- function(datasets, edits, ground_truth = NULL) {
  validate_qc_datasets(datasets)
  if (!is.data.frame(edits) || !all(c("domain", "operation") %in% names(edits))) {
    stop("edits must be a data frame with domain and operation columns.",
         call. = FALSE)
  }
  if (!is.null(ground_truth)) validate_evaluation_table(ground_truth, "ground_truth")

  original_mapping <- function(domain) {
    rows <- seq_len(nrow(datasets[[domain]]))
    data.frame(
      domain = rep(domain, length(rows)),
      stable_record_id = sprintf("%s:%06d", domain, rows),
      reference_row_id = rows,
      corrupted_row_id = rows
    )
  }
  mapping <- stats::setNames(lapply(names(datasets), original_mapping), names(datasets))
  log <- data.frame(
    error_id = sprintf("INJECTION%06d", seq_len(nrow(edits))),
    domain = as.character(edits$domain),
    operation = as.character(edits$operation),
    reference_row_id = rep(NA_integer_, nrow(edits)),
    stable_record_id = rep(NA_character_, nrow(edits)),
    variable = rep(NA_character_, nrow(edits)),
    stringsAsFactors = FALSE
  )
  log$previous_value <- rep(list(NULL), nrow(edits))
  log$new_value <- rep(list(NULL), nrow(edits))
  for (i in seq_len(nrow(edits))) {
    domain <- log$domain[i]
    op <- log$operation[i]
    context <- paste0("Edit ", i, ": ")
    if (!domain %in% names(datasets)) {
      stop(context, "domain was not provided in datasets.", call. = FALSE)
    }
    if (!op %in% c("set_value", "duplicate_row", "drop_row", "drop_column")) {
      stop(context, "unknown operation: ", op, ".", call. = FALSE)
    }
    data <- datasets[[domain]]
    rows <- mapping[[domain]]

    if (op != "drop_column") {
      row <- if ("row_id" %in% names(edits)) edits$row_id[[i]] else NA
      if (length(row) != 1L || !valid_evaluation_rows(row, allow_missing = FALSE)) {
        stop(context, "row_id must identify an original record.", call. = FALSE)
      }
      map_row <- match(row, rows$reference_row_id)
      if (is.na(map_row)) {
        stop(context, "row_id must identify an original record.", call. = FALSE)
      }
      current_row <- rows$corrupted_row_id[map_row]
      if (is.na(current_row)) {
        stop(context, "the original record was already removed.", call. = FALSE)
      }
      log$reference_row_id[i] <- as.integer(row)
      log$stable_record_id[i] <- rows$stable_record_id[map_row]
    }

    if (op %in% c("set_value", "drop_column")) {
      variable <- if ("variable" %in% names(edits)) edits$variable[[i]] else NA
      if (length(variable) != 1L || !variable %in% names(data)) {
        stop(context, "variable must identify an available column.", call. = FALSE)
      }
      variable <- as.character(variable)
      log$variable[i] <- variable
    }

    if (op == "set_value") {
      replacement <- if ("value" %in% names(edits)) edits$value[[i]] else NULL
      if (!is.atomic(replacement) || length(replacement) != 1L) {
        stop(context, "provide one atomic replacement value.", call. = FALSE)
      }
      column <- data[[variable]]
      if (!is_sdtm_scalar_column(column)) {
        stop(context, "the selected column must contain one value per record.",
             call. = FALSE)
      }
      log$previous_value[i] <- list(column[current_row])
      if (is.factor(column)) column <- as.character(column)
      column[current_row] <- replacement
      data[[variable]] <- column
      log$new_value[i] <- list(column[current_row])
    } else if (op == "duplicate_row") {
      copied <- data[current_row, , drop = FALSE]
      data <- rbind(data, copied)
      new_id <- paste0(rows$stable_record_id[map_row], ":dup", i)
      rows <- rbind(rows, data.frame(
        domain = domain, stable_record_id = new_id,
        reference_row_id = as.integer(row), corrupted_row_id = nrow(data)
      ))
      log$stable_record_id[i] <- new_id
      log$new_value[i] <- list(copied)
    } else if (op == "drop_row") {
      log$previous_value[i] <- list(data[current_row, , drop = FALSE])
      data <- data[-current_row, , drop = FALSE]
      after <- which(rows$corrupted_row_id > current_row)
      rows$corrupted_row_id[after] <- rows$corrupted_row_id[after] - 1L
      rows$corrupted_row_id[map_row] <- NA_integer_
    } else {
      log$previous_value[i] <- list(data[[variable]])
      data[[variable]] <- NULL
    }
    datasets[[domain]] <- data
    mapping[[domain]] <- rows
  }
  row_mapping <- do.call(rbind, unname(mapping))
  log$corrupted_row_id <- row_mapping$corrupted_row_id[
    match(log$stable_record_id, row_mapping$stable_record_id)
  ]
  list(datasets = datasets, injection_log = log, row_mapping = row_mapping,
       ground_truth = ground_truth)
}

#' Evaluate QC findings against independently defined violations
#'
#' Match detected and expected issues one-to-one by rule, domain, affected
#' variables, and row location. An independent baseline can exclude
#' pre-existing issues.
#'
#' @param qc_results The result from [run_qc()], or its issues data frame.
#' @param ground_truth An expected-violations data frame with rule_id, domain,
#'   variable, and optional row_id or stable_record_id. Row IDs refer to the
#'   corrupted input. Leave both row IDs missing for column-level checks.
#'   For dataset-level checks, also use NA for variable. Alternatively, pass
#'   the output of [inject_errors()] containing ground truth.
#' @param row_mapping Optional stable row mapping from [inject_errors()].
#' @param baseline Independently documented pre-existing violations using
#'   the same fields and location conventions as ground_truth.
#' @return Overall, rule, and domain metrics, matched issue indices, false
#'   positives and negatives, and detections excluded by the baseline.
#'   Undefined precision, recall, and F1 are missing values.
#' @export
evaluate_qc <- function(qc_results, ground_truth, row_mapping = NULL,
                        baseline = NULL) {
  issues <- qc_results
  if (is.list(qc_results) && !is.data.frame(qc_results)) issues <- qc_results$issues
  if (is.list(ground_truth) && !is.data.frame(ground_truth) &&
      "ground_truth" %in% names(ground_truth)) {
    if (is.null(row_mapping)) row_mapping <- ground_truth$row_mapping
    ground_truth <- ground_truth$ground_truth
  }
  detected <- evaluation_keys(issues, row_mapping, "detected issues")
  expected <- evaluation_keys(ground_truth, row_mapping, "ground_truth")
  excluded <- rep(FALSE, nrow(issues))
  if (!is.null(baseline)) {
    prior <- evaluation_keys(baseline, row_mapping, "baseline")
    excluded <- evaluation_occurrences(detected) %in% evaluation_occurrences(prior)
  }
  candidate <- which(!excluded)
  matches <- match(evaluation_occurrences(detected[candidate]),
                   evaluation_occurrences(expected))
  paired <- !is.na(matches)
  tp <- candidate[paired]
  fp <- candidate[!paired]
  fn <- setdiff(seq_len(nrow(ground_truth)), matches[paired])

  grouped <- function(field) {
    levels <- unique(c(as.character(issues[[field]][candidate]),
                       as.character(ground_truth[[field]])))
    data.frame(
      stats::setNames(list(levels), field),
      evaluation_metrics(tabulate(match(issues[[field]][tp], levels), length(levels)),
                         tabulate(match(issues[[field]][fp], levels), length(levels)),
                         tabulate(match(ground_truth[[field]][fn], levels), length(levels)))
    )
  }
  list(
    overall = evaluation_metrics(length(tp), length(fp), length(fn)),
    by_rule = grouped("rule_id"),
    by_domain = grouped("domain"),
    matched = data.frame(detected_index = tp, ground_truth_index = matches[paired]),
    false_positives = issues[fp, , drop = FALSE],
    false_negatives = ground_truth[fn, , drop = FALSE],
    baseline_detections = issues[excluded, , drop = FALSE]
  )
}

validate_evaluation_table <- function(table, label) {
  required <- c("rule_id", "domain", "variable")
  if (!is.data.frame(table) || !all(required %in% names(table))) {
    stop(label, " must be a data frame with rule_id, domain, and variable.",
         call. = FALSE)
  }
  if (any(is_sdtm_missing(as.character(table$rule_id))) ||
      any(!table$domain %in% qc_domains)) {
    stop(label, " must contain non-missing rule IDs and supported domains.",
         call. = FALSE)
  }
}

valid_evaluation_rows <- function(rows, allow_missing = TRUE) {
  if (!is.numeric(rows) || any(is.nan(rows))) return(FALSE)
  present <- !is.na(rows)
  (allow_missing || all(present)) &&
    all(is.finite(rows[present]) & rows[present] > 0 &
          rows[present] <= .Machine$integer.max &
          rows[present] == floor(rows[present]))
}

evaluation_keys <- function(table, mapping, label) {
  validate_evaluation_table(table, label)
  rows <- if ("row_id" %in% names(table)) table$row_id else rep(NA_integer_, nrow(table))
  if (is.logical(rows) && all(is.na(rows))) rows <- as.integer(rows)
  if (!valid_evaluation_rows(rows)) {
    stop(label, " row_id must contain positive integers or missing values.",
         call. = FALSE)
  }
  if ("stable_record_id" %in% names(table)) {
    stable <- as.character(table$stable_record_id)
    use_id <- !is_sdtm_missing(stable)
    if (any(use_id)) {
      mapping_cols <- c("domain", "stable_record_id", "corrupted_row_id")
      if (!is.data.frame(mapping) || !all(mapping_cols %in% names(mapping)) ||
          anyDuplicated(mapping[c("domain", "stable_record_id")])) {
        stop("Provide a valid row_mapping for stable record matching.", call. = FALSE)
      }
      mapped <- match(evaluation_key(table$domain[use_id], stable[use_id]),
                      evaluation_key(mapping$domain, mapping$stable_record_id))
      positions <- mapping$corrupted_row_id[mapped]
      if (anyNA(positions) || !valid_evaluation_rows(positions) ||
          any(!is.na(rows[use_id]) & rows[use_id] != positions)) {
        stop(label, " has stable record IDs that are missing, removed, or inconsistent.",
             call. = FALSE)
      }
      rows[use_id] <- positions
    }
  }

  variable <- as.character(table$variable)
  variable[is_sdtm_missing(variable)] <- NA_character_
  populated <- !is.na(variable)
  variable[populated] <- vapply(strsplit(variable[populated], ","), function(parts) {
    paste(sort(trimws(parts)), collapse = ", ")
  }, character(1))
  evaluation_key(table$rule_id, table$domain, variable, as.integer(rows))
}

evaluation_key <- function(...) {
  parts <- list(...)
  if (!length(parts[[1L]])) return(character())
  fields <- lapply(parts, function(part) {
    missing <- is.na(part)
    part <- enc2utf8(as.character(part))
    field <- paste0(nchar(part, type = "bytes"), ":", part)
    field[missing] <- "-1:"
    field
  })
  do.call(paste0, fields)
}

evaluation_occurrences <- function(keys) {
  if (!length(keys)) return(character())
  paste0(keys, "#", stats::ave(seq_along(keys), keys, FUN = seq_along))
}

evaluation_metrics <- function(tp, fp, fn) {
  ratio <- function(numerator, denominator) {
    out <- rep(NA_real_, length(numerator))
    defined <- denominator > 0L
    out[defined] <- numerator[defined] / denominator[defined]
    out
  }
  data.frame(
    n_true_positive = as.integer(tp),
    n_false_positive = as.integer(fp),
    n_false_negative = as.integer(fn),
    precision = ratio(tp, tp + fp),
    recall = ratio(tp, tp + fn),
    f1 = ratio(2 * tp, 2 * tp + fp + fn)
  )
}
