#' Check SDTM date representations and chronological order
#'
#' Apply GEN09 to selected SDTM dates and GEN10 to the defined DM and AE
#' start/end pairs. Partial dates describe intervals. A chronological issue
#' is reported only when every possible end precedes every possible start.
#' Complete date-times with explicit offsets are compared in UTC. A pair
#' with an explicit offset on only one side is not compared.
#'
#' @inheritParams check_structure
#' @return A named list containing the \code{issues} and \code{checks} data frames.
#' @export
check_dates <- function(data, domain) {
  validate_qc_input(data, domain)
  variables <- unlist(qc_params("GEN09")$date_variables[[domain]], use.names = FALSE)
  order_pair <- unlist(qc_params("GEN10")$pairs[[domain]], use.names = FALSE)
  format_results <- vector("list", length(variables))
  parsed <- vector("list", length(variables))

  for (i in seq_along(variables)) {
    variable <- variables[i]
    values <- data[[variable]]
    if (length(primary_unavailable(data, variable))) {
      format_results[[i]] <- primary_skip(
        "GEN09", domain, variable, primary_unavailable_reason(variable)
      )
      next
    }
    if (!is.character(values) && !is.factor(values)) {
      format_results[[i]] <- primary_skip(
        "GEN09", domain, variable, "Date/time values are not character."
      )
      next
    }

    dates <- sdtm_date_parse(values)
    parsed[[i]] <- dates
    rows <- which(dates$status == "invalid")
    eligible <- dates$status %in% c("valid", "invalid")
    n_unsupported <- sum(dates$status == "unsupported")
    reason <- primary_excluded_reason(n_unsupported, "unsupported SDTM date/time forms")
    format_results[[i]] <- primary_record_result(
      data, domain, "GEN09", variable, eligible, rows, as.character(values[rows]),
      "Valid SDTM ISO 8601 date or date-time", reason = reason
    )
  }

  if (!length(order_pair)) {
    date_order <- qc_result(checks = qc_status(
      "GEN10", domain, NA_character_, 0L, 0L, "No start/end date pair is defined for LB."
    ))
  } else {
    pair <- paste(order_pair, collapse = ", ")
    order_idx <- match(order_pair, variables)
    if (length(order_idx) != 2L || anyNA(order_idx)) {
      stop("Chronology metadata must define one validated date pair per domain.",
           call. = FALSE)
    }
    dates_pair <- parsed[order_idx]
    missing <- vapply(dates_pair, is.null, logical(1))
    if (any(missing)) {
      date_order <- primary_skip("GEN10", domain, pair,
                                 primary_unavailable_reason(order_pair[missing]))
    } else {
      start <- dates_pair[[1L]]
      end <- dates_pair[[2L]]
      comparable <- start$status == "valid" & end$status == "valid" &
        start$zoned == end$zoned
      # Interval upper bounds are exclusive except when the value is an exact instant.
      end_before_start <- end$upper < start$lower |
        (end$upper == start$lower &
           (end$fraction < start$fraction |
              (!end$exact & end$fraction == start$fraction)))
      violation <- comparable & end_before_start
      ordered <- comparable & (end$lower > start$upper |
                                 (end$lower == start$upper &
                                    end$fraction >= start$fraction))
      rows <- which(violation)
      reason <- if (sum(!comparable) || sum(comparable & !(violation | ordered))) {
        sprintf(
          "%d pair(s) excluded because of missing, invalid, unsupported, or incomparable values. %d ordering(s) are indeterminate.",
          sum(!comparable), sum(comparable & !(violation | ordered))
        )
      } else {
        NA_character_
      }
      date_order <- primary_record_result(
        data, domain, "GEN10", pair, violation | ordered, rows,
        primary_row_values(data, order_pair, rows),
        "End date/time not definitely before start date/time", reason = reason
      )
    }
  }
  do.call(bind_qc, c(format_results, list(date_order)))
}

sdtm_date_parse <- function(values) {
  text <- as.character(values)
  text[is_sdtm_missing(values)] <- NA_character_
  unique_text <- unique(text)
  parsed <- sdtm_date_atomic(unique_text)

  # The v1 comparison profile recognizes interval syntax and documents it as
  # unsupported. Do not excuse malformed endpoints as unsupported intervals.
  intervals <- which(parsed$status == "invalid" & grepl("/", unique_text, fixed = TRUE))
  if (length(intervals)) {
    parsed$status[intervals] <- vapply(unique_text[intervals], function(x) {
      if (!grepl("^[^/]+/[^/]+$", x, perl = TRUE)) return("invalid")
      endpoints <- strsplit(x, "/", fixed = TRUE)[[1L]]
      endpoint_dates <- sdtm_date_atomic(endpoints)$status %in% c("valid", "unsupported")
      duration <- vapply(endpoints, sdtm_date_duration, logical(1))
      if (all(endpoint_dates) || (sum(endpoint_dates) == 1L && sum(duration) == 1L)) {
        "unsupported"
      } else {
        "invalid"
      }
    }, character(1))
  }
  parsed <- parsed[match(text, unique_text), , drop = FALSE]
  rownames(parsed) <- NULL
  parsed
}

sdtm_date_atomic <- function(text) {
  pattern <- paste0(
    "\\A([0-9]{4}|-)(?:-([0-9]{2}|-)(?:-([0-9]{2}|-))?)?",
    "(?:T([0-9]{2}|-)(?::([0-9]{2}|-)(?::([0-9]{2}|-)",
    "(?:\\.([0-9]+))?)?)?(Z|[+-][0-9]{2}:[0-9]{2})?)?\\z"
  )
  names <- c("year", "month", "day", "hour", "minute", "second", "fraction", "zone")
  prototype <- as.data.frame(stats::setNames(rep(list(character()), length(names)), names))
  tokens <- utils::strcapture(pattern, text, prototype, perl = TRUE)
  status <- rep("invalid", length(text))
  status[is.na(text)] <- "missing"

  matches <- !is.na(tokens$year)
  present <- !is.na(tokens) & tokens != ""
  present_idx <- max.col(present[, 1:6, drop = FALSE], ties.method = "last")
  masked <- as.matrix(tokens[, 1:6, drop = FALSE]) == "-"
  masked[is.na(masked)] <- FALSE
  ends_with_mask <- masked[cbind(seq_along(text), present_idx)]
  numbers <- lapply(tokens[1:6], function(x) suppressWarnings(as.integer(x)))

  year <- numbers$year
  month <- numbers$month
  day <- numbers$day
  hour <- numbers$hour
  minute <- numbers$minute
  second <- numbers$second
  # A missing year can include a leap year. An unknown month can have 31 days.
  safe_year <- ifelse(is.na(year), 2000L, year)
  leap <- safe_year %% 4L == 0L & (safe_year %% 100L != 0L | safe_year %% 400L == 0L)
  month_days <- c(31L, 28L, 31L, 30L, 31L, 30L, 31L, 31L, 30L, 31L, 30L, 31L)
  max_day <- month_days[ifelse(is.na(month) | month < 1L | month > 12L, 1L, month)] +
    as.integer(!is.na(month) & month == 2L & leap)
  zoned <- present[, "zone"]
  explicit_offset <- zoned & !tokens$zone %in% "Z"
  offset <- numeric(length(text))
  offset_hour <- as.integer(substr(tokens$zone[explicit_offset], 2L, 3L))
  offset_minute <- as.integer(substr(tokens$zone[explicit_offset], 5L, 6L))
  offset[explicit_offset] <- (offset_hour * 3600 + offset_minute * 60) *
    ifelse(startsWith(tokens$zone[explicit_offset], "-"), -1, 1)

  valid <- matches & !ends_with_mask &
    (is.na(month) | (month >= 1L & month <= 12L)) &
    (is.na(day) | (day >= 1L & day <= max_day)) &
    (!present[, "hour"] | present[, "day"]) &
    (is.na(hour) | hour <= 23L) &
    (is.na(minute) | minute <= 59L) &
    (is.na(second) | second <= 59L) &
    (!present[, "fraction"] | !is.na(second))
  valid[which(explicit_offset)[offset_hour > 23L | offset_minute > 59L]] <- FALSE

  has_mask <- rowSums(masked) > 0L
  status[which(valid & has_mask)] <- "unsupported"
  resolved <- which(valid & !has_mask)
  status[resolved] <- "valid"
  lower <- upper <- rep(NA_real_, length(text))
  exact <- rep(FALSE, length(text))
  fraction <- rep("", length(text))
  if (length(resolved)) {
    r <- resolved
    day_text <- sprintf("%04d-%02d-%02d", year[r], ifelse(is.na(month[r]), 1L, month[r]),
                        ifelse(is.na(day[r]), 1L, day[r]))
    epoch <- as.numeric(as.Date(day_text, format = "%Y-%m-%d")) * 86400
    # Keep fractional digits separate from epoch seconds to avoid precision
    # loss for close instants. Removing trailing zeros makes lexical ordering
    # equivalent to numeric ordering for the remaining decimal digits.
    fraction[r] <- sub("0+$", "", tokens$fraction[r])
    lower[r] <- epoch + ifelse(is.na(hour[r]), 0L, hour[r]) * 3600 +
      ifelse(is.na(minute[r]), 0L, minute[r]) * 60 +
      ifelse(is.na(second[r]), 0L, second[r]) - offset[r]
    span <- ifelse(is.na(month[r]), (365L + leap[r]) * 86400,
                   ifelse(is.na(day[r]), max_day[r] * 86400,
                          ifelse(is.na(hour[r]), 86400,
                                 ifelse(is.na(minute[r]), 3600,
                                        ifelse(is.na(second[r]), 60, 0)))))
    upper[r] <- lower[r] + span
    exact[r] <- span == 0
  }
  data.frame(status = status, lower = lower, upper = upper, fraction = fraction,
             exact = exact, zoned = zoned, stringsAsFactors = FALSE)
}

sdtm_date_duration <- function(x) {
  units <- "(?:[0-9]+(?:\\.[0-9]+)?)"
  pattern <- paste0("\\AP(?=\\d|T\\d)(?:", units, "W|(?:", units, "Y)?(?:",
                    units, "M)?(?:", units, "D)?(?:T(?=\\d)(?:", units,
                    "H)?(?:", units, "M)?(?:", units, "S)?)?)\\z")
  grepl(pattern, x, perl = TRUE)
}
