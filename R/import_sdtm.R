#' Import one SDTM dataset from CSV
#'
#' Read a UTF-8 comma-separated file into a tibble with character columns.
#' Column names, row order, and nonempty values are preserved. Empty fields
#' become missing values, including quoted empty fields. Literal values such
#' as "NA" and "NULL" and fields containing only whitespace are kept as text.
#'
#' @param file Path to a local CSV file with a header row.
#' @return A tibble. Malformed CSV and empty or duplicate column names
#'   produce errors.
#' @export
import_sdtm <- function(file) {
  if (!is.character(file) || length(file) != 1L || is.na(file) ||
      !nzchar(file)) {
    stop("file must be one path to a local CSV file.", call. = FALSE)
  }
  file <- path.expand(file)
  if (!grepl("\\.csv$", file, ignore.case = TRUE)) {
    stop("file must have a .csv extension.", call. = FALSE)
  }
  if (!file.exists(file) || dir.exists(file)) {
    stop("CSV file does not exist or is not a file: ", file, call. = FALSE)
  }

  bytes <- readr::read_file_raw(file)
  if (any(bytes == as.raw(0))) {
    stop("CSV file contains a NUL byte.", call. = FALSE)
  }
  csv <- rawToChar(bytes)
  Encoding(csv) <- "UTF-8"
  if (!validUTF8(csv)) {
    stop("CSV file must be valid UTF-8.", call. = FALSE)
  }
  csv <- sub("^\ufeff", "", csv)
  records <- count_csv_records(csv)

  data <- suppressWarnings(readr::with_edition(2L, readr::read_csv(
    I(csv),
    col_types = readr::cols(.default = readr::col_character()),
    na = "",
    trim_ws = FALSE,
    name_repair = "minimal",
    skip_empty_rows = FALSE,
    num_threads = 1L,
    show_col_types = FALSE,
    progress = FALSE,
    lazy = FALSE
  )))

  problems <- readr::problems(data)
  if (nrow(problems)) {
    stop(sprintf(
      "Malformed CSV at record %d: expected %s; found %s.",
      problems$row[1L], problems$expected[1L], problems$actual[1L]
    ), call. = FALSE)
  }
  validate_sdtm_column_names(data)
  if (nrow(data) != records - 1L) {
    stop("Malformed CSV: the number of parsed rows does not match the file.",
         call. = FALSE)
  }
  data
}

count_csv_records <- function(csv) {
  if (!nzchar(csv)) {
    stop("CSV file must contain a header row.", call. = FALSE)
  }

  # Guard against silent quote recovery by readr. A quoted field may contain
  # commas, doubled quotes, and physical line breaks.
  field <- '(?:"(?:[^"]++|"")*+"|[^",\\r\\n]*+)'
  record <- paste0("\\G(?=[\\s\\S])", field, "(?:,", field,
                   ")*+(?:\\r\\n|\\n|\\z)")
  matches <- gregexpr(record, csv, perl = TRUE, useBytes = TRUE)[[1L]]
  matched <- attr(matches, "match.length")
  consumed <- sum(pmax(matched, 0L))
  count <- sum(matched > 0L)
  if (consumed != nchar(csv, type = "bytes")) {
    stop(sprintf("Malformed CSV quoting or line ending at record %d.",
                 count + 1L), call. = FALSE)
  }
  count
}
