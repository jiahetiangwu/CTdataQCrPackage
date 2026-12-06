# Names used inside ggplot2::aes().
utils::globalVariables(c("label", "n", "rate", "severity", "text"))

check_status_labels <- c(PASS = "Passed", FAIL = "Failed", SKIPPED = "Skipped",
                         NOT_APPLICABLE = "Not applicable")

severity_colors <- c(Error = "#dc3c3d", Warning = "#fbb315")

qc_value_boxes <- function(...) {
  bslib::layout_column_wrap(width = "200px", fill = FALSE, class = "mb-3", ...)
}

qc_value_box <- function(title, output_id, theme = NULL) {
  bslib::value_box(title, shiny::textOutput(output_id, inline = TRUE), theme = theme)
}

qc_card <- function(title, ...) {
  bslib::card(full_screen = TRUE, bslib::card_header(title), ...)
}

qc_plot_card <- function(title, output_id) {
  bslib::card(full_screen = TRUE, height = "520px", bslib::card_header(title),
              shiny::plotOutput(output_id))
}

format_count <- function(x) format(x, big.mark = ",", trim = TRUE, scientific = FALSE)

format_rate <- function(x) ifelse(is.na(x), "-", sprintf("%.1f%%", 100 * x))

format_affected <- function(metrics) {
  sprintf("%s (%s)", format_count(metrics$n_affected_records),
          format_rate(metrics$affected_record_rate))
}

rule_names <- function(rule_id) {
  rules <- read_qc_metadata("qc_rules.csv")
  rules$rule_name[match(rule_id, rules$rule_id)]
}

rule_labels <- function(rule_id) paste(rule_id, rule_names(rule_id))

# Named choices for a filter, most frequent first, with counts in the labels.
count_choices <- function(values, labels = values) {
  present <- !is.na(values)
  if (!any(present)) return(character())
  counts <- sort(table(values[present]), decreasing = TRUE)
  first <- match(names(counts), values)
  stats::setNames(names(counts),
                  sprintf("%s (%s)", labels[first], format_count(as.integer(counts))))
}

write_qc_csv <- function(data, file) {
  utils::write.csv(data, file, na = "", row.names = FALSE, fileEncoding = "UTF-8")
}

flagged_records <- function(issues, datasets, domain) {
  x <- issues[issues$domain %in% domain & !is.na(issues$row_id), , drop = FALSE]
  rows <- sort(unique(x$row_id))
  groups <- factor(x$row_id, levels = rows)
  rules <- vapply(split(x$rule_id, groups),
                  function(ids) paste(unique(ids), collapse = "; "), character(1))
  data.frame(QC_ROW = rows, QC_N_ISSUES = as.integer(table(groups)),
             QC_RULES = unname(rules),
             as.data.frame(datasets[[domain]])[rows, , drop = FALSE],
             check.names = FALSE, row.names = NULL)
}

plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_line(colour = "#e7e7e7"),
      axis.text.x = ggplot2::element_text(colour = "#666666"),
      axis.text.y = ggplot2::element_text(colour = "#0b0b0b", lineheight = 0.85),
      legend.position = "top", legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(5, 18, 5, 5)
    )
}

# Top groups of an issue table as stacked error/warning bars with totals.
plot_issue_counts <- function(issues, field, top = 10L) {
  shiny::validate(shiny::need(nrow(issues) > 0L, "No issues to show."))
  group <- issues[[field]]
  group[is.na(group)] <- "(whole dataset)"
  labels <- if (field == "rule_id") rule_labels(group) else group
  labels <- vapply(unique(labels), function(x) {
    paste(strwrap(x, 28), collapse = "\n")
  }, character(1))[labels]
  totals <- utils::head(sort(table(labels), decreasing = TRUE), top)
  levels <- rev(names(totals))
  counts <- as.data.frame(
    table(label = factor(labels, levels),
          severity = factor(issues$severity, c("ERROR", "WARNING"),
                            names(severity_colors))),
    responseName = "n"
  )
  ends <- data.frame(label = factor(names(totals), levels), n = as.integer(totals))
  ggplot2::ggplot(counts[counts$n > 0L, ], ggplot2::aes(x = n, y = label)) +
    ggplot2::geom_col(ggplot2::aes(fill = severity), width = 0.6,
                      colour = "white", linewidth = 0.4, show.legend = TRUE,
                      position = ggplot2::position_stack(reverse = TRUE)) +
    ggplot2::geom_text(data = ends, ggplot2::aes(label = format_count(n)),
                       hjust = -0.2, size = 3.2, colour = "#0b0b0b") +
    ggplot2::scale_fill_manual(values = severity_colors, drop = FALSE) +
    ggplot2::scale_x_continuous(labels = format_count,
                                expand = ggplot2::expansion(mult = c(0, 0.28)),
                                breaks = function(x) unique(floor(pretty(x, 4)))) +
    ggplot2::labs(x = NULL, y = NULL) +
    plot_theme()
}

plot_affected_rate <- function(by_domain) {
  x <- data.frame(label = factor(by_domain$domain, rev(by_domain$domain)),
                  rate = by_domain$affected_record_rate,
                  text = format_rate(by_domain$affected_record_rate))
  x <- x[!is.na(x$rate), , drop = FALSE]
  shiny::validate(shiny::need(nrow(x) > 0L, "No records to show."))
  ggplot2::ggplot(x, ggplot2::aes(x = rate, y = label)) +
    ggplot2::geom_col(width = 0.5, fill = "#194b7a") +
    ggplot2::geom_text(ggplot2::aes(label = text), hjust = -0.2, size = 3.4,
                       colour = "#0b0b0b") +
    ggplot2::scale_x_continuous(labels = format_rate, limits = c(0, 1),
                                expand = ggplot2::expansion(mult = c(0, 0.12))) +
    ggplot2::labs(x = NULL, y = NULL) +
    plot_theme()
}
