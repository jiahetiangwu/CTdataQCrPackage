# Shiny module for one QC report page. `scope` is a domain (DM, AE, or LB) or
# "CROSS" for the cross-domain rules.

qc_scope_ui <- function(id, title) {
  ns <- shiny::NS(id)
  second_chart <- if (id == "CROSS") "Issues by domain" else "Issues by variable"
  state <- sprintf("output['%s']", ns("state"))
  shiny::tagList(
    shiny::h2(title, class = "h4"),
    shiny::conditionalPanel(
      paste(state, "== 'absent'"),
      shiny::div(class = "alert alert-info", role = "alert",
                 "This domain was not uploaded for this run.")
    ),
    shiny::conditionalPanel(
      paste(state, "== 'ready'"),
      qc_value_boxes(
        qc_value_box(if (id == "CROSS") "Records in all domains" else "Records checked",
                     ns("n_records")),
        qc_value_box("Errors", ns("n_errors"), theme = "text-danger"),
        qc_value_box("Warnings", ns("n_warnings")),
        qc_value_box("Records affected", ns("affected"))
      ),
      bslib::card(
        # Let the dropdown menus extend past the card.
        style = "overflow: visible;",
        bslib::card_body(
          style = "overflow: visible;", fillable = FALSE,
          bslib::layout_column_wrap(
            width = "200px",
            qc_filter(ns("severity"), "Severity"),
            qc_filter(ns("only_rules"), "Show only rules"),
            qc_filter(ns("hide_rules"), "Hide rules", "None"),
            qc_filter(ns("variable"), "Variable")
          ),
          shiny::div(class = "small text-muted", shiny::textOutput(ns("filter_info")))
        )
      ),
      bslib::layout_column_wrap(
        width = 1 / 2,
        qc_plot_card("Issues by rule", ns("by_rule")),
        qc_plot_card(second_chart, ns("by_second"))
      ),
      bslib::navset_card_underline(
        full_screen = TRUE,
        bslib::nav_panel(
          "Issues",
          bslib::card_body(
            fillable = FALSE,
            shiny::div(
              class = "d-flex justify-content-between align-items-center mb-2",
              shiny::span(class = "text-muted",
                          "Select a row to see the rule and the original record."),
              shiny::downloadButton(ns("download"), "Download these issues",
                                    class = "btn-sm")
            ),
            DT::DTOutput(ns("issues"))
          )
        ),
        bslib::nav_panel(
          "Check status",
          bslib::card_body(
            fillable = FALSE,
            shiny::p(class = "text-muted", shiny::textOutput(ns("check_info"))),
            DT::DTOutput(ns("checks"))
          )
        )
      )
    )
  )
}

qc_filter <- function(id, label, placeholder = "All") {
  shiny::selectizeInput(id, label, choices = NULL, multiple = TRUE, width = "100%",
                        options = list(placeholder = placeholder,
                                       plugins = list("remove_button")))
}

qc_scope_server <- function(id, scope, results, qc_data) {
  shiny::moduleServer(id, function(input, output, session) {
    cross <- scope == "CROSS"

    output$state <- shiny::renderText({
      if (cross || scope %in% results()$metadata$domains) "ready" else "absent"
    })
    shiny::outputOptions(output, "state", suspendWhenHidden = FALSE)

    available <- shiny::reactive({
      shiny::req(cross || scope %in% results()$metadata$domains)
      results()
    })
    issues <- shiny::reactive(qc_scope_rows(available()$issues, scope))
    checks <- shiny::reactive(qc_scope_rows(available()$checks, scope))
    metrics <- shiny::reactive({
      summary <- available()$summary
      if (cross) return(qc_issue_metrics(issues(), summary$overall$n_records))
      summary$by_domain[summary$by_domain$domain == scope, , drop = FALSE]
    })

    output$n_records <- shiny::renderText(format_count(metrics()$n_records))
    output$n_errors <- shiny::renderText(format_count(metrics()$n_errors))
    output$n_warnings <- shiny::renderText(format_count(metrics()$n_warnings))
    output$affected <- shiny::renderText(format_affected(metrics()))

    shiny::observeEvent(issues(), {
      rules <- count_choices(issues()$rule_id, rule_labels(issues()$rule_id))
      choices <- list(severity = count_choices(issues()$severity),
                      only_rules = rules, hide_rules = rules,
                      variable = count_choices(issues()$variable))
      for (field in names(choices)) {
        shiny::updateSelectizeInput(session, field, choices = choices[[field]],
                                    selected = character())
      }
    })
    filtered <- shiny::reactive({
      filter_qc_issues(issues(), severity = input$severity,
                       only_rules = input$only_rules,
                       hide_rules = input$hide_rules, variable = input$variable)
    })
    output$filter_info <- shiny::renderText({
      sprintf("Charts and issue table show %s of %s issues.",
              format_count(nrow(filtered())), format_count(nrow(issues())))
    })

    output$by_rule <- shiny::renderPlot({
      plot_issue_counts(filtered(), "rule_id")
    }, res = 96)
    output$by_second <- shiny::renderPlot({
      plot_issue_counts(filtered(), if (cross) "domain" else "variable")
    }, res = 96)

    output$issues <- DT::renderDT({
      x <- filtered()
      shown <- data.frame(
        Rule = x$rule_id, Severity = x$severity, Subject = x$subject_id,
        Row = x$row_id, Variable = x$variable, Observed = x$observed_value,
        Expected = x$expected_value, Message = x$message
      )
      if (cross) shown <- cbind(Domain = x$domain, shown)
      DT::datatable(shown, rownames = FALSE, selection = "single",
                    options = list(scrollX = TRUE, pageLength = 10L,
                                   language = list(emptyTable = "No issues found")))
    })
    proxy <- DT::dataTableProxy("issues", session = session)
    shiny::observeEvent(input$issues_rows_selected, {
      issue <- filtered()[input$issues_rows_selected, , drop = FALSE]
      shiny::req(nrow(issue) == 1L, !is.na(issue$rule_id))
      shiny::showModal(issue_modal(issue, qc_data()))
      DT::selectRows(proxy, NULL)
    })

    output$check_info <- shiny::renderText({
      counts <- table(factor(checks()$status, names(check_status_labels)))
      paste(paste(counts, tolower(check_status_labels)), collapse = ", ")
    })
    output$checks <- DT::renderDT({
      x <- checks()
      x <- x[order(match(x$status, c("FAIL", "SKIPPED", "NOT_APPLICABLE", "PASS"))), ]
      DT::datatable(
        data.frame(Rule = x$rule_id,
                   Name = rule_names(x$rule_id), Domain = x$domain,
                   Variable = x$variable,
                   Status = unname(check_status_labels[x$status]),
                   Evaluated = x$n_evaluated, Issues = x$n_issues,
                   Reason = x$reason),
        rownames = FALSE, selection = "none",
        options = list(scrollX = TRUE, pageLength = 10L)
      )
    })

    output$download <- shiny::downloadHandler(
      filename = paste0("QC_Issues_", scope, ".csv"),
      content = function(file) write_qc_csv(filtered(), file)
    )
  })
}

# Rows of an issue or check table that belong to one report page.
qc_scope_rows <- function(table, scope) {
  keep <- if (scope == "CROSS") {
    startsWith(table$rule_id, "CD")
  } else {
    table$domain %in% scope
  }
  table[keep, , drop = FALSE]
}

filter_qc_issues <- function(issues, severity = NULL, only_rules = NULL,
                             hide_rules = NULL, variable = NULL) {
  keep <- rep(TRUE, nrow(issues))
  if (length(severity)) keep <- keep & issues$severity %in% severity
  if (length(only_rules)) keep <- keep & issues$rule_id %in% only_rules
  if (length(hide_rules)) keep <- keep & !issues$rule_id %in% hide_rules
  if (length(variable)) keep <- keep & issues$variable %in% variable
  issues[keep, , drop = FALSE]
}

issue_modal <- function(issue, datasets) {
  rule <- qc_rule(issue$rule_id)
  data <- datasets[[issue$domain]]
  value <- function(x) if (is.na(x)) "(not given)" else x
  fact <- function(label, text) {
    shiny::tagList(shiny::tags$dt(class = "col-sm-3", label),
                   shiny::tags$dd(class = "col-sm-9", text))
  }
  record <- if (is.na(issue$row_id)) {
    shiny::p(class = "text-muted",
             "This issue applies to the whole dataset, not to one record.")
  } else {
    flagged <- strsplit(value(issue$variable), ",\\s*")[[1L]]
    rows <- lapply(names(data), function(name) {
      cell <- as.character(data[[name]][issue$row_id])
      hit <- name %in% flagged
      shiny::tags$tr(
        class = if (hit) "table-warning",
        shiny::tags$th(scope = "row", name, if (hit) " (checked)"),
        shiny::tags$td(if (is.na(cell)) shiny::em(class = "text-muted", "missing") else cell)
      )
    })
    shiny::tags$table(class = "table table-sm", shiny::tags$tbody(rows))
  }
  shiny::modalDialog(
    title = paste(issue$rule_id, rule$rule_name),
    size = "l", easyClose = TRUE, footer = shiny::modalButton("Close"),
    shiny::tags$dl(
      class = "row",
      fact("Severity", issue$severity),
      fact("Message", value(issue$message)),
      fact("Observed", value(issue$observed_value)),
      fact("Expected", value(issue$expected_value)),
      fact("Fails when", rule$violation_condition),
      fact("Source", rule$source_reference)
    ),
    shiny::h3(class = "h6", if (is.na(issue$row_id)) "Original record" else
      sprintf("Original %s record (row %s)", issue$domain, format_count(issue$row_id))),
    record
  )
}
