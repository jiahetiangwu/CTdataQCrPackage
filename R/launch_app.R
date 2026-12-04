#' Launch the SDTM quality control dashboard
#'
#' Import CSV datasets, run the package's QC checks, explore the results, and
#' download CSV or Excel reports.
#'
#' @param launch If `TRUE` (the default), start the app. Use `FALSE` to
#'   return the Shiny application object.
#' @param ... Arguments passed to [shiny::runApp()].
#' @return A Shiny application when `launch = FALSE`; otherwise the result
#'   of running the application.
#' @export
launch_app <- function(launch = TRUE, ...) {
  if (!is.logical(launch) || length(launch) != 1L || is.na(launch)) {
    stop("launch must be TRUE or FALSE.", call. = FALSE)
  }
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The dashboard requires the shiny package.", call. = FALSE)
  }
  app <- shiny::shinyApp(ui = qc_dashboard_ui(), server = qc_dashboard_server)
  if (launch) shiny::runApp(app, ...) else app
}

qc_dashboard_ui <- function() {
  shiny::fluidPage(
    title = "SDTM Quality Control",
    shiny::tags$head(
      shiny::tags$style(shiny::HTML(paste(
        "body { background: #f4f6fa; color: #17273d; }",
        ".qc-header { padding: 14px 0; margin: 0 0 14px; }",
        ".qc-header h1 { font-size: 32px; font-weight: 650; }",
        ".qc-card { background: white; border-radius: 8px; padding: 12px 16px;",
        "border: 1px solid #d6dfeb; margin: 14px 0; min-height: 92px; }",
        ".qc-card .value { font-size: 22px; color: #194b7a; font-weight: 600; }",
        ".qc-table { overflow-x: auto; margin-top: 16px; }",
        ".qc-status { margin: 10px 0; }",
        ".tab-pane { padding-top: 12px; }"
      )))
    ),
    shiny::div(class = "qc-header", shiny::h1("SDTM quality control"),
               shiny::p("Upload one CSV per domain to check data and review findings.")),
    shiny::sidebarLayout(
      shiny::sidebarPanel(
        shiny::fileInput("dm", "Demographics (DM)", accept = ".csv"),
        shiny::fileInput("ae", "Adverse Events (AE)", accept = ".csv"),
        shiny::fileInput("lb", "Laboratory Test Results (LB)", accept = ".csv"),
        shiny::actionButton("run", "Run QC", class = "btn-primary"),
        shiny::div(class = "qc-status", shiny::textOutput("run_status")),
        shiny::uiOutput("downloads"), width = 3
      ),
      shiny::mainPanel(
        shiny::tabsetPanel(
          shiny::tabPanel(
            "Inputs",
            shiny::div(class = "qc-table", shiny::tableOutput("input_info")),
            shiny::selectInput("preview_domain", "Preview domain", choices = NULL),
            shiny::div(class = "qc-table", shiny::tableOutput("preview"))
          ),
          shiny::tabPanel(
            "Overview",
            shiny::fluidRow(
              shiny::column(3, qc_dashboard_card("Input records", "n_records")),
              shiny::column(3, qc_dashboard_card("Errors", "n_errors")),
              shiny::column(3, qc_dashboard_card("Warnings", "n_warnings")),
              shiny::column(3, qc_dashboard_card("Affected records", "affected"))
            ),
            shiny::div(class = "qc-table", shiny::tableOutput("domain_summary")),
            shiny::fluidRow(
              shiny::column(6, shiny::plotOutput("by_domain", height = "260px")),
              shiny::column(6, shiny::plotOutput("by_severity", height = "260px"))
            ),
            shiny::fluidRow(
              shiny::column(6, shiny::plotOutput("by_type", height = "290px")),
              shiny::column(6, shiny::plotOutput("by_rule", height = "290px"))
            ),
            shiny::div(class = "qc-status", shiny::textOutput("execution_info"))
          ),
          shiny::tabPanel(
            "Issues",
            shiny::fluidRow(
              shiny::column(3, shiny::selectInput("issue_domain", "Domain",
                                                 c("All", "DM", "AE", "LB"))),
              shiny::column(3, shiny::selectInput("issue_severity", "Severity",
                                                 c("All", "ERROR", "WARNING"))),
              shiny::column(3, shiny::selectInput("issue_rule", "Rule", "All")),
              shiny::column(3, shiny::selectInput("issue_type", "Issue type", "All"))
            ),
            shiny::fluidRow(
              shiny::column(6, shiny::selectInput(
                "issue_sort", "Sort by",
                c("Input order" = "input", "Domain" = "domain",
                  "Rule" = "rule_id", "Severity" = "severity", "Row" = "row_id")
              )),
              shiny::column(6, shiny::numericInput("issue_page", "Page", 1L,
                                                  min = 1L, step = 1L))
            ),
            shiny::textOutput("issue_page_info"),
            shiny::div(class = "qc-table", shiny::tableOutput("issues"))
          ),
          shiny::tabPanel(
            "Check status",
            shiny::plotOutput("by_status", height = "240px"),
            shiny::div(class = "qc-table", shiny::tableOutput("checks"))
          )
        ),
        width = 9
      )
    )
  )
}

qc_dashboard_card <- function(label, output_id) {
  shiny::div(class = "qc-card", shiny::div(label),
             shiny::div(class = "value", shiny::textOutput(output_id)))
}

qc_dashboard_server <- function(input, output, session) {
  uploads <- shiny::reactive({
    Filter(Negate(is.null), list(DM = input$dm, AE = input$ae, LB = input$lb))
  })
  datasets <- shiny::reactive({
    files <- uploads()
    shiny::validate(shiny::need(length(files) > 0L, "Upload a CSV to preview data."))
    tryCatch(lapply(files, import_qc_upload), error = function(error) {
      shiny::validate(shiny::need(FALSE, conditionMessage(error)))
    })
  })

  shiny::observeEvent(uploads(), {
    shiny::updateSelectInput(session, "preview_domain", choices = names(uploads()))
  }, ignoreNULL = FALSE)
  output$input_info <- shiny::renderTable({
    values <- datasets()
    data.frame(
      Domain = names(values),
      Records = vapply(values, nrow, integer(1), USE.NAMES = FALSE),
      Variables = vapply(values, ncol, integer(1), USE.NAMES = FALSE)
    )
  })
  output$preview <- shiny::renderTable({
    shiny::req(input$preview_domain)
    shiny::req(input$preview_domain %in% names(datasets()))
    utils::head(datasets()[[input$preview_domain]], 10)
  })

  current_run <- shiny::eventReactive(input$run, {
    shiny::validate(shiny::need(length(uploads()) > 0L, "Upload a CSV before running QC."))
    result <- tryCatch(
      list(value = run_qc(datasets()), error = NULL),
      error = function(error) list(value = NULL, error = conditionMessage(error))
    )
    result$uploads <- uploads()
    result
  })
  results <- shiny::reactive({
    run <- current_run()
    shiny::validate(shiny::need(identical(run$uploads, uploads()),
                               "Run QC again after changing the uploads."))
    shiny::validate(shiny::need(is.null(run$error), run$error))
    run$value
  })
  output$run_status <- shiny::renderText({
    if (!isTRUE(input$run > 0L)) return("Choose a file, then run QC.")
    results()
    "QC complete. Review the Overview, Issues, and Check status tabs."
  })
  shiny::observeEvent(results(), {
    summary <- results()$summary
    shiny::updateSelectInput(session, "issue_rule",
                             choices = c("All", summary$by_rule$rule_id))
    shiny::updateSelectInput(session, "issue_type",
                             choices = c("All", summary$by_issue_type$issue_type))
  })

  overall <- shiny::reactive(results()$summary$overall)
  output$n_records <- shiny::renderText(format(overall()$n_records, big.mark = ","))
  output$n_errors <- shiny::renderText(format(overall()$n_errors, big.mark = ","))
  output$n_warnings <- shiny::renderText(format(overall()$n_warnings, big.mark = ","))
  output$affected <- shiny::renderText({
    value <- overall()
    count <- format(value$n_affected_records, big.mark = ",")
    rate <- value$affected_record_rate
    if (is.na(rate)) count else sprintf("%s (%.1f%%)", count, 100 * rate)
  })
  output$domain_summary <- shiny::renderTable({
    results()$summary$by_domain
  })
  output$execution_info <- shiny::renderText({
    metadata <- results()$metadata
    sprintf("Run %s   |   Package %s   |   Rule dictionary %s   |   %.2f seconds",
            metadata$qc_timestamp, metadata$package_version, metadata$rule_version,
            metadata$runtime_seconds)
  })

  output$by_domain <- shiny::renderPlot({
    x <- results()$summary$by_domain
    plot_qc_counts(x$domain, x$n_issues, "Issues by domain")
  })
  output$by_severity <- shiny::renderPlot({
    x <- results()$summary$by_severity
    plot_qc_counts(x$severity, x$n_issues, "Issues by severity")
  })
  output$by_type <- shiny::renderPlot({
    x <- results()$summary$by_issue_type
    plot_qc_counts(x$issue_type, x$n_issues, "Issues by category")
  })
  output$by_rule <- shiny::renderPlot({
    x <- results()$summary$by_rule
    indices <- utils::head(order(x$n_issues, decreasing = TRUE), 10)
    plot_qc_counts(x$rule_id[indices], x$n_issues[indices], "Issues by rule (top 10)")
  })
  output$by_status <- shiny::renderPlot({
    x <- results()$summary$by_check_status
    plot_qc_counts(x$status, x$n_checks, "Checks by execution status")
  })

  filtered_issues <- shiny::reactive({
    value <- results()$issues
    filters <- list(domain = input$issue_domain, severity = input$issue_severity,
                    rule_id = input$issue_rule, issue_type = input$issue_type)
    for (field in names(filters)) {
      selected <- filters[[field]]
      if (isTRUE(selected != "All")) {
        value <- value[which(value[[field]] == selected), , drop = FALSE]
      }
    }
    field <- input$issue_sort
    if (length(field) == 1L && field %in% names(value)) {
      value <- value[order(value[[field]], value$row_id), , drop = FALSE]
    }
    value
  })
  issue_page <- shiny::reactive({
    value <- filtered_issues()
    page_size <- 25L
    pages <- max(1L, ceiling(nrow(value) / page_size))
    page <- input$issue_page
    if (is.null(page) || !is.finite(page)) page <- 1L
    page <- max(1L, min(pages, floor(page)))
    first <- (page - 1L) * page_size + 1L
    last <- min(nrow(value), page * page_size)
    page_rows <- if (last >= first) seq.int(first, last) else integer()
    list(table = value[page_rows, , drop = FALSE],
         page = page, pages = pages, n_issues = nrow(value))
  })
  shiny::observeEvent(list(input$issue_domain, input$issue_severity,
                           input$issue_rule, input$issue_type,
                           input$issue_sort, input$run), {
    shiny::updateNumericInput(session, "issue_page", value = 1L)
  })
  output$issue_page_info <- shiny::renderText({
    x <- issue_page()
    sprintf("%d issues match these filters. Page %d of %d.",
            x$n_issues, x$page, x$pages)
  })
  output$issues <- shiny::renderTable(issue_page()$table)
  output$checks <- shiny::renderTable(results()$checks)

  output$download_csv <- shiny::downloadHandler(
    filename = function() "QC_Issues.csv",
    content = function(file) generate_qc_report(results(), format = "csv", file = file)
  )
  output$downloads <- shiny::renderUI({
    results()
    excel <- if (requireNamespace("writexl", quietly = TRUE)) {
      shiny::downloadButton("download_xlsx", "Excel report")
    } else {
      shiny::helpText("Install writexl to enable Excel downloads.")
    }
    shiny::tagList(shiny::downloadButton("download_csv", "CSV issues"), excel)
  })
  output$download_xlsx <- shiny::downloadHandler(
    filename = function() "QC_Report.xlsx",
    content = function(file) generate_qc_report(results(), format = "xlsx", file = file)
  )
}

import_qc_upload <- function(file) {
  if (!grepl("\\.csv$", file$name, ignore.case = TRUE)) {
    stop("Please upload a CSV file: ", file$name, call. = FALSE)
  }
  path <- file$datapath
  if (!grepl("\\.csv$", path, ignore.case = TRUE)) {
    path <- tempfile(fileext = ".csv")
    on.exit(unlink(path), add = TRUE)
    if (!file.copy(file$datapath, path)) {
      stop("Could not open the uploaded file: ", file$name, call. = FALSE)
    }
  }
  tryCatch(import_sdtm(path), error = function(error) {
    stop(file$name, ": ", conditionMessage(error), call. = FALSE)
  })
}

plot_qc_counts <- function(labels, counts, title) {
  previous <- graphics::par(mar = c(3, 9, 3, 1))
  on.exit(graphics::par(previous), add = TRUE)
  if (!length(counts) || all(counts == 0L)) {
    graphics::plot.new()
    graphics::title(main = title)
    graphics::text(0.5, 0.5, "No results in this group", col = "#53657d")
  } else {
    graphics::barplot(rev(counts), names.arg = rev(labels), main = title,
                      horiz = TRUE, las = 1, col = "#3377ab", border = NA,
                      xlim = c(0, max(counts) * 1.08), cex.names = 0.85)
  }
}
