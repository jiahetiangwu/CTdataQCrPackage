#' Launch the SDTM quality control dashboard
#'
#' Import CSV datasets, run the package's QC checks, review a QC report for
#' each domain, and download CSV or Excel reports. The dashboard uses the
#' optional shiny, bslib, DT, and ggplot2 packages.
#'
#' @param launch If `TRUE` (the default), start the app. Use `FALSE` to
#'   return the Shiny application object.
#' @param ... Arguments passed to [shiny::runApp()].
#' @param demo_dir Folder holding demonstration files named `dm.csv`, `ae.csv`,
#'   and/or `lb.csv`. The dashboard offers a demo button when any are found.
#' @return A Shiny application when `launch = FALSE`; otherwise the result
#'   of running the application.
#' @export
launch_app <- function(launch = TRUE, ...,
                       demo_dir = "test_output/02_experiments/5pct/data") {
  if (!is.logical(launch) || length(launch) != 1L || is.na(launch)) {
    stop("launch must be TRUE or FALSE.", call. = FALSE)
  }
  needed <- c("shiny", "bslib", "DT", "ggplot2")
  absent <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
  if (length(absent)) {
    stop("The dashboard requires these packages: ",
         paste(absent, collapse = ", "), ".", call. = FALSE)
  }
  demo_files <- find_demo_files(demo_dir)
  app <- shiny::shinyApp(
    ui = qc_dashboard_ui(has_demo = length(demo_files) > 0L),
    server = qc_dashboard_server(demo_files),
    onStart = function() {
      # Shiny's 5 MB default is too small for typical LB datasets.
      limit <- max(getOption("shiny.maxRequestSize", 0), 200 * 1024^2)
      previous <- options(shiny.maxRequestSize = limit)
      shiny::onStop(function() options(previous))
    }
  )
  if (launch) shiny::runApp(app, ...) else app
}

qc_dashboard_ui <- function(has_demo = FALSE) {
  bslib::page_navbar(
    title = "SDTM Quality Control",
    id = "page",
    theme = bslib::bs_theme(version = 5, primary = "#194b7a"),
    fillable = FALSE,
    sidebar = bslib::sidebar(
      title = "Data",
      width = 280,
      shiny::fileInput("dm", "Demographics (DM)", accept = ".csv"),
      shiny::fileInput("ae", "Adverse Events (AE)", accept = ".csv"),
      shiny::fileInput("lb", "Laboratory Results (LB)", accept = ".csv"),
      shiny::actionButton("run", "Run QC", class = "btn-primary"),
      if (has_demo) shiny::actionButton("load_demo", "Load demo data",
                                        class = "btn-outline-primary"),
      shiny::div(class = "small text-muted", shiny::textOutput("run_status"))
    ),
    header = shiny::uiOutput("notice"),
    bslib::nav_panel("Overview", when_qc_ready(qc_overview_ui())),
    bslib::nav_panel("DM", when_qc_ready(qc_scope_ui("DM", "Demographics (DM)"))),
    bslib::nav_panel("AE", when_qc_ready(qc_scope_ui("AE", "Adverse Events (AE)"))),
    bslib::nav_panel("LB", when_qc_ready(qc_scope_ui("LB", "Laboratory Results (LB)"))),
    bslib::nav_panel("Cross-domain",
                     when_qc_ready(qc_scope_ui("CROSS", "Cross-domain checks"))),
    bslib::nav_panel("Data preview", qc_preview_ui()),
    bslib::nav_panel("Download", when_qc_ready(qc_download_ui()))
  )
}

when_qc_ready <- function(...) {
  shiny::conditionalPanel("output.qc_state == 'ready'", ...)
}

qc_overview_ui <- function() {
  shiny::tagList(
    qc_value_boxes(
      qc_value_box("Records checked", "n_records"),
      qc_value_box("Errors", "n_errors", theme = "text-danger"),
      qc_value_box("Warnings", "n_warnings"),
      qc_value_box("Records affected", "affected")
    ),
    qc_card("Domain comparison", shiny::tableOutput("domain_summary")),
    bslib::layout_column_wrap(
      width = 1 / 2,
      qc_plot_card("Share of records affected", "rate_by_domain"),
      qc_plot_card("Issues by domain", "by_domain"),
      qc_plot_card("Issues by category", "by_type"),
      qc_plot_card("Rules with the most issues", "by_rule")
    ),
    qc_card("Checks by status", shiny::tableOutput("check_summary")),
    shiny::p(class = "small text-muted", shiny::textOutput("execution_info"))
  )
}

qc_preview_ui <- function() {
  shiny::tagList(
    qc_card("Loaded datasets", shiny::tableOutput("input_info")),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header("First 100 records"),
      bslib::card_body(
        fillable = FALSE,
        shiny::selectInput("preview_domain", "Domain", choices = NULL),
        DT::DTOutput("preview")
      )
    )
  )
}

qc_download_ui <- function() {
  bslib::layout_column_wrap(
    width = "320px",
    bslib::card(
      bslib::card_header("Full QC report"),
      shiny::p("Excel workbook with summaries, issues by domain, check status,",
               "and the rule dictionary."),
      shiny::uiOutput("excel_button")
    ),
    bslib::card(
      bslib::card_header("All issues"),
      shiny::p("One row per issue, across all domains."),
      shiny::downloadButton("download_csv", "Download CSV")
    ),
    bslib::card(
      bslib::card_header("Domain summary"),
      shiny::p("Counts of issues and affected records for each domain."),
      shiny::downloadButton("download_summary", "Download CSV")
    ),
    bslib::card(
      bslib::card_header("Flagged records"),
      shiny::p("Original records that have at least one issue, with the rules",
               "they broke."),
      shiny::selectInput("flagged_domain", "Domain", choices = NULL),
      shiny::downloadButton("download_flagged", "Download CSV")
    )
  )
}

qc_dashboard_server <- function(demo_files = list()) {
  function(input, output, session) {
    use_demo <- shiny::reactiveVal(FALSE)
    run_value <- shiny::reactiveVal(NULL)

    uploads <- shiny::reactive({
      if (use_demo()) return(demo_files)
      Filter(Negate(is.null), list(DM = input$dm, AE = input$ae, LB = input$lb))
    })
    datasets <- shiny::reactive({
      files <- uploads()
      shiny::validate(shiny::need(length(files) > 0L,
                                  "Upload a CSV to preview data."))
      tryCatch(lapply(files, import_qc_upload), error = function(error) {
        shiny::validate(shiny::need(FALSE, conditionMessage(error)))
      })
    })
    execute_qc <- function() {
      files <- uploads()
      run_value(shiny::withProgress(message = "Running QC checks...", value = 0.5, {
        tryCatch({
          data <- datasets()
          list(value = run_qc(data), datasets = data, error = NULL, uploads = files)
        }, error = function(error) {
          list(value = NULL, error = conditionMessage(error), uploads = files)
        })
      }))
    }
    shiny::observeEvent(list(input$dm, input$ae, input$lb), use_demo(FALSE),
                        ignoreInit = TRUE, priority = 10)
    shiny::observeEvent(input$run, execute_qc())
    shiny::observeEvent(input$load_demo, {
      use_demo(TRUE)
      execute_qc()
    })

    qc_message <- shiny::reactive({
      run <- run_value()
      if (is.null(run)) {
        "Upload one CSV per domain, then select Run QC."
      } else if (!identical(run$uploads, uploads())) {
        "Run QC again after changing the uploads."
      } else {
        run$error
      }
    })
    results <- shiny::reactive({
      message <- qc_message()
      shiny::validate(shiny::need(is.null(message), message))
      run_value()$value
    })
    qc_data <- shiny::reactive({
      results()
      run_value()$datasets
    })
    output$qc_state <- shiny::renderText({
      if (is.null(qc_message())) "ready" else "waiting"
    })
    shiny::outputOptions(output, "qc_state", suspendWhenHidden = FALSE)
    output$notice <- shiny::renderUI({
      message <- qc_message()
      if (is.null(message)) return(NULL)
      failed <- !is.null(run_value()$error) && identical(message, run_value()$error)
      shiny::div(class = paste("alert", if (failed) "alert-danger" else "alert-info"),
                 role = "alert", message)
    })
    output$run_status <- shiny::renderText({
      if (!is.null(qc_message())) return("")
      paste0("QC complete", if (use_demo()) " (demo data)", ": ",
             paste(results()$metadata$domains, collapse = ", "))
    })

    # Data preview
    shiny::observe({
      choices <- names(uploads())
      shiny::updateSelectInput(session, "preview_domain",
                               choices = if (length(choices)) choices else character())
    })
    output$input_info <- shiny::renderTable({
      values <- datasets()
      data.frame(
        Domain = names(values),
        Records = format_count(vapply(values, nrow, integer(1), USE.NAMES = FALSE)),
        Variables = vapply(values, ncol, integer(1), USE.NAMES = FALSE)
      )
    }, width = "100%", align = "lrr")
    output$preview <- DT::renderDT({
      shiny::req(input$preview_domain %in% names(datasets()))
      DT::datatable(utils::head(datasets()[[input$preview_domain]], 100L),
                    rownames = FALSE, selection = "none",
                    options = list(scrollX = TRUE, pageLength = 10L))
    })

    # Overview
    overall <- shiny::reactive(results()$summary$overall)
    output$n_records <- shiny::renderText(format_count(overall()$n_records))
    output$n_errors <- shiny::renderText(format_count(overall()$n_errors))
    output$n_warnings <- shiny::renderText(format_count(overall()$n_warnings))
    output$affected <- shiny::renderText(format_affected(overall()))
    output$domain_summary <- shiny::renderTable({
      x <- results()$summary$by_domain
      data.frame(
        Domain = x$domain, Records = format_count(x$n_records),
        Issues = format_count(x$n_issues), Errors = format_count(x$n_errors),
        Warnings = format_count(x$n_warnings),
        "Records affected" = format_count(x$n_affected_records),
        "% affected" = format_rate(x$affected_record_rate), check.names = FALSE
      )
    }, width = "100%", align = "lrrrrrr")
    output$check_summary <- shiny::renderTable({
      checks <- results()$checks
      counts <- table(factor(checks$domain, qc_domains),
                      factor(checks$status, names(check_status_labels)))
      counts <- counts[results()$metadata$domains, , drop = FALSE]
      x <- as.data.frame.matrix(counts)
      names(x) <- check_status_labels
      cbind(Domain = rownames(x), x)
    }, width = "100%", align = "lrrrr")
    output$execution_info <- shiny::renderText({
      metadata <- results()$metadata
      sprintf("Run %s | Package %s | Rule dictionary %s | %.2f seconds",
              metadata$qc_timestamp, metadata$package_version,
              metadata$rule_version, metadata$runtime_seconds)
    })
    output$rate_by_domain <- shiny::renderPlot({
      plot_affected_rate(results()$summary$by_domain)
    }, res = 96)
    output$by_domain <- shiny::renderPlot({
      plot_issue_counts(results()$issues, "domain")
    }, res = 96)
    output$by_type <- shiny::renderPlot({
      plot_issue_counts(results()$issues, "issue_type")
    }, res = 96)
    output$by_rule <- shiny::renderPlot({
      plot_issue_counts(results()$issues, "rule_id")
    }, res = 96)

    # Domain and cross-domain reports
    for (scope in c(qc_domains, "CROSS")) {
      qc_scope_server(scope, scope, results, qc_data)
    }

    # Downloads
    shiny::observeEvent(results(), {
      shiny::updateSelectInput(session, "flagged_domain",
                               choices = results()$metadata$domains)
    })
    output$excel_button <- shiny::renderUI({
      if (requireNamespace("writexl", quietly = TRUE)) {
        shiny::downloadButton("download_xlsx", "Download Excel", class = "btn-primary")
      } else {
        shiny::helpText("Install writexl to enable Excel downloads.")
      }
    })
    output$download_xlsx <- shiny::downloadHandler(
      filename = "QC_Report.xlsx",
      content = function(file) generate_qc_report(results(), "xlsx", file)
    )
    output$download_csv <- shiny::downloadHandler(
      filename = "QC_Issues.csv",
      content = function(file) generate_qc_report(results(), "csv", file)
    )
    output$download_summary <- shiny::downloadHandler(
      filename = "QC_Domain_Summary.csv",
      content = function(file) {
        write_qc_csv(summarize_qc(results(), "domain"), file)
      }
    )
    output$download_flagged <- shiny::downloadHandler(
      filename = function() paste0("Flagged_Records_", input$flagged_domain, ".csv"),
      content = function(file) {
        write_qc_csv(flagged_records(results()$issues, qc_data(),
                                     input$flagged_domain), file)
      }
    )
  }
}

find_demo_files <- function(demo_dir) {
  if (is.null(demo_dir)) return(list())
  files <- stats::setNames(file.path(demo_dir, paste0(tolower(qc_domains), ".csv")),
                           qc_domains)
  lapply(as.list(files[file.exists(files)]), function(path) {
    list(name = basename(path), datapath = normalizePath(path, winslash = "/"))
  })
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
