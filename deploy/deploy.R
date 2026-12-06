# Build the hosted dashboard, and optionally publish it to shinyapps.io.
# Run from the package folder:
#   Rscript deploy/deploy.R             build deploy/bundle only
#   Rscript deploy/deploy.R --publish   build, then publish
app_name <- "ctdataqc"
demo_data <- "test_output/02_experiments/5pct/data"
bundle <- "deploy/bundle"

stopifnot(file.exists("DESCRIPTION", "deploy/app.R"), dir.exists(demo_data))
# Keep bundle/rsconnect, which records where the app was published.
unlink(file.path(bundle, c("app.R", "pkg", "demo")), recursive = TRUE)
for (folder in c("pkg", "demo")) {
  dir.create(file.path(bundle, folder), recursive = TRUE, showWarnings = FALSE)
}
copied <- c(
  file.copy("deploy/app.R", bundle),
  file.copy(c("DESCRIPTION", "NAMESPACE", "R", "inst"),
            file.path(bundle, "pkg"), recursive = TRUE),
  file.copy(file.path(demo_data, c("dm.csv", "ae.csv", "lb.csv")),
            file.path(bundle, "demo"))
)
stopifnot(all(copied))
# Scan app.R only: the bundled package is not on CRAN.
writeLines("pkg/", file.path(bundle, ".renvignore"))
message("Built ", bundle)

if ("--publish" %in% commandArgs(trailingOnly = TRUE)) {
  options(repos = c(CRAN = "https://cloud.r-project.org"))
  rsconnect::deployApp(bundle, appName = app_name,
                       appTitle = "SDTM Quality Control",
                       account = "sofiaz", server = "shinyapps.io", launch.browser = FALSE,
                       forceUpdate = TRUE)
}
