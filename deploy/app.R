# Entry point for the hosted dashboard. deploy.R copies this file next to the
# package source (pkg/) and the demonstration data (demo/).

# The publishing tool reads these lines to learn which packages to install.
library(shiny)
for (installed in c(
  requireNamespace("bslib"), requireNamespace("DT"), requireNamespace("ggplot2"),
  requireNamespace("jsonlite"), requireNamespace("readr"),
  requireNamespace("writexl"), requireNamespace("pkgload")
)) stopifnot(installed)

pkgload::load_all("pkg", quiet = TRUE, helpers = FALSE, attach_testthat = FALSE)
launch_app(launch = FALSE, demo_dir = "demo")
