# Install the R packages needed to run, test and build the app.
#   Rscript scripts/install_deps.R
# shinylive depends on 'archive', which needs the libarchive system library
# (macOS: brew install libarchive; Ubuntu: apt install libarchive-dev).

app_deps <- c("shiny", "bslib", "ggplot2", "DT", "survival", "readxl")
dev_deps <- c("testthat", "shinylive", "writexl")

missing <- setdiff(c(app_deps, dev_deps), rownames(utils::installed.packages()))
if (length(missing)) {
  repos <- getOption("repos")
  if (is.null(repos) || identical(unname(repos["CRAN"]), "@CRAN@")) {
    options(repos = c(CRAN = "https://cloud.r-project.org"))
  }
  utils::install.packages(missing)
}
invisible(lapply(c(app_deps, dev_deps), function(p) {
  if (!requireNamespace(p, quietly = TRUE)) stop("Package not available: ", p)
}))
message("All dependencies installed.")
