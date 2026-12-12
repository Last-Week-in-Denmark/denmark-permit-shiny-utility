# Build the static GitHub Pages site with Shinylive (R runs in the browser via
# webR, so uploaded data never leaves the user's machine).
#
#   Rscript scripts/build_site.R [output_dir]      (default: _site)
#
# Only the files the app needs are exported; the exported index.html is then
# wrapped with the shared Last Week in Denmark navigation bar, served by the
# showcase site at /shared/v1/ (https://last-week-in-denmark.github.io/).

args <- commandArgs(trailingOnly = TRUE)
out_dir <- if (length(args)) args[[1]] else "_site"
app_files <- c("app.R", "R", "i18n")

stage <- file.path(tempdir(), "app")
unlink(stage, recursive = TRUE)
dir.create(stage, recursive = TRUE)
file.copy(app_files, stage, recursive = TRUE)

unlink(out_dir, recursive = TRUE)
shinylive::export(stage, out_dir, quiet = TRUE)

index_path <- file.path(out_dir, "index.html")
html <- readLines(index_path, warn = FALSE, encoding = "UTF-8")
html <- paste(html, collapse = "\n")

head_extra <- paste(
  '<meta name="description" content="How long are people waiting for Danish permanent residence? Community data, analysed in your browser.">',
  '<link rel="stylesheet" href="/shared/v1/nav.css">',
  '<script src="/shared/v1/nav.js" defer></script>',
  "<style>",
  "  html, body { height: 100%; margin: 0; }",
  "  body { display: flex; flex-direction: column; }",
  "  #root { flex: 1 1 auto; min-height: 0; height: auto !important; width: 100% !important; }",
  "</style>",
  sep = "\n    "
)
html <- sub("<title>Shiny App</title>",
            "<title>Residence permit queue tracker \u2013 Last Week in Denmark</title>",
            html, fixed = TRUE)
html <- sub("</head>", paste0("  ", head_extra, "\n  </head>"), html, fixed = TRUE)
if (!grepl("/shared/v1/nav.js", html, fixed = TRUE)) stop("Failed to inject the LWID nav bar")

con <- file(index_path, open = "w", encoding = "UTF-8")
writeLines(html, con)
close(con)

# GitHub Pages must not run Jekyll over the export.
file.create(file.path(out_dir, ".nojekyll"))
message("Site written to ", normalizePath(out_dir))
