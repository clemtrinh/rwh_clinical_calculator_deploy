#!/usr/bin/env Rscript
# =============================================================================
# Build the static shinylive (webR) site for GitHub Pages.
#
# Produces a self-contained static site in ./site that runs the Shiny app
# entirely in the browser via WebAssembly - no Shiny Server / R backend needed.
#
# Local use:   Rscript build_site.R
# CI use:      same command, run by .github/workflows/deploy.yml
#
# Only the files the app needs at runtime are exported (app.R, R/, data/), so
# the repo's .git, .github, dev scripts and build tooling are never bundled
# into the published site.
# =============================================================================

if (!requireNamespace("shinylive", quietly = TRUE))
  stop("The 'shinylive' package is required. Install it with install.packages('shinylive').",
       call. = FALSE)

out_dir <- "site"

# Stage only the runtime app files in a clean temp dir, then export from there.
app_files <- c("app.R", "R", "data")
missing   <- app_files[!file.exists(app_files)]
if (length(missing))
  stop("Missing required app file(s): ", paste(missing, collapse = ", "), call. = FALSE)

staging <- file.path(tempdir(), "shinylive_app")
unlink(staging, recursive = TRUE)
dir.create(staging, recursive = TRUE)
file.copy(app_files, staging, recursive = TRUE)

message("Exporting shinylive site to '", out_dir, "' ...")
unlink(out_dir, recursive = TRUE)
shinylive::export(staging, out_dir)

# GitHub Pages (and Jekyll) ignore files/folders that start with an underscore.
# shinylive emits a _brand.yml-style asset layout that is fine, but adding a
# .nojekyll marker guarantees Pages serves every asset verbatim.
file.create(file.path(out_dir, ".nojekyll"))

message("Done. Static site written to '", normalizePath(out_dir), "'.")
message("Preview locally by serving the folder with any static file server, e.g.:")
message("  python -m http.server -d ", out_dir, "   then open http://localhost:8000")
