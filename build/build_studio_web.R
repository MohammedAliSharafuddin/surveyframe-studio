# build/build_studio_web.R
# Builds browser SurveyStudio as a static Shinylive site.
#
#   Rscript build/build_studio_web.R [output_dir] [--surveyframe-ref=<ref>]
#                                    [--wasm-repo=<dir>]
#
# Output goes to build/site/ by default (gitignored). Serve it with
#   Rscript -e 'httpuv::runStaticServer("build/site", port = 8765)'
#
# --surveyframe-ref=cran (the default) bundles the surveyframe release on
# CRAN, as r-universe builds it for webR.
# --surveyframe-ref=<ref> names a branch, tag or SHA of
# MohammedAliSharafuddin/surveyframe. The webR binary of that ref is built
# beforehand (the studio-web workflow does it with r-wasm/actions) into a
# local package repository, and --wasm-repo=<dir> names that folder. The
# site then carries the webR binary from <dir> in place of the CRAN one.
#
# Trap: Shinylive's own webR repository serves an older surveyframe (0.4.2
# on 2026-12-12). shinylive::export() bundles a package from the repository
# its installed DESCRIPTION names, so surveyframe is installed here from
# https://cran.r-universe.dev into a temporary library placed first on the
# library path. shinylive then bundles r-universe's webR build of the CRAN
# release. shinyStorePlus comes from CRAN and loads from the webR repository.

local({
  `%||%` <- function(a, b) if (is.null(a)) b else a
  args <- commandArgs(trailingOnly = TRUE)
  opt <- function(name, default = NULL) {
    hit <- grep(paste0("^--", name, "="), args, value = TRUE)
    if (length(hit)) sub(paste0("^--", name, "="), "", hit[length(hit)]) else default
  }
  positional <- args[!grepl("^--", args)]
  here <- normalizePath(dirname(sub("^--file=", "",
    grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), mustWork = TRUE)
  app_dir <- file.path(here, "app")
  out_dir <- if (length(positional)) positional[1] else file.path(here, "site")
  ref <- opt("surveyframe-ref", "cran")
  if (!nzchar(ref)) ref <- "cran"
  wasm_repo <- opt("wasm-repo")
  if (!identical(ref, "cran") && is.null(wasm_repo)) {
    stop("--surveyframe-ref=", ref, " needs --wasm-repo=<dir> with the webR binary of that ref.")
  }

  for (p in c("shinylive", "httpuv", "jsonlite")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Install the ", p, " package first.")
  }

  lib <- file.path(tempdir(), "studio-web-lib")
  dir.create(lib, showWarnings = FALSE)
  message("Installing surveyframe from r-universe and shinyStorePlus from CRAN into ", lib)
  utils::install.packages("surveyframe", lib = lib,
                          repos = "https://cran.r-universe.dev",
                          dependencies = FALSE, quiet = TRUE)
  utils::install.packages("shinyStorePlus", lib = lib,
                          repos = "https://cloud.r-project.org",
                          dependencies = NA, quiet = TRUE)
  .libPaths(c(lib, .libPaths()))

  desc <- utils::packageDescription("surveyframe", lib.loc = lib)
  if (!grepl("r-universe", desc$Repository %||% "")) {
    stop("surveyframe did not install from r-universe (Repository: ",
         desc$Repository %||% "none", ").")
  }
  message("surveyframe ", desc$Version, " from ", desc$Repository)

  # shinylive finds the packages to bundle by reading app.R. If it does not
  # parse, the export still succeeds and bundles nothing.
  invisible(parse(file.path(app_dir, "app.R")))
  if (dir.exists(out_dir)) unlink(out_dir, recursive = TRUE)
  shinylive::export(app_dir, out_dir, quiet = TRUE)

  # The app runs in a frame, so the browser tab shows the page around it.
  # Name that page as the package names its app (SurveyStudio from 0.4.4,
  # where the app sets its own title), and give it the package's icon.
  index <- file.path(out_dir, "index.html")
  html <- readLines(index, warn = FALSE)
  if (sum(grepl("<title>Shiny App</title>", html, fixed = TRUE)) != 1) stop("page title not found in ", index)
  html <- sub("<title>Shiny App</title>", "<title>SurveyStudio</title>", html, fixed = TRUE)
  icon <- system.file("shiny", "www", "surveyframe-shiny-square-icon.png", package = "surveyframe")
  if (nzchar(icon)) {
    file.copy(icon, file.path(out_dir, "favicon.png"), overwrite = TRUE)
    file.copy(icon, file.path(out_dir, "favicon.ico"), overwrite = TRUE)
    html <- sub("<title>SurveyStudio</title>",
                "<title>SurveyStudio</title><link rel=\"icon\" type=\"image/png\" href=\"favicon.png\">",
                html, fixed = TRUE)
  }
  writeLines(html, index)

  # Confirm the bundled surveyframe is the one just installed.
  pkg_root <- file.path(out_dir, "shinylive", "webr", "packages")
  bundled <- list.files(file.path(pkg_root, "surveyframe"), pattern = "[.]tgz$", full.names = TRUE)
  if (length(bundled) != 1) stop("surveyframe was not bundled into ", out_dir)
  version <- desc$Version

  # A git ref: put the webR binary of that ref where the CRAN one was, and
  # record its source in the bundle's metadata.
  if (!identical(ref, "cran")) {
    built <- list.files(wasm_repo, pattern = "^surveyframe_.*[.]tgz$",
                        recursive = TRUE, full.names = TRUE)
    built <- built[grepl("emscripten", built)]
    if (length(built) != 1) {
      stop("Expected 1 webR binary of surveyframe in ", wasm_repo, ", found ", length(built), ".")
    }
    version <- sub("^surveyframe_(.*)[.]tgz$", "\\1", basename(built))
    unlink(bundled)
    target <- file.path(pkg_root, "surveyframe", basename(built))
    if (!file.copy(built, target)) stop("Could not copy ", built, " into ", pkg_root)
    meta_path <- file.path(pkg_root, "metadata.rds")
    meta <- readRDS(meta_path)
    entry <- meta[["surveyframe"]]
    entry$version <- version
    entry$assets[[1]]$filename <- basename(built)
    entry$assets[[1]]$url <- paste0("github::MohammedAliSharafuddin/surveyframe@", ref)
    entry$assets[[1]]$version <- version
    entry$ref <- paste0("MohammedAliSharafuddin/surveyframe@", ref)
    entry$path <- paste0("packages/surveyframe/", basename(built))
    meta[["surveyframe"]] <- entry
    saveRDS(meta, meta_path)
    message("Bundled the webR binary of surveyframe@", ref, " (", version, ") from ", built)
  }

  size <- sum(file.size(list.files(out_dir, recursive = TRUE, full.names = TRUE)))
  message(sprintf("Exported to %s (%.0f MB), surveyframe %s bundled.",
                  normalizePath(out_dir), size / 1e6, version))
  writeLines(if (identical(ref, "cran")) version else paste0(version, " (", ref, ")"),
             file.path(out_dir, "surveyframe-version.txt"))
})
