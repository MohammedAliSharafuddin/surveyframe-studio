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
  # The site installs like an app: a manifest, app icons and the theme
  # colour. The icons are drawn from the package's mark, without its
  # wordmark, on a full square so a phone can mask them to its own shape.
  for (n in c(192, 512)) {
    file.copy(file.path(here, "icons", sprintf("icon-%d.png", n)),
              file.path(out_dir, sprintf("icon-%d.png", n)), overwrite = TRUE)
  }
  icons <- unlist(lapply(c(192, 512), function(n) lapply(c("any", "maskable"), function(p)
    list(src = sprintf("icon-%d.png", n), sizes = sprintf("%dx%d", n, n), type = "image/png", purpose = p))),
    recursive = FALSE)
  jsonlite::write_json(list(
    name = "SurveyStudio", short_name = "SurveyStudio",
    description = "Design, collect and analyse a survey from 1 file.",
    start_url = "./", scope = "./", display = "standalone",
    background_color = "#0B3A78", theme_color = "#0B3A78", icons = icons),
    file.path(out_dir, "manifest.webmanifest"), auto_unbox = TRUE, pretty = TRUE)
  head_tags <- paste0("<title>SurveyStudio</title>",
                      "<link rel=\"manifest\" href=\"manifest.webmanifest\">",
                      "<meta name=\"theme-color\" content=\"#0B3A78\">",
                      "<link rel=\"apple-touch-icon\" href=\"icon-192.png\">")
  if (sum(grepl("<title>SurveyStudio</title>", html, fixed = TRUE)) != 1) stop("page title not found in ", index)
  html <- sub("<title>SurveyStudio</title>", head_tags, html, fixed = TRUE)
  writeLines(html, index)

  # After 1 full load the site opens offline. Shinylive's service worker
  # serves the app from memory but keeps no copy of the site's files, so
  # it gains 3 things here: a cache name tied to this build, so a new
  # release replaces the old copy, a copy of the files the page loads
  # before the worker starts, and a fetch rule. Files under shinylive/,
  # which carry the R engine and the packages, come from the cache once
  # fetched. The page and the app's own files come from the network when
  # it answers, so a new release still arrives, and from the cache when it
  # does not.
  sw_path <- file.path(out_dir, "shinylive-sw.js")
  sw <- paste(readLines(sw_path, warn = FALSE), collapse = "\n")
  page_refs <- unique(c(
    regmatches(paste(html, collapse = "\n"),
               gregexpr("(src|href)=\"\\./[^\"]+\"", paste(html, collapse = "\n")))[[1]],
    regmatches(paste(html, collapse = "\n"),
               gregexpr("from \"\\./[^\"]+\"", paste(html, collapse = "\n")))[[1]]))
  page_refs <- sub("^(src|href)=\"|^from \"", "", sub("\"$", "", page_refs))
  precache <- unique(c("./", "app.json", "manifest.webmanifest", "favicon.png",
                       "icon-192.png", "icon-512.png", page_refs))
  precache <- precache[precache == "./" | file.exists(file.path(out_dir, sub("^\\./", "", precache)))]
  build_tag <- paste0("v10-sf-", gsub("[^0-9A-Za-z.]", "-", desc$Version), "-",
                      format(Sys.time(), "%Y%m%d%H%M%S", tz = "UTC"))
  patch_once <- function(x, anchor, replacement) {
    if (lengths(regmatches(x, gregexpr(anchor, x, fixed = TRUE))) != 1) {
      stop("Service worker anchor not found once: ", anchor)
    }
    sub(anchor, replacement, x, fixed = TRUE)
  }
  sw <- patch_once(sw, 'var version = "v10";', paste0(
    'var version = "', build_tag, '";\n',
    '// surveyframe: files the page loads before this worker starts.\n',
    'var sfPrecache = ', jsonlite::toJSON(precache), ';\n',
    'self.addEventListener("install", (event) => {\n',
    '  event.waitUntil(caches.open(version + cacheName).then((cache) => Promise.all(\n',
    '    sfPrecache.map((u) => cache.add(new Request(u, { cache: "reload" })).catch(() => null)))));\n',
    '});'))
  # The R packages that the bundle lacks come from the webR package
  # repository on another origin, which the worker otherwise passes by.
  # They are kept too, so the app opens offline after 1 load.
  sw <- patch_once(sw, '  if (self.location.origin !== url.origin) return;\n', paste0(
    '  if (self.location.origin !== url.origin) {\n',
    '    // surveyframe: R packages from the webR repository, kept for offline use.\n',
    '    if (request.method === "GET" && /^https:\\/\\/(repo|webr)\\.r-wasm\\.org\\//.test(request.url)) {\n',
    '      event.respondWith((async () => {\n',
    '        const cache = await caches.open(version + cacheName);\n',
    '        const hit = await cache.match(request);\n',
    '        if (hit) return hit;\n',
    '        const res = await fetch(request);\n',
    '        if (res.ok) await cache.put(request, res.clone()).catch(() => null);\n',
    '        return res;\n',
    '      })());\n',
    '    }\n',
    '    return;\n',
    '  }\n'))
  sw <- patch_once(sw, '\n  if (useCaching) {\n', paste0(
    '\n  // surveyframe: offline after 1 full load.\n',
    '  {\n',
    '    const sfBase = self.location.origin + dirname(self.location.pathname);\n',
    '    const sfEngine = request.url.startsWith(sfBase + "/shinylive/");\n',
    '    const sfCoi = (r) => coiRequested ? addCoiHeaders(r) : r;\n',
    '    event.respondWith((async () => {\n',
    '      const cache = await caches.open(version + cacheName);\n',
    '      if (sfEngine) {\n',
    '        const hit = await cache.match(request);\n',
    '        if (hit) return sfCoi(hit);\n',
    '      }\n',
    '      try {\n',
    '        const res = await fetch(request);\n',
    '        if (res.status === 200 && res.type === "basic") await cache.put(request, res.clone()).catch(() => null);\n',
    '        return sfCoi(res);\n',
    '      } catch (err) {\n',
    '        const hit = await cache.match(request, { ignoreSearch: true });\n',
    '        if (hit) return sfCoi(hit);\n',
    '        throw err;\n',
    '      }\n',
    '    })());\n',
    '    return;\n',
    '  }\n',
    '  if (useCaching) {\n'))
  # The browser stops an idle worker after about 30 seconds, and a new
  # release replaces the worker in an open page. Either way the worker
  # starts again without the open app, and a download came back 404. The
  # worker now asks the page to register the app again and waits for it.
  sw <- patch_once(sw, '        let pollCount = 5;\n', paste0(
    '        // surveyframe: a restarted worker asks the page for the app again.\n',
    '        if (!apps[m_appPath[1]]) {\n',
    '          const sfPages = await self.clients.matchAll({ type: "window", includeUncontrolled: true });\n',
    '          sfPages.forEach((c) => c.postMessage({ type: "sfRegisterAgain" }));\n',
    '        }\n',
    '        let pollCount = 60;\n'))
  writeLines(sw, sw_path)
  message("Service worker cache ", build_tag, ", ", length(precache), " files copied ahead.")

  # The page side: Shinylive registers the app again when a worker
  # announces its start, but a new release's worker announces it before it
  # takes over the page, so the page missed it. The page now also
  # registers again when the worker asks or a new worker takes over.
  sl_path <- file.path(out_dir, "shinylive", "shinylive.js")
  sl <- paste(readLines(sl_path, warn = FALSE), collapse = "\n")
  sl <- patch_once(sl, '    if (event.data.type === "serviceworkerStart") {\n',
    '    if (event.data.type === "serviceworkerStart" || event.data.type === "sfRegisterAgain") {\n')
  sl <- patch_once(sl, '  navigator.serviceWorker.addEventListener("message", onServiceWorkerMessage);\n', paste0(
    '  navigator.serviceWorker.addEventListener("message", onServiceWorkerMessage);\n',
    '  // surveyframe: a new worker that takes over the page has not seen the app.\n',
    '  const sfOnControllerChange = () => {\n',
    '    if (serving && navigator.serviceWorker.controller) createHttpRequestChannel(proxy, appName, urlPath, isServing);\n',
    '  };\n',
    '  navigator.serviceWorker.addEventListener("controllerchange", sfOnControllerChange);\n'))
  sl <- patch_once(sl, '        "message",\n        onServiceWorkerMessage\n      );\n', paste0(
    '        "message",\n        onServiceWorkerMessage\n      );\n',
    '      navigator.serviceWorker.removeEventListener("controllerchange", sfOnControllerChange);\n'))
  writeLines(sl, sl_path)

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
