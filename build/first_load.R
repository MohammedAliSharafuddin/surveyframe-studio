# build/first_load.R
# The first load of browser SurveyStudio on a phone, and its second open
# with the network gone.
#
#   Rscript build/first_load.R [site_dir] [--out=first-load.json]
#
# Serves site_dir (default build/site/) on a local port and opens it in
# headless Chrome at 360 x 740, as a phone. It records the seconds to a
# working first screen and the bytes the page downloaded, then stops the
# server and opens the site again, which must work from the browser's
# copy. A phone network is slower than the runner's, so the bytes are
# also given as seconds of download at 500 kbit/s (Chrome's Slow 3G) and
# at 4 Mbit/s. Exits with status 1 when either open fails.

suppressPackageStartupMessages({
  library(chromote)
  library(jsonlite)
})
`%||%` <- function(a, b) if (is.null(a)) b else a

args <- commandArgs(trailingOnly = TRUE)
here <- normalizePath(dirname(sub("^--file=", "",
  grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), mustWork = TRUE)
positional <- args[!grepl("^--", args)]
site <- normalizePath(if (length(positional)) positional[1] else file.path(here, "site"), mustWork = TRUE)
out <- sub("^--out=", "", grep("^--out=", args, value = TRUE)[1] %||% "--out=first-load.json")

port <- httpuv::randomPort()
base <- sprintf("http://127.0.0.1:%d/", port)
server <- processx::process$new(
  file.path(R.home("bin"), "Rscript"),
  c("-e", sprintf("httpuv::runStaticServer('%s', port = %d, browse = FALSE)", site, port)),
  stdout = "|", stderr = "|")
on.exit(if (server$is_alive()) server$kill(), add = TRUE)
for (i in 1:50) {
  ok <- tryCatch({ con <- url(base); readLines(con, 1, warn = FALSE); close(con); TRUE },
                 error = function(e) { try(close(con), silent = TRUE); FALSE })
  if (ok) break
  Sys.sleep(0.2)
}

b <- ChromoteSession$new(width = 360, height = 740)
invisible(b$Emulation$setDeviceMetricsOverride(width = 360, height = 740,
                                               deviceScaleFactor = 2, mobile = TRUE))
invisible(b$Emulation$setTouchEmulationEnabled(enabled = TRUE, maxTouchPoints = 5L))
invisible(b$Network$enable())
via_worker <- character()
net_bytes <- 0
b$Network$responseReceived(callback_ = function(m) {
  if (isTRUE(m$response$fromServiceWorker)) via_worker <<- c(via_worker, m$requestId)
}, wait_ = FALSE)
# The address of each request, so a request that fails with the server
# stopped can be named.
req_url <- new.env()
failed <- character()
b$Network$requestWillBeSent(callback_ = function(m) {
  assign(m$requestId, m$request$url, envir = req_url)
}, wait_ = FALSE)
b$Network$loadingFailed(callback_ = function(m) {
  u <- get0(m$requestId, envir = req_url, inherits = FALSE) %||% m$requestId
  failed <<- c(failed, paste(u, m$errorText %||% ""))
}, wait_ = FALSE)
b$Network$loadingFinished(callback_ = function(m) {
  if (!(m$requestId %in% via_worker)) net_bytes <<- net_bytes + (m$encodedDataLength %||% 0)
}, wait_ = FALSE)

js <- function(expr, await = FALSE) {
  r <- b$Runtime$evaluate(expr, awaitPromise = await, returnByValue = TRUE, timeout_ = 120)
  if (!is.null(r$exceptionDetails)) stop(r$exceptionDetails$text)
  r$result$value
}
ready <- function() isTRUE(tryCatch(js(paste0(
  "(function(){var f=document.querySelector('iframe');if(!f||!f.contentDocument)return false;",
  "var d=f.contentDocument,w=f.contentWindow;",
  "return !!d.querySelector('a[data-tab]')&&!!w.Shiny&&!!w.Shiny.shinyapp&&w.Shiny.shinyapp.isConnected();})()")),
  error = function(e) FALSE))
open_timed <- function(timeout = 600) {
  t0 <- Sys.time()
  b$Page$navigate(base, wait_ = FALSE)
  repeat {
    Sys.sleep(1)
    secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (ready()) return(secs)
    if (secs > timeout) return(NA_real_)
  }
}

cat("First load of", base, "at 360 x 740\n")
first_secs <- open_timed()
# The worker keeps its copy as it fetches. Give the last writes a moment.
Sys.sleep(5)
cache <- tryCatch(js(paste0(
  "(async function(){var n=0,bytes=0;for(const k of await caches.keys()){",
  "const c=await caches.open(k);for(const r of await c.keys()){const res=await c.match(r);",
  "const len=Number(res.headers.get('content-length'));",
  "bytes+=len>0?len:(await res.clone().blob()).size;n++;}}return {n:n,bytes:bytes};})()"),
  await = TRUE), error = function(e) list(n = 0, bytes = 0))
bytes <- net_bytes + (cache$bytes %||% 0)
controlled <- isTRUE(tryCatch(js("!!navigator.serviceWorker.controller"), error = function(e) FALSE))
kept_hosts <- tryCatch(js(paste0(
  "(async function(){var h={};for(const k of await caches.keys()){const c=await caches.open(k);",
  "for(const r of await c.keys()){var u=new URL(r.url).host;h[u]=(h[u]||0)+1;}}return h;})()"),
  await = TRUE), error = function(e) list())
cat("Worker controls the page: ", controlled, ". Files kept by host: ",
    paste(sprintf("%s %s", names(kept_hosts), unlist(kept_hosts)), collapse = ", "), "\n", sep = "")
# The engine and package files of 1 MB or more, and whether the worker
# kept each, show which part of the site an offline open would lack.
kept_paths <- tryCatch(unlist(js(paste0(
  "(async function(){var p=[];for(const k of await caches.keys()){const c=await caches.open(k);",
  "for(const r of await c.keys()){p.push(new URL(r.url).pathname);}}return p;})()"),
  await = TRUE)), error = function(e) character())
big <- list.files(file.path(site, "shinylive"), recursive = TRUE, full.names = TRUE)
big <- big[file.size(big) >= 1e6]
big_rel <- sub(paste0("^", site, "/"), "", big)
# The small engine files that start R, which the size list above leaves out.
for (f in c("shinylive/webr/webr.mjs", "shinylive/webr/webr-worker.js", "shinylive/webr/R.js",
            "shinylive/webr/library.js.metadata", "shinylive/shinylive.css", "app.json")) {
  cat(sprintf("  %s %s\n", if (any(endsWith(kept_paths, f))) "kept" else "NOT KEPT", f))
}
big_kept <- vapply(big_rel, function(f) any(endsWith(kept_paths, f)), logical(1))
cat(sprintf("Files of 1 MB or more under shinylive/: %d, kept by the worker: %d\n",
            length(big_rel), sum(big_kept)))
if (length(big_rel)) cat(sprintf("  %s %s (%.1f MB)\n", ifelse(big_kept, "kept", "NOT KEPT"),
                                 big_rel, file.size(big) / 1e6), sep = "")

cat("Stopping the server and opening the site again\n")
server$kill()
Sys.sleep(1)
failed <- character()
offline_secs <- open_timed(timeout = 300)
if (is.na(offline_secs)) {
  seen <- tryCatch(js(paste0(
    "(function(){var f=document.querySelector('iframe');var t=document.body?document.body.innerText:'';",
    "if(f&&f.contentDocument&&f.contentDocument.body)t+=' | frame: '+f.contentDocument.body.innerText;",
    "return t.slice(0,600);})()")), error = function(e) conditionMessage(e))
  cat("The page with the server stopped reads:", seen, "\n")
  # Requests from the page itself. The R engine's own worker keeps a log
  # of its own, which this list leaves out.
  # Ask the worker for the engine files directly, so its answer for each
  # shows whether the copy it kept is served with the server stopped.
  probe <- tryCatch(js(paste0(
    "(async function(){var out=[];for(const p of ['shinylive/webr/R.wasm','shinylive/webr/R.js',",
    "'shinylive/webr/webr-worker.js','shinylive/webr/library.data.gz','shinylive/shinylive.js']){",
    "var t0=performance.now();try{const ctl=new AbortController();setTimeout(()=>ctl.abort(),20000);",
    "const r=await fetch(p,{signal:ctl.signal});const n=(await r.arrayBuffer()).byteLength;",
    "out.push(p+' '+r.status+' '+n+' bytes '+Math.round(performance.now()-t0)+' ms type '+",
    "(r.headers.get('content-type')||''));}catch(e){out.push(p+' failed '+e.name+' after '+",
    "Math.round(performance.now()-t0)+' ms');}}",
    "var m=await caches.match(new Request('shinylive/webr/R.wasm'));",
    "out.push('cache match for R.wasm: '+(m?m.status+' vary '+(m.headers.get('vary')||'none'):'none'));",
    "out.push('controller: '+!!navigator.serviceWorker.controller);return out.join('\\n');})()"),
    await = TRUE), error = function(e) conditionMessage(e))
  cat("The worker's answers with the server stopped:\n", probe, "\n", sep = "")
  cat(sprintf("Requests that failed with the server stopped: %d\n", length(failed)))
  if (length(failed)) cat(sprintf("  %s\n", utils::head(unique(failed), 25)), sep = "")
}
b$close()

res <- list(
  size = "360x740", first_screen_seconds = round(first_secs, 1),
  bytes = round(bytes), megabytes = round(bytes / 1e6, 1),
  files_kept = cache$n %||% 0,
  slow_3g_download_seconds = round(bytes * 8 / 500e3),
  mobile_4mbit_download_seconds = round(bytes * 8 / 4e6),
  worker_controls_page = controlled, files_kept_by_host = kept_hosts,
  large_files_not_kept = as.list(big_rel[!big_kept]),
  offline_first_screen_seconds = round(offline_secs, 1),
  opens_offline = !is.na(offline_secs))
write_json(res, out, auto_unbox = TRUE, pretty = TRUE)
cat(sprintf(paste0("First screen in %.0f s on the runner, %.1f MB downloaded (%.0f s at Slow 3G, %.0f s at 4 Mbit/s).\n",
                   "Offline open: %s.\n"),
            first_secs %||% NA, bytes / 1e6, res$slow_3g_download_seconds,
            res$mobile_4mbit_download_seconds,
            if (res$opens_offline) sprintf("works, first screen in %.0f s", offline_secs) else "FAILED"))
if (is.na(first_secs) || !res$opens_offline) quit(status = 1)
