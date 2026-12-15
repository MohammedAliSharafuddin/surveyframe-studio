# build/walkthrough/download_probe.R
# Finds why a download link that a fetch from the page returns gives no
# file when it is pressed. Opens 1 demo on Report, then presses a plain
# file link on the page as a check of the test browser, and presses
# Studio's report link 3 ways. For each press it prints the requests the
# page made, their status, and whether the service worker answered them,
# and whether a file arrived.
#
#   Rscript build/walkthrough/download_probe.R [site_url ...]

suppressPackageStartupMessages({ library(chromote); library(jsonlite) })
`%||%` <- function(a, b) if (is.null(a)) b else a
sites <- commandArgs(trailingOnly = TRUE)
if (!length(sites)) sites <- "http://127.0.0.1:8765/"

probe <- function(base) {
  cat("\n######## ", base, "\n")
  b <- ChromoteSession$new(width = 1280, height = 800)
  on.exit(try(b$close(), silent = TRUE))
  b$Runtime$enable(); b$Network$enable()
  log <- list()
  b$Network$requestWillBeSent(callback_ = function(m) {
    if (grepl("download|favicon|probe", m$request$url))
      log[[length(log) + 1]] <<- sprintf("req  %s %s type=%s", m$request$method, m$request$url, m$type %||% "")
  })
  b$Network$responseReceived(callback_ = function(m) {
    if (grepl("download|favicon|probe", m$response$url))
      log[[length(log) + 1]] <<- sprintf("resp %s %s fromServiceWorker=%s type=%s", m$response$status,
        m$response$url, isTRUE(m$response$fromServiceWorker), m$type %||% "")
  })
  b$Network$loadingFailed(callback_ = function(m) {
    log[[length(log) + 1]] <<- sprintf("fail %s %s %s", m$requestId, m$errorText %||% "", m$type %||% "")
  })
  b$Browser$downloadWillBegin(callback_ = function(m)
    log[[length(log) + 1]] <<- sprintf("dl begin %s %s", m$suggestedFilename %||% "", m$url %||% ""))
  b$Browser$downloadProgress(callback_ = function(m)
    if (!identical(m$state, "inProgress")) log[[length(log) + 1]] <<- sprintf("dl %s %s bytes", m$state, m$receivedBytes %||% ""))
  js <- function(expr, timeout = 60, await = FALSE) {
    r <- b$Runtime$evaluate(expr, returnByValue = TRUE, awaitPromise = await, timeout_ = timeout)
    if (!is.null(r$exceptionDetails)) stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
    r$result$value
  }
  PRE <- "var F=document.querySelector('iframe');var d=F.contentDocument,w=F.contentWindow;"
  run <- function(body, ...) js(sprintf("(function(){%s;%s})()", PRE, body), ...)
  wait_for <- function(pred, timeout = 60) { t0 <- Sys.time(); repeat {
    if (isTRUE(tryCatch(pred(), error = function(e) FALSE))) return(TRUE)
    if (difftime(Sys.time(), t0, units = "secs") > timeout) return(FALSE); Sys.sleep(0.5) } }
  b$Page$navigate(base, wait_ = TRUE)
  if (!wait_for(function() isTRUE(run("return !!d.querySelector('a[data-tab]')&&!!w.Shiny&&w.Shiny.shinyapp.isConnected()")), 400))
    stop("Studio did not start")
  cat("controller:", js("String(!!navigator.serviceWorker.controller)"),
      " scope:", js("(async()=>{var r=await navigator.serviceWorker.getRegistration();return r?r.scope+' '+(r.active&&r.active.scriptURL):'none'})()", await = TRUE), "\n")
  cat("iframe src:", run("return F.src"), " iframe controlled:", run("return String(!!w.navigator.serviceWorker.controller)"), "\n")
  run("w.$('#start_demo_pick').val('two_group').trigger('change');setTimeout(function(){w.$('#start_demo_btn').click()},300);return 1")
  wait_for(function() isTRUE(run("return !!d.getElementById('studio_demo_banner')")), 120)
  run("d.querySelector('.studio-nav a[data-tab=\"export\"]').click();return 1"); Sys.sleep(5)
  cat("report link:", run("var a=d.getElementById('download_report_btn');return a?a.outerHTML.slice(0,300):'none'"), "\n")
  cat("base tag:", run("var x=d.querySelector('base');return x?x.href:'none'"), " doc url:", run("return d.URL"), "\n")
  dir <- tempfile("dl"); dir.create(dir)
  b$Browser$setDownloadBehavior(behavior = "allow", downloadPath = normalizePath(dir), eventsEnabled = TRUE)
  press <- function(label, setup_js, id, in_frame = TRUE) {
    log <<- list()
    before <- list.files(dir)
    if (nzchar(setup_js)) run(setup_js)
    xy <- unlist(if (in_frame) run(sprintf("var a=d.getElementById('%s');a.scrollIntoView({block:'center'});var r=a.getBoundingClientRect(),f=F.getBoundingClientRect();return [f.left+r.left+r.width/2,f.top+r.top+r.height/2]", id))
                 else js(sprintf("(function(){var a=document.getElementById('%s');var r=a.getBoundingClientRect();return [r.left+r.width/2,r.top+r.height/2]})()", id)))
    for (type in c("mouseMoved", "mousePressed", "mouseReleased"))
      b$Input$dispatchMouseEvent(type = type, x = xy[1], y = xy[2], button = "left", clickCount = if (type == "mouseMoved") 0L else 1L)
    got <- wait_for(function() { f <- setdiff(list.files(dir), before); length(f[!grepl("crdownload$", f)]) > 0 }, 40)
    cat(sprintf("\n-- %s: %s\n", label, if (got) paste("file", paste(setdiff(list.files(dir), before), collapse = ", ")) else "NO FILE"))
    for (x in log) cat("   ", x, "\n")
  }
  # 1. The test browser itself: a plain file on the site, pressed.
  js("(function(){var a=document.createElement('a');a.id='probe_plain';a.href='favicon.png';a.download='probe.png';a.textContent='PLAIN';a.style='position:fixed;left:5px;top:5px;z-index:99999;background:#ff0;padding:8px';document.body.appendChild(a);return 1})()")
  press("plain file link on the top page", "", "probe_plain", in_frame = FALSE)
  # 2. Studio's report link as it is.
  press("report link as Shiny draws it", "", "download_report_btn")
  # 3. The same link without target=_blank.
  press("report link without target", "d.getElementById('download_report_btn').removeAttribute('target');return 1", "download_report_btn")
  # 4. The same address fetched by the page.
  log <<- list()
  r <- run("var a=d.getElementById('download_report_btn');return w.fetch(a.href).then(r=>r.status+' '+r.headers.get('content-disposition'))", await = TRUE, timeout = 200)
  cat("\n-- fetch of the same address:", r, "\n"); for (x in log) cat("   ", x, "\n")
}
for (s in sites) tryCatch(probe(s), error = function(e) cat("probe failed on", s, ":", conditionMessage(e), "\n"))
