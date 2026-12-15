# build/walkthrough/every_demo.R
# Opens every demo in browser SurveyStudio and visits every screen, and
# records each error Studio shows in red: an output that stopped with an
# error, and an error notification. The default window is a laptop at a
# browser zoom of 80 percent (device pixel ratio 0.8), where a chart can
# round to a different size than at 100 percent.
#
#   Rscript build/walkthrough/every_demo.R [--size=WxH] [--dpr=N]
#                                          [--demos=a,b] [--out=<dir>]
#                                          [site_url]
#
# --size defaults to 1280x800 and --dpr to 0.8. --demos limits the walk to
# the named demos. Writes <out>/every-demo/ with findings.csv and a
# screenshot of each screen that showed an error. Exits with status 1 when
# any screen showed an error or a demo did not open.

suppressPackageStartupMessages({ library(chromote); library(jsonlite) })
`%||%` <- function(a, b) if (is.null(a)) b else a

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "(=|$)"), args, value = TRUE)
  if (!length(hit)) return(default)
  v <- sub(paste0("^--", name, "=?"), "", hit[length(hit)])
  if (nzchar(v)) v else TRUE
}
size <- opt("size", "1280x800")
if (!grepl("^[0-9]+x[0-9]+$", size)) stop("--size must be WxH, such as 1280x800")
width <- as.integer(sub("x.*", "", size))
height <- as.integer(sub(".*x", "", size))
dpr <- as.numeric(opt("dpr", 0.8))
only <- opt("demos", "")
only <- if (isTRUE(only) || !nzchar(only)) character() else strsplit(only, ",")[[1]]
positional <- args[!grepl("^--", args)]
base <- if (length(positional)) positional[1] else "http://127.0.0.1:8765/"
out <- file.path(opt("out", "out"), "every-demo")
unlink(out, recursive = TRUE); dir.create(out, recursive = TRUE)

findings <- data.frame(demo = character(), screen = character(), kind = character(),
                       detail = character())
note <- function(demo, screen, kind, detail) {
  findings[nrow(findings) + 1, ] <<- list(demo, screen, kind, detail)
  cat(sprintf("  [%s] %s / %s: %s\n", kind, demo, screen, detail))
}

b <- ChromoteSession$new(width = width, height = height)
invisible(b$Emulation$setDeviceMetricsOverride(width = width, height = height,
  deviceScaleFactor = dpr, mobile = FALSE))
invisible(b$Runtime$enable())

js <- function(expr, timeout = 60) {
  r <- b$Runtime$evaluate(expr, returnByValue = TRUE, timeout_ = timeout)
  if (!is.null(r$exceptionDetails))
    stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
PRE <- "var F=document.querySelector('iframe');var d=F.contentDocument,w=F.contentWindow;"
run <- function(body, ...) js(sprintf("(function(){%s;%s})()", PRE, body), ...)
wait_for <- function(pred, timeout = 60, every = 0.5) {
  t0 <- Sys.time()
  repeat {
    if (isTRUE(tryCatch(pred(), error = function(e) FALSE)))
      return(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    if (difftime(Sys.time(), t0, units = "secs") > timeout) return(NA)
    Sys.sleep(every)
  }
}
idle <- function(timeout = 150) {
  q <- 0
  wait_for(function() { busy <- run("return d.documentElement.classList.contains('shiny-busy')")
    q <<- if (isFALSE(busy)) q + 1 else 0; q >= 4 }, timeout, 0.5)
}
nav <- function(tab) {
  sel <- if (tab == "plan") "a[data-nav=\"plan\"]" else sprintf("a[data-tab=\"%s\"]", tab)
  run(sprintf("var a=d.querySelector('.studio-nav %s');if(!a)throw new Error('no tab %s');a.click();return 1",
              sel, tab))
  Sys.sleep(1)
  idle()
}
# Red errors on the screen that is open: an output that stopped with an
# error (a validate() message is grey, so it is left out) and an error
# notification.
red_js <- "var s=d.querySelector('[id^=\"screen-\"].active')||d.body;
  var o=[...s.querySelectorAll('.shiny-output-error')].filter(e=>!e.classList.contains('shiny-output-error-validation')&&e.offsetParent!==null)
    .map(e=>'output '+(e.id||e.closest('[id]')&&e.closest('[id]').id||'')+': '+e.innerText.trim().replace(/\\s+/g,' ').slice(0,200));
  var n=[...d.querySelectorAll('.shiny-notification-error')].map(e=>'notification: '+e.innerText.trim().replace(/\\s+/g,' ').slice(0,200));
  return o.concat(n);"

cat("Every demo at", width, "by", height, "DPR", dpr, "on", base, "\n")
b$Page$navigate(base, wait_ = TRUE)
t <- wait_for(function() isTRUE(run("return !!d.querySelector('a[data-tab]')&&!!w.Shiny&&w.Shiny.shinyapp.isConnected()")), 400)
if (is.na(t)) stop("Studio did not start")
# A fresh start: clear saved work from an earlier visit.
run("w.indexedDB.deleteDatabase('app'+w.hashCode('surveyframe-studio-own'));return 1")
b$Page$reload(); Sys.sleep(2)
wait_for(function() isTRUE(run("return !!w.Shiny&&w.Shiny.shinyapp.isConnected()")), 400)
idle()
cat(sprintf("Studio ready in %.0f s\n", t))

demos <- unlist(run("return [...d.querySelectorAll('#start_demo_pick option')].map(o=>o.value)"))
if (length(only)) demos <- intersect(only, demos)
screens <- unlist(run("var t=[...d.querySelectorAll('.studio-nav a[data-tab]')].map(a=>a.getAttribute('data-tab'));
  if(d.querySelector('.studio-nav a[data-nav=\"plan\"]'))t.splice(t.indexOf('design')+1,0,'plan');
  return [...new Set(t)]"))
cat("Demos:", length(demos), " Screens:", paste(screens, collapse = ", "), "\n")

for (i in seq_along(demos)) {
  demo <- demos[i]
  t0 <- Sys.time()
  cat(sprintf("\n== %d/%d %s\n", i, length(demos), demo))
  opened <- tryCatch({
    nav("open")
    run(sprintf("w.$('#start_demo_pick').val(%s).trigger('change');setTimeout(function(){w.$('#start_demo_btn').click()},300);return 1",
                toJSON(demo, auto_unbox = TRUE)))
    !is.na(wait_for(function() isTRUE(run("return !!d.getElementById('studio_demo_banner')")), 120))
  }, error = function(e) { note(demo, "open", "ERROR", conditionMessage(e)); FALSE })
  if (!opened) { note(demo, "open", "ERROR", "the demo did not open"); next }
  idle()
  # Close any notification left from the screen before.
  run("d.querySelectorAll('.shiny-notification .shiny-notification-close').forEach(x=>x.click());return 1")
  for (s in screens) {
    seen <- tryCatch({
      nav(s)
      unlist(run(red_js))
    }, error = function(e) paste("walk:", conditionMessage(e)))
    if (length(seen)) {
      for (x in unique(seen)) note(demo, s, "RED", x)
      b$screenshot(file.path(out, sprintf("%s_%s.png", demo, s)), wait_ = TRUE)
      run("d.querySelectorAll('.shiny-notification .shiny-notification-close').forEach(x=>x.click());return 1")
    }
  }
  cat(sprintf("  %s done in %.0f s\n", demo, as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

utils::write.csv(findings, file.path(out, "findings.csv"), row.names = FALSE)
cat(sprintf("\nEvery demo at %dx%d, DPR %s: %d demos, %d screens, %d findings. Output in %s\n",
            width, height, dpr, length(demos), length(screens), nrow(findings), out))
b$close()
if (nrow(findings) > 0) quit(status = 1)
