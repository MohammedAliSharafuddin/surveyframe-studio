# build/time_report.R
# Times the first Report run of a demo in browser SurveyStudio.
#
#   Rscript build/time_report.R [site_url] [--demo=two_group]
#                               [--size=1366x768] [--out=timing.json]
#
# It opens <site_url>?demo=<demo>, waits until the responses are loaded and
# Shiny is idle, then opens the Report screen and measures 2 times from that
# click: the first research question result on screen, and the last one
# with the Report card finished. The result goes to timing.json.

suppressPackageStartupMessages({ library(chromote); library(jsonlite) })
`%||%` <- function(a, b) if (is.null(a)) b else a

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit)) sub(paste0("^--", name, "="), "", hit[length(hit)]) else default
}
positional <- args[!grepl("^--", args)]
base <- if (length(positional)) positional[1] else "http://127.0.0.1:8765/"
demo <- opt("demo", "two_group")
size <- opt("size", "1366x768")
out_file <- opt("out", "timing.json")
width <- as.integer(sub("x.*", "", size))
height <- as.integer(sub(".*x", "", size))

b <- ChromoteSession$new(width = width, height = height)
js <- function(expr, timeout = 60) {
  r <- b$Runtime$evaluate(expr, returnByValue = TRUE, timeout_ = timeout)
  if (!is.null(r$exceptionDetails))
    stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
frame <- function(body) js(sprintf(
  "(function(){var f=document.querySelector('iframe');if(!f||!f.contentDocument)return null;var d=f.contentDocument,w=f.contentWindow;%s})()",
  body))
wait_for <- function(pred, timeout = 300, every = 0.1) {
  t0 <- Sys.time()
  repeat {
    if (isTRUE(tryCatch(pred(), error = function(e) FALSE)))
      return(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) return(NA_real_)
    Sys.sleep(every)
  }
}
idle <- function(timeout = 300) {
  quiet <- 0
  wait_for(function() {
    busy <- frame("return d.documentElement.classList.contains('shiny-busy')")
    quiet <<- if (isFALSE(busy)) quiet + 1 else 0
    quiet >= 6
  }, timeout = timeout, every = 0.25)
}

b$Page$navigate(paste0(base, "?demo=", demo), wait_ = TRUE)
t_start <- wait_for(function() isTRUE(frame(
  "return !!d.querySelector('a[data-tab]')&&!!w.Shiny&&!!w.Shiny.shinyapp&&w.Shiny.shinyapp.isConnected()")),
  timeout = 300, every = 0.5)
if (is.na(t_start)) stop("SurveyStudio did not start at ", base)
t_loaded <- wait_for(function() grepl("Responses loaded", frame("return d.body.innerText") %||% ""),
                     timeout = 120, every = 0.5)
idle()
frame("d.querySelector('a[data-tab=\"export\"]').click();return 1")
t_click <- Sys.time()
since_click <- function(t) if (is.na(t)) NA_real_ else
  as.numeric(difftime(Sys.time(), t_click, units = "secs"))
# Results are the research question cards that carry a result line.
count_js <- "var o=d.getElementById('export_interpretations_ui');if(!o)return 0;
  return o.querySelectorAll('.sf-interp-result').length"
t_first <- since_click(wait_for(function() isTRUE(frame(count_js) >= 1), timeout = 300))
t_last <- wait_for(function() {
  done <- frame("var o=d.getElementById('export_interpretations_ui');
    return !!o && !o.classList.contains('recalculating') &&
      !d.documentElement.classList.contains('shiny-busy') &&
      !o.querySelector('[data-sf-pending]')")
  isTRUE(done) && isTRUE(frame(count_js) >= 1)
}, timeout = 300)
t_last <- since_click(t_last)
n_results <- frame(count_js)
n_cards <- frame("var o=d.getElementById('export_interpretations_ui');return o?o.querySelectorAll('.sf-interp-card').length:0")

res <- list(demo = demo, size = size, base = base,
            seconds_to_app = round(t_start, 2),
            seconds_first_result = round(t_first, 2),
            seconds_last_result = round(t_last, 2),
            result_cards = n_results, research_questions = n_cards,
            surveyframe = tryCatch(readLines(paste0(base, "surveyframe-version.txt"), warn = FALSE)[1],
                                   error = function(e) NA_character_))
writeLines(toJSON(res, auto_unbox = TRUE, pretty = TRUE, na = "null"), out_file)
cat(toJSON(res, auto_unbox = TRUE, pretty = TRUE, na = "null"), "\n")
b$close()
if (is.na(t_first) || is.na(t_last)) quit(status = 1)
