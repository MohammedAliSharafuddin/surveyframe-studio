# build/test_studio_web.R
# Automated browser test of browser SurveyStudio, in headless Chrome.
#
#   Rscript build/test_studio_web.R [site_dir_or_url] [demo]
#
# With a folder (default build/site/) it serves the folder on a local
# port. With an http(s) address it tests that site, as the live one.
# Steps:
#   1. ?demo=<demo> (default two_group) loads, waiting for "Responses loaded"
#   2. every screen in the sidebar opens with no Shiny output error
#   3. every a.shiny-download-link returns 200 with the expected content:
#      .sframe JSON, HTML report, pre-analysis plan, Apps Script, survey HTML
#   4. a blank start opens on Design and takes a .sframe upload
#   5. autosave: after the upload the work is saved, and a reload brings it back
#   6. "Start again" clears the saved work
#   7. an unknown demo name warns and starts blank
#   8. at 360 x 740 the first load is timed and weighed, and with the
#      server stopped the site opens again from the browser's copy
# Exits with status 1 when any check fails.

suppressPackageStartupMessages({
  library(chromote)
  library(jsonlite)
})
`%||%` <- function(a, b) if (is.null(a)) b else a

args <- commandArgs(trailingOnly = TRUE)
here <- normalizePath(dirname(sub("^--file=", "",
  grep("^--file=", commandArgs(FALSE), value = TRUE)[1])), mustWork = TRUE)
target <- if (length(args) >= 1) args[1] else file.path(here, "site")
demo <- if (length(args) >= 2) args[2] else "two_group"
out_dir <- file.path(tempdir(), "studio-web-test")
dir.create(out_dir, showWarnings = FALSE)

# -- Serve -----------------------------------------------------------------
server <- NULL
if (grepl("^https?://", target)) {
  base <- sub("/?$", "/", target)
} else {
  port <- httpuv::randomPort()
  server <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("-e", sprintf("httpuv::runStaticServer('%s', port = %d, browse = FALSE)",
                    normalizePath(target), port)),
    stdout = "|", stderr = "|")
  on.exit(server$kill(), add = TRUE)
  base <- sprintf("http://127.0.0.1:%d/", port)
  for (i in 1:50) {
    ok <- tryCatch({ con <- url(base); readLines(con, 1, warn = FALSE); close(con); TRUE },
                   error = function(e) { try(close(con), silent = TRUE); FALSE })
    if (ok) break
    Sys.sleep(0.2)
  }
}
cat("Testing", base, "\n")

# -- Results ---------------------------------------------------------------
results <- data.frame(step = character(), check = character(), ok = logical(),
                      detail = character())
record <- function(step, check, ok, detail = "") {
  results[nrow(results) + 1, ] <<- list(step, check, isTRUE(ok), as.character(detail)[1])
  cat(sprintf("  [%s] %s: %s %s\n", if (isTRUE(ok)) "PASS" else "FAIL", step, check, detail))
}

# -- Browser helpers -------------------------------------------------------
b <- ChromoteSession$new(width = 1280, height = 900)
console_errors <- character()
invisible(b$Runtime$enable())
b$Runtime$consoleAPICalled(callback_ = function(m) if (m$type == "error") {
  v <- vapply(m$args, function(a) as.character(a$value %||% a$description %||% ""), "")
  console_errors <<- c(console_errors, paste(v, collapse = " "))
}, wait_ = FALSE)

js <- function(expr, timeout = 60, await = FALSE) {
  r <- b$Runtime$evaluate(expr, awaitPromise = await, returnByValue = TRUE,
                          timeout_ = timeout)
  if (!is.null(r$exceptionDetails)) {
    stop("JS error: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  }
  r$result$value
}
FRAME <- "document.querySelector('iframe')"
frame_text <- function() {
  js(sprintf("(function(){var f=%s;return f&&f.contentDocument&&f.contentDocument.body?f.contentDocument.body.innerText:''})()", FRAME)) %||% ""
}
frame_js <- function(body, ...) {
  js(sprintf("(function(){var f=%s;if(!f||!f.contentDocument)return null;var d=f.contentDocument;var w=f.contentWindow;%s})()", FRAME, body), ...)
}
wait_for <- function(pred, timeout = 300, every = 1) {
  t0 <- Sys.time()
  repeat {
    v <- tryCatch(pred(), error = function(e) FALSE)
    if (isTRUE(v)) return(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    if (as.numeric(difftime(Sys.time(), t0, units = "secs")) > timeout) return(NA)
    Sys.sleep(every)
  }
}
# Shiny is idle for 1.5 s in a row.
wait_idle <- function(timeout = 120) {
  quiet <- 0
  wait_for(function() {
    busy <- frame_js("return d.documentElement.classList.contains('shiny-busy')")
    quiet <<- if (isFALSE(busy)) quiet + 1 else 0
    quiet >= 3
  }, timeout = timeout, every = 0.5)
}
open_page <- function(query = "") {
  b$Page$navigate(paste0(base, query), wait_ = TRUE)
  # The app is ready once Studio's sidebar is there and Shiny is connected.
  wait_for(function() isTRUE(frame_js(
    "return !!d.querySelector('a[data-tab]') && !!w.Shiny && !!w.Shiny.shinyapp && w.Shiny.shinyapp.isConnected()")),
    timeout = 300)
}
upload_file <- function(input_id, path) {
  # The file is attached in page JavaScript through a DataTransfer, which
  # fires the same change event a person choosing the file does.
  text <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  frame_js(sprintf(
    "var inp=d.getElementById(%s);var dt=new w.DataTransfer();
     dt.items.add(new w.File([%s], %s, {type:'application/json'}));
     inp.files=dt.files;w.jQuery(inp).trigger('change');return inp.files.length",
    toJSON(input_id, auto_unbox = TRUE), toJSON(text, auto_unbox = TRUE),
    toJSON(basename(path), auto_unbox = TRUE)))
}

# == 1. Demo loads ===========================================================
cat("\n1. ?demo=", demo, "\n", sep = "")
t_app <- open_page(paste0("?demo=", demo))
record("1 demo", "app starts", !is.na(t_app), sprintf("%.0f s to the sidebar", t_app %||% NA))
t_resp <- wait_for(function() grepl("Responses loaded", frame_text()), timeout = 120)
record("1 demo", "\"Responses loaded\" shows", !is.na(t_resp),
       sprintf("%.0f s after the sidebar", t_resp %||% NA))

# == 2. Every screen ==========================================================
cat("\n2. Screens\n")
tabs <- frame_js("return [...d.querySelectorAll('a[data-tab]')].map(a=>a.getAttribute('data-tab'))")
tabs <- unique(unlist(tabs))
record("2 screens", "sidebar lists screens", length(tabs) >= 8, paste(tabs, collapse = ", "))
plan_note_seen <- NA
for (tab in tabs) {
  frame_js(sprintf("var a=d.querySelector('a[data-tab=\"%s\"]');a.click();return true", tab))
  # The first screen that runs the plan: how long it takes to finish.
  if (tab %in% c("analysis", "export") && is.na(plan_note_seen)) {
    plan_note_seen <- TRUE
    t_plan <- wait_idle(timeout = 180)
    record("2 screens", "analysis plan finishes",
           !is.na(t_plan), sprintf("on %s, plan done in about %.0f s", tab, t_plan %||% NA))
  }
  Sys.sleep(1)
  wait_idle()
  st <- frame_js(sprintf(
    "var s=d.querySelector('#screen-%1$s')||d.querySelector('[data-screen=\"%1$s\"]');
     var active=d.querySelector('a[data-tab=\"%1$s\"]').classList.contains('active');
     var errs=[...d.querySelectorAll('.shiny-output-error:not(.shiny-output-error-validation)')]
       .filter(e=>e.offsetParent!==null).map(e=>e.innerText.slice(0,160));
     return {active:active, errors:errs}", tab))
  errs <- unlist(st$errors)
  record("2 screens", tab, isTRUE(st$active) && !length(errs),
         if (length(errs)) paste(errs, collapse = " | ") else "")
}

# == 3. Every download link ====================================================
cat("\n3. Downloads\n")
fetch_js <- "
(async function(){
  var w=document.querySelector('iframe').contentWindow, d=w.document, out=[];
  var done=%s;
  for (const a of d.querySelectorAll('a.shiny-download-link')) {
    if (done.includes(a.id)) continue;
    if (!a.href || a.href.endsWith('#') || a.getAttribute('href')==='') { out.push({id:a.id, status:0}); continue; }
    try {
      const r = await w.fetch(a.href);
      const t = await r.text();
      out.push({id:a.id, status:r.status, type:r.headers.get('content-type')||'',
                disp:r.headers.get('content-disposition')||'', size:t.length,
                head:t.slice(0,400), text:(a.id==='download_sframe_btn'? t : '')});
    } catch (e) { out.push({id:a.id, status:-1, err:String(e)}); }
  }
  return out;
})()"
seen <- list()
for (tab in tabs) {
  frame_js(sprintf("d.querySelector('a[data-tab=\"%s\"]').click();return true", tab))
  Sys.sleep(1)
  wait_idle()
  done <- names(Filter(function(r) identical(as.integer(r$status), 200L), seen))
  res <- js(sprintf(fetch_js, toJSON(as.character(done))), timeout = 600, await = TRUE)
  for (r in res) if (is.null(seen[[r$id]]) || (seen[[r$id]]$status %||% 0) != 200) seen[[r$id]] <- c(r, tab = tab)
}
looks <- list(
  download_sframe_btn = function(r) { x <- tryCatch(fromJSON(r$text, simplifyVector = FALSE), error = function(e) NULL); !is.null(x$items) || !is.null(x$meta) },
  download_report_btn = function(r) grepl("<html|<!DOCTYPE", r$head, ignore.case = TRUE),
  download_plan_btn = function(r) grepl("<html|<!DOCTYPE", r$head, ignore.case = TRUE),
  collect_gs_dl = function(r) grepl("function\\s+do(Post|Get)|SpreadsheetApp", r$head) || grepl("\\.gs", r$disp),
  collect_survey_dl = function(r) grepl("<html|<!DOCTYPE", r$head, ignore.case = TRUE)
)
for (id in names(looks)) {
  r <- seen[[id]]
  if (is.null(r)) { record("3 downloads", id, FALSE, "link not found on any screen"); next }
  ok <- identical(as.integer(r$status), 200L) && r$size > 0 && looks[[id]](r)
  record("3 downloads", id, ok, sprintf("%s, %s, %s chars, %s", r$status, r$type, r$size, sub(".*filename\\*?=", "", r$disp)))
}
for (id in setdiff(names(seen), names(looks))) {
  r <- seen[[id]]
  # A link with no href is an export Studio has not prepared on this demo.
  if ((r$status %||% 0) == 0) { cat(sprintf("  [SKIP] 3 downloads: %s has no link on this demo\n", id)); next }
  record("3 downloads", id, identical(as.integer(r$status), 200L) && r$size > 0,
         sprintf("%s, %s, %s chars", r$status, r$type, r$size))
}
sframe_text <- seen$download_sframe_btn$text %||% ""
sframe_path <- file.path(out_dir, "uploaded.sframe")
writeLines(sframe_text, sframe_path, useBytes = TRUE)
sframe_title <- tryCatch(fromJSON(sframe_text)$meta$title, error = function(e) NULL) %||% ""

# == 4. Blank start and .sframe upload ======================================
cat("\n4. Blank start and upload\n")
# A fresh blank entry: clear any store left by an earlier run.
invisible(open_page(""))
invisible(frame_js("w.indexedDB.deleteDatabase('app'+w.hashCode('surveyframe-studio-own'));return true"))
t_blank <- open_page("")
record("4 blank", "blank start loads", !is.na(t_blank), sprintf("%.0f s", t_blank %||% NA))
invisible(wait_idle())
active <- frame_js("var a=d.querySelector('a[data-tab].active');return a?a.getAttribute('data-tab'):''")
record("4 blank", "opens on Design", identical(active, "design"), active)
page_title <- frame_js("return w.parent.document.title") %||% ""
record("4 blank", "browser tab says SurveyStudio", identical(page_title, "SurveyStudio"), page_title)
record("4 blank", "no questionnaire open", !grepl("Responses loaded", frame_text()))
invisible(upload_file("instr_file", sframe_path))
t_up <- wait_for(function() grepl("Questionnaire loaded", frame_text()) ||
                   (nzchar(sframe_title) && grepl(sframe_title, frame_text(), fixed = TRUE)), timeout = 60)
record("4 blank", ".sframe upload opens the questionnaire", !is.na(t_up), sframe_title)

# == 5. Autosave and reload ===================================================
cat("\n5. Autosave\n")
t_saved <- wait_for(function() !is.null(frame_js("return d.body.getAttribute('data-sfweb-saved')")), timeout = 30)
record("5 autosave", "work saved after the upload", !is.na(t_saved))
Sys.sleep(1.5)  # IndexedDB write
stored <- js("(async function(){var w=document.querySelector('iframe').contentWindow;
  var db=new w.Dexie('app'+w.hashCode('surveyframe-studio-own'));
  db.version(1).stores({shinyStoresPlus:'++id,app,var,type,value,created'});
  var rows=await db.shinyStoresPlus.toArray(); db.close();
  return rows.map(r=>r.var+':'+String(r.value).length).join(',');})()", await = TRUE)
record("5 autosave", "IndexedDB holds the state", grepl("sfweb_state:[0-9]{3,}", stored %||% ""), stored)
invisible(b$Page$reload())
Sys.sleep(1)
t_re <- open_page("")
t_rest <- wait_for(function() identical(frame_js("return d.body.getAttribute('data-sfweb-restored')"), "true"), timeout = 30)
record("5 autosave", "reload restores the work", !is.na(t_rest))
# The status line reads "Valid Questionnaire" once the restored one renders.
last_txt <- ""
t_title <- wait_for(function() {
  last_txt <<- gsub("\\s+", " ", frame_text())
  grepl("Valid Questionnaire", last_txt) && grepl(sframe_title, last_txt, fixed = TRUE)
}, timeout = 40)
record("5 autosave", "restored questionnaire is the uploaded one", !is.na(t_title),
       if (is.na(t_title)) substr(last_txt, 1, 600) else sframe_title)

# == 6. Start again ============================================================
cat("\n6. Start again\n")
# The links sit in the side menu or in the More actions menu, whichever
# shows at this size. A surveyframe with no More actions menu (0.4.3)
# keeps them in the corner.
foot <- frame_js(paste0(
  "var f=d.getElementById('sfweb-foot');var m=d.getElementById('sfweb-menu-cran');",
  "var shown=f&&f.getClientRects().length>0;",
  "if(shown&&f.closest('#studio_sidebar'))return 'side menu';",
  "if(m&&!m.parentNode.classList.contains('sfweb-hidden'))return 'more menu';",
  "if(shown&&!d.getElementById('studio_more_menu'))return 'corner, no More actions menu';",
  "return 'none'")) %||% "none"
record("6 reset", "CRAN and Start again links are in a menu",
       foot %in% c("side menu", "more menu", "corner, no More actions menu"), foot)
invisible(frame_js("w.confirm=function(){return true};d.querySelector('.sfweb-reset').click();return true"))
Sys.sleep(3)
invisible(open_page(""))
Sys.sleep(5)
record("6 reset", "saved work cleared",
       is.null(frame_js("return d.body.getAttribute('data-sfweb-restored')")))

# == 7. Unknown demo =========================================================
cat("\n7. Unknown demo\n")
invisible(open_page("?demo=no_such_demo"))
t_warn <- wait_for(function() grepl("There is no demo called", frame_text()), timeout = 30)
record("7 unknown demo", "warns and starts blank", !is.na(t_warn))

# == 8. Phone first load and offline open ===================================
# Needs the site folder, since the check stops its own server to show the
# site opens from the browser's copy. On a runner that tests a served URL,
# the folder is site/ in the working directory.
site_dir <- if (!grepl("^https?://", target)) target else if (dir.exists("site")) "site" else ""
if (nzchar(site_dir)) {
  cat("\n8. Phone first load and offline open\n")
  fl_out <- file.path(out_dir, "first-load.json")
  system2(file.path(R.home("bin"), "Rscript"),
          c(shQuote(file.path(here, "first_load.R")), shQuote(site_dir), paste0("--out=", fl_out)))
  fl <- tryCatch(fromJSON(fl_out), error = function(e) list())
  record("8 phone", "first screen at 360 x 740", is.numeric(fl$first_screen_seconds) && !is.na(fl$first_screen_seconds),
         sprintf("%s s, %s MB", fl$first_screen_seconds %||% "no", fl$megabytes %||% "?"))
  record("8 phone", "opens again with the server stopped", isTRUE(fl$opens_offline),
         sprintf("%s s", fl$offline_first_screen_seconds %||% "no"))
}

# -- Report ------------------------------------------------------------------
b$screenshot(file.path(out_dir, "last.png"), wait_ = TRUE)
errs <- unique(substr(console_errors, 1, 200))
if (length(errs)) {
  cat("\nBrowser console errors (not counted as failures):\n")
  cat(paste0("  ", errs), sep = "\n")
}
n_fail <- sum(!results$ok)
cat(sprintf("\n%d checks, %d passed, %d failed. Artefacts in %s\n",
            nrow(results), sum(results$ok), n_fail, out_dir))
utils::write.csv(results, file.path(out_dir, "results.csv"), row.names = FALSE)
b$close()
if (n_fail) quit(status = 1)
