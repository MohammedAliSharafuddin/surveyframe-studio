# build/walkthrough/pass1.R
# Pass 1 of the "Using AI tools for study" walk-through: drives browser
# SurveyStudio from a blank start through the whole workflow at one window
# size, screenshots every step and checks for console errors, failed
# requests, elements wider than the window and clipped content, inside
# Studio and inside the builder's own frame. It times each step.
#
#   Rscript build/walkthrough/pass1.R --size=WxH [--touch] [--dpr=N]
#                                     [--out=<dir>] [site_url]
#
# --size defaults to 1920x1080. --touch emulates a touch screen as a phone
# or tablet browser reports it. --dpr sets the device pixel ratio
# (default 1). site_url defaults to http://127.0.0.1:8765/ (a server must
# be running). Writes <out>/<W>x<H>/ (out defaults to out/ under the current
# folder): step PNGs, findings.csv, log.json with every finding and step
# time, and the data and files downloaded on the way. Exits with status 1
# when a step fails, or the walk logs a console error, a failed request or
# an element wider than the window.
#
# The builder steps call the builder's own handlers (the functions its
# buttons call) and set its fields with change events, as typing does.

suppressPackageStartupMessages({ library(chromote); library(jsonlite) })
`%||%` <- function(a, b) if (is.null(a)) b else a

args <- commandArgs(trailingOnly = TRUE)
opt <- function(name, default = NULL) {
  hit <- grep(paste0("^--", name, "(=|$)"), args, value = TRUE)
  if (!length(hit)) return(default)
  v <- sub(paste0("^--", name, "=?"), "", hit[length(hit)])
  if (nzchar(v)) v else TRUE
}
size <- opt("size", "1920x1080")
if (!grepl("^[0-9]+x[0-9]+$", size)) stop("--size must be WxH, such as 390x844")
width <- as.integer(sub("x.*", "", size))
height <- as.integer(sub(".*x", "", size))
touch <- isTRUE(opt("touch", FALSE))
dpr <- as.numeric(opt("dpr", 1))
positional <- args[!grepl("^--", args)]
base <- if (length(positional)) positional[1] else "http://127.0.0.1:8765/"
here <- normalizePath(dirname(sub("^--file=", "",
  grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "make_data.R"))
out <- file.path(opt("out", "out"), sprintf("%dx%d", width, height))
unlink(out, recursive = TRUE); dir.create(out, recursive = TRUE)

findings <- data.frame(step = character(), kind = character(), detail = character())
note <- function(step, kind, detail) {
  findings[nrow(findings) + 1, ] <<- list(step, kind, detail)
  cat(sprintf("  [%s] %s: %s\n", kind, step, detail))
}

b <- ChromoteSession$new(width = width, height = height)
invisible(b$Emulation$setDeviceMetricsOverride(width = width, height = height,
  deviceScaleFactor = dpr, mobile = touch))
if (touch) invisible(b$Emulation$setTouchEmulationEnabled(enabled = TRUE))
invisible(b$Runtime$enable())
invisible(b$Network$enable())
# A request that fails, or answers with status 400 or more, is a finding.
failed_requests <- character()
req_urls <- new.env()
b$Network$requestWillBeSent(callback_ = function(m) assign(m$requestId, m$request$url, envir = req_urls), wait_ = FALSE)
b$Network$responseReceived(callback_ = function(m) if (isTRUE(m$response$status >= 400))
  failed_requests <<- c(failed_requests, sprintf("%s %s", m$response$status, m$response$url)), wait_ = FALSE)
b$Network$loadingFailed(callback_ = function(m) if (!isTRUE(m$canceled))
  failed_requests <<- c(failed_requests, sprintf("%s %s", m$errorText,
    get0(m$requestId, envir = req_urls, inherits = FALSE) %||% m$requestId)), wait_ = FALSE)
errs <- character()
b$Runtime$consoleAPICalled(callback_ = function(m) if (m$type == "error") {
  v <- vapply(m$args, function(a) as.character(a$value %||% a$description %||% ""), "")
  errs <<- c(errs, paste(v, collapse = " "))
}, wait_ = FALSE)
b$Runtime$exceptionThrown(callback_ = function(m)
  errs <<- c(errs, paste("EXCEPTION", m$exceptionDetails$exception$description %||% m$exceptionDetails$text)),
  wait_ = FALSE)

js <- function(expr, timeout = 60, await = FALSE) {
  r <- b$Runtime$evaluate(expr, awaitPromise = await, returnByValue = TRUE, timeout_ = timeout)
  if (!is.null(r$exceptionDetails))
    stop("JS: ", r$exceptionDetails$exception$description %||% r$exceptionDetails$text)
  r$result$value
}
# S: Studio's document and window. B, BD: the builder's window and document.
PRE <- "var F=document.querySelector('iframe');var d=F.contentDocument,w=F.contentWindow;
  var BF=d.getElementById('design_frame');var B=BF?BF.contentWindow:null,BD=BF?BF.contentDocument:null;
  function setv(id,v){var e=BD.getElementById(id);if(!e)throw new Error('no field '+id);
    if(e.type==='checkbox'){e.checked=!!v;}else{e.value=v;}
    e.dispatchEvent(new B.Event('input',{bubbles:true}));e.dispatchEvent(new B.Event('change',{bubbles:true}));e.dispatchEvent(new B.FocusEvent('blur'));return true;}
  function bclick(sel){var e=BD.querySelector(sel);if(!e)throw new Error('no '+sel);e.click();return true;}
  function bbtn(text){var e=[...BD.querySelectorAll('button')].filter(x=>x.textContent.trim()===text&&x.offsetParent!==null);
    if(!e.length)throw new Error('no visible button '+text);e[0].click();return true;}"
run <- function(body, ...) js(sprintf("(function(){%s;%s})()", PRE, body), ...)
# The phone view keeps the status panel in the closed Menu, where Shiny does not render it, so checks also read the header and the Quality summary.
txt <- function() gsub("\\s+", " ", run("return d.body.innerText+' '+[...d.querySelectorAll('.studio-nav-wrap')].map(x=>x.textContent).join(' ')") %||% "")
wait_for <- function(pred, timeout = 60, every = 0.5) {
  t0 <- Sys.time()
  repeat {
    if (isTRUE(tryCatch(pred(), error = function(e) FALSE))) return(as.numeric(difftime(Sys.time(), t0, units = "secs")))
    if (difftime(Sys.time(), t0, units = "secs") > timeout) return(NA)
    Sys.sleep(every)
  }
}
idle <- function(timeout = 180) {
  q <- 0
  wait_for(function() { busy <- run("return d.documentElement.classList.contains('shiny-busy')")
    q <<- if (isFALSE(busy)) q + 1 else 0; q >= 3 }, timeout, 0.5)
}
nav <- function(tab) {
  try(run("var m=[...d.querySelectorAll('button,a')].find(x=>x.textContent.trim()==='Menu'&&x.offsetParent!==null);if(m)m.click();return 1"), silent = TRUE)
  Sys.sleep(0.4)
  sel <- if (tab == "plan") "a[data-nav=\"plan\"]" else sprintf("a[data-tab=\"%s\"]", tab)
  run(sprintf("d.querySelector('.studio-nav %s').click();return 1", sel))
  Sys.sleep(1); idle()
}

# Overflow and clipping, in Studio and in the builder.
probe_js <- "
function scan(doc, win, where){
  var W=win.innerWidth, out=[];
  var se=doc.scrollingElement||doc.documentElement;
  if(se.scrollWidth>W+2) out.push(where+': page is '+se.scrollWidth+' px wide in a '+W+' px view');
  // The builder's closed item editor waits off-canvas, which is by design.
  var parked=doc.querySelector('.inspector:not(.open)');
  var els=[...doc.querySelectorAll('body *')].filter(e=>e.offsetParent!==null&&e.getClientRects().length&&!(parked&&(parked.contains(e)||e.classList.contains('build-shell')))&&!e.classList.contains('sr-only'));
  els.forEach(function(e){
    var cs=win.getComputedStyle(e);
    if(e.scrollWidth>e.clientWidth+4 && e.clientWidth>0 && /(hidden|clip)/.test(cs.overflowX) && !/(SELECT|INPUT|TEXTAREA)/.test(e.tagName))
      out.push(where+': clipped '+e.tagName.toLowerCase()+(e.id?'#'+e.id:'')+(typeof e.className==='string'&&e.className?'.'+e.className.trim().split(/\\s+/).slice(0,2).join('.'):'')+' content '+e.scrollWidth+' in '+e.clientWidth+' px');
  });
  var off=els.filter(function(e){var r=e.getBoundingClientRect();return r.width>0&&r.right>W+2&&e.children.length===0;})
    .map(function(e){var p=e,sc=false;while(p&&p!==doc.body){var o=win.getComputedStyle(p).overflowX;if(/(auto|scroll)/.test(o)){sc=true;break;}p=p.parentElement;}
      return (sc?'scrolls sideways ':'off screen ')+e.tagName.toLowerCase()+(e.id?'#'+e.id:'')+' right '+Math.round(e.getBoundingClientRect().right);});
  var uniq=[...new Set(off.filter(x=>x.startsWith('off')))].slice(0,5); uniq.forEach(x=>out.push(where+': '+x));
  var sc=[...new Set(off.filter(x=>x.startsWith('scrolls')))].length; if(sc) out.push(where+': '+sc+' elements in a sideways-scrolling box');
  return out;
}
var res=scan(d,w,'Studio');
if(BF && BF.offsetParent!==null) res=res.concat(scan(BD,B,'Builder'));
return res;"
n_step <- 0
logged <- 0
logged_req <- 0
step_times <- data.frame(step = character(), seconds = numeric(), ok = logical())
step <- function(name, expr) {
  n_step <<- n_step + 1
  label <- sprintf("%02d_%s", n_step, name)
  cat("\n==", label, "\n")
  t0 <- Sys.time()
  ok <- tryCatch({ force(expr); TRUE }, error = function(e) { note(label, "ERROR", conditionMessage(e)); FALSE })
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  step_times[nrow(step_times) + 1, ] <<- list(label, round(secs, 2), ok)
  cat(sprintf("  %.1f s\n", secs))
  for (x in unique(failed_requests[seq_along(failed_requests) > logged_req])) note(label, "REQUEST", substr(x, 1, 300))
  logged_req <<- length(failed_requests)
  nt <- tryCatch(unlist(run("return [...d.querySelectorAll('.shiny-notification')].map(x=>x.innerText.trim())")), error = function(e) NULL)
  for (x in unique(nt)) if (nzchar(x)) note(label, "NOTICE", substr(gsub("\\s+", " ", x), 1, 300))
  cat(sprintf("---- %s\n", label), errs[seq_len(length(errs)) > logged], sep = "\n", file = file.path(out, "r_messages.log"), append = TRUE)
  logged <<- length(errs)
  Sys.sleep(0.6)
  p <- tryCatch(unlist(run(probe_js)), error = function(e) paste("probe failed:", conditionMessage(e)))
  for (x in unique(p)) note(label, if (grepl("(off screen|page is)", x)) "WIDE" else if (grepl("clipped", x)) "CLIPPED" else "info", x)
  b$screenshot(file.path(out, paste0(label, ".png")), wait_ = TRUE)
  invisible(ok)
}
# Press a download link as a person does, with a tap on a touch screen
# and the mouse otherwise, and wait for the file in a download folder. A
# fetch from the page can return the file while the browser's own download
# of the same link fails, so each link is pressed as well as fetched.
press_link <- function(id, file, limit = 120) {
  dir <- file.path(out, "pressed", sub("[.][^.]*$", "", file))
  unlink(dir, recursive = TRUE); dir.create(dir, recursive = TRUE)
  b$Browser$setDownloadBehavior(behavior = "allow", downloadPath = normalizePath(dir),
                                eventsEnabled = TRUE)
  xy <- unlist(run(sprintf("var a=d.getElementById('%s');if(!a)throw new Error('no link %s');
    a.scrollIntoView({block:'center'});var r=a.getBoundingClientRect(),f=F.getBoundingClientRect();
    return [f.left+r.left+r.width/2,f.top+r.top+r.height/2]", id, id)))
  if (touch) {
    pt <- list(list(x = xy[1], y = xy[2]))
    b$Input$dispatchTouchEvent(type = "touchStart", touchPoints = pt)
    b$Input$dispatchTouchEvent(type = "touchEnd", touchPoints = list())
  } else {
    for (type in c("mouseMoved", "mousePressed", "mouseReleased"))
      b$Input$dispatchMouseEvent(type = type, x = xy[1], y = xy[2], button = "left",
                                 clickCount = if (type == "mouseMoved") 0L else 1L)
  }
  got <- character(); seen <- character()
  t <- wait_for(function() {
    n <- tryCatch(run("return [...d.querySelectorAll('.shiny-notification')].map(z=>z.innerText.replace(/^\\W+/,'')).join(' | ')"), error = function(e) "")
    if (is.character(n) && nzchar(n)) seen <<- unique(c(seen, n))
    f <- list.files(dir, full.names = TRUE)
    got <<- f[!grepl("[.]crdownload$", f) & file.size(f) > 0]
    length(got) > 0
  }, limit)
  if (is.na(t)) {
    why <- tryCatch(run(sprintf("var a=d.getElementById('%s');var x=%f-F.getBoundingClientRect().left,y=%f-F.getBoundingClientRect().top;
      var e=d.elementFromPoint(x,y);var n=[...d.querySelectorAll('.shiny-notification')].map(z=>z.innerText).join(' | ');
      return 'at point: '+(e?(e.tagName+'#'+e.id+'.'+e.className):'none')+'; link class: '+a.className+'; href: '+String(a.getAttribute('href')).slice(0,60)+'; notes: '+n",
      id, xy[1], xy[2])), error = function(e) conditionMessage(e))
    cat("  notifications while waiting:", paste(seen, collapse = " || "), "\n")
    cat("  press diagnosis:", why, "\n  folder holds:", paste(list.files(dir, all.files = TRUE, no.. = TRUE), collapse = ", "), "\n")
    stop(id, " was pressed and no file arrived in ", limit, " s")
  }
  head <- readChar(got[1], min(300, file.size(got[1])), useBytes = TRUE)
  if (grepl("Couldn't find parent page|<title>404|^Not Found", head, useBytes = TRUE))
    stop(id, " was pressed and the file holds an error page")
  cat(sprintf("  pressed %s: %s, %d bytes in %.0f s\n", id, basename(got[1]), file.size(got[1]), t))
  invisible(got[1])
}
fetch_link <- function(id, file) {
  r <- js(sprintf("(async function(){var w=document.querySelector('iframe').contentWindow;var a=w.document.getElementById('%s');
    if(!a||!a.href||a.href.endsWith('#'))return {status:0};var r=await w.fetch(a.href);var t=await r.text();
    return {status:r.status,text:t}})()", id), timeout = 300, await = TRUE)
  if (!identical(as.integer(r$status), 200L)) stop(id, " returned ", r$status)
  writeLines(r$text, file.path(out, file), useBytes = TRUE)
  press_link(id, file)
  r$text
}

cat("Pass 1 at", width, "by", height, "on", base, "\n")

# == Open ======================================================================
step("open_blank", {
  b$Page$navigate(base, wait_ = TRUE)
  t <- wait_for(function() isTRUE(run("return !!d.querySelector('a[data-tab]')&&!!w.Shiny&&w.Shiny.shinyapp.isConnected()")), 300)
  if (is.na(t)) stop("Studio did not start")
  # A fresh start: clear saved work from an earlier pass.
  run("w.indexedDB.deleteDatabase('app'+w.hashCode('surveyframe-studio-own'));return 1")
  b$Page$reload(); Sys.sleep(2)
  wait_for(function() isTRUE(run("return !!w.Shiny&&w.Shiny.shinyapp.isConnected()")), 300); idle()
  # The blank-start line sits in the builder's empty list, inside design_frame.
  wait_for(function() isTRUE(run("return !!BD&&!!BD.getElementById('itemList')")), 60)
  said <- paste(txt(), gsub("\\s+", " ", run("return BD?BD.body.innerText:''") %||% ""))
  if (!grepl("No questionnaire open", said)) note("open", "ISSUE", "blank start does not say No questionnaire open")
})

# == Design ====================================================================
step("design_empty", {
  nav("design"); wait_for(function() isTRUE(run("return !!B&&!!B.qAdd")), 60)
  # A blank start cues Survey settings 3 times until the first tap on it.
  cue <- run("var s=BD.getElementById('settingsBtn');if(!s)return null;var c=B.getComputedStyle(s);
    return {on:s.classList.contains('sf-cue'),name:c.animationName,count:c.animationIterationCount}")
  if (!isTRUE(cue$on)) note("cue", "ISSUE", "Survey settings shows no cue at a blank start")
  else cat(sprintf("  Survey settings cue: %s, played %s times\n", cue$name, cue$count))
  if (isTRUE(cue$on) && !identical(cue$count, "3")) note("cue", "ISSUE", sprintf("cue plays %s times, 3 expected", cue$count))
})
step("settings_general", {
  run("B.openSettings('meta');return 1")
  gone <- run("var s=BD.getElementById('settingsBtn');return {on:!!s&&s.classList.contains('sf-cue'),kept:B.localStorage.getItem('sf_cue_done')}")
  if (isTRUE(gone$on) || !identical(gone$kept, "1")) note("cue", "ISSUE", "the first tap on Survey settings did not end the cue")
  run("setv('s-title','Using AI tools for study');
       setv('s-desc','A technology acceptance survey of how university students use AI tools for study. Demonstration with simulated responses.');return 1")
})
step("settings_study", {
  run("B.showST('study');setv('s-problem','How do perceived usefulness and perceived ease of use shape students\\' intention to use AI tools for study?');
       setv('s-pop','University students, undergraduate and postgraduate');setv('s-n','80');return 1")
})
bib <- paste(readLines(file.path(here, "references.bib")), collapse = "\n")
step("settings_references", {
  run(sprintf("B.showST('refs');setv('r-bib',%s);B.addRefsFromBib();return 1", toJSON(bib, auto_unbox = TRUE)))
  n <- run("return (B.S.references||B.S.meta.references||[]).length")
  if (!isTRUE(n >= 7)) note("references", "ISSUE", sprintf("%s references stored after import", n %||% "no"))
})
step("settings_saved", { run("B.saveSettings();return 1") })
step("welcome_page", {
  run("B.openInsp('__welcome');setv('s-wi','This short survey asks how you use AI tools in your studies. Taking part is voluntary and anonymous, and it takes about 3 minutes.');return 1")
})
step("answer_options_level", {
  run("B.openChoiceModal();setv('c-id','level');B.addCRow('undergraduate','Undergraduate');B.addCRow('postgraduate','Postgraduate');return 1")
  Sys.sleep(0.5); b$screenshot(file.path(out, sprintf("%02d_answer_options_dialog.png", n_step)), wait_ = TRUE)
  run("B.saveChoice();return 1")
})
items <- list(
  list("level", "single_choice", "What is your level of study?"),
  list("pu1", "likert", "Using AI tools helps me complete my coursework more quickly."),
  list("pu2", "likert", "Using AI tools improves the quality of my study work."),
  list("pu3", "likert", "I find AI tools useful in my studies."),
  list("peou1", "likert", "Learning to use AI tools was easy for me."),
  list("peou2", "likert", "I find it easy to get AI tools to do what I want them to do."),
  list("peou3", "likert", "I find AI tools easy to use."),
  list("bi1", "likert", "I intend to continue using AI tools for my studies."),
  list("bi2", "likert", "I plan to use AI tools in my studies next semester."))
for (it in items) {
  step(paste0("item_", it[[1]]), {
    run(sprintf("B.qAdd('%s');return 1", it[[2]])); Sys.sleep(0.4)
    run(sprintf("setv('fi-id',%s);return 1", toJSON(it[[1]], auto_unbox = TRUE))); Sys.sleep(0.3)
    run(sprintf("setv('fi-lbl',%s);return 1", toJSON(it[[3]], auto_unbox = TRUE)))
    if (it[[1]] == "level") run("setv('fi-cs','level');return 1")
    got <- run(sprintf("var i=B.S.items.find(x=>x.id==='%s');return i?i.label:null", it[[1]]))
    if (!identical(got, it[[3]])) stop("item ", it[[1]], " not stored as written (", got %||% "missing", ")")
  })
}
agree <- run("var c=B.S.choices.find(x=>x.id==='agree5');return c?c.labels.join(' | '):''")
cat("  Likert labels:", agree, "\n")
if (!grepl("Strongly disagree", agree) || length(strsplit(agree, " \\| ")[[1]]) != 5)
  note("likert_set", "ISSUE", paste("default agreement set is", agree))
scales <- list(list("pu", "Perceived Usefulness", c("pu1", "pu2", "pu3")),
               list("peou", "Perceived Ease of Use", c("peou1", "peou2", "peou3")),
               list("bi", "Behavioural Intention to Use", c("bi1", "bi2")))
for (sc in scales) {
  step(paste0("scale_", sc[[1]]), {
    run(sprintf("B.openScaleModal();setv('sc-id','%s');setv('sc-lbl',%s);%s;return 1", sc[[1]],
                toJSON(sc[[2]], auto_unbox = TRUE),
                paste(sprintf("BD.getElementById('sci_%s').click()", sc[[3]]), collapse = ";")))
    Sys.sleep(0.4); b$screenshot(file.path(out, sprintf("%02d_scale_dialog.png", n_step)), wait_ = TRUE)
    run("B.saveScale();return 1")
  })
}
has_cite <- run("return !!BD.querySelector('#m-scale [id*=cit],#m-scale [id*=ref]')")
if (!isTRUE(has_cite)) note("scales", "ISSUE", "the scale dialog has no field to cite the scale's source")
step("preview_desktop", { run("B.setMode('preview');return 1"); Sys.sleep(2) })
step("preview_mobile", { run("var m=BD.getElementById('cvW-mobile');if(m)m.click();return 1"); Sys.sleep(1.5) })
step("design_done", { run("B.setMode('build');return 1") })

# == Plan ======================================================================
step("plan_open", { nav("plan"); Sys.sleep(1) })
set_role <- function(role, values)
  run(sprintf("var s=BD.getElementById('role_%s');if(!s)throw new Error('no role %s');var v=%s;
    var opts=[...s.options].map(o=>o.value);var miss=v.filter(x=>!opts.includes(x));if(miss.length)throw new Error('role %s lacks '+miss.join(',')+' (has '+opts.join(',')+')');
    [...s.options].forEach(o=>{o.selected=v.includes(o.value)});s.dispatchEvent(new B.Event('change',{bubbles:true}));return 1",
    role, role, toJSON(values), role))
rq <- function(name, q, method, roles, h0 = NULL, h1 = NULL, rule = "", alt = NULL) {
  step(paste0("plan_", name), {
    run("B.openRQModal();return 1"); Sys.sleep(0.4)
    run(sprintf("setv('rq-q',%s);var o=BD.getElementById('rq-obj');if(o&&!BD.getElementById('rq-obj-field').hidden&&o.options.length>1){o.value=o.options[o.options.length-1].value;o.dispatchEvent(new B.Event('change'))}
                 setv('rq-test','%s');return 1", toJSON(q, auto_unbox = TRUE), method)); Sys.sleep(0.4)
    for (r in names(roles)) set_role(r, roles[[r]])
    if (!is.null(h0)) run(sprintf("setv('rq-h0',%s);setv('rq-h1',%s);return 1",
                                  toJSON(h0, auto_unbox = TRUE), toJSON(h1, auto_unbox = TRUE)))
    if (!is.null(alt)) run(sprintf("setv('rq-opt-if_assumptions_fail','%s');return 1", alt))
    run(sprintf("setv('rq-interp',%s);return 1", toJSON(rule, auto_unbox = TRUE)))
    Sys.sleep(0.4); b$screenshot(file.path(out, sprintf("%02d_rq_dialog.png", n_step)), wait_ = TRUE)
    n0 <- run("return B.S.analysis_plan.length")
    run("B.saveRQ();return 1"); Sys.sleep(0.5)
    if (run("return B.S.analysis_plan.length") <= n0) {
      msg <- run("var t=[...BD.querySelectorAll('.toast,.tst,[class*=toast]')].map(x=>x.innerText).join(' | ');return t")
      stop("research question not saved: ", msg)
    }
  })
}
rq("mc_pu", "Measurement check: internal consistency reliability of Perceived Usefulness",
   "reliability_alpha", list(items = c("pu1", "pu2", "pu3")), rule = "Cronbach's alpha of .70 or above.")
rq("mc_peou", "Measurement check: internal consistency reliability of Perceived Ease of Use",
   "reliability_alpha", list(items = c("peou1", "peou2", "peou3")), rule = "Cronbach's alpha of .70 or above.")
rq("mc_bi", "Measurement check: internal consistency reliability of Behavioural Intention to Use",
   "reliability_alpha", list(items = c("bi1", "bi2")), rule = "Cronbach's alpha of .70 or above.")
rq("rq1", "RQ1: To what extent do Perceived Usefulness and Perceived Ease of Use predict students' Behavioural Intention to use AI tools for study?",
   "regression_linear", list(dependent = "bi", predictors = c("pu", "peou")),
   h0 = "Neither Perceived Usefulness nor Perceived Ease of Use predicts Behavioural Intention.",
   h1 = "H1a: Perceived Usefulness has a positive effect on Behavioural Intention. H1b: Perceived Ease of Use has a positive effect on Behavioural Intention.",
   rule = "Reject H0 for a predictor if p < .05. Report R squared, standardised coefficients and their 95% confidence intervals.")
rq("rq2", "RQ2: Is there a difference in Behavioural Intention between undergraduate and postgraduate students?",
   "t_test_ind", list(group = "level", outcome = "bi"),
   h0 = "Behavioural Intention does not differ between undergraduate and postgraduate students.",
   h1 = "H2: Behavioural Intention differs between undergraduate and postgraduate students.",
   rule = "Reject H0 if p < .05. Report Cohen's d with its 95% confidence interval.", alt = "mann_whitney")
cat("  plan entries:", run("return B.S.analysis_plan.length"), "\n")
step("plan_model", {
  run("B.modelFromScales();return 1"); Sys.sleep(0.8)
  nm <- run("return (B.S.models||[]).length")
  if (!isTRUE(nm >= 1)) note("model", "ISSUE", "Create model from scales made no model")
})
if (identical(Sys.getenv("DUMP_PAYLOAD"), "1")) {
  p <- js("(async function(){var F=document.querySelector('iframe');var B=F.contentDocument.getElementById('design_frame').contentWindow;
    var p=B.sframePayload();p.hash.value=await B.sframeHash(p);return JSON.stringify(p,null,2)})()", await = TRUE)
  writeLines(p, file.path(out, "builder_payload.sframe")); cat("  payload written\n"); quit(save = "no")
}
# The builder's own file before the save, printed so a failed save can be
# replayed against the server.
local({
  p <- tryCatch(js("(async function(){var F=document.querySelector('iframe');var B=F.contentDocument.getElementById('design_frame').contentWindow;
    var p=B.sframePayload();p.hash.value=await B.sframeHash(p);return JSON.stringify(p,null,2)})()", await = TRUE),
    error = function(e) NULL)
  if (is.character(p)) {
    f <- file.path(out, "builder_payload.sframe"); writeLines(p, f)
    z <- memCompress(charToRaw(p), "gzip")
    cat("BEGIN PAYLOAD\n", gsub("(.{100})", "\\1\n", jsonlite::base64_enc(z)), "\nEND PAYLOAD\n", sep = "")
  }
})
step("plan_saved_to_studio", {
  st <- function() run("var s=d.getElementById('design_save');return {disabled:s.disabled, saved:d.getElementById('design_saved').offsetParent!==null, unsaved:d.getElementById('design_unsaved').offsetParent!==null, plan:B.S.analysis_plan.length}")
  cat("  before save:", toJSON(st(), auto_unbox = TRUE), "\n")
  run("d.getElementById('design_save').click();return 1")
  # The builder's own save state shows at every width. Studio's status
  # panel sits in the closed Menu on a phone, where Shiny does not render it.
  t <- wait_for(function() grepl("^Saved", run("return (BD.getElementById('saveSt')||{}).textContent||''")) ||
                  grepl("Valid Questionnaire|\\(1\\.0\\.0\\) Saved", txt()), 60)
  if (is.na(t)) {
    cat("  design status:", gsub("\\s+", " ", run("var s=d.getElementById('design_status');return s?s.textContent:'none'")), "\n")
    cat("  notes:", run("return [...d.querySelectorAll('.shiny-notification')].map(z=>z.innerText).join(' | ')"), "\n")
    cat("  builder toasts:", run("return [...BD.querySelectorAll('.toast,.tst,[class*=toast]')].map(x=>x.innerText).join(' | ')"), "\n")
    cat("  after:", toJSON(st(), auto_unbox = TRUE), "\n")
    stop("status did not reach Valid Questionnaire: ", substr(txt(), 1, 300))
  }
  Sys.sleep(3); idle()
  cat("  after save:", toJSON(st(), auto_unbox = TRUE), "\n")
  if (isTRUE(run("return !!d.querySelector('.modal.show,.modal.in')"))) note("plan_save", "ISSUE", "a dialog opened on the first Save to Studio")
  dsg <- gsub("\\s+", " ", run("return d.getElementById('screen-design').innerText"))
  if (grepl("cannot", dsg)) note("plan_save", "ISSUE", substr(dsg, 1, 300))
  wait_for(function() isTRUE(run("return d.getElementById('design_saved').offsetParent!==null")), 30)
  idle()
})
step("report_plan_export", {
  nav("export")
  # The first export asks, since it fixes the questionnaire. Its Export
  # button is the download.
  run("d.getElementById('plan_export_ask').click();return 1")
  t <- wait_for(function() isTRUE(run("var a=d.getElementById('plan_export_confirm');return !!a&&a.getClientRects().length>0&&!!a.href&&!a.classList.contains('disabled')")), 30)
  if (is.na(t)) stop("the question before the first plan export did not open")
  Sys.sleep(1)
  p <- paste(readLines(press_link("plan_export_confirm", "pre_analysis_plan.html"), warn = FALSE), collapse = "\n")
  # The plan numbers the questions itself, so look for their wording.
  for (q in c("To what extent do Perceived Usefulness and Perceived Ease of Use predict", "Is there a difference in Behavioural Intention between undergraduate"))
    if (!grepl(q, p, fixed = TRUE)) note("plan_export", "ISSUE", paste("the pre-analysis plan does not show:", q))
})

# == Collect ===================================================================
# getClientRects() counts a button pinned to the foot of a phone, which has
# no offsetParent. The survey file is locked until a test answer passes on Host.
step("collect_locked", {
  nav("collect")
  locked <- run("var a=d.getElementById('collect_survey_dl_locked'),b=d.getElementById('collect_survey_dl');
    return {locked:!!a&&a.getClientRects().length>0&&a.disabled,open:!!b&&b.getClientRects().length>0}")
  if (!isTRUE(locked$locked) || isTRUE(locked$open)) note("collect", "ISSUE", "the survey file is offered before a Host test passed")
})
# The Apps Script collector is step 1 of the Sheet route on Host, once the
# sheet's address is in.
step("host_collector", {
  nav("host")
  run("var e=d.getElementById('collect_sheet_url');e.value='https://docs.google.com/spreadsheets/d/1AbCdEfGhIjKlMnOpQrStUvWxYz0123456789abcdefg/edit';w.jQuery(e).trigger('change');return 1")
  Sys.sleep(1); idle()
  g <- fetch_link("collect_gs_dl", "collector.gs")
  if (!grepl("1AbCdEfGhIjKlMnOpQrStUvWxYz0123456789abcdefg", g, fixed = TRUE)) note("host_collector", "ISSUE", "the Apps Script does not carry the sheet's address")
})
# A stand-in answers the Host test inside this browser, as the collector
# does after a good test, so the walk stores nothing on a real Sheet. It
# shows that Studio opens Collect after a pass. It says nothing about a
# deployed web app, which has its own test by hand.
step("host_test_stand_in", {
  run("var u='https://script.google.com/macros/s/WALK-STAND-IN/exec',real=w.fetch;w.sfWalkSent=null;
    w.fetch=function(a,o){if(String(a)!==u)return real.apply(w,arguments);w.sfWalkSent=JSON.parse(o.body);
      return Promise.resolve(new w.Response(JSON.stringify({status:'ok',test:true,literal:true,missing:[]})));};
    var e=d.getElementById('collect_endpoint');e.value=u;w.jQuery(e).trigger('change');return 1")
  t <- wait_for(function() isTRUE(run("var x=d.getElementById('host_test_btn');return !!x&&x.getClientRects().length>0")), 30)
  if (is.na(t)) stop("Send a test answer did not show once an address was in")
  Sys.sleep(1); idle()
  run("d.getElementById('host_test_btn').click();return 1")
  t <- wait_for(function() grepl("The test passed", run("return (d.getElementById('host_test_status')||{}).innerText||''")), 30)
  if (is.na(t)) stop("the Host test did not pass: ", run("return (d.getElementById('host_test_status')||{}).innerText||''"))
  if (!identical(run("return (w.sfWalkSent||{}).__surveyframe_action||''"), "test")) note("host", "ISSUE", "the Host test did not send a test answer")
})
step("collect", {
  nav("collect")
  t <- wait_for(function() isTRUE(run("var a=d.getElementById('collect_survey_dl');return !!a&&a.getClientRects().length>0&&!a.classList.contains('disabled')")), 30)
  if (is.na(t)) stop("the survey file stayed locked after the Host test passed")
  s <- fetch_link("collect_survey_dl", "survey.html")
  if (!grepl("WALK-STAND-IN", s, fixed = TRUE)) note("collect", "ISSUE", "the survey file does not carry the web app address")
})

# == Responses =================================================================
step("responses_empty", { nav("responses") })
step("responses_upload", {
  blank <- fetch_link("download_sample_csv", "blank.csv")
  header <- strsplit(strsplit(blank, "\n")[[1]][1], ",")[[1]]
  header <- gsub('^"|"$', "", header)
  cat("  CSV columns:", paste(header, collapse = ", "), "\n")
  dat <- ai_tools_data(header)
  csv <- file.path(out, "ai_tools_simulated_responses.csv")
  utils::write.csv(dat, csv, row.names = FALSE, na = "")
  text <- paste(readLines(csv), collapse = "\n")
  run(sprintf("var inp=d.getElementById('resp_file');var dt=new w.DataTransfer();
    dt.items.add(new w.File([%s],'ai_tools_simulated_responses.csv',{type:'text/csv'}));inp.files=dt.files;
    w.jQuery(inp).trigger('change');return 1", toJSON(text, auto_unbox = TRUE)))
  wait_for(function() grepl("Upload complete", txt()), 30)
  run("d.getElementById('resp_id_col').value='respondent_id';w.jQuery('#resp_id_col').trigger('change');
       d.getElementById('resp_time_col').value='submitted_at';w.jQuery('#resp_time_col').trigger('change');return 1")
  Sys.sleep(1); run("d.getElementById('load_responses_btn').click();return 1")
  # Studio opens Quality once the file is read. The first check there can fetch 31.2 MB.
  t <- wait_for(function() grepl("Responses loaded|80 Respondents", txt()), 240)
  if (is.na(t)) stop("responses did not load: ", substr(txt(), 1, 400))
  cat(sprintf("  responses shown after %.0f s\n", t))
  idle()
})

# == Analyse ===================================================================
step("quality", { nav("quality") })
step("explore", { nav("dashboard") })
step("reliability", {
  nav("reliability")
  r <- txt()
  for (s in c("Perceived Usefulness", "Perceived Ease of Use", "Behavioural Intention"))
    if (!grepl(s, r, fixed = TRUE)) note("reliability", "ISSUE", paste(s, "not shown"))
})
step("analyse", {
  nav("analysis"); idle(240)
  r <- txt()
  for (k in c("RQ1", "RQ2")) if (!grepl(k, r, fixed = TRUE)) note("analyse", "ISSUE", paste(k, "result not shown"))
  if (grepl("Error|error:", r)) note("analyse", "ISSUE", "the screen shows an error")
  writeLines(r, file.path(out, "analyse_text.txt"))
})
step("analyse_table_chart", {
  run("var t=[...d.querySelectorAll('#screen-analysis button,#screen-analysis a,#screen-analysis summary')].find(x=>/Table and chart/.test(x.textContent)&&x.offsetParent!==null);if(t)t.click();return !!t")
  Sys.sleep(3); idle()
})

# == Report ====================================================================
step("report_interpret", {
  nav("export")
  ok <- run(sprintf("var t=[...d.querySelectorAll('#screen-export textarea')].filter(x=>x.offsetParent!==null);
    var box=t.find(x=>{var p=x;for(var i=0;i<8&&p;i++){p=p.parentElement;if(p&&/RQ1:/.test(p.innerText)&&!/RQ2:/.test(p.innerText))return true;}return false;})||t[0];
    if(!box)return false;box.focus();box.value=%s;w.jQuery(box).trigger('input').trigger('change');box.blur();return box.id||true",
    toJSON("Perceived Usefulness and Perceived Ease of Use each predicted Behavioural Intention, in line with H1a and H1b.", auto_unbox = TRUE)))
  if (isFALSE(ok)) stop("no interpretation box on Report")
  cat("  interpretation written in", ok, "\n")
  Sys.sleep(1.5)
})
step("report_export", {
  r <- fetch_link("download_report_btn", "report.html")
  if (!grepl("Davis", r)) note("report", "ISSUE", "the report's reference list does not show Davis (1989)")
  s <- fetch_link("download_sframe_btn", "ai_tools.sframe")
  x <- fromJSON(s, simplifyVector = FALSE)
  cat("  .sframe:", length(x$items), "items,", length(x$scales), "scales,", length(x$analysis_plan), "plan entries\n")
})
# The browser stops an idle service worker after about 30 seconds, and the
# restarted worker no longer knows the open app, so a later download came
# back 404. Stop the worker as the browser would, then download again.
step("download_after_worker_restart", {
  b$ServiceWorker$enable()
  b$ServiceWorker$stopAllWorkers()
  Sys.sleep(1)
  fetch_link("download_report_btn", "report_after_restart.html")
  cat("  the report downloads after the worker restarts\n")
})
# A page left open sits idle while a person reads, and the browser stops
# the worker. Wait as a person would, then press the download again.
step("download_after_idle", {
  Sys.sleep(75)
  press_link("download_report_btn", "report_after_idle.html")
  cat("  the report downloads when pressed after 75 s idle\n")
})
# A new release replaces the service worker in an open page, and the new
# worker had not seen the app, so a download came back 404. Register the
# worker again under another address, as a release does, then download.
step("download_after_new_worker", {
  swapped <- js("(async function(){var reg=await navigator.serviceWorker.getRegistration();
    if(!reg||!reg.active)return 'no worker';var u=new URL(reg.active.scriptURL);
    u.searchParams.set('walk',String(Date.now()));
    var changed=new Promise(function(r){navigator.serviceWorker.addEventListener('controllerchange',function(){r('swapped')},{once:true});setTimeout(function(){r('no change')},20000)});
    await navigator.serviceWorker.register(u.href,{scope:reg.scope});return await changed})()", timeout = 60, await = TRUE)
  cat("  worker:", swapped, "\n")
  if (!identical(swapped, "swapped")) stop("the new worker did not take over the page: ", swapped)
  Sys.sleep(1)
  fetch_link("download_report_btn", "report_after_new_worker.html")
  cat("  the report downloads after a new worker takes over\n")
})
step("references", { nav("references") })
step("amendments", { nav("amendments") })

# == Autosave ==================================================================
step("reload_restores", {
  b$Page$reload(); Sys.sleep(2)
  t <- wait_for(function() identical(run("return d.body.getAttribute('data-sfweb-restored')"), "true"), 60)
  if (is.na(t)) stop("saved work did not come back after reload")
  nav("quality")
  t2 <- wait_for(function() grepl("80 Respondents", txt()) && grepl("9 Answer columns", txt()), 40)
  if (is.na(t2)) note("autosave", "ISSUE", "after reload the questionnaire or responses are missing")
})

# A demo opened from the start screen is saved like any other work. Opened
# again on the next visit it said "Loaded from R" and lost its demo line,
# so it read as the researcher's own questionnaire.
step("demo_restores_as_demo", {
  nav("open")
  run("var w=d.defaultView;w.$('#start_demo_pick').val('two_group').trigger('change');setTimeout(function(){w.$('#start_demo_btn').click()},300);return 1")
  # A saved questionnaire is open, so Studio asks first.
  t <- wait_for(function() isTRUE(run("var x=d.getElementById('open_demo_confirm');return !!x&&x.offsetParent!==null")), 30)
  if (is.na(t)) note("demo", "ISSUE", "Studio did not ask before a demo replaced the open questionnaire")
  else { Sys.sleep(1); run("d.getElementById('open_demo_confirm').click();return 1") }
  t <- wait_for(function() isTRUE(run("return !!d.getElementById('studio_demo_banner')")), 60)
  if (is.na(t)) stop("the two_group demo did not open")
  Sys.sleep(4)
  b$Page$reload(); Sys.sleep(2)
  t <- wait_for(function() identical(run("return d.body.getAttribute('data-sfweb-restored')"), "true"), 60)
  if (is.na(t)) stop("the demo did not come back after reload")
  nav("open")
  badge <- run("return (d.getElementById('open_status')||{}).innerText||''")
  cat("  badge:", badge, "\n")
  if (!grepl("Demo: two_group", badge, fixed = TRUE)) stop("the reopened demo's badge reads: ", badge)
  if (!isTRUE(run("return !!d.getElementById('studio_demo_banner')"))) stop("the reopened demo lost its demo line")
})

# == Your own files ============================================================
# A researcher opens the .sframe they saved earlier, as a file from their
# phone, and downloads it again.
upload <- function(input_id, name, text, type) {
  run(sprintf("var inp=d.getElementById('%s');var dt=new w.DataTransfer();
    dt.items.add(new w.File([%s],%s,{type:'%s'}));inp.files=dt.files;
    w.jQuery(inp).trigger('change');return 1", input_id, toJSON(text, auto_unbox = TRUE),
    toJSON(name, auto_unbox = TRUE), type))
}
step("open_own_sframe", {
  own <- file.path(out, "ai_tools.sframe")
  if (!file.exists(own)) stop("no saved .sframe from the report step")
  nav("open")
  upload("instr_file", "Using AI tools for study.sframe", paste(readLines(own, warn = FALSE), collapse = "\n"), "application/json")
  msg <- ""
  t <- wait_for(function() { msg <<- run("return [...d.querySelectorAll('.shiny-notification')].map(z=>z.innerText).join(' | ')"); grepl("Questionnaire loaded|rror", msg) }, 60)
  cat("  open:", msg, "\n")
  if (is.na(t) || !grepl("Questionnaire loaded", msg)) stop("the saved .sframe did not open: ", msg)
  idle(); nav("open")
  badge <- run("return (d.getElementById('open_status')||{}).innerText||''")
  cat("  badge:", badge, "\n")
  if (!grepl("File checked: hash verified", badge, fixed = TRUE)) note("own_sframe", "ISSUE", paste("the Open badge reads:", badge))
  nav("export")
  f <- press_link("download_sframe_btn", "own_again.sframe")
  x <- fromJSON(f, simplifyVector = FALSE)
  if (length(x$items) != 9) note("own_sframe", "ISSUE", sprintf("the downloaded .sframe has %d items, 9 expected", length(x$items)))
  cat("  opened the saved file and downloaded it again:", length(x$items), "items\n")
})
# A Qualtrics export carries 2 rows under its column names, question text
# and import codes, and its own columns. Both rows must not become responses.
step("responses_qualtrics_csv", {
  blank <- readLines(file.path(out, "blank.csv"), warn = FALSE)[1]
  header <- gsub('^"|"$', "", strsplit(blank, ",")[[1]])
  dat <- ai_tools_data(header)
  items <- setdiff(names(dat), c("respondent_id", "started_at", "submitted_at"))
  n <- nrow(dat)
  stamp <- format(as.POSIXct("2026-12-01 09:00:00", tz = "UTC") + seq_len(n) * 600, "%Y-%m-%d %H:%M:%S")
  q <- data.frame(StartDate = stamp, EndDate = stamp, Status = 0, Progress = 100,
                  "Duration (in seconds)" = 300, Finished = 1, RecordedDate = stamp,
                  ResponseId = sprintf("R_%04d", seq_len(n)), check.names = FALSE)
  q <- cbind(q, dat[items])
  qline <- function(v) { v <- ifelse(is.na(v), "", v); paste0('"', gsub('"', '""', v), '"', collapse = ",") }
  importid <- c("startDate", "endDate", "status", "progress", "duration", "finished",
                "recordedDate", "_recordId", paste0("QID", seq_along(items)))
  lines <- c(qline(names(q)), qline(c("Start Date", "End Date", "Response Type", "Progress",
                                       "Duration (in seconds)", "Finished", "Recorded Date",
                                       "Response ID", paste("Question text for", items))),
             qline(sprintf('{"ImportId":"%s"}', importid)),
             vapply(seq_len(n), function(i) qline(as.character(unlist(q[i, ]))), ""))
  writeLines(lines, file.path(out, "qualtrics_export.csv"))
  nav("responses")
  upload("resp_file", "qualtrics_export.csv", paste(lines, collapse = "\n"), "text/csv")
  wait_for(function() grepl("Upload complete", txt()), 30)
  run("d.getElementById('resp_id_col').value='ResponseId';w.jQuery('#resp_id_col').trigger('change');
       d.getElementById('resp_time_col').value='RecordedDate';w.jQuery('#resp_time_col').trigger('change');return 1")
  Sys.sleep(1); run("d.getElementById('load_responses_btn').click();return 1")
  t <- wait_for(function() grepl("responses loaded|Error:", txt()), 60)
  msg <- run("return [...d.querySelectorAll('.shiny-notification')].map(z=>z.innerText).join(' | ')")
  cat("  Qualtrics load:", msg, "\n")
  if (is.na(t) || !grepl(sprintf("%d responses loaded", n), msg)) stop("the Qualtrics export did not load as ", n, " responses: ", msg)
  idle()
})

e <- unique(substr(errs, 1, 200)); e <- e[!grepl("^preload error", e)]
for (x in e) note("console", "CONSOLE", x)
utils::write.csv(findings, file.path(out, "findings.csv"), row.names = FALSE)
counts <- c(errors = sum(findings$kind == "ERROR"), issues = sum(findings$kind == "ISSUE"),
            console = sum(findings$kind == "CONSOLE"), requests = sum(findings$kind == "REQUEST"),
            wide = sum(findings$kind == "WIDE"), clipped = sum(findings$kind == "CLIPPED"))
writeLines(toJSON(list(size = sprintf("%dx%d", width, height), touch = touch, dpr = dpr,
                       base = base, counts = as.list(counts), steps = step_times,
                       findings = findings), auto_unbox = TRUE, pretty = TRUE),
           file.path(out, "log.json"))
cat(sprintf("\nPass 1 at %dx%d%s, DPR %s: %d step errors, %d issues, %d console errors, %d failed requests, %d wider than the window, %d clipped. Output in %s\n",
            width, height, if (touch) " touch" else "", dpr, counts[["errors"]], counts[["issues"]],
            counts[["console"]], counts[["requests"]], counts[["wide"]], counts[["clipped"]], out))
b$close()
if (counts[["errors"]] + counts[["console"]] + counts[["requests"]] + counts[["wide"]] > 0) quit(status = 1)
