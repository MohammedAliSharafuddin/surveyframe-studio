# build/app/app.R
# Browser SurveyStudio: the wrapper that build/build_studio_web.R exports with
# Shinylive. It runs SurveyStudio from the bundled surveyframe and adds 4
# things the package app does not have:
#   1. ?demo=<name> on the page address opens that demo with its responses,
#      as the start screen's demo button does.
#   2. Autosave through shinyStorePlus. The work (questionnaire, responses,
#      builder state and screen) is kept in the browser's IndexedDB, one
#      store per entry point, and comes back after a reload.
#   3. A link to the package on CRAN and a "Start again" link that clears the
#      saved work and reloads. They sit in the side menu from 900 px and in
#      the More actions menu below it.
#   4. Download source (.zip) through the zip package. Studio calls
#      utils::zip(), which runs a zip program webR does not have.
# The app state lives in the server's local `rv`, so the wrapper appends a
# call to its own hook at the end of the Studio server function.

library(shiny)
library(surveyframe)
library(shinyStorePlus)
library(zip)

STORE_PREFIX <- "surveyframe-studio-"
DEMO_NAMES <- as.character(surveyframe::sframe_list_demos()$name)

# The app starts blank on Design. A demo is loaded per session
# once the browser has sent the page address.
shiny::shinyOptions(
  surveyframe_instrument = NULL,
  surveyframe_responses = NULL,
  surveyframe_initial_screen = "design"
)

# The same steps as surveyframe:::sframe_studio_app(), kept here so the
# wrapper can reach the Studio ui and server separately.
app_path <- system.file("shiny", package = "surveyframe")
studio_env <- new.env(parent = asNamespace("surveyframe"))
sys.source(file.path(app_path, "app.R"), envir = studio_env)
if (dir.exists(file.path(app_path, "www"))) {
  shiny::addResourcePath("sfstudio", file.path(app_path, "www"))
}
# Optional packages the browser build needs: psych for reliability and EFA,
# GPArotation for omega, MASS and nnet for the ordinal and multinomial models,
# logistf for Firth logistic regression and naniar for the missing-data test.
# Named here so Shinylive installs them. surveyframe attaches them as needed.
if (FALSE) {
  library(psych)
  library(MASS)
  library(nnet)
  library(GPArotation)
  library(logistf)
  library(naniar)
}

builder_dir <- system.file("builder", package = "surveyframe")
if (nzchar(builder_dir)) shiny::addResourcePath("sfbuilder", builder_dir)

# The state kept between visits, as gzip-compressed, base64-encoded R
# serialisation. It holds R objects exactly, amendment logs included.
sfweb_pack <- function(rv) {
  state <- list(
    builder = rv$builder,
    instrument = rv$instrument,
    responses = rv$responses,
    active_screen = rv$active_screen,
    open_verification = rv$open_verification,
    # A demo stays a demo when it opens again: its name, its lock, the
    # hashes that count as written and whether its saves stay in the session.
    demo = rv$demo,
    locked = rv$locked,
    written = rv$written,
    session_only = rv$session_only,
    # Host and Collect: the Sheet link, the test that passed and the shared
    # link, by study. They stay in this browser.
    collect = rv$collect,
    # When the study last changed and when a copy was downloaded.
    work = rv$work
  )
  raw <- memCompress(serialize(state, NULL), type = "gzip")
  jsonlite::base64_enc(raw)
}

sfweb_unpack <- function(text) {
  raw <- jsonlite::base64_dec(text)
  unserialize(memDecompress(raw, type = "gzip"))
}

# setupStorage() reads `input` and `output` from its calling frame with `$`,
# which does not look in enclosing environments, so it is called from a
# function that holds both as arguments.
start_store <- function(app_id, input, output, session) {
  shinyStorePlus::setupStorage(appId = app_id, inputs = list("sfweb_state"),
                               outputs = FALSE, session = session)
}

# Runs at the end of each Studio session's server function, inside it.
sfweb_hook <- function(env) {
  input <- env$input
  output <- env$output
  session <- env$session
  rv <- env$rv
  switch_tab <- env$switch_tab
  sync_builder_inputs <- env$sync_builder_inputs
  builder_state_from_instrument <- get("builder_state_from_instrument", envir = env)

  # Download source (.zip), as Studio writes it, zipped in R.
  studio_excl <- get("studio_excl", envir = env)
  studio_report_args <- get("studio_report_args", envir = env)
  output$download_source_btn <- downloadHandler(
    filename = function() paste0(
      gsub("[^a-zA-Z0-9]", "_", (rv$instrument$meta$title %||% "survey")), "_report_source.zip"),
    content = function(file) {
      showNotification("Building the source folder and the finished report. This can take a minute.",
                       id = "src_busy", duration = NULL, type = "message")
      on.exit(removeNotification("src_busy"), add = TRUE)
      tryCatch({
        dir <- file.path(tempfile("src-"), "report_source")
        dir.create(dirname(dir))
        studio_excl(do.call(surveyframe::render_report,
                            c(studio_report_args(), list(format = "qmd", output_file = dir))))
        fmt <- input$rpt_format %||% "html"
        finished <- paste0(if (is.null(rv$responses)) "pre_analysis_plan." else "report.", fmt)
        made <- tryCatch({
          studio_excl(do.call(surveyframe::render_report, c(studio_report_args(),
            list(format = fmt, output_file = file.path(dirname(dir), finished)))))
          file.exists(file.path(dirname(dir), finished))
        }, error = function(e) FALSE)
        zip::zip(file, c(basename(dir), if (isTRUE(made)) finished),
                 root = dirname(dir), recurse = TRUE)
      }, error = function(e) {
        showNotification(paste("Source error:", conditionMessage(e)), type = "error")
      })
    }
  )

  last_written <- ""
  initial_content <- NULL
  started <- FALSE
  restored <- FALSE
  user_saved <- FALSE
  # Until the store has answered, a draft that Design sends could take the
  # place of the saved work still being read. Studio asks Design to wait.
  rv$store_pending <- TRUE

  apply_state <- function(state) {
    rv$builder <- state$builder %||% builder_state_from_instrument(state$instrument)
    rv$instrument <- state$instrument
    rv$responses <- state$responses
    rv$open_verification <- state$open_verification
    rv$demo <- state$demo
    if (!is.null(state$locked)) rv$locked <- state$locked
    if (!is.null(state$written)) rv$written <- state$written
    if (!is.null(state$session_only)) rv$session_only <- state$session_only
    # Work saved by an earlier version holds no `collect`.
    if (!is.null(state$collect)) rv$collect <- state$collect
    if (!is.null(state$work)) rv$work <- state$work
    # Work that came from R in an earlier visit is that visit's saved work,
    # where the package can say so.
    if (is.null(state$demo) && identical(state$open_verification, "r") &&
        exists("sframe_studio_open_label", envir = env, inherits = TRUE)) {
      rv$open_verification <- "restored"
    }
    if (!is.null(rv$builder)) sync_builder_inputs(rv$builder)
    screen <- state$active_screen %||% "open"
    switch_tab(screen)
    rv$store_pending <- FALSE
  }

  # The dated note on return, or the plain sentence where the package cannot
  # say the dates.
  return_note <- function(state) {
    if (is.null(state$demo) && exists("sframe_studio_return_message", envir = env, inherits = TRUE)) {
      return(get("sframe_studio_return_message", envir = env)(
        state$instrument$meta$title, state$work, isolate(input$sf_tz_offset)))
    }
    "Your saved work from your last visit is open again."
  }

  observeEvent(input$sfweb_query, once = TRUE, {
    query <- shiny::parseQueryString(sub("^\\?", "", input$sfweb_query %||% ""))
    demo <- query$demo %||% ""
    entry <- "own"
    if (nzchar(demo)) {
      if (demo %in% DEMO_NAMES) {
        d <- surveyframe::sframe_demo(demo, preview = FALSE)
        rv$builder <- builder_state_from_instrument(d$instrument)
        rv$instrument <- d$instrument
        rv$responses <- d$responses
        rv$open_verification <- "r"
        # The same state the start screen's demo button sets, so the demo
        # banner shows and the questionnaire is locked.
        rv$demo <- demo
        rv$locked <- TRUE
        rv$saved_path <- NULL
        rv$session_only <- FALSE
        if (exists("sframe_studio_written_hashes", envir = env, inherits = TRUE)) {
          rv$written <- get("sframe_studio_written_hashes", envir = env)(d$instrument)
        }
        sync_builder_inputs(rv$builder)
        switch_tab(if (is.null(d$responses)) "design" else "dashboard")
        entry <- demo
      } else {
        showNotification(
          paste0("There is no demo called \"", demo, "\". Open a questionnaire, ",
                 "or use one of: ", paste(DEMO_NAMES, collapse = ", "), "."),
          type = "warning", duration = NULL)
      }
    }
    initial_content <<- isolate(list(rv$builder, rv$instrument, rv$responses, rv$collect))
    started <<- TRUE
    session$sendCustomMessage("sfweb-entry", paste0(STORE_PREFIX, entry))
    start_store(paste0(STORE_PREFIX, entry), input, output, session)
    # An empty store sends nothing, so the wait ends by itself.
    later::later(function() shiny::withReactiveDomain(session, {
      if (isTRUE(isolate(rv$store_pending))) rv$store_pending <- FALSE
    }), 6)
  })

  # A value arriving from the store, being saved work from an earlier visit.
  observeEvent(input$sfweb_state, {
    value <- input$sfweb_state
    if (!nzchar(value) || identical(value, last_written) || restored || user_saved) return()
    state <- tryCatch(sfweb_unpack(value), error = function(e) NULL)
    if (is.null(state)) return()
    restored <<- TRUE
    last_written <<- value
    apply_state(state)
    session$sendCustomMessage("sfweb-restored", TRUE)
    # A note that cannot be written never stops the work from opening.
    if (!is.null(state$instrument)) showNotification(
      tryCatch(return_note(state), error = function(e) "Your saved work from your last visit is open again."),
      type = "message", duration = 12)
  }, ignoreInit = FALSE)

  # Autosave: any change to the work is written into the hidden input, and
  # shinyStorePlus stores it on the input's change event. The state a demo
  # or a blank start opens with is not saved, so the first save is a real
  # change, and a stored state is never overwritten by the opening one. A
  # change of screen alone does not count as a change of the work.
  state_now <- reactive({
    rv$builder; rv$instrument; rv$responses; rv$active_screen; rv$demo; rv$collect; rv$work
    list(content = list(rv$builder, rv$instrument, rv$responses, rv$collect),
         packed = tryCatch(sfweb_pack(rv), error = function(e) NULL))
  }) |> debounce(800)

  observe({
    now <- state_now()
    packed <- now$packed
    if (is.null(packed) || !started) return()
    if (identical(packed, last_written)) return()
    if (!restored && !user_saved && identical(now$content, initial_content)) return()
    user_saved <<- TRUE
    last_written <<- packed
    updateTextInput(session, "sfweb_state", value = packed)
    session$sendCustomMessage("sfweb-saved", nchar(packed))
  })
}

# The Studio server with the hook appended, in its own environment.
studio_server <- studio_env$server
body(studio_server) <- as.call(c(as.list(body(studio_server)),
                                 quote(sfweb_hook(environment()))))
environment(studio_server) <- studio_env
assign("sfweb_hook", sfweb_hook, envir = studio_env)

sfweb_head <- tags$head(
  tags$style(HTML("
    #sfweb-store { display: none; }
    /* The links sit in the side menu from 900 px, where the menu shows its
       labels, and in the More actions menu otherwise. With neither menu on
       the page they keep to the corner. */
    #sfweb-foot { position: fixed; right: 12px; bottom: 8px; z-index: 2000;
      font-size: 12px; color: #555; background: rgba(255,255,255,.85);
      padding: 2px 8px; border-radius: 4px; }
    #sfweb-foot a { color: #555; text-decoration: underline; }
    #sfweb-foot.sfweb-side { position: static; z-index: auto; background: none;
      padding: 0 20px 16px; border-radius: 0; color: var(--sf-nav-muted, #9aa); }
    #sfweb-foot.sfweb-side a { color: inherit; }
    #sfweb-foot.sfweb-hidden, .sfweb-menu-item.sfweb-hidden { display: none; }
  ")),
  tags$script(HTML("
    (function () {
      function pageQuery() {
        try {
          if (window.parent && window.parent !== window && window.parent.location.search) {
            return window.parent.location.search;
          }
        } catch (e) {}
        return window.location.search || '';
      }
      var entry = null;
      $(document).on('shiny:connected', function () {
        Shiny.setInputValue('sfweb_query', pageQuery());
      });
      Shiny.addCustomMessageHandler('sfweb-entry', function (id) { entry = id; });
      var askedToKeep = false;
      Shiny.addCustomMessageHandler('sfweb-saved', function (n) {
        // Asked once, after the first save: the browser then keeps this
        // site's storage when the disk runs low. A browser may say no.
        if (!askedToKeep && navigator.storage && navigator.storage.persist) {
          askedToKeep = true;
          navigator.storage.persist().catch(function () {});
        }
        document.body.setAttribute('data-sfweb-saved', String(Date.now()));
      });
      Shiny.addCustomMessageHandler('sfweb-restored', function (x) {
        document.body.setAttribute('data-sfweb-restored', 'true');
      });
      // The CRAN and Start again links: in the side menu when it shows
      // its labels, in the More actions menu otherwise.
      function placeLinks() {
        var foot = document.getElementById('sfweb-foot');
        if (!foot) return;
        var side = document.getElementById('studio_sidebar');
        var menu = document.getElementById('studio_more_menu');
        if (menu && !document.getElementById('sfweb-menu-cran')) {
          [['sfweb-menu-cran', 'https://cran.r-project.org/package=surveyframe', 'surveyframe on CRAN'],
           ['sfweb-menu-reset', '#', 'Start again']].forEach(function (x) {
            var li = document.createElement('li');
            li.setAttribute('role', 'none');
            li.className = 'sfweb-menu-item sfweb-hidden';
            var a = document.createElement('a');
            a.id = x[0];
            a.href = x[1];
            a.setAttribute('role', 'menuitem');
            if (x[0] === 'sfweb-menu-cran') { a.target = '_blank'; a.rel = 'noopener'; }
            else a.className = 'sfweb-reset';
            a.textContent = x[2];
            li.appendChild(a);
            menu.appendChild(li);
          });
        }
        var sideOpen = side && side.offsetParent !== null && side.offsetWidth >= 160;
        var items = document.querySelectorAll('.sfweb-menu-item');
        if (sideOpen) {
          if (foot.parentNode !== side) side.appendChild(foot);
          foot.className = 'sfweb-side';
        } else if (menu) {
          foot.className = 'sfweb-hidden';
        } else {
          if (foot.parentNode !== document.body) document.body.appendChild(foot);
          foot.className = '';
        }
        for (var i = 0; i < items.length; i++) {
          items[i].classList.toggle('sfweb-hidden', !!sideOpen || !menu);
        }
      }
      $(document).on('shiny:connected', placeLinks);
      $(window).on('resize', placeLinks);
      setInterval(placeLinks, 1000);
      $(document).on('click', '.sfweb-reset', function (ev) {
        ev.preventDefault();
        if (!window.confirm('Clear the work saved in this browser and start again?')) return;
        var name = 'app' + hashCode(entry || '');
        var req = window.indexedDB.deleteDatabase(name);
        req.onsuccess = req.onerror = req.onblocked = function () {
          (window.parent && window.parent !== window ? window.parent : window).location.reload();
        };
      });
    })();
  "))
)

studio_ui <- function(req) {
  ui <- studio_env$ui
  if (is.function(ui)) ui <- ui(req)
  tagList(
    sfweb_head,
    ui,
    shinyStorePlus::initStore(),
    tags$div(id = "sfweb-store", textInput("sfweb_state", NULL, value = "")),
    tags$div(id = "sfweb-foot",
      tags$a(href = "https://cran.r-project.org/package=surveyframe", target = "_blank",
             rel = "noopener", "surveyframe on CRAN"),
      " | ", tags$a(id = "sfweb-reset", class = "sfweb-reset", href = "#", "Start again"))
  )
}

shinyApp(ui = studio_ui, server = studio_server)
