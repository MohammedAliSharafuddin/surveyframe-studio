# build/app/app.R
# Browser SurveyStudio: the wrapper that build/build_studio_web.R exports with
# Shinylive. It runs SurveyStudio from the bundled surveyframe and adds 6
# things the package app does not have:
#   1. ?demo=<name> on the page address opens that demo with its responses.
#      With no demo the app starts blank on Design, ready to build. The
#      package opens on Open Questionnaire, which assumes a returning user
#      with a file (0.4.4 adds a start screen, then this goes back to it).
#   2. Autosave through shinyStorePlus. The work (questionnaire, responses,
#      builder state and screen) is kept in the browser's IndexedDB, one
#      store per entry point, and comes back after a reload.
#   3. A footer naming the surveyframe version (the same as on CRAN) with a
#      "Start again" link that clears the saved work and reloads.
#   4. Download source (.zip) through the zip package. Studio calls
#      utils::zip(), which runs a zip program webR does not have.
#   6. A questionnaire made from a blank start stays savable. Studio
#      rebuilds the open questionnaire from the builder's state and stamps
#      a fresh created_at when the state has none, so the content no longer
#      matched the hash it was read with: Design was blocked, Save to Studio
#      disabled and the .sframe download failed. Stopgap for 0.4.4.
#   5. A line saying the analysis plan is running, on Analyse and Report,
#      while their results compute. The first run takes about 13 s in the
#      browser on two_group, and the package shows a blank card meanwhile.
#      Stopgap until surveyframe 0.4.4 is on CRAN.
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
# A blank-start questionnaire has no created_at. Rebuilding it must not
# stamp one, or it stops matching the text it was read from (item 6 above).
studio_validate_draft <- studio_env$builder_validate_draft
studio_env$builder_validate_draft <- function(meta, ..., origin = NULL) {
  out <- studio_validate_draft(meta = meta, ..., origin = origin)
  if (is.null(meta$created_at) && !is.null(origin) && !is.null(out$instrument)) {
    out$instrument$meta$created_at <- NULL
    # The .sframe download reads this, so it is worked out again on the
    # questionnaire as it now is.
    if (isTRUE(out$valid)) {
      out$revision_problem <- surveyframe:::sframe_builder_revision_problem(out$instrument)
    }
  }
  out
}

# Optional packages the browser build needs: psych for reliability and EFA,
# MASS and nnet for the ordinal and multinomial models. Named here so
# Shinylive installs them. They are attached by surveyframe as it needs them.
if (FALSE) {
  library(psych)
  library(MASS)
  library(nnet)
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
    open_verification = rv$open_verification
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

  apply_state <- function(state) {
    rv$builder <- state$builder %||% builder_state_from_instrument(state$instrument)
    rv$instrument <- state$instrument
    rv$responses <- state$responses
    rv$open_verification <- state$open_verification
    if (!is.null(rv$builder)) sync_builder_inputs(rv$builder)
    screen <- state$active_screen %||% "open"
    switch_tab(screen)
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
        sync_builder_inputs(rv$builder)
        switch_tab(if (is.null(d$responses)) "preview" else "dashboard")
        entry <- demo
      } else {
        showNotification(
          paste0("There is no demo called \"", demo, "\". Open a questionnaire, ",
                 "or use one of: ", paste(DEMO_NAMES, collapse = ", "), "."),
          type = "warning", duration = NULL)
      }
    }
    initial_content <<- isolate(list(rv$builder, rv$instrument, rv$responses))
    started <<- TRUE
    session$sendCustomMessage("sfweb-entry", paste0(STORE_PREFIX, entry))
    start_store(paste0(STORE_PREFIX, entry), input, output, session)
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
    showNotification("Your saved work from your last visit is open again.",
                     type = "message")
  }, ignoreInit = FALSE)

  # Autosave: any change to the work is written into the hidden input, and
  # shinyStorePlus stores it on the input's change event. The state a demo
  # or a blank start opens with is not saved, so the first save is a real
  # change, and a stored state is never overwritten by the opening one. A
  # change of screen alone does not count as a change of the work.
  state_now <- reactive({
    rv$builder; rv$instrument; rv$responses; rv$active_screen
    list(content = list(rv$builder, rv$instrument, rv$responses),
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
    .sfweb-running { margin: 0 0 12px; padding: 10px 14px; border-radius: 6px;
      background: #e8f3f1; color: #134e48; border-left: 4px solid #1f7a6e;
      font-size: 14px; }
    .sfweb-running .sfweb-spin { display: inline-block; width: 12px; height: 12px;
      margin-right: 8px; border: 2px solid #1f7a6e; border-right-color: transparent;
      border-radius: 50%; animation: sfweb-spin .8s linear infinite; vertical-align: -1px; }
    @keyframes sfweb-spin { to { transform: rotate(360deg); } }
    #sfweb-foot { position: fixed; right: 12px; bottom: 8px; z-index: 2000;
      font-size: 12px; color: #555; background: rgba(255,255,255,.85);
      padding: 2px 8px; border-radius: 4px; }
    #sfweb-foot a { color: #555; text-decoration: underline; }
    /* On a phone the footer closes the page, where it covers nothing. */
    @media (max-width: 700px) {
      #sfweb-foot { position: static; display: block; text-align: center;
        margin: 16px auto 12px; background: none; }
    }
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
      Shiny.addCustomMessageHandler('sfweb-saved', function (n) {
        document.body.setAttribute('data-sfweb-saved', String(Date.now()));
      });
      Shiny.addCustomMessageHandler('sfweb-restored', function (x) {
        document.body.setAttribute('data-sfweb-restored', 'true');
      });
      // While the plan runs, the results output is marked recalculating.
      // A line above it says what is happening and counts the seconds.
      var WATCH = { 'screen-analysis': 'analysis_results_row',
                    'screen-export': 'export_interpretations_ui' };
      var started = {};
      setInterval(function () {
        var busy = document.documentElement.classList.contains('shiny-busy');
        Object.keys(WATCH).forEach(function (screenId) {
          var screen = document.getElementById(screenId);
          var out = document.getElementById(WATCH[screenId]);
          if (!screen || !out) return;
          var note = document.getElementById('sfweb-running-' + screenId);
          var waiting = busy && screen.classList.contains('active') &&
            out.classList.contains('recalculating');
          if (!waiting) {
            if (note) note.style.display = 'none';
            delete started[screenId];
            return;
          }
          if (!started[screenId]) started[screenId] = Date.now();
          if (!note) {
            note = document.createElement('div');
            note.id = 'sfweb-running-' + screenId;
            note.className = 'sfweb-running';
            note.setAttribute('role', 'status');
            note.setAttribute('aria-live', 'polite');
            out.parentNode.insertBefore(note, out);
          }
          var secs = Math.round((Date.now() - started[screenId]) / 1000);
          note.innerHTML = '<span class=sfweb-spin></span>' +
            'Running your analysis plan in your browser (' + secs + ' s). ' +
            'The first run takes up to 20 seconds. Opening the results again is quicker.';
          note.style.display = '';
        });
      }, 300);
      $(document).on('click', '#sfweb-reset', function (ev) {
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
      paste0("Preview: SurveyStudio ", utils::packageVersion("surveyframe"), ", as on"),
      tags$a(href = "https://cran.r-project.org/package=surveyframe", target = "_blank", rel = "noopener", "CRAN"),
      " | ", tags$a(id = "sfweb-reset", href = "#", "Start again"))
  )
}

shinyApp(ui = studio_ui, server = studio_server)
