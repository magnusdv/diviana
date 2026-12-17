setupSolve = function(input, output, session, dvi, settings, checkDatabase,
                      pedigrees, pmData, debug = FALSE) {

  # Reactive values and settings
  tables = reactiveValues(AM = NULL, PM = NULL, LR = NULL, EX = NULL, JT = NULL)
  logMessage = reactiveVal(character())
  state = reactiveValues(proc = NULL, started = NULL, elapsed = 0, stage = "", detail = "")
  logfile = tempfile("diviana-solve-")

  solveArgs = reactive(list(
    threshold = input$LRthresh, maxIncomp = input$maxIncomp,
    strict = input$strictUndisputed, limit = input$pairLRmin,
    maxAssign = settings$maxAssign, computeLR0 = settings$computeLR0,
    ignoreSex = input$ignoresex, joint = !isTRUE(input$skipJoint),
    verbose = TRUE, debug = debug, detailedOutput = TRUE
  ))

  # Helper functions

  elapsed = function() {
    as.numeric(difftime(Sys.time(), state$started, units = "secs"))
  }

  clearResults = function() {
    tables$AM = tables$PM = tables$LR = tables$EX = tables$JT = NULL
    logMessage(character())
  }

  readLog = function() {
    if(!file.exists(logfile)) return(character())
    tryCatch(readLines(logfile, warn = FALSE), error = function(e) isolate(logMessage()))
  }

  notifyError = function(e) {
    # Extract the original error and strip ANSI colour codes
    if(inherits(e, "callr_error") && !is.null(e$parent))
      e = e$parent

    msg = gsub("\033\\[[0-9;]*m", "", conditionMessage(e))

    # Explain zero likelihood for an AM family
    if(grepl("Impossible initial data: AM component ([0-9]+)", msg)) {
      family = sub(".*AM component ([0-9]+).*", "\\1", msg)
      msg = paste0(sprintf("The reference data for family %s has likelihood 0! ", family),
                   "A mutation model must be applied in order to proceed.")
    }

    showNotification(paste("Error:", msg), type = "error", duration = NULL, id = "solveStatus")
  }

  # Collect results or stop the background process
  finish = function(p, reason = NULL) {
    sessionEnded = identical(reason, "Session ended")

    on.exit({
      state$proc = NULL
      try(p$cleanup(), silent = TRUE)
      unlink(logfile)
    })

    tryCatch({
      if(!is.null(reason) && p$is_alive()) p$kill()
      if(sessionEnded) return()

      logMessage(readLog())
      if(!is.null(reason))
        return(showNotification(paste("Analysis", reason), duration = 4, id = "solveStatus"))

      res = p$get_result()

      # Preserve the recorded family and sample order
      amOrder = order(match(res$AM$Family, names(pedigrees())))
      pmOrder = order(match(res$PM$Sample, pmData()$Sample))
      tables$AM = res$AM[amOrder, , drop = FALSE]
      tables$PM = res$PM[pmOrder, , drop = FALSE]
      tables$LR = res$LRmatrix
      tables$EX = res$exclusionMatrix
      tables$JT = res$jointTables

      msg = sprintf("Analysis completed in %.1f s", elapsed())
      showNotification(msg, duration = 4, id = "solveStatus")
    }, error = function(e) {
      if(!sessionEnded) notifyError(e)
    })
  }

  # Start analysis

  # Run after any input changes have cleared the previous results
  observeEvent(input$solve, {
    if(!is.null(state$proc) || !checkDatabase()) return()

    dat = dvi()
    hasCandidates = length(dat$pm) > 0 && length(dat$missing) > 0
    req(length(dat$am) > 0, hasCandidates || NROW(dat$identifications) > 0)

    removeNotification("solveStatus")
    clearResults()

    state$started = Sys.time()
    state$elapsed = 0
    state$stage = "Starting R"
    state$detail = ""

    tryCatch({
      args = solveArgs()
      if(!isTRUE(args$threshold > 1))
        stop2("`threshold` must be a number larger than 1")

      # Some Windows installations block supervisor.exe
      state$proc = callr::r_bg(
        function(...) {
          options(warn = 1, width = 1000)
          dvir::dviSolve(...)
        },
        args = c(list(dat), args), stdout = logfile, stderr = "2>&1",
        supervise = .Platform$OS.type != "windows", user_profile = FALSE
      )
    }, error = function(e) {
      logMessage(readLog())
      unlink(logfile)
      notifyError(e)
    })
  }, priority = -2)

  # Abort analysis and reset results

  # Invalidate results after input updates but before polling
  observeEvent(list(dvi(), solveArgs(), input$resetall), {
    if(!is.null(state$proc)) finish(state$proc, "aborted: inputs changed")
    clearResults()
  }, ignoreInit = TRUE, priority = -1)

  # Give explicit cancellation priority over other updates
  observeEvent(input$abortSolve, {
    if(!is.null(state$proc)) finish(state$proc, "aborted")
  }, priority = 100)

  session$onSessionEnded(function() {
    p = isolate(state$proc)
    if(!is.null(p)) finish(p, "Session ended")
  })

  # Monitor progress

  updateProgress = function(log) {
    # Find the latest logHeader() and remove decoration and timing
    header = tail(grep("^------ [^-]", log), 1)
    if(!length(header)) return()

    stage = sub("^------ ", "", log[header])
    stage = trimws(sub("  \\[\\+.*$| -+$", "", stage))
    detail = ""

    # Restrict the search to the current stage
    if(stage == "AM-driven: Complex families") {
      lines = log[header:length(log)]
      fam = tail(grep("^Family ", lines), 1)

      # Only show assignments for the latest family
      if(length(fam)) {
        stage = paste("AM-driven:", lines[fam])
        lines = lines[fam:length(lines)]
        count = tail(grep("^Number of assignments: ", lines, value = TRUE), 1)

        if(length(count)) {
          detail = sub("Number of assignments:", "Joint assignments:", count, fixed = TRUE)
          detail = sub(" (exact)", "", detail, fixed = TRUE)
        }
      }
    }

    state$stage = stage
    state$detail = detail
  }

  # Poll only while a computation is running
  observe({
    p = state$proc
    if(is.null(p)) return()

    # Keep reactive reads in finish() out of the polling dependencies
    if(!p$is_alive()) return(isolate(finish(p)))

    invalidateLater(250, session)
    state$elapsed = floor(elapsed())

    # Parse the log only when its contents change
    log = readLog()
    if(identical(log, isolate(logMessage()))) return()

    logMessage(log)
    updateProgress(log)
  }, priority = -2)

  # User interface

  output$solveButton = renderUI({
    if(is.null(state$proc))
      actionBttn("solve", "SOLVE", icon = icon("calculator"), color = "primary",
                 block = TRUE, style = "material-flat") |> wrap_tooltip("solve")
    else
      actionBttn("abortSolve", "ABORT", color = "danger",
                 block = TRUE, style = "material-flat")
  })
  outputOptions(output, "solveButton", suspendWhenHidden = FALSE)

  observe(shinyjs::toggleState("downloadTables_bttn", !is.null(tables$AM) && !is.null(tables$PM)))

  # Keep the spinner and panel independent of the changing text outputs
  output$solveProgress = renderUI({
    if(is.null(state$proc)) return(NULL)
    div(class = "card card-body mb-2 dvi-progress",
        div(class = "aligned-row", style = "gap:10px;",
            span(class = "dvi-spinner", `aria-hidden` = "true"),
            div(class = "flex-grow-1 text-truncate",
              strong("Analysis in progress"),
              div(class = "text-truncate", textOutput("solveStage", inline = TRUE)),
              div(class = "small text-muted text-truncate", style = "height:1.2em;",
                  textOutput("solveDetail", inline = TRUE))),
            div(class = "small text-muted text-right ml-auto flex-shrink-0",
                div(class = "mb-1", paste("Started at", format(state$started, "%H:%M"))),
                textOutput("solveElapsed", inline = TRUE))))
  })

  output$solveElapsed = renderText({
    sec = state$elapsed
    if(sec < 60) sprintf("Elapsed: %d s", sec)
    else sprintf("Elapsed: %d min %d s", sec %/% 60, sec %% 60)
  })

  output$solveStage = renderText(state$stage)
  output$solveDetail = renderText(state$detail)
  output$solvelog = renderText(paste(logMessage(), collapse = "\n"))

  list(tables = tables, log = logMessage)
}
