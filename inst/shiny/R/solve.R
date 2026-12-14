setupSolve = function(input, output, session, dvi, settings, checkDatabase,
                      pedigrees, pmData, debug = FALSE) {
  tables = reactiveValues(AM = NULL, PM = NULL, LR = NULL, EX = NULL, JT = NULL)
  logMessage = reactiveVal(character())
  s = reactiveValues(proc = NULL, started = NULL, elapsed = 0, stage = "", detail = "")
  logfile = tempfile("diviana-solve-")

  solveArgs = reactive(list(threshold = input$LRthresh, maxIncomp = input$maxIncomp,
    strict = input$strictUndisputed, limit = input$pairLRmin, maxAssign = settings$maxAssign,
    computeLR0 = settings$computeLR0, ignoreSex = input$ignoresex, joint = !isTRUE(input$skipJoint),
    verbose = TRUE, debug = debug, detailedOutput = TRUE))

  clearResults = function() {
    tables$AM = tables$PM = tables$LR = tables$EX = tables$JT = NULL
    logMessage(character())
  }
  readLog = function() {
    if(!file.exists(logfile)) return(character())
    tryCatch(readLines(logfile, warn = FALSE), error = function(e) isolate(logMessage()))
  }

  # Unwrap subprocess errors and retain the explanation of impossible AM data
  notifyError = function(e) {
    if(inherits(e, "callr_error") && !is.null(e$parent)) e = e$parent
    msg = gsub("\033\\[[0-9;]*m", "", conditionMessage(e))
    if(grepl("Impossible initial data: AM component ([0-9]+)", msg)) {
      family = sub(".*AM component ([0-9]+).*", "\\1", msg)
      msg = paste0(sprintf("The reference data for family %s has likelihood 0! ", family),
                   "A mutation model must be applied in order to proceed.")
    }
    showNotification(paste("Error:", msg), type = "error", duration = NULL, id = "solveStatus")
  }

  # Collect results or abort, and release the process and temporary files
  finish = function(p, reason = NULL) {
    on.exit({
      s$proc = NULL
      try(p$cleanup(), silent = TRUE)
      unlink(logfile)
    })
    tryCatch({
      if(!is.null(reason) && p$is_alive()) p$kill()
      if(identical(reason, "Session ended")) return()
      logMessage(readLog())
      if(!is.null(reason))
        return(showNotification(paste("Analysis", reason), duration = 4, id = "solveStatus"))
      res = p$get_result()
      # Preserve the recorded family and sample order
      am = res$AM
      pm = res$PM
      am = am[order(match(am$Family, names(pedigrees()))), , drop = FALSE]
      pm = pm[order(match(pm$Sample, pmData()$Sample)), , drop = FALSE]
      tables$AM = am
      tables$PM = pm
      tables$LR = res$LRmatrix
      tables$EX = res$exclusionMatrix
      tables$JT = res$jointTables
      elapsed = as.numeric(difftime(Sys.time(), s$started, units = "secs"))
      showNotification(sprintf("Analysis completed in %.1f s", elapsed), duration = 4, id = "solveStatus")
    }, error = function(e) {
      if(!identical(reason, "Session ended")) notifyError(e)
    })
  }

  # Pass only the DVI object and computational settings to the child process
  observeEvent(input$solve, {
    if(!is.null(s$proc) || !checkDatabase()) return()
    dat = dvi()
    req(length(dat$am) > 0, (length(dat$pm) > 0 && length(dat$missing) > 0) ||
          NROW(dat$identifications) > 0)
    removeNotification("solveStatus")
    clearResults()
    s$started = Sys.time()
    s$elapsed = 0
    s$stage = "Starting R"
    s$detail = ""
    tryCatch({
      args = solveArgs()
      if(!isTRUE(args$threshold > 1)) stop("`threshold` must be a number larger than 1", call. = FALSE)
      s$proc = callr::r_bg(function(...) {
        options(warn = 1)
        dvir::dviSolve(...)
      }, args = c(list(dat), args), stdout = logfile, stderr = "2>&1", supervise = TRUE,
      user_profile = FALSE)
    }, error = function(e) {
      logMessage(readLog())
      unlink(logfile)
      notifyError(e)
    })
  }, priority = -2)

  # Abort and invalidate after data/settings updates, but before collecting results
  observeEvent(list(dvi(), solveArgs(), input$resetall), {
    if(!is.null(s$proc)) finish(s$proc, "aborted: inputs changed")
    clearResults()
  }, ignoreInit = TRUE, priority = -1)
  observeEvent(input$abortSolve, {
    if(!is.null(s$proc)) finish(s$proc, "aborted")
  }, priority = 100)
  session$onSessionEnded(function() {
    p = isolate(s$proc)
    if(!is.null(p)) finish(p, "Session ended")
  })

  # Poll only while a computation is running
  observe({
    p = s$proc
    if(is.null(p)) return()
    if(!p$is_alive()) return(isolate(finish(p)))
    invalidateLater(250, session)
    s$elapsed = floor(as.numeric(difftime(Sys.time(), s$started, units = "secs")))
    log = readLog()
    logMessage(log)

    # Extract the current stage from logHeader() output
    h = tail(grep("^------ [^-]", log), 1)
    if(!length(h)) return()
    stage = trimws(sub("  \\[\\+.*$| -+$", "", sub("^------ ", "", log[h])))
    lines = log[seq.int(h, length(log))]
    detail = ""
    if(stage %in% c("AM-driven: Simple families", "AM-driven: Complex families")) {
      fam = grep("^[0-9]+ (simple|complex) famil(y|ies): ", lines, value = TRUE)[1]
      if(!is.na(fam))
        stage = if(startsWith(fam, "1 ")) paste("AM-driven: Family", sub("^[^:]+: ", "", fam))
                else paste0(stage, " (", sub(" .*", "", fam), ")")
    }
    if(startsWith(stage, "AM-driven: Simple families")) {
      fam = tail(grep("^Family ", lines, value = TRUE), 1)
      if(length(fam)) detail = paste("Latest:", fam)
    }
    a = tail(grep("^Number of assignments: ", lines, value = TRUE), 1)
    if(length(a)) {
      n = format(as.numeric(sub("^Number of assignments: ([^ ]+).*", "\\1", a)),
                 big.mark = ",", scientific = FALSE, trim = TRUE)
      detail = if(startsWith(stage, "AM-driven: Family ")) paste("Evaluating", n, "joint assignments")
               else paste("Latest joint assignment count:", n)
      if(endsWith(a, "(lower bound)")) detail = paste(detail, "(lower bound)")
    }
    s$stage = stage
    s$detail = detail
  }, priority = -2)

  output$solveButton = renderUI({
    if(is.null(s$proc))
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
    if(is.null(s$proc)) return(NULL)
    div(class = "card card-body mb-2 dvi-progress",
        div(class = "aligned-row", style = "gap:10px;",
            span(class = "dvi-spinner", `aria-hidden` = "true"),
            div(class = "flex-grow-1 text-truncate", strong("Analysis in progress"),
                div(class = "text-truncate", tags$small(class = "text-muted mr-2", "Current step:"),
                    strong(textOutput("solveStage", inline = TRUE))),
                div(class = "small text-truncate", style = "height:1.2em;", textOutput("solveDetail", inline = TRUE))),
            div(class = "small text-muted text-right ml-auto flex-shrink-0",
                div(class = "mb-1", paste("Started at", format(s$started, "%H:%M"))),
                textOutput("solveElapsed", inline = TRUE))))
  })
  output$solveElapsed = renderText(sprintf("Elapsed: %.0f s", s$elapsed))
  output$solveStage = renderText(s$stage)
  output$solveDetail = renderText(s$detail)
  output$solvelog = renderText(paste(logMessage(), collapse = "\n"))

  list(tables = tables, log = logMessage)
}
