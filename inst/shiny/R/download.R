# Download the current DVI dataset
setupDataDownload = function(input, output, dvi, databaseReady, .debug) {
  observeEvent(input$downloaddata, {
    x = req(dvi())
    simple = firstMissingDVI(x)
    showModal(modalDialog(
      title = "Download DVI dataset",
      radioButtons("downloadFormat", NULL,
                   choices = c("R / dviData (.rds)" = "rds", "Familias DVI (.fam)" = "fam")),
      if(!databaseReady())
        div(class = "alert alert-warning py-1 px-2 mt-2",
            "No frequency database selected. Data will be saved with equal allele frequencies."),
      conditionalPanel("input.downloadFormat == 'fam'",
        if(length(simple$missing) < length(x$missing))
          div(class = "alert alert-warning py-1 px-2 mt-2",
              "Familias does not support families with multiple missing persons. Only one missing from each family will be used."),
        if(length(simple$am) < length(x$am))
          div(class = "alert alert-warning py-1 px-2 mt-2",
              "Families without missing persons will be omitted.")
      ),
      footer = tagList(modalButton("Cancel"),
                       downloadButton("downloadDvi", "Download", class = "btn-success")),
      size = "m"
    ))
  })

  output$downloadDvi = downloadHandler(
    filename = function() paste0("dviData.", input$downloadFormat %||% "rds"),
    content = function(file) { .debug("download data")
      x = req(dvi())
      tryCatch({
        if(endsWith(file, ".fam"))
          dvir::writeFamDVI(firstMissingDVI(x), famfile = file, verbose = FALSE)
        else
          saveRDS(x, file)
        removeModal()
      }, error = function(e) {
        unlink(file)
        errModal(e)
      })
    }
  )
}


# Temporary export utility until writeFamDVI supports complex = "first"
firstMissingDVI = function(x) {
  fams = getFamily(x, x$missing)
  x$missing = x$missing[!duplicated(fams)]
  x$am = x$am[names(x$am) %in% fams]
  x
}

# Shared export modal for AM, PM, pedigrees and frequencies
exportModal = function(title, name, ns, ext = "txt", warning = NULL, size = "m") {
  modalDialog(
    title = title,
    div(class = "pb-2",
        textInput(ns("exportName"), "File name", value = name, width = "100%")),
    radioButtons(ns("exportFormat"), "Format", inline = TRUE,
                 choices = setNames(c(ext, "xlsx"), c(sprintf("Plain text (.%s)", ext), "Excel (.xlsx)"))),
    warning,
    footer = tagList(modalButton("Cancel"),
                     downloadButton(ns("exportDownload"), "Download", class = "btn-success")),
    size = size
  )
}

exportFilename = function(name, format, default, ext = "txt") {
  name = trimws(name %||% "")
  if(!nzchar(name)) name = default
  name = sub(sprintf("\\.(%s|xlsx)$", ext), "", name, ignore.case = TRUE)
  paste0(basename(name), ".", format %||% ext)
}

setupPedExport = function(input, output, pedigrees) {
  ns = NS("pedExport")
  observeEvent(input$exportPedButton, {
    req(length(pedigrees()) > 0L)
    showModal(exportModal("Export pedigrees", "pedigrees", ns, ext = "ped"))
  })

  output[[ns("exportDownload")]] = downloadHandler(
    filename = function() exportFilename(input[[ns("exportName")]], input[[ns("exportFormat")]], "pedigrees", "ped"),
    content = function(file) {
      peds = lapply(req(pedigrees()), `[[`, "ped")
      tryCatch({
        dat = cbind(famid = rep(names(peds), pedsize(peds)),
                    as.data.frame.pedList(peds, markers = NULL))
        if(endsWith(file, ".xlsx"))
          openxlsx::write.xlsx(dat, file, sheetName = "Pedigrees", rowNames = FALSE)
        else
          utils::write.table(dat, file, sep = "\t", quote = FALSE, row.names = FALSE)
        removeModal()
      }, error = function(e) {
        unlink(file)
        errModal(e)
      })
    }
  )
}

downloadTables = function(results, filename, log = NULL) {

  results$AM$LR  = safeFormat(results$AM$LR)
  results$AM$GLR = safeFormat(results$AM$GLR)

  results$PM$LR  = safeFormat(results$PM$LR)
  results$PM$GLR = safeFormat(results$PM$GLR)

  results$LR[] = safeFormat(results$LR)

  # Export each joint family on a separate sheet
  joint = lapply(results$JT, \(x) head(x, 1000))
  fam = names(joint)
  if(is.null(fam)) fam = seq_along(joint)

  # Keep family labels within Excel's sheet name restrictions
  nms = sprintf("Joint %s", fam)
  nms = chartr("[]:*?/\\", "_______", nms)
  nms = sub("'+$", "", substr(nms, 1, 31))
  if(anyDuplicated(tolower(nms)))
    nms = sub("'+$", "", substr(sprintf("%d %s", seq_along(nms), nms), 1, 31))
  names(joint) = nms
  results = c(results[c("AM", "PM", "LR", "EX")], joint)

  nLR = ncol(results$LR)
  nEX = ncol(results$EX)

  hs = openxlsx::createStyle(textDecoration = "bold")
  hsc = openxlsx::createStyle(textDecoration = "bold", halign = "center")

  wb = openxlsx::buildWorkbook(results, headerStyle = hs,
                               rowNames = c(FALSE, FALSE, TRUE, TRUE, rep(FALSE, length(joint))))

  openxlsx::setColWidths(wb, 1, cols = seq_len(ncol(results$AM)), widths = "auto")
  openxlsx::setColWidths(wb, 2, cols = seq_len(ncol(results$PM)), widths = "auto")
  openxlsx::setColWidths(wb, 3, cols = seq_len(nLR + 1), widths = 12)
  openxlsx::setColWidths(wb, 4, cols = seq_len(nEX + 1), widths = 6)

  # Center matrix headers
  openxlsx::addStyle(wb, 3, cols = seq_len(nLR + 1), rows = 1, style = hsc, stack = TRUE)
  openxlsx::addStyle(wb, 4, cols = seq_len(nEX + 1), rows = 1, style = hsc, stack = TRUE)

  # Preserve the log's lines and spacing
  if(length(log)) {
    openxlsx::addWorksheet(wb, "Log", gridLines = FALSE)
    openxlsx::writeData(wb, "Log", log, colNames = FALSE)
    textStyle = openxlsx::createStyle(fontName = "Consolas", fontSize = 10)
    openxlsx::addStyle(wb, "Log", style = textStyle, rows = seq_along(log), cols = 1)
    openxlsx::setColWidths(wb, "Log", cols = 1, widths = 120)
  }

  openxlsx::saveWorkbook(wb, file = filename, overwrite = TRUE)
  invisible(wb)
}


safeFormat = function(v, ...) {
  res = format(v, ...)
  res[is.na(v) | trimws(res) == "NA"] = ""
  res
}
