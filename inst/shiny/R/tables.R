# formatGenoTable = function(x) {
#   gt(x, rownames_to_stub = TRUE) |>
#     opt_stylize(style = 6) |>
#     opt_row_striping() |>
#     tab_options(
#       table.font.size = px(12),
#       data_row.padding = px(0),
#       container.overflow.y = TRUE,
#       table.align = "left"
#     ) |>
#     tab_style(style = cell_text(whitespace = "nowrap"),
#               locations = cells_stub())
# }



# Result tables -----------------------------------------------------------

# Fill colours in table & plot
COLS_BG = c(
  "Undisputed"      = "#86DD76", # "#61D04F", #palette()[3]
  "Match (GLR)"     = "#86DD76",
  "Symmetric match" = "greenyellow",
  "Probable"        = "orange",
  "Probable (GLR)"    = "orange",
  "Symmetric probable" = "#FFBE59",
  "Disputed"        = "yellow",
  "Nonidentifiable" = "gray95",
  "Excluded"        = "#E6D5E5", #"#E3CDE6",
  "No match"        = NA,
  "Inconclusive"    = NA,
  "Inconclusive GLR"= NA
)

# Text colour + carrier symbols in plot
redText = c("Nonidentifiable", "No match", "Inconclusive")

# Utility to remove asterisks, e.g. 'Excluded*'
baseConclusion = function(x) gsub("*", "", x, fixed = TRUE)

formatResultTable = function(x, title = NULL, usealias = FALSE, aliasPM = NULL,
                             style = 6, compact = FALSE) {

  if(is.character(x)) {
    emptyGT = gt(data.frame(Message = x)) |>
      tab_options(
        column_labels.hidden = TRUE,
        table.width = pct(100),
        table.align = "left")
    return(emptyGT)
  }

  if(usealias && !is.null(aliasPM) && !all(is.na(x$Sample))) {
    spl = strsplit(x$Sample, "/", fixed = TRUE)
    len1 = lengths(spl) == 1
    x$Sample[len1] = aliasPM[x$Sample[len1]] # this handles NAs!
    x$Sample[!len1] = vapply(spl[!len1], \(s) paste(aliasPM[s], collapse = "/"), character(1))
  }

  if(isTRUE(compact))
    x = x[.compactRows(x), , drop = FALSE]

  tab = gt(x) |>
    .addTitle(title) |>
    opt_stylize(style = style,
                add_row_striping = TRUE) |>
    tab_options(
      data_row.padding = px(2),
      table.align = "left",
      table.width = pct(100),
      container.overflow.x = TRUE,
      container.overflow.y = TRUE,
      container.width = pct(100)
    )

  if(!nrow(x))
    return(tab)

  tab = tab |>
    sub_missing(missing_text = "") |>
    fmt_scientific(c("LR", "GLR"), decimals = 2, exp_style = "e", force_sign_n = TRUE) |>
    fmt_number("LR",  decimals = 2, rows = LR >= 0.1 & LR < 1000) |>
    fmt_number("GLR", decimals = 2, rows = GLR >= 0.1 & GLR < 1000) |>
    cols_add(colour = unname(COLS_BG[baseConclusion(Conclusion)])) |>
    cols_hide("colour") |>
    tab_style(
      style = cell_fill(color = from_column(column = "colour")),
      locations = cells_body(columns = "Conclusion", rows = !is.na(colour))
    ) |>
    tab_style(
      style = cell_text(color = "red"),
      locations = cells_body(columns = "Conclusion", rows = baseConclusion(Conclusion) %in% redText)
    ) |>
    tab_style(
      style = cell_text(whitespace = "nowrap"),
      locations = cells_body()
    )

  tab
}

.compactRows = function(x) {
  baseConclusion(x$Conclusion) %notin% c("No match", "Excluded", "Nonidentifiable")
}

.addTitle = function(tab, title = NULL) {
  if(is.null(title))
    return(tab)

  tab |>
    tab_header(title = title) |>
    tab_options(
      container.padding.y = px(0)
    ) |>
    tab_style(
      style = list(
        gt::cell_text(align = "left", size = "medium", style = "italic", weight = "normal"),
        gt::cell_borders(style = NULL),
        "padding-bottom: 8px; padding-top: 0; padding-right: 0;"
      ),
      locations = gt::cells_title()
    )
}

# Mutation and result matrices ----------------------------------------------

# Shared formatting options
formatMatrix = function(m) {
  nr=nrow(m); nc=ncol(m)
  wraptxt = if(any(nchar(c(rownames(m), colnames(m))) > 7)) NULL else "nowrap"

  m |>
    as.data.frame() |>
    gt(rownames_to_stub = TRUE) |>
    fmt(where(is.numeric), fns = \(x)
        ifelse(x != 0 & abs(x) < 0.001, sprintf("%.3e", x), sprintf("%.4g", x))) |>
    sub_missing(missing_text = "-") |>
    tab_style(
      style = cell_text(weight = "bold", size = "90%", whitespace = wraptxt),
      locations = list(cells_column_labels(), cells_stub())
    ) |>
    tab_style(
      style = list(cell_fill(color = "transparent"),
                   cell_borders(sides = "all", style = "hidden")),
      locations = cells_stubhead()
    ) |>
    cols_align("center") |>
    tab_options(
      table.align = "left",
      table_body.hlines.style = "solid",
      table_body.vlines.style = "solid",
      column_labels.vlines.style = "solid",
      data_row.padding = if(nr > 20) px(1) else if(nr > 10) px(3),
      column_labels.padding.horizontal = if(nc > 20) px(2) else if(nc > 10) px(4),
      table.font.size = if(nr > 25 || nc > 20) "75%" else if(nr > 15 || nc > 10) "90%"
    )
}

lrLegend = function(threshold) {
  box = function(txt, col) span(txt, style = paste0("background:", col))
  lab = function(x) paste0("LR\u2009\u2265\u2009",
                          format(x, big.mark = if(x >= 1e4) "\u2009" else "", scientific = FALSE))
  lower = max(1, threshold/10)
  div(class = "lr-legend",
      box(lab(threshold), "lightgreen"),
      if(lower < threshold) box(lab(lower), "#E8FBD7"),
      box("LR\u2009<\u20091", "#FBE3E3"))
}

# Scroller needs paging internally, even though no controls are shown
pairDT = function(dat, matrixView, class, ...) {
  # Count only data columns when sizing the matrices
  nc = if(matrixView) ncol(dat) - 1L else 0L
  if(nrow(dat) > 40 || nc > 20) class = paste(class, "pair-small")
  else if(nrow(dat) > 20 || nc > 10) class = paste(class, "pair-medium")

  scroll = nrow(dat) > 100
  opts = list(dom = "t", searching = FALSE, scrollX = TRUE, scrollY = "540px",
              scrollCollapse = TRUE, paging = scroll, scroller = scroll,
              deferRender = TRUE, ordering = !matrixView, orderClasses = FALSE)
  if(matrixView)
    opts$columnDefs = list(list(defaultContent = '<span class="empty">-</span>', targets = "_all"))
  else {
    # Sort on the original LR, including when two displayed values coincide
    opts$order = list(list(0, "asc"), list(1, "asc"), list(3, "desc"))
    opts$columnDefs = list(list(type = "natural", targets = 0:2),
                           list(orderData = 5, targets = 3),
                           list(visible = FALSE, targets = 5))
  }
  DT::datatable(dat, class = class, rownames = FALSE, selection = "none", options = opts,
                extensions = if(scroll) "Scroller" else character(), ...)
}

lrTable = function(m, ex, am, cutoff, aliases) {
  # Only expand pairs above the cutoff, in the original ID space
  idx = which(m > cutoff, arr.ind = TRUE)
  pm = rownames(m)[idx[, 1]]
  missing = colnames(m)[idx[, 2]]
  family = am$Family[match(missing, am$Missing)]
  lr = m[idx]
  counts = ex[cbind(pm, missing)]
  if(!is.null(aliases))
    pm = unname(aliases[pm])

  dat = list2DF(list(Family = family, Missing = missing, PM = pm,
                     LR = sprintf("%.8e", lr), Exclusions = counts, value = lr))
  pairDT(dat, matrixView = FALSE, class = "stripe compact nowrap", plugins = "natural")
}

pairMatrix = function(m, threshold, aliases, exclusions = FALSE) {
  req(nrow(m) > 0, ncol(m) > 0)
  pm = rownames(m)
  if(!is.null(aliases))
    pm = unname(aliases[pm])

  # Grey out empty margins and flag fully excluded rows and columns
  na = is.na(m)
  emptyRows = rowSums(na) == ncol(m)
  emptyCols = colSums(na) == nrow(m)
  rowsEx = colsEx = FALSE
  if(exclusions) {
    ok = m <= threshold
    rowsEx = !emptyRows & rowSums(ok, na.rm = TRUE) == 0
    colsEx = !emptyCols & colSums(ok, na.rm = TRUE) == 0
  }
  label = function(x, empty, excluded) {
    txt = htmltools::htmlEscape(x)
    txt[excluded] = sprintf('<span class="excluded">%s</span>', txt[excluded])
    txt[empty] = sprintf('<span class="empty">%s</span>', txt[empty])
    txt
  }
  headers = c(" ", label(colnames(m), emptyCols, colsEx))
  stub = label(pm, emptyRows, rowsEx)

  # Classify before rounding and format one column at a time
  breaks = c(1, max(1, threshold/10), threshold)
  cell = function(x) {
    if(exclusions) {
      txt = as.character(x)
      cls = c("high", "medium", "excluded")[1L + (x > 0) + (x > threshold)]
    }
    else {
      txt = sprintf("%.4g", x)
      small = which(x > 0 & x < 0.001)
      txt[small] = sprintf("%.3e", x[small])
      cls = c("low", "", "medium", "high")[1L + findInterval(x, breaks)]
    }
    mark = which(cls != "")
    txt[mark] = sprintf('<span class="%s">%s</span>', cls[mark], txt[mark])
    txt[is.na(x)] = NA_character_
    txt
  }
  cells = lapply(seq_len(ncol(m)), \(j) cell(m[, j]))
  dat = list2DF(c(list(PM = stub), setNames(cells, colnames(m))))
  pairDT(dat, matrixView = TRUE, class = "compact nowrap cell-border pair-matrix",
         colnames = headers, escape = FALSE)
}

formatJointTab = function(x, vics, miss, title = NULL, usealias = FALSE, aliasPM = NULL,
                          maxrows = 100, columns = "PM") {
  # Keep assignment columns first, followed by likelihoods
  hidden = if(identical(columns, "Missing")) vics else miss
  x = x[, !colnames(x) %in% hidden, drop = FALSE]
  x = x[, order(!colnames(x) %in% c(vics, miss)), drop = FALSE]
  clnms = colnames(x)
  collabs = clnms
  vcol = clnms %in% vics
  mcol = clnms %in% miss

  nr = nrow(x)
  nc = ncol(x)
  if(nr > maxrows) {
    x = x[1:maxrows, , drop = FALSE]
    nr = maxrows
  }
  if(usealias && !is.null(aliasPM)) {
    collabs[vcol] = aliasPM[clnms[vcol]]
    x[mcol] = lapply(x[mcol], \(z) {
      a = match(z, names(aliasPM), nomatch = 0L)
      replace(z, a > 0L, aliasPM[a])
    })
  }
  wraptxt = if(any(nchar(collabs) > 7)) NULL else "nowrap"

  gt(x) |>
    cols_label(.list = as.list(setNames(collabs, clnms))) |>
    .addTitle(title) |>
    opt_row_striping() |>
    tab_options(
      table.align = "left",
      data_row.padding = if(nr > 15) px(1) else px(2),
      table.font.size = if(nc > 15) "90%" else "95%",
      container.padding.y = px(0),
      container.overflow.x = TRUE,
      container.overflow.y = TRUE
    ) |>
    tab_style(
      style = cell_text(weight = "bold", whitespace = wraptxt),
      locations = list(cells_column_labels())
    ) |>
    fmt_number(columns = starts_with("loglik"), decimals = 2) |>
    fmt_scientific(columns = starts_with("LR"), decimals = 2, exp_style = "e") |>
    tab_style(
      style = cell_fill(color = if(identical(columns, "Missing")) "#E6E6FA" else "#FFE5B4"),
      locations = cells_column_labels(which(vcol | mcol))
    ) |>
    cols_align(align = "center") |>
    tooltipHeader(list(
      loglik = "Joint log-likelihood of the assignment using all data",
      loglik0 = "Reference-free log-likelihood, i.e., considering the victims alone",
      LR = "Joint LR (against unrelated) using all data",
      `LR[1:k]` = "LR comparing the best assignment (row 1) with row k",
      LR0 = "Reference-free LR: Evidence for the victim relationship alone",
      LRref = "Additional LR contribution from the reference data (= LR/LR0)"
    ))
}

# Used in the main app: Insert missing row/columns
completeMatrix = function(m, rownames, colnames) {
  if(identical(rownames(m), rownames) && identical(colnames(m), colnames))
    return(m)

  rr = .mysetdiff(rownames, rownames(m))
  if(length(rr))
    m = rbind(m, matrix(NA, nrow = length(rr), ncol = ncol(m), dimnames = list(rr, NULL)))

  cc = .mysetdiff(colnames, colnames(m))
  if(length(cc))
    m = cbind(m, matrix(NA, nrow = nrow(m), ncol = length(cc), dimnames = list(NULL, cc)))

  m[rownames, colnames, drop = FALSE]
}

# Utility: Add tooltips to column headers in gt table
tooltipHeader = function(tab, tips) {
  cols = intersect(names(tips), names(gt::extract_body(tab, build_stage = "init", incl_hidden_cols = TRUE)))
  labs = lapply(cols, \(x)
    gt::html(sprintf('<span title="%s">%s</span>',
      htmltools::htmlEscape(tips[[x]], attribute = TRUE), x)))
  names(labs) = cols

  do.call(gt::cols_label, c(list(tab), labs))
}
