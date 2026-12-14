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

# Result matrices (LR/exclusion) ----------------------------------------------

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

formatExclusionMatrix = function(m, title = NULL, maxIncomp = 2, usealias = FALSE,
                                 aliasPM = NULL, transpose = FALSE) {
  if(usealias && !is.null(aliasPM))
    rownames(m) = aliasPM[rownames(m)]

  if (transpose) m = t(m)

  rowsEx = which(apply(m, 1, allAbove, maxIncomp))
  colsEx = which(apply(m, 2, allAbove, maxIncomp))
  naMat = is.na(m)
  naRows = rownames(m)[rowSums(naMat) == ncol(m)]
  naCols = colnames(m)[colSums(naMat) == nrow(m)]

  if(!is.null(title))
    title = gt::html(as.character(div(class = "aligned-row-wide", title)))

  tbl = formatMatrix(m) |>
    .addTitle(title) |>
    tab_style(
      style = cell_text(color = "red"),
      locations = list(cells_column_labels(colsEx), cells_stub(rowsEx))
    ) |>
    tab_style(
      style = cell_text(color = "gray60"),
      locations = list(cells_column_labels(naCols), cells_stub(naRows))
    ) |>
    tab_options(
      column_labels.background.color = "#E6E6FA",
      stub.background.color = "#FFE5B4"
    )

  # Colour individual entries
  for(cl in colnames(m)) {
    tbl = tbl |>
      tab_style(
        style = cell_text(color = "red"),
        locations = cells_body(rows = m[,cl] > maxIncomp, columns = cl)
      ) |>
      tab_style(
        style = cell_fill(color = "lightgreen"),
        locations = cells_body(rows = m[,cl] == 0, columns = cl)
      ) |>
      tab_style(
        style = cell_fill(color = "#E8FBD7"),
        locations = cells_body(rows = m[,cl] > 0 & m[,cl] <= maxIncomp, columns = cl)
      ) |>
      tab_style(
        style = cell_text(color = "gray"),
        locations = cells_body(rows = is.na(m[,cl]), columns = cl)
      )
  }

  tbl
}


formatLRmatrix = function(m, title = NULL, LRthresh = 1e4, usealias = FALSE,
                          aliasPM = NULL, transpose = FALSE) {
  if(usealias && !is.null(aliasPM))
    rownames(m) = aliasPM[rownames(m)]

  if (transpose) m = t(m)

  naMat = is.na(m)
  naRows = rownames(m)[rowSums(naMat) == ncol(m)]
  naCols = colnames(m)[colSums(naMat) == nrow(m)]

  thresh2 = max(1, LRthresh/10)

  # Add colour legend to title
  if(!is.null(title)) {
    box = function(txt, col)
      span(txt, style = paste0("display:inline-block; padding:2px 5px; margin-left:4px;",
                               "border:1px solid #ccc; border-radius:4px; background:", col))
    lab = function(x) paste0("LR\u2009\u2265\u2009",
                             format(x, big.mark = if(x >= 1e4) "\u2009" else "", scientific = FALSE))

    title = gt::html(as.character(div(class = "aligned-row-wide",
      span(title),
      span(style = "font-size:small; font-style:normal; white-space:nowrap;",
        box(lab(LRthresh), "lightgreen"),
        if(thresh2 < LRthresh) box(lab(thresh2), "#E8FBD7"),
        box("LR\u2009<\u20091", "#FBE3E3")
      )
    )))
  }

  tbl = formatMatrix(m) |>
    .addTitle(title) |>
    tab_style(
      style = cell_text(color = "gray60"),
      locations = list(cells_column_labels(naCols), cells_stub(naRows))
    ) |>
    tab_options(
      column_labels.background.color = "#E6E6FA",
      stub.background.color = "#FFE5B4"
    )

  # Colour individual entries
  for(cl in colnames(m)) {
    tbl = tbl |>
      tab_style(
        style = cell_fill(color = "lightgreen"),
        locations = cells_body(rows = m[,cl] >= LRthresh, columns = cl)
      ) |>
      tab_style(
        style = cell_fill(color = "#E8FBD7"),
        locations = cells_body(rows = m[,cl] < LRthresh & m[,cl] >= thresh2, columns = cl)
      ) |>
      tab_style(
        style = cell_fill(color = "#FBE3E3"),
        locations = cells_body(rows = m[,cl] < 1-1e10, columns = cl)
      ) |>
      tab_style(
        style = cell_text(color = "gray"),
        locations = cells_body(rows = is.na(m[,cl]), columns = cl)
      )
  }

  tbl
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
  rr = .mysetdiff(rownames, rownames(m))
  if(length(rr))
    m = rbind(m, matrix(NA, nrow = length(rr), ncol = ncol(m), dimnames = list(rr, NULL)))

  cc = .mysetdiff(colnames, colnames(m))
  if(length(cc))
    m = cbind(m, matrix(NA, nrow = nrow(m), ncol = length(cc), dimnames = list(NULL, cc)))

  m[rownames, colnames, drop = FALSE]
}

# Utility: Check if all elements exceed a certain value (and not all NA)
allAbove = function(x, val) {
  !all(is.na(x)) && all(x > val, na.rm = TRUE)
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
