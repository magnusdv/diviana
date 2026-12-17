
# Temporary name waiting for better solution in dvir
plotSolutionDIVIANA = function(dvi, summary, pednrs = NULL, labs = dvi$missing,
                               nrowAM = NULL, ncolAM = NULL, ...) {

  Nped = length(dvi$am)
  if(is.null(pednrs))
    pednrs = seq_len(Nped)

  pageN = length(pednrs)

  if(is.null(nrowAM) && is.null(ncolAM))
    nrowAM = if(pageN > 4) 2 else NA

  amDim = dvir:::amArrayDim(pageN, nrowAM %||% NA, ncolAM %||% NA)

  refs = typedMembers(dvi$am)
  miss = dvi$missing

  # Match by ID in case the AM table is sorted
  conc = summary$Conclusion[match(miss, summary$Missing)]
  cols = COLS_BG[conc]
  fill = split.default(miss, cols)

  # Cross out exclusions and mark unresolved cases in red
  excl = miss[conc %in% c("Excluded", "No candidates")]
  stillmiss = miss[is.na(cols) | conc %in% c("Excluded", "No candidates", "Nonidentifiable")]
  linecol = list("red" = stillmiss)

  tryCatch(
    plotDVI(dvi, style = 0, pm = FALSE, am = pednrs, labs = labs,
            nrowAM = amDim[1], ncolAM = amDim[2],
            widths = rep(1, amDim[2]), heights = rep(1, amDim[1]),
            titles = NULL, fill = fill, hatched = refs, deceased = excl,
            col = linecol, carrier = stillmiss, lwd = list("1.5" = c(excl)), ...),
    error = function(e) {
      msg = conditionMessage(e)
      stop2(if(grepl("cex", msg)) "Cannot fit graph" else msg)
    })
}
