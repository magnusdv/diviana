# Summarise the loaded data and pedigrees
dviSummary = function(am, pm, peds, amAlleles, dbMarkers, dbLabel, nAdded = 0L) {
  # Helpers for summary text
  count = function(n, singular, plural = paste0(singular, "s"))
    paste(n, if(n == 1L) singular else plural)
  warn = function(x, when = TRUE) if(when) tags$em(x, class = "text-orange") else x
  line = function(label, ...) div(strong(paste0(label, ": ")), ...)
  detail = function(...) div(..., class = "ml-3")
  sep = " · "

  sexText = function(sex) {
    if(!length(sex)) return("")
    # Count males, females and unknown sex
    n = tabulate(match(sex, c(1L, 2L), nomatch = 3L), nbins = 3L)
    used = which(n > 0L)
    labels = c("male", "female", "unknown sex")

    # Distinguish single, uniform and mixed groups
    if(length(sex) == 1L)
      text = labels[used]
    else if(length(used) == 1L)
      text = paste("all", labels[used])
    else
      text = toString(paste(n[used], c("male", "female", "unknown")[used]))
    paste0(" (", text, ")")
  }

  # Count samples and families
  nAM = NROW(am)
  nPM = NROW(pm)
  nFam = length(peds)
  hasData = nAM + nPM + nFam > 0L

  # Count unassigned samples and families without loaded references
  refs = lapply(peds, `[[`, "refs")
  refIDs = unlist(refs, use.names = FALSE)
  unassigned = sum(am$Sample %notin% refIDs)
  refFam = rep.int(seq_along(peds), lengths(refs))
  noRefs = sum(tabulate(refFam[refIDs %in% am$Sample], nbins = nFam) == 0L)

  # Describe AM sample assignments
  if(!unassigned)
    assignment = if(nAM == 1L) " (assigned to pedigree)" else " (all assigned to pedigrees)"
  else {
    txt = paste(unassigned, "not assigned to pedigrees")
    if(unassigned == nAM)
      txt = if(nAM == 1L) "Not assigned to pedigree" else "None assigned to pedigrees"
    assignment = tagList(sep, warn(txt))
  }

  # Count AM samples without any observed alleles
  untyped = if(length(amAlleles))
    sum(.rowSums(amAlleles %notin% c("", ".", "-", "0", "NA", NA),
                 nAM, ncol(amAlleles)) == 0L) else nAM

  # Count missing persons and family types
  nMiss = lengths(lapply(peds, `[[`, "miss"))
  nMissing = sum(nMiss)
  simple = sum(nMiss == 1L)
  complex = sum(nMiss > 1L)
  noMissing = sum(nMiss == 0L)

  # Describe the mix of simple and complex families
  types = toString(c(if(simple) paste(simple, "simple"), if(complex) paste(complex, "complex")))
  if(nFam && simple == nFam)
    types = if(nFam == 1L) "simple" else "all simple"
  else if(nFam && complex == nFam)
    types = if(nFam == 1L) "complex" else "all complex"

  # Get sex of each missing person
  missingSex = unlist(lapply(peds, function(x)
    x$ped$SEX[match(x$miss, x$ped$ID)]), use.names = FALSE)

  # Get marker names, including those absent from the database
  metadata = c(".rowid", "Fam", "origFam", "Sample", "Alias", "AMEL", "Sex")
  amMarkers = if(nAM) unique.default(normaliseName(.mysetdiff(names(am), metadata))) else character()
  pmMarkers = if(nPM) unique.default(normaliseName(.mysetdiff(names(pm), metadata))) else character()

  # Count shared markers when both AM and PM are loaded
  both = nAM > 0L && nPM > 0L
  markers = if(both) .myintersect(amMarkers, pmMarkers) else c(amMarkers, pmMarkers)
  nMark = length(markers)

  # Format marker counts
  if(both && (nMark != length(amMarkers) || nMark != length(pmMarkers)))
    markerText = sprintf("%d (AM), %d (PM); %d shared", length(amMarkers), length(pmMarkers), nMark)
  else if(!nMark)
    markerText = "0"
  else {
    markerSource = if(both) "AM and PM" else if(nAM) "AM" else "PM"
    markerText = sprintf("%d (%s)", nMark, markerSource)
  }

  # Count markers absent from the database
  hasDB = length(dbMarkers) > 0L
  absent = if(hasDB) sum(markers %notin% normaliseName(dbMarkers)) else 0L

  # Prepare sample summaries
  untypedText = if(untyped) tagList(sep, warn(paste(untyped, "untyped")))
  amText = if(nAM) tagList(count(nAM, "sample"), assignment, untypedText) else warn("0 samples", hasData)
  pmText = if(nPM) tagList(count(nPM, "sample"),
    sexText(match(pm$Sex, c("M", "F"), nomatch = 0L))) else warn("0 samples", hasData)

  # Assemble the summary box
  content = div(style = "font-weight:normal;line-height:1.25",
    line("AM", amText),
    line("Pedigrees", warn(as.character(nFam), hasData && !nFam),
      if(nzchar(types)) paste0(" (", types, ")")),
    if(noMissing) detail(warn(paste(count(noMissing, "family", "families"),
                                    "without missing persons"))),
    if(noRefs) detail(warn(paste(count(noRefs, "family", "families"), "without references"))),
    line("Missing", as.character(nMissing), sexText(missingSex)),
    line("PM", pmText),
    line("Markers", warn(markerText, hasData && !nMark),
      if(absent) tagList(sep, warn(paste(absent, "absent from database")))),
    line("Frequencies", if(hasDB) dbLabel else warn("N/A", hasData),
      if(nAdded) tagList(sep, warn(count(nAdded, "added allele"))))
  )

  bs4Dash::bs4InfoBox(title = NULL, width = 12, elevation = 1, color = "warning",
                     value = content, icon = shiny::icon("info"))
}
