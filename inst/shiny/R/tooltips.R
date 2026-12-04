
TT = list(
  usealias = "Use aliases in plots and tables",
  resetall = "Reset all",
  settings = "Open settings window",
  downloaddata = "Download DVI dataset",
  downloadRes = "Export results to Excel",
  debug = "Debugging mode",
  dviplot = "DVI overview plot",
  newped = "Add new pedigree",
  editped = "Edit this pedigree",
  delped = "Delete this pedigree",
  relabelPeds = "Relabel families and missing persons",
  solve = "Run complete DVI pipeline",
  LRthresh = "LR threshold for conclusive evidence",
  LRthresh2 = "LR threshold for probable evidence",
  maxIncomp = "Maximum number of incompatible markers",
  clearsel = "Clear selection",
  sex1 = "Male", sex2 = "Female", sex0 = "Unknown sex",
  remove = "Remove individual and descendants",
  missing = "Missing",
  nonmissing = "Non-missing",
  sibleft = "Sibling to the left",
  sibright = "Sibling to the right",
  untyped = "Unassign selected refs",
  pedhelp = "Help",
  mutApplyAll = "Apply to all markers", # Unused?
  mutradio_none = "Disable all mutation models",
  mutradio_standard = "Apply a common model to all markers (see Settings)",
  mutradio_original = "Use mutation models from the original input (if available)",
  pairLRmin = "Minimum pairing LR to consider in analysis",
  compactTabs = "Show compact tables",
  mergePmLR = "Pairwise LR between informative samples",
  strictUndisp = "For undisputed matches, require all competing LRs < 1",
  skipJoint = "Skip joint analysis in complex families"
)

wrap_tooltip = function(tag, id, placement = "top"){
  if(id %in% names(TT)){
    tag$attribs$`data-toggle` = "tooltip"
    tag$attribs$title = TT[[id]]
    tag$attribs$`data-placement` = placement
    tag$attribs$`data-trigger`="hover"
    #tag$attribs$`data-container` = "body"  # Ensure global container
  }
  tag
}

# addTooltips = function(session, tooltipList = TT, ns = identity) { #print(tooltipList)
#   for(id in names(tooltipList)) { #print(id)
#     addTooltip(ns(id), session = session,
#                options = list(title = tooltipList[[id]]))
#   }
# }
