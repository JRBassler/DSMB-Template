# =============================================================================
# app_options.R - the Display options panel (right side of the app)
#
# A module can offer display choices by giving its `module` list an `options`
# entry (see modules/_template.R). The panel then appears on that tab only;
# the left sidebar keeps report-wide choices. Each set of options keeps its
# own values: several tabs can share one set (the three outcome tabs share
# "outcomes"); otherwise a set belongs to one tab. Every option has a default
# (usually from R/settings.R); reports built in the Report tab use the values
# on screen, and session_info.txt records them.
#
# Inside the module, the values are in cx$opts (e.g. cx$opts$by_site).
#
# Building blocks for `options$groups[[i]]$items`:
#   opt_check(id, label, default)                  a checkbox (TRUE/FALSE)
#   opt_choice(id, label, choices, default)        one of several; style
#     "segmented" (2-3 short choices side by side) or "radio" (a list)
#   opt_select(id, label, choices, default)        a drop-down; `choices` can be
#     a function(cx) returning a named vector (filled in once data are loaded)
#   opt_number(id, label, default, min, max, step) a number; `follow` resets it
#     when another option changes, e.g. a cutoff that depends on the method
#   opt_fixed(text)                                a line with a tick (always on)
#   opt_note(text)                                 a short note
# Any item can set `sub` (a small line under it) and `closed_only = TRUE`
# (shown only when this data version has closed views).
#
# =============================================================================

### Building blocks (used in module files) ####
# Each returns a plain list describing one control; options_panel_ui() draws it.
opt_check  <- function(id, label, default = FALSE, sub = NULL, closed_only = FALSE)
  list(type = "check", id = id, label = label, default = isTRUE(default), 
       sub = sub, closed_only = closed_only)

opt_choice <- function(id, label, choices, default = choices[[1]], style = c("radio", "segmented"), 
                       sub = NULL, closed_only = FALSE)
  list(type = "choice", id = id, label = label, choices = choices, default = default, 
       style = match.arg(style), 
       sub = sub, closed_only = closed_only)

opt_select <- function(id, label, choices, default, sub = NULL, closed_only = FALSE)
  list(type = "select", id = id, label = label, choices = choices, default = default, 
       sub = sub, closed_only = closed_only)

opt_number <- function(id, label, default, min = NA, max = NA, step = NA, follow = NULL, 
                       sub = NULL, closed_only = FALSE)
  list(type = "number", id = id, label = label, default = default, min = min, max = max, step = step,
       follow = follow, sub = sub, closed_only = closed_only)

opt_fixed  <- function(text) list(type = "fixed", text = text)
opt_note   <- function(text) list(type = "note", text = text)

### Option sets ####
# option_set(): the option set a module uses: options$set if given, otherwise
# the module's own id (NULL if it offers no options).
option_set <- function(entry) {
  o <- entry$mod$options
  if (is.null(o)) return(NULL)
  if (!is.null(o$set)) o$set else entry$id
  }

# option_items(): every item of a set that holds a value (not fixed lines or notes).
option_items <- function(spec) {
  it <- unlist(lapply(spec$groups, `[[`, "items"), recursive = FALSE)
  Filter(function(i) !is.null(i$id), it)
  }

# option_defaults(): a named list of each item's default value.
option_defaults <- function(spec) {
  it <- option_items(spec)
  stats::setNames(lapply(it, `[[`, "default"), vapply(it, `[[`, "", "id"))
  }

# option_input_id(): the Shiny input id of an item, e.g. "opt_baseline_by_site".
option_input_id <- function(set, id) paste0("opt_", set, "_", id)

# collect_option_sets(): all option sets offered by the loaded modules, each as
# list(spec, tabs = the module ids that use it, notes = per-tab notes from
# module$options_note).
collect_option_sets <- function(mods) {
  sets <- list()
  for (e in mods) {
    s <- option_set(e); if (is.null(s)) next
    if (is.null(sets[[s]])) sets[[s]] <- list(spec = e$mod$options, tabs = character(0), notes = list())
    sets[[s]]$tabs <- c(sets[[s]]$tabs, e$id)
    if (!is.null(e$mod$options_note)) sets[[s]]$notes[[e$id]] <- e$mod$options_note
    }
  sets
  }

# module_opts(): the values a module sees: its set's defaults, overridden by
# the values in cx$options[[set]] (the panel's current values).
module_opts <- function(entry, cx) {
  s <- option_set(entry); if (is.null(s)) return(cx$opts)
  utils::modifyList(option_defaults(entry$mod$options), as.list(cx$options[[s]]))
  }

# opts_or_defaults(): inside a module, its option values, with defaults for any not given (so
# compute() also works when called directly, outside run_module()).
opts_or_defaults <- function(spec, opts) utils::modifyList(option_defaults(spec), as.list(opts))

# options_text(): one line per option set, for session_info.txt.
options_text <- function(mods, cx) {
  sets <- collect_option_sets(mods)
  vapply(names(sets), function(s) {
    v <- utils::modifyList(option_defaults(sets[[s]]$spec), as.list(cx$options[[s]]))
    paste0("  ", if (!is.null(sets[[s]]$spec$title)) sets[[s]]$spec$title else s, ": ",
           paste(names(v), vapply(v, function(x) paste(format(x), collapse = ","), ""), sep = " = ", collapse = "; "))
    }, "")
  }

### The panel (UI) ####
# js_in(): a JavaScript condition that is true while one of these tabs is open
# (for conditionalPanel()).
js_in <- function(ids) paste0("[", paste0("'", ids, "'", collapse = ","), "].indexOf(input.nav) > -1")

# option_item_ui(): the control for one item. Items marked closed_only are left
# out when the data version has no closed views.
option_item_ui <- function(set, it, has_closed) {
  if (isTRUE(it$closed_only) && !has_closed) return(NULL)
  sub <- if (!is.null(it$sub)) div(class = "dsmb-opts-sub", it$sub)
  iid <- if (!is.null(it$id)) option_input_id(set, it$id)
  switch(it$type,
    fixed  = div(class = "dsmb-opts-fixed", icon("check"), it$text),
    note   = div(class = "dsmb-opts-sub dsmb-opts-flag", icon("circle-info"), it$text),
    check  = tagList(checkboxInput(iid, it$label, value = it$default), sub),
    choice = div(class = if (it$style == "segmented") "dsmb-seg" else "dsmb-opts-radio",
                 radioButtons(iid, span(class = "dsmb-opts-label", it$label), choices = it$choices, selected = it$default,
                              inline = it$style == "segmented"), sub),
    select = tagList(selectInput(iid, span(class = "dsmb-opts-label", it$label),
                                 choices = if (is.function(it$choices)) stats::setNames(it$default, "Loading...") else it$choices,
                                 selected = it$default, selectize = FALSE), sub),
    number = tagList(numericInput(iid, span(class = "dsmb-opts-label", it$label), value = it$default,
                                  min = it$min, max = it$max, step = it$step), sub))
  }

# options_panel_ui(): the whole panel. One <aside>, fixed to the right edge,
# holding every set; each set's title and controls show only while one of its
# tabs is open. The panel itself is hidden on tabs without options.
options_panel_ui <- function(sets, has_closed) {
  if (!length(sets)) return(NULL)
  all_tabs <- unlist(lapply(sets, `[[`, "tabs"))
  titles <- lapply(names(sets), function(s) conditionalPanel(js_in(sets[[s]]$tabs), inline = TRUE,
    span(class = "dsmb-opts-title", if (!is.null(sets[[s]]$spec$title)) sets[[s]]$spec$title else "Display options")))
  bodies <- lapply(names(sets), function(s) {
    sp <- sets[[s]]$spec
    conditionalPanel(js_in(sets[[s]]$tabs),
      if (!is.null(sp$lead)) div(class = "dsmb-opts-lead", sp$lead),
      lapply(sp$groups, function(g) div(class = "dsmb-opts-group",
        if (!is.null(g$label)) div(class = "dsmb-opts-label", g$label),
        lapply(g$items, function(it) option_item_ui(s, it, has_closed)),
        # notes for one tab of a shared set (e.g. "no p-values on this tab")
        if (!is.null(g$tab_notes)) lapply(names(sets[[s]]$notes), function(tab)
          conditionalPanel(js_in(tab), div(class = "dsmb-opts-sub dsmb-opts-flag", icon("circle-info"), sets[[s]]$notes[[tab]]))))))
    })
  
  conditionalPanel(condition = js_in(all_tabs), class = "dsmb-opts-wrap",
                   tags$aside(id = "dsmb-opts", class = "dsmb-opts is-open", `aria-label` = "Display options for this tab",
                              tags$button(type = "button", 
                                          class = "dsmb-opts-toggle", 
                                          `aria-expanded` = "true",
                                          `aria-controls` = "dsmb-opts-body",
                                          title = "Show or hide the display options for this tab",
                                          icon("sliders"), 
                                          span(class = "dsmb-opts-titles", titles), 
                                          span(class = "dsmb-opts-chev", icon("chevron-right"))),
                              div(id = "dsmb-opts-body", class = "dsmb-opts-body", bodies)))
  }

# options_panel_js: browser script for the panel: keeps it just below the top
# bar, opens and closes it, and starts it closed on narrow screens.
options_panel_js <- HTML("
(function () {
  // Keep the panel just below the top bar, and let it collapse to a narrow tab.
  function place() { var l = document.querySelector('.bslib-sidebar-layout');
    if (l) document.documentElement.style.setProperty('--dsmb-top', l.getBoundingClientRect().top + 'px'); }
  function setOpen(a, open) { a.classList.toggle('is-open', open);
    a.querySelector('.dsmb-opts-toggle').setAttribute('aria-expanded', open ? 'true' : 'false'); }
  document.addEventListener('DOMContentLoaded', function () {
    place(); var a = document.getElementById('dsmb-opts'); if (!a) return;
    if (window.innerWidth < 992) setOpen(a, false);
    a.querySelector('.dsmb-opts-toggle').addEventListener('click', function () { setOpen(a, !a.classList.contains('is-open')); });
  });
  window.addEventListener('resize', place);
  $(document).on('shiny:connected', place);
})();")

### Server side ####
# One reactive per option set, holding its current values (debounced, so typing
# a number does not redraw the tab at every keystroke). Fills in drop-downs
# whose choices come from the data, and resets numbers that follow another option.
options_server <- function(sets, input, session, base_cx) {
  out <- list()
  for (s in names(sets)) local({
    s <- s; items <- option_items(sets[[s]]$spec)
    for (it in items) local({
      it <- it; iid <- option_input_id(s, it$id)
      if (identical(it$type, "select") && is.function(it$choices)) observeEvent(base_cx(), {
        ch <- it$choices(base_cx()); sel <- if (!is.null(input[[iid]]) && input[[iid]] %in% ch) input[[iid]] else it$default
        updateSelectInput(session, iid, choices = ch, selected = sel)
      }, once = TRUE)
      if (identical(it$type, "number") && !is.null(it$follow)) {
        fid <- option_input_id(s, it$follow$option)
        observeEvent(input[[fid]], {
          v <- it$follow$values[[input[[fid]]]]; if (!is.null(v)) updateNumericInput(session, iid, value = v)
        }, ignoreInit = TRUE)
      }
    })
    vals <- reactive({
      v <- lapply(items, function(it) { x <- input[[option_input_id(s, it$id)]]
        if (is.null(x) || (is.numeric(x) && is.na(x))) it$default else x })
      stats::setNames(v, vapply(items, `[[`, "", "id"))
    })
    out[[s]] <<- debounce(vals, 300)
  })
  out
}

# options_summary(): a short, readable summary of a set's values: "By site: off; Show p-values: on".
options_summary <- function(spec, values) {
  it <- option_items(spec)
  parts <- vapply(it, function(i) {
    v <- values[[i$id]]; if (is.null(v)) v <- i$default
    val <- switch(i$type,
      check  = if (isTRUE(v)) "on" else "off",
      choice = { n <- names(i$choices)[match(v, i$choices)]; if (length(n) && !is.na(n)) n else as.character(v) },
      select = if (identical(v, "all")) "all" else as.character(v),
      as.character(v))
    paste0(i$label, ": ", val)
  }, "")
  paste(parts, collapse = "; ")
}

# restore_options(): set the panel's inputs from saved values (a report
# selection loaded in the Report tab).
restore_options <- function(session, sets, values) {
  for (s in intersect(names(sets), names(values))) for (i in option_items(sets[[s]]$spec)) {
    v <- values[[s]][[i$id]]; if (is.null(v)) next
    iid <- option_input_id(s, i$id)
    switch(i$type,
      check  = updateCheckboxInput(session, iid, value = isTRUE(v)),
      choice = updateRadioButtons(session, iid, selected = v),
      select = updateSelectInput(session, iid, selected = v),
      number = updateNumericInput(session, iid, value = as.numeric(v)))
  }
}
