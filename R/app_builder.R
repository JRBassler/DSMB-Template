# =============================================================================
# app_builder.R - the Report tab: choose what goes into a downloaded report.
#
# Two kinds of report, for the report view chosen in the sidebar:
#   Full report       starts with every tab marked in_report = Y in
#                     modules/module_list.csv ticked; any tab can be unticked,
#                     and others added.
#   Report Draft      starts with nothing ticked. For each tab ticked, the
#                     reviewer can untick individual tables and figures and
#                     write a comment on the tab and on each item. The Word
#                     file is marked DRAFT FOR INTERNAL REVIEW, opens with a
#                     review summary, and shows each comment in a shaded box
#                     with its tab or item.
# Tabs that cannot run in the current view (for example, open-report-only
# tabs in a closed view) are listed but cannot be ticked. Each tab uses the
# display options set in its Display options panel.
# Every download includes the selection (and comments) as a .json file that
# can be loaded back here, for the next round of review.
#
# Main pieces:
#   report_tab_ui()       the page: mode, reviewer, tab list, download bar
#   report_progress_js    the progress bar, clock and time remaining
#   report_tab_server()   remembers the selection, lists each tab's items,
#                         builds the plan, and runs the download
# The Word file itself is written by R/app_report.R.
# =============================================================================

# report_tab_ui(): the Report tab's page. Most of it is static; the list of
# tabs (rb_list), the summary line (rb_summary) and messages are drawn by the
# server.
report_tab_ui <- function() {
  div(class = "dsmb-module dsmb-builder",
    div(class = "dsmb-module-head",
        div(div(class = "dsmb-crumb", "Report"), h2(class = "dsmb-module-title", "Build a report"),
            p(class = "dsmb-desc", "Choose what goes into the Word report for the report view selected on the left."))),
    # Full report or Report Draft
    div(class = "dsmb-rb-modes",
        radioButtons("rb_mode", NULL, inline = TRUE,
          choiceNames = list(
            span(class = "dsmb-rb-mode", icon("file-lines"), span(strong("Full report"),
                 span(class = "dsmb-rb-mode-desc", "Starts with the sections that belong in the report"))),
            span(class = "dsmb-rb-mode", icon("magnifying-glass"), span(strong("Report Draft"),
                 span(class = "dsmb-rb-mode-desc", "Starts empty: pick what the team should check, and say why")))),
          choiceValues = c("full", "draft"), selected = "full")),
    # Reviewer and date: Report Drafts only. The date is a text box
    # (YYYY-MM-DD) and is checked when the report is built.
    conditionalPanel("input.rb_mode == 'draft'",
      div(class = "dsmb-block dsmb-rb-review",
          div(class = "dsmb-rb-review-grid",
              textInput("rb_reviewer", "Reviewer", placeholder = "Name or initials"),
              textInput("rb_date", "Review date", value = format(Sys.Date()), placeholder = "YYYY-MM-DD")),
          p(class = "dsmb-note", "The Word file is marked DRAFT FOR INTERNAL REVIEW - NOT FOR DISTRIBUTION on every page, and its name starts with DRAFT_."))),
    # Quick selections, and loading a selection saved with an earlier report
    div(class = "dsmb-rb-tools",
        span(class = "dsmb-rb-tools-label", "Select:"),
        actionLink("rb_default", "Full-report sections"), actionLink("rb_all", "Everything available"), actionLink("rb_none", "Nothing"),
        div(class = "dsmb-rb-load", fileInput("rb_load", NULL, accept = ".json", buttonLabel = "Load a saved selection...",
                                              placeholder = ".json file"))),
    uiOutput("rb_load_msg"),
    uiOutput("rb_list"),
    # Bottom bar: what will be built, and the download button
    div(class = "dsmb-rb-bar",
        div(class = "dsmb-rb-bar-row",
            uiOutput("rb_summary", inline = TRUE),
            downloadButton("rb_download", "Download report", class = "btn-primary dsmb-dl")),
        # Progress while a report is built: filled by the server's messages,
        # with the clock kept by the browser so it moves even during long steps.
        div(id = "rb-progress", class = "dsmb-rb-progress", role = "status", `aria-live` = "polite", hidden = NA,
            div(class = "dsmb-rb-progress-top",
                span(id = "rb-progress-text", "Starting..."),
                span(class = "dsmb-rb-progress-time", span(id = "rb-progress-pct", "0%"), span(id = "rb-progress-clock"))),
            div(class = "dsmb-rb-track", div(id = "rb-progress-fill", class = "dsmb-rb-fill")))),
    tags$script(HTML(report_progress_js)))
}

# report_progress_js: browser side of the progress bar. The server sends
# "rb-progress" messages (fraction done, text, state: busy, done or error);
# the browser keeps the clock, estimates the time left from the fraction done
# (once past 12%), and disables the download button until the build ends.
report_progress_js <- "
(function () {
  // t0: start time; frac: fraction done (never goes backwards)
  var t0 = null, frac = 0, timer = null, busy = false;
  function el(id) { return document.getElementById(id); }
  function clock(s) { s = Math.max(0, Math.round(s)); var m = Math.floor(s / 60); return m + ':' + ('0' + (s % 60)).slice(-2); }
  function tick() {
    if (t0 === null) return;
    var e = (Date.now() - t0) / 1000, txt = clock(e) + ' elapsed';
    if (busy && frac >= 0.12 && frac < 1) txt += ', about ' + clock(e * (1 - frac) / frac) + ' left';
    el('rb-progress-clock').textContent = txt;
  }
  function show(f, text, state) {
    var box = el('rb-progress'); if (!box) return;
    box.hidden = false; box.className = 'dsmb-rb-progress' + (state ? ' is-' + state : '');
    if (f !== null) { frac = Math.max(frac, Math.min(1, f)); el('rb-progress-fill').style.width = (100 * frac).toFixed(0) + '%';
                      el('rb-progress-pct').textContent = (100 * frac).toFixed(0) + '%'; }
    if (text) el('rb-progress-text').textContent = text;
    tick();
  }
  // lock(): dim the download button while a report is being built. It uses
  // its own class, not Bootstrap's 'disabled': Shiny ignores clicks on a
  // download button marked 'disabled', and this runs before Shiny sees the
  // click that starts the download.
  function lock(on) { var b = el('rb_download'); if (b) { b.classList.toggle('dsmb-busy', on); b.setAttribute('aria-disabled', on ? 'true' : 'false'); } }
  // A click on Download report starts the clock (ignored while busy)
  document.addEventListener('click', function (ev) {
    var b = ev.target.closest && ev.target.closest('#rb_download'); if (!b) return;
    if (busy) { ev.preventDefault(); ev.stopImmediatePropagation(); return; }
    busy = true; frac = 0; t0 = Date.now(); lock(true);
    show(0, 'Starting...', 'busy'); clearInterval(timer); timer = setInterval(tick, 500);
  }, true);
  $(document).on('shiny:connected', function () {
    Shiny.addCustomMessageHandler('rb-progress', function (m) {
      if (m.state === 'done') {
        busy = false; lock(false); clearInterval(timer); show(1, m.text, 'done');
        el('rb-progress-clock').textContent = 'took ' + clock((Date.now() - t0) / 1000);
      } else if (m.state === 'error') {
        busy = false; lock(false); clearInterval(timer); show(null, m.text, 'error');
      } else show(m.frac, m.text, 'busy');
    });
  });
})();"

# report_tab_server(): server logic of the Report tab.
#   mods, views     the modules and the report views available (app.R)
#   base_cx         the context for the chosen view; cx_full the same with
#                   every tab's display options (used to build the report)
#   runs            each tab's run() reactive, to list its tables and figures
#   opt_sets, opt_vals   display option sets and their current values
#   root            the app folder (for renv.lock)
report_tab_server <- function(input, output, session, mods, views, base_cx, cx_full, runs, opt_sets, opt_vals, root = ".") {
  ids <- names(mods)
  # The selection, kept apart from the inputs so it survives redraws:
  #   tabs   ticked or not, per tab (unset = the mode's default)
  #   com    comment per tab;  items / icom: items kept and their comments
  #   bump   a counter; increasing it redraws the list of tabs
  st <- reactiveValues(tabs = list(), com = list(), items = list(), icom = list(), bump = 0)
  ik <- reactiveValues()            # the item keys currently listed for each tab
  loading <- reactiveVal(FALSE)     # TRUE while a loaded file sets the mode
  mode <- reactive(if (identical(input$rb_mode, "draft")) "draft" else "full")
  # in_full(): is the tab part of the full report (in_report = Y)?
  in_full <- function(id) toupper(mods[[id]]$row$in_report) == "Y"
  # tick_of(): is the tab ticked? Unset tabs follow the mode: full report
  # tabs ticked in Full report, nothing ticked in a Report Draft.
  tick_of <- function(id, m) { v <- st$tabs[[id]]; if (is.null(v)) m == "full" && in_full(id) else isTRUE(v) }
  # bump(): redraw the list of tabs
  bump <- function() st$bump <- isolate(st$bump) + 1
  # set_ticks(): tick each tab where f(id) is TRUE, untick the rest
  set_ticks <- function(f) { for (id in ids) st$tabs[[id]] <- f(id); bump() }

  # Inputs -> remembered selection (so it survives a change of view or a redraw)
  observe({
    for (id in ids) {
      v <- input[[paste0("rb_tab_", id)]]; if (!is.null(v)) isolate(st$tabs[[id]] <- v)
      cm <- input[[paste0("rb_com_", id)]]; if (!is.null(cm)) isolate(st$com[[id]] <- cm)
      k <- ik[[id]]$keys; g <- ik[[id]]$gen
      for (j in seq_along(k)) {
        v <- input[[sprintf("rb_it_%s_%s_%d", id, g, j)]]
        if (!is.null(v)) isolate({ x <- st$items[[id]]; if (is.null(x)) x <- list(); x[[k[j]]] <- v; st$items[[id]] <- x })
        cm <- input[[sprintf("rb_ic_%s_%s_%d", id, g, j)]]
        if (!is.null(cm)) isolate({ x <- st$icom[[id]]; if (is.null(x)) x <- list(); x[[k[j]]] <- cm; st$icom[[id]] <- x })
      }
    }
  })

  # Switching between Full report and Report Draft starts that selection
  # afresh (comments already written are kept).
  observeEvent(input$rb_mode, {
    if (isTRUE(loading())) { loading(FALSE); return() }
    st$tabs <- list(); st$items <- list(); bump()
  }, ignoreInit = TRUE)
  # Quick selections
  observeEvent(input$rb_default, set_ticks(function(id) in_full(id)))
  observeEvent(input$rb_all, { c <- base_cx(); set_ticks(function(id) is.null(module_gate_reason(mods[[id]], c))) })
  observeEvent(input$rb_none, set_ticks(function(id) FALSE))

  ### The list of tabs, by section ####
  # Each tab: a tick box (or, if it cannot run in this view, the reason), its
  # display options, and in a Report Draft a comment box and the list of its
  # tables and figures.
  output$rb_list <- renderUI({
    st$bump; c <- base_cx(); m <- isolate(mode())
    secs <- unique(vapply(mods, `[[`, "", "section"))
    tagList(lapply(secs, function(sec) {
      es <- Filter(function(e) e$section == sec, mods)
      div(class = "dsmb-rb-section",
          h3(class = "dsmb-rb-sec-title", sec),
          lapply(es, function(e) {
            id <- e$id; why <- module_gate_reason(e, c)
            badge <- if (in_full(id)) span(class = "dsmb-rb-badge", "Full report")
            if (!is.null(why))
              return(div(class = "dsmb-rb-row is-off",
                         div(class = "dsmb-rb-off-name", icon("ban"), e$title, badge),
                         div(class = "dsmb-rb-why", why$text)))
            div(class = "dsmb-rb-row",
                checkboxInput(paste0("rb_tab_", id), span(class = "dsmb-rb-name", e$title, badge), value = isolate(tick_of(id, m))),
                if (!is.null(option_set(e))) uiOutput(paste0("rb_opt_", id)),
                conditionalPanel(sprintf("input.rb_mode == 'draft' && input.rb_tab_%s", id),
                  div(class = "dsmb-rb-detail",
                      textAreaInput(paste0("rb_com_", id), NULL, value = isolate(st$com[[id]]) %||0% "", rows = 2, width = "100%",
                                    placeholder = "What should the team check in this tab? (optional)"),
                      tags$details(class = "dsmb-rb-items", open = if (isTRUE(isolate(input[[paste0("rb_open_", id)]]))) NA,
                        ontoggle = sprintf("Shiny.setInputValue('rb_open_%s', this.open)", id),
                        tags$summary("Tables and figures: open to choose which to include and comment on each one."),
                        uiOutput(paste0("rb_items_", id))))))
          }))
    }))
  })

  # Per-tab outputs (local() keeps each tab's id)
  for (id in ids) local({
    id <- id; e <- mods[[id]]
    # The tab's display options, as they will be used
    if (!is.null(option_set(e))) output[[paste0("rb_opt_", id)]] <- renderUI({
      v <- opt_vals[[option_set(e)]]()
      div(class = "dsmb-rb-opts", icon("sliders"), paste("Display options:", options_summary(e$mod$options, v)))
    })
    # Its tables and figures: worked out only once the list is opened (so the
    # Report tab never runs every module). The input names carry a generation
    # number, so a redraw (after loading a file, say) never picks up old values.
    output[[paste0("rb_items_", id)]] <- renderUI({
      g <- st$bump
      req(isTRUE(input[[paste0("rb_open_", id)]]), isTRUE(input[[paste0("rb_tab_", id)]]), mode() == "draft")
      r <- runs[[id]]()
      if (!r$ok) return(p(class = "dsmb-empty", "Nothing to choose from in this view."))
      it <- report_items(r$blocks); ik[[id]] <- list(keys = it$key, gen = g)
      sel <- isolate(st$items[[id]]); ic <- isolate(st$icom[[id]])
      tagList(lapply(seq_len(nrow(it)), function(j) div(class = "dsmb-rb-item",
        checkboxInput(sprintf("rb_it_%s_%s_%d", id, g, j), span(it$label[j], if (!identical(it$kind[j], it$label[j])) span(class = "dsmb-rb-kind", it$kind[j])),
                      value = if (is.null(sel)) TRUE else isTRUE(sel[[it$key[j]]])),
        conditionalPanel(sprintf("input.rb_it_%s_%s_%d", id, g, j),
          textAreaInput(sprintf("rb_ic_%s_%s_%d", id, g, j), NULL, value = ic[[it$key[j]]] %||0% "", rows = 1, width = "100%",
                        placeholder = "Comment on this item (optional)")))))
    })
  })

  ### What will be built ####
  # plan(): the selection as build_report_docx() takes it: mode, tabs ticked
  # (and able to run in this view), and for Report Drafts the
  # reviewer, date, comments, and items kept (only when some were unticked).
  plan <- function() {
    m <- mode(); c <- base_cx()
    tabs <- Filter(function(id) is.null(module_gate_reason(mods[[id]], c)) && tick_of(id, m), ids)
    p <- list(mode = m, tabs = tabs, items = list(), comments = list(), item_comments = list(),
              reviewer = if (m == "draft") trimws(input$rb_reviewer %||0% "") else "",
              review_date = if (m == "draft") { d <- suppressWarnings(as.Date(trimws(input$rb_date %||0% ""), optional = TRUE))
                                                 if (length(d) && !is.na(d)) format(d) else "" } else "")
    if (m == "draft") for (id in tabs) {
      cm <- st$com[[id]]; if (!is.null(cm) && nzchar(trimws(cm))) p$comments[[id]] <- cm
      k <- ik[[id]]$keys; sel <- st$items[[id]]
      if (!is.null(sel)) {
        if (is.null(k)) p$items[[id]] <- names(sel)[vapply(sel, isTRUE, TRUE)]   # loaded from a file, list not opened
        else { keep <- k[vapply(k, function(x) isTRUE(sel[[x]]), TRUE)]
               if (length(keep) < length(k)) p$items[[id]] <- keep }
      }
      ic <- st$icom[[id]]
      if (length(ic)) { ic <- ic[vapply(ic, function(x) nzchar(trimws(x)), TRUE)]
        if (!is.null(p$items[[id]])) ic <- ic[names(ic) %in% p$items[[id]]]
        if (length(ic)) p$item_comments[[id]] <- ic }
    }
    p
  }

  # The line next to the download button: sections, view, report type
  output$rb_summary <- renderUI({
    st$bump; c <- base_cx(); m <- mode()
    for (id in ids) input[[paste0("rb_tab_", id)]]      # update as boxes are ticked
    p <- plan(); n <- length(p$tabs)
    span(class = "dsmb-rb-count",
         if (n) strong(n, if (n == 1) " section" else " sections") else strong(class = "dsmb-rb-warn", "Nothing selected"),
         paste0(" | ", c$view_label, " | ", if (m == "draft") "Report Draft" else "Full report"))
  })

  # The download. File name: DSMB_report_<version>_<view>.zip, with DRAFT_
  # in front and the date at the end for Report Drafts.
  output$rb_download <- downloadHandler(
    filename = function() {
      c <- base_cx()
      paste0(if (mode() == "draft") "DRAFT_" else "", "DSMB_report_", c$version$id, "_", c$view,
             if (mode() == "draft") paste0("_", format(Sys.Date(), "%Y%m%d")), ".zip")
    },
    content = function(file) {
      # say(): send progress to the browser (see report_progress_js)
      say <- function(f, txt, state = "busy") session$sendCustomMessage("rb-progress", list(frac = f, text = txt, state = state))
      say(0, "Starting...")
      res <- tryCatch(make_report_zip(file, cx_full(), mods, root = root, plan = plan(), progress = say), error = function(e) e)
      if (inherits(res, "error")) {
        say(NA, paste("The report could not be built:", conditionMessage(res)), "error"); stop(res)
      }
      say(1, "Report ready. Your browser is saving the .zip file (check your downloads).", "done")
    })

  ### Load a saved selection (and comments) ####
  # Reads a report_selection.json or draft_comments.json from an earlier
  # report, sets the mode, view, ticks, comments, reviewer and display
  # options from it, and says if it was made for another data version.
  output$rb_load_msg <- renderUI(NULL)
  observeEvent(input$rb_load, {
    pl <- tryCatch(read_report_plan(input$rb_load$datapath), error = function(e) e)
    if (inherits(pl, "error")) { output$rb_load_msg <- renderUI(div(class = "dsmb-msg dsmb-msg-fix", strong("Could not load that file."), p(conditionMessage(pl)))); return() }
    notes <- character(0)
    c <- base_cx()
    if (!identical(pl$data_version, c$version$id))
      notes <- c(notes, paste0("It was made for data version ", pl$data_version, "; the app is showing ", c$version$id, ". Check that the comments still apply."))
    if (!is.null(pl$view) && !identical(pl$view, c$view)) {
      if (pl$view %in% views) { updateRadioButtons(session, "view", selected = pl$view); notes <- c(notes, paste0("The report view was switched to ", REPORT_VIEWS[[pl$view]], ", as in the file.")) }
      else notes <- c(notes, paste0("It was made for the ", REPORT_VIEWS[[pl$view]], ", which this data version does not have."))
    }
    if (!identical(pl$mode, mode())) { loading(TRUE); updateRadioButtons(session, "rb_mode", selected = pl$mode) }
    st$tabs <- stats::setNames(as.list(ids %in% pl$tabs), ids)
    st$com <- pl$comments
    st$items <- lapply(pl$items, function(k) if (is.null(k)) NULL else stats::setNames(as.list(rep(TRUE, length(k))), k))
    st$icom <- pl$item_comments
    if (identical(pl$mode, "draft")) {
      updateTextInput(session, "rb_reviewer", value = pl$reviewer)
      if (nzchar(pl$review_date)) updateTextInput(session, "rb_date", value = pl$review_date)
    }
    if (!is.null(pl$display_options)) restore_options(session, opt_sets, pl$display_options)
    bump()
    output$rb_load_msg <- renderUI(div(class = "dsmb-msg dsmb-msg-info",
      strong(paste0("Loaded: ", length(pl$tabs), " section", if (length(pl$tabs) != 1) "s", if (identical(pl$mode, "draft")) " with comments", ".")),
      if (length(notes)) lapply(notes, function(x) p(x)), p(class = "dsmb-msg-detail", "Display options were also set as in the file.")))
  })
}
