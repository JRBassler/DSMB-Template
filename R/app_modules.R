# =============================================================================
# app_modules.R - the module system
#
# A module is one R file in modules/ that defines a list called `module`
# (see modules/_template.R). modules/module_list.csv says which modules the app
# shows, in what order and section, in which report views, and whether each
# is ticked for a full report in the Report tab. Turning a module off =
# enabled N.
#
# This file holds:
#   block_*()             the building blocks a module returns (tables, plots, ...)
#   load_modules()        reads the module list and the module files
#   module_gate_reason()  whether a module can run for a context, and if not why
#   run_module()          runs a module safely (errors become messages)
#   module_frame_ui/server()  one tab on screen
# =============================================================================

### Report blocks: what a module puts on screen and in the Word report ####
# A module's report() returns a list of blocks. The app draws them on screen and
# writes the same blocks to Word, so the two can never disagree.
# `heading`: the Word heading level of the title (3 by default, under the
# section's level-2 heading). `landscape = TRUE` puts the table on landscape
# pages in the Word report (for wide listings).
# block_table(): a table. `listing = TRUE` for record-level listings (search
# and paging on screen); `page_length` is the number of rows per page there.
# `split_cols`: in Word, a table with more columns than this (after the
# first) is split into several tables, each repeating the first column. On
# screen the table stays whole and scrolls sideways.
block_table <- function(df, title = NULL, note = NULL, listing = FALSE, page_length = 10, heading = 3, landscape = FALSE,
                        split_cols = NULL) {
  list(type = "table", data = df, title = title, note = note, listing = listing, page_length = page_length,
       heading = heading, landscape = landscape, split_cols = split_cols)
}
# block_plot(): a ggplot (or a stacked plot from stack_plots()), drawn at
# width x height inches in the Word report.
block_plot <- function(plot, title = NULL, note = NULL, width = REPORT_FIG_WIDTH, height = REPORT_FIG_HEIGHT) {
  list(type = "plot", plot = plot, title = title, note = note, width = width, height = height)
}
# block_text(): Markdown text. `screen_only = TRUE` shows it in the app only
# (for instructions or reminders that do not belong in the report).
block_text <- function(text, title = NULL, screen_only = FALSE)
  list(type = "text", text = paste(text, collapse = "\n\n"), title = title, screen_only = screen_only)
# A row of headline figures. `items`: list of list(value, label, sub), e.g.
#   list(list(value = "1,000", label = "Randomized", sub = "100% of target")).
# On screen: a row of tiles. In Word: a small table.
block_kpis <- function(items, title = NULL, note = NULL) list(type = "kpis", items = items, title = title, note = note)
# A large centred title (report cover). `lines` are smaller lines under it.
block_title <- function(text, lines = NULL) list(type = "title", text = text, lines = lines)
# Starts a new page in the Word report; nothing on screen.
block_pagebreak <- function() list(type = "pagebreak")

### Messages ####
# Shown instead of a tab's content when it cannot be shown. The kinds let users
# tell "nothing to show yet" (info) from "something to fix" (fix, error), a
# module still to be written (planned), and one that belongs to the other
# report (view). `head` replaces the kind's usual bold heading.
msg_box <- function(kind = c("info", "fix", "error", "planned", "view"), text, detail = NULL, head = NULL) {
  kind <- match.arg(kind)
  if (is.null(head)) head <- switch(kind,
    info    = "Not enough data yet",
    fix     = "Something needs to be fixed",
    error   = "This module could not be shown",
    planned = "Not built yet",
    view    = "Not part of this report")
  div(class = paste("dsmb-msg", paste0("dsmb-msg-", kind)),
      strong(head), p(text), if (!is.null(detail)) p(class = "dsmb-msg-detail", detail))
}

### Loading modules ####
# read_module_list(): modules/module_list.csv as text, with empty cells as "".
read_module_list <- function(root = ".") {
  m <- utils::read.csv(file.path(root, "modules/module_list.csv"), colClasses = "character", na.strings = NULL)
  m[is.na(m)] <- ""
  m
}

# load_one_module(): source one module file into its own environment (so its
# helper objects do not collide with other modules) and return its `module`
# list. Stops with a readable message if the file does not follow the template.
load_one_module <- function(path) {
  env <- new.env(parent = globalenv())
  sys.source(path, envir = env)
  if (!exists("module", envir = env, inherits = FALSE)) stop("The file does not define `module`. See modules/_template.R.")
  mod <- get("module", envir = env)
  for (f in c("compute", "report")) if (!is.function(mod[[f]])) stop("`module$", f, "` must be a function. See modules/_template.R.")
  mod
}

# load_modules(): read the module list and every enabled module file. Returns a
# named list of entries: list(row, id, title, section, mod, state, why), where
# state is "ok", "planned" (file not written yet), "broken" (could not be
# loaded), or "skipped" (needs a data file the study does not list). Never
# stops the app: a module that fails to load is shown with a message instead.
load_modules <- function(study, root = ".") {
  ml <- read_module_list(root)
  out <- list()
  for (i in seq_len(nrow(ml))) {
    r <- ml[i, ]
    if (toupper(r$enabled) != "Y") next
    path <- file.path(root, "modules", r$file)
    entry <- list(row = r, id = r$id, title = r$title, section = r$section, mod = NULL, state = "ok", why = NULL)
    if (!file.exists(path)) {
      entry$state <- "planned"
      entry$why <- paste0("modules/", r$file, " has not been written yet.")
      if (!SHOW_PLANNED_MODULES) next
    } else {
      mod <- tryCatch(load_one_module(path), error = function(e) e)
      if (inherits(mod, "error")) {
        entry$state <- "broken"; entry$why <- paste0("modules/", r$file, " could not be loaded: ", conditionMessage(mod))
      } else {
        entry$mod <- mod
        need <- setdiff(mod$needs$datasets, names(study$cfg$files))
        if (length(need)) {
          entry$state <- "skipped"
          entry$why <- paste0("Needs the ", paste(dataset_name(study, need), collapse = " and "),
                              if (length(need) > 1) " data sets, which are" else " data set, which is",
                              " not listed under files: in study_config.yml.")
        }
      }
    }
    out[[r$id]] <- entry
  }
  out
}

# Modules switched off in the list or skipped for missing data, for the Info tab.
modules_not_shown <- function(mods, root = ".") {
  ml <- read_module_list(root)
  off <- ml[toupper(ml$enabled) != "Y", c("order", "title")]
  off$reason <- rep("Switched off in modules/module_list.csv", nrow(off))
  sk <- Filter(function(e) e$state == "skipped", mods)
  if (length(sk)) off <- rbind(off, data.frame(order = vapply(sk, function(e) e$row$order, ""), title = names(sk),
                                               reason = vapply(sk, `[[`, "", "why")))
  off
}

### Can this module run on this context? ####
# module_gate_reason(): why a module cannot run for this context, as
# list(kind, text, detail), or NULL if it can. Checked in order: load state,
# report view, required datasets and columns (module$needs), then the
# module's own check() function.
module_gate_reason <- function(entry, cx) {
  g <- function(kind, text, detail = NULL, head = NULL) list(kind = kind, text = text, detail = detail, head = head)   # one reason
  if (entry$state == "planned") return(g("planned", entry$why))
  if (entry$state == "broken")  return(g("error", entry$why))
  if (entry$state == "skipped") return(g("fix", entry$why))
  r <- entry$row
  if (!cx$closed && toupper(r$open) != "Y")   return(g("view", "This module is part of the closed report only.", head = "Closed report only"))
  if (cx$closed && toupper(r$closed) != "Y")  return(g("view", "This module is unchanged from the open report, so it is part of the open report only.",
                                                       head = "See Open Report"))
  mod <- entry$mod
  for (ds in mod$needs$datasets) {
    x <- cx$data[[ds]]
    if (is.null(x)) return(g("info", paste0("This data version has no ", dataset_name(cx$study, ds), " data set yet.")))
    if (!nrow(x))   return(g("info", paste0("This data version has no records in the ", dataset_name(cx$study, ds), " data set yet.")))
  }
  for (ds in names(mod$needs$columns)) {
    miss <- setdiff(mod$needs$columns[[ds]], names(cx$data[[ds]]))
    if (length(miss)) return(g("fix", paste0("Needs column(s) ", paste(miss, collapse = ", "), " in the ", dataset_name(cx$study, ds), " data set."),
      "Map your column in config/variable_map.csv, or add it to the data (see docs/USING_YOUR_OWN_DATA.md)."))
  }
  if (is.function(mod$check)) {
    ok <- tryCatch(mod$check(cx), error = function(e) conditionMessage(e))
    if (!isTRUE(ok)) return(g(if (is.list(ok) && !is.null(ok$kind)) ok$kind else "info", if (is.list(ok)) ok$text else as.character(ok)))
  }
  NULL
}
# module_gate(): the same, as a message box for the screen (NULL if it can run).
module_gate <- function(entry, cx) {
  r <- module_gate_reason(entry, cx)
  if (is.null(r)) NULL else msg_box(r$kind, r$text, r$detail, r$head)
}

# run_module(): run a module on a context. Returns list(ok = TRUE, result,
# blocks) or list(ok = FALSE, gate = message box). The module's display
# options are put in cx$opts first. Errors become readable messages, so one
# broken module never stops the others.
run_module <- function(entry, cx) {
  if (!is.null(entry$mod$options)) cx$opts <- module_opts(entry, cx)   # this tab's display options (R/app_options.R)
  gate <- module_gate(entry, cx)
  if (!is.null(gate)) return(list(ok = FALSE, gate = gate))
  res <- tryCatch({
    result <- entry$mod$compute(cx)
    list(ok = TRUE, result = result, blocks = entry$mod$report(cx, result))
  }, error = function(e) list(ok = FALSE, gate = msg_box("error",
        paste0("An error occurred while preparing this module: ", conditionMessage(e)),
        "Other modules are not affected. If the data check tab shows problems, fix those first.")))
  res
}

### On screen ####
# module_frame_ui(): one tab: section name, title, description, and the body
# (filled by module_frame_server()).
module_frame_ui <- function(entry) {
  ns <- NS(entry$id)
  desc <- if (!is.null(entry$mod$description)) entry$mod$description else ""
  crumb <- if (!identical(entry$section, entry$title)) div(class = "dsmb-crumb", entry$section)
  div(class = "dsmb-module",
      div(class = "dsmb-module-head",
          div(crumb, h2(class = "dsmb-module-title", entry$title), if (nzchar(desc)) p(class = "dsmb-desc", desc))),
      uiOutput(ns("body")))
}

# render_blocks_ui(): draw a module's blocks on screen. Tables and figures get
# a card; plots and listings are filled in by render_blocks_server(). A module
# can supply its own ui/server for interactive parts; it still returns blocks
# for the report.
render_blocks_ui <- function(blocks, ns) {
  tagList(lapply(seq_along(blocks), function(i) {
    b <- blocks[[i]]
    if (b$type == "pagebreak") return(NULL)
    body <- switch(b$type,
      # Summary tables are plain HTML; listings get DT's search and paging.
      table = if (isTRUE(b$listing)) DT::DTOutput(ns(paste0("b", i)), height = "auto", fill = FALSE) else html_table(b$data),
      kpis  = div(class = "dsmb-kpis", lapply(b$items, function(k)
                div(class = "dsmb-kpi", div(class = "dsmb-kpi-value", k$value), div(class = "dsmb-kpi-label", k$label),
                    if (!is.null(k$sub)) div(class = "dsmb-kpi-sub", k$sub)))),
      plot  = plotOutput(ns(paste0("b", i)), height = paste0(round(b$height * 90), "px")),
      # Links open in a new browser tab, so following one never leaves the app
      text  = HTML(gsub("<a href=", "<a target=\"_blank\" rel=\"noopener\" href=",
                        markdown::markdownToHTML(text = b$text, fragment.only = TRUE), fixed = TRUE)),
      title = div(class = "dsmb-title", h2(b$text), lapply(b$lines, function(l) p(l))))
    if (b$type == "title") return(body)
    if (b$type == "kpis") return(div(class = "dsmb-kpi-wrap", if (!is.null(b$title)) h3(class = "dsmb-block-title", b$title), body,
                                     if (!is.null(b$note)) p(class = "dsmb-note", b$note)))
    div(class = paste("dsmb-block", paste0("dsmb-block-", b$type), if (isTRUE(b$screen_only)) "dsmb-screen-only"),
        if (!is.null(b$title)) h3(class = "dsmb-block-title", b$title),
        div(class = "dsmb-block-body", body),
        if (!is.null(b$note)) p(class = "dsmb-note", b$note),
        if (isTRUE(b$screen_only)) p(class = "dsmb-screen-tag", icon("eye"), "Shown here only; not in the downloaded report."))
  }))
}

# A summary table as plain HTML. Columns that hold only numbers (counts,
# percentages, changes) are right-aligned so digits line up.
html_table <- function(df) {
  if (!nrow(df)) return(p(class = "dsmb-empty", "No records."))
  is_num <- vapply(df, function(x) { x <- trimws(as.character(x)); x <- x[!is.na(x) & nzchar(x)]
    length(x) > 0 && all(grepl("^[-+<>]?[0-9][0-9,.]*( ?\\(.*\\))?( ?\\[[0-9,]+\\])?$", x)) }, TRUE)
  is_num[1] <- FALSE
  # Columns without spaces (IDs, dates, codes) never wrap.
  no_space <- vapply(df, function(x) !any(grepl(" ", trimws(as.character(x)))), TRUE)
  cls <- ifelse(is_num, "num", ifelse(no_space, "nowrap", ""))
  tags$div(class = "dsmb-table-wrap", tags$table(class = "dsmb-table",
    tags$thead(tags$tr(lapply(seq_along(df), function(j) tags$th(class = cls[j], names(df)[j])))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(seq_along(df), function(j) {
      v <- df[[j]][i]; v <- if (is.na(v)) "" else format(v)
      if (j == 1 && grepl("^ {2,}", v)) tags$td(class = "indent", trimws(v)) else tags$td(class = cls[j], v)
    }))))))
}

# render_blocks_server(): the parts of a tab that need a server: listings
# (searchable DT tables) and plots. Output ids are "b1", "b2", ... by block.
render_blocks_server <- function(blocks, output) {
  for (i in seq_along(blocks)) local({
    b <- blocks[[i]]; id <- paste0("b", i)
    # Listings get DT's search box; per-column filters are avoided because their
    # numeric sliders need a JavaScript library some DT installations lack.
    # Long free-text columns (e.g. descriptions) wrap in a wide column; the
    # rest stay on one line, so rows stay short.
    long <- which(vapply(b$data, function(x) mean(nchar(as.character(x)), na.rm = TRUE) > 30, TRUE)) - 1
    if (b$type == "table" && isTRUE(b$listing)) output[[id]] <- DT::renderDT(DT::datatable(b$data, rownames = FALSE,
      filter = "none", fillContainer = FALSE, class = "compact hover dsmb-listing",
      options = list(pageLength = b$page_length, dom = if (isTRUE(b$listing)) "lftip" else "t",
                     paging = isTRUE(b$listing), scrollX = TRUE, ordering = isTRUE(b$listing),
                     columnDefs = if (length(long)) list(list(className = "dt-wrap", targets = as.list(long))) else list())))
    if (b$type == "plot") output[[id]] <- renderPlot(b$plot, res = 96)
  })
}

# module_frame_server(): the server for one tab. `cx` is a reactive context
# (with this tab's display options). Returns the tab's run() reactive, so the
# Report tab can list its tables and figures without running it twice.
module_frame_server <- function(entry, cx) {
  force(entry); force(cx)   # evaluate now: callers pass these from inside a loop
  moduleServer(entry$id, function(input, output, session) {
    ns <- session$ns
    run <- reactive({ req(cx()); run_module(entry, cx()) })
    output$body <- renderUI({
      r <- run()
      if (!r$ok) return(r$gate)
      if (is.function(entry$mod$ui)) entry$mod$ui(ns("custom")) else render_blocks_ui(r$blocks, ns)
    })
    if (!is.null(entry$mod) && is.function(entry$mod$server)) {
      # Custom modules get the context and their computed result as reactives.
      entry$mod$server("custom", cx, reactive({ r <- run(); req(r$ok); r$result }))
    } else {
      observe({ r <- run(); if (r$ok) render_blocks_server(r$blocks, output) })
    }
    run
  })
}
