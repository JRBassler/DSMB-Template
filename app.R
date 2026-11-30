# =============================================================================
# app.R - DSMB report app
#
# Start the app from this folder with:
#   shiny::runApp()
#
# What lives where:
#   config/                  everything specific to one trial (study settings,
#                            dictionaries, sites, study groups)
#   modules/module_list.csv  which tabs appear, in which order and report view
#   R/settings.R             report-wide settings (data version, small-cell
#                            rule, display defaults, page breaks)
#   R/                       the app engine; modules/ holds one file per tab
#
# This file builds the page (top bar, left sidebar, tabs, Report tab) and the
# server logic that ties them together. Each tab's content comes from its
# module file; see modules/_template.R.
# =============================================================================
library(shiny)
library(bslib)
library(ggplot2)   # modules draw their plots with ggplot2

# Load the app engine. The order matters: settings first, then the helpers
# that later files use. (R/_disable_autoload.R stops Shiny from loading the
# R/ folder by itself in alphabetical order.)
for (f in c("R/settings.R", "R/outliers.R", "tools/validate_data.R",
            "R/app_core.R", "R/app_modules.R", "R/app_functions.R", "R/app_options.R",
            "R/app_outcomes.R", "R/app_report.R", "R/app_builder.R")) source(f, local = FALSE)

# The trial (config/) and its tabs (modules/), read once when the app starts.
study <- load_study(".")
mods  <- load_modules(study, ".")

### Data version shown in the app ####
# REPORT_DATA_VERSION in R/settings.R names one of the data versions listed in
# config/study_config.yml; when it is empty, the latest version is used.
report_version <- if (nzchar(REPORT_DATA_VERSION)) REPORT_DATA_VERSION else tail(names(study$versions), 1)
if (!report_version %in% names(study$versions))
  stop("REPORT_DATA_VERSION in R/settings.R is \"", REPORT_DATA_VERSION, "\", which is not a data version id in config/study_config.yml. ",
       "Use one of: ", paste(names(study$versions), collapse = ", "), call. = FALSE)
rc <- study$versions[[report_version]]

# Report views this version supports: always "open"; "coded" and "unblinded"
# only when the randomization key is in the version's closed/ folder.
views <- available_views(study, report_version)

### Look and feel ####
# Colors: green (text and top bar), white/gray (background), and one accent that
# follows the report view: gold for the open report, red for closed views
# (the switch happens in www/app.css through the body class "dsmb-closed").
# Fonts are bundled in www/fonts (SIL Open Font License), so the app needs no
# internet connection.
theme <- bs_theme(
  version = 5, bg = "#F3F5F8", fg = "#1A5632", primary = "#FDB913", danger = "#8C2B36",   # %USER:OPTION% colours; keep in step with www/app.css
  base_font = "'Public Sans', system-ui, sans-serif", heading_font = "'Source Serif 4', Georgia, serif",
  font_scale = 0.95, "border-radius" = "6px", "navbar-padding-y" = "0.35rem")

# One line under each report view's name in the sidebar.
view_descriptions <- c(   # %USER:OPTION% wording under each report view in the sidebar
  open      = "Pooled across study groups. For the open session.",
  coded     = "By study group, labelled by code. DSMB only.",
  unblinded = "By study group, with group names. DSMB only.")

# nav_items(): the tabs of the top bar, one per module, grouped by the
# `section` column of modules/module_list.csv.
nav_items <- function() {
  sections <- unique(vapply(mods, `[[`, "", "section"))
  lapply(sections, function(sec) {
    es <- Filter(function(e) e$section == sec, mods)
    # A section with one module is a plain tab named after the section;
    # a section with several is a drop-down menu.
    if (length(es) == 1) return(nav_panel(title = sec, value = es[[1]]$id, module_frame_ui(es[[1]])))
    panels <- lapply(es, function(e) nav_panel(title = e$title, value = e$id, module_frame_ui(e)))
    do.call(nav_menu, c(list(title = sec), unname(panels)))
  })
}

### Display options panel (right side) ####
# Shown only on tabs whose module offers `options` (R/app_options.R), so the
# left sidebar keeps only report-wide choices. It can be collapsed to a narrow
# tab; each tab's choices also apply to its part of every download.
opt_sets <- collect_option_sets(mods)

### Page layout ####
#   top bar       brand, study id, one tab or menu per section, and the Report
#                 tab on the far right (after nav_spacer())
#   header        the view banner (open or closed) and the Display options panel
#   left sidebar  study, data version, report view, "Build a report" button,
#                 and the data check status
ui <- do.call(page_navbar, c(
  list(title = span(class = "dsmb-brand", span(class = "dsmb-brand-mark", icon("shield-halved")),
                    span(study$cfg$app$title), span(class = "dsmb-brand-study", study$cfg$study$id)),
       window_title = paste(study$cfg$app$title, "-", study$cfg$study$id),
       id = "nav", fillable = FALSE, bg = "#1A5632", inverse = TRUE, theme = theme,   # %USER:OPTION% top bar colour (bg)
       header = tagList(
         tags$head(tags$link(rel = "stylesheet", href = "app.css"),
                   # The server sends "dsmb-view" when the report view changes;
                   # the body class switches the accent colour (www/app.css).
                   tags$script(HTML("Shiny.addCustomMessageHandler('dsmb-view', function(m) {
                     document.body.classList.toggle('dsmb-closed', m.closed); });")),
                   tags$script(options_panel_js)),
         uiOutput("view_banner"),
         options_panel_ui(opt_sets, has_closed = length(views) > 1)),
       sidebar = sidebar(
         width = 300, open = "desktop", class = "dsmb-side",
         div(class = "dsmb-side-block",
             div(class = "dsmb-side-label", "Study"),
             div(class = "dsmb-side-study", study$cfg$study$title)),
         div(class = "dsmb-side-block",
             div(class = "dsmb-side-label", "Data version"),
             div(class = "dsmb-side-value", rc$label),
             div(class = "dsmb-side-sub", paste0("Data as of ", format(rc$data_as_of, "%d %B %Y")))),
         # Report view: open (pooled), closed with coded groups, or closed with
         # group names. Every tab and every download follows this choice.
         div(class = "dsmb-side-block",
             radioButtons("view", span(class = "dsmb-side-label", "Report view"),
                          choiceNames = lapply(views, function(v) span(class = "dsmb-view-choice",
                            span(class = "dsmb-view-name", REPORT_VIEWS[[v]]), span(class = "dsmb-view-desc", view_descriptions[[v]]))),
                          choiceValues = views),
             if (length(views) == 1) div(class = "dsmb-side-sub", "Closed views appear when the randomization key is in this data version's closed/ folder.")),
         div(class = "dsmb-side-block",
             actionButton("go_report", "Build a report", icon = icon("file-export"), class = "btn-primary w-100 dsmb-dl"),
             div(class = "dsmb-side-sub", "Choose the sections for a full report, or a troubleshooting copy with comments for the team.")),
         uiOutput("checks_note"))),
  nav_items(), list(nav_spacer(), nav_panel(title = span(icon("file-export"), "Report"), value = "report", report_tab_ui()))))

### Server ####
server <- function(input, output, session) {

  # Confidentiality notice: nothing loads until the user agrees.
  # The text is confidentiality_notice: in config/study_config.yml.
  agreed <- reactiveVal(FALSE)
  showModal(modalDialog(
    title = "Confidentiality notice", easyClose = FALSE, size = "l",
    HTML(markdown::markdownToHTML(text = study$cfg$app$confidentiality_notice, fragment.only = TRUE)),
    footer = tagList(actionButton("leave", "Leave"), actionButton("agree", "I agree", class = "btn-primary"))))
  observeEvent(input$agree, { agreed(TRUE); removeModal() })
  observeEvent(input$leave, session$close())

  # The context (data, dictionaries, view, checks) for the chosen report view.
  # One context per view, built once per session and reused when the user
  # switches back.
  cache <- new.env()
  base_cx <- reactive({
    req(agreed(), input$view)
    key <- input$view
    if (is.null(cache[[key]])) withProgress(message = "Loading report...", value = 0.5, {
      cache[[key]] <- build_context(study, report_version, input$view)
      cache[[key]]$modules <- mods      # so the Info tab can list module status
    })
    cache[[key]]
  })

  # Display options, one set of values per option set (R/app_options.R).
  opt_vals <- options_server(opt_sets, input, session, base_cx)

  # cx_for(): the context one tab sees. Each tab sees only its own option set,
  # so changing one tab's options never recomputes the others.
  cx_for <- function(e) {
    s <- option_set(e)
    if (is.null(s)) return(base_cx)
    reactive({ c <- base_cx(); c$options[[s]] <- opt_vals[[s]](); c })
  }
  # The context for a whole report: every option set at once.
  cx_full <- reactive({ c <- base_cx(); for (s in names(opt_vals)) c$options[[s]] <- opt_vals[[s]](); c })

  # The page's accent colour follows the view: gold for the open report, red
  # whenever a closed view is shown.
  observe(session$sendCustomMessage("dsmb-view", list(closed = isTRUE(base_cx()$closed))))

  # Banner at the top of every tab: which view is shown, and the data date.
  output$view_banner <- renderUI({
    c <- base_cx()
    if (c$closed)
      div(class = "dsmb-banner dsmb-banner-closed", icon("lock"),
          span(strong(paste0(c$view_label, ".")), " For DSMB members only; never share with the study team."),
          span(class = "dsmb-banner-date", paste0(c$version$label, ", data as of ", format(c$data_as_of, "%d %b %Y"))))
    else
      div(class = "dsmb-banner dsmb-banner-open", icon("people-group"),
          span(strong("Open report."), " Data are pooled across study groups."),
          span(class = "dsmb-banner-date", paste0(c$version$label, ", data as of ", format(c$data_as_of, "%d %b %Y"))))
  })

  # Data check status at the bottom of the sidebar (details: Data checks tab).
  output$checks_note <- renderUI({
    ch <- base_cx()$checks
    if (is.null(ch) || !nrow(ch)) div(class = "dsmb-checks dsmb-checks-ok", icon("circle-check"), "Data checks passed")
    else div(class = "dsmb-checks dsmb-checks-bad", icon("triangle-exclamation"),
             paste0(nrow(ch), " data check issue", if (nrow(ch) > 1) "s", ". See Data checks."))
  })

  # One server per tab. Each returns its run() reactive (the tab's computed
  # result), which the Report tab uses to list a tab's tables and figures.
  runs <- list()
  for (e in mods) local({ e <- e; runs[[e$id]] <<- module_frame_server(e, cx_for(e)) })

  # The Report tab: what goes into a downloaded report (R/app_builder.R)
  report_tab_server(input, output, session, mods, views, base_cx, cx_full, runs, opt_sets, opt_vals, root = ".")
  observeEvent(input$go_report, nav_select("nav", "report"))
}

shinyApp(ui, server)
