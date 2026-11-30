# =============================================================================
# _template.R - copy this file to write a new module (a new tab and report
# section). Then add one row to modules/module_list.csv with the file name.
# %USER:OPTION% to add your own tab, copy this file and fill in each part
#
# A module is a list called `module`. Only compute() and report() are
# required; with just those two, the app draws your tables, plots, and text on
# screen and writes the same content to the Word report automatically.
#
# What your functions receive: `cx`, the context for the chosen data version and
# report view, already blinded correctly:
#   cx$data$adsl, cx$data$adae, ...   datasets, with columns typed (dates are
#                                     Dates, numbers are numbers)
#   cx$closed                         TRUE in the closed report views
#   cx$grp_efficacy, cx$grp_safety    in closed views, the column to group by
#                                     ("TRTP" planned arm / "TRTA" actual arm);
#                                     NULL in the open view
#   cx$open_by                        in the open view, the column to break
#                                     results down by (site by default)
#   cx$data_as_of, cx$version                 data version date and details
#   cx$prior, cx$prior_version            the previous data version (open view), if any
#   cx$data$adae$NEWFL                "Y" for records new since the previous version
#   cx$cfg, cx$dd, cx$endpts, cx$arms, cx$sites   configuration and dictionaries
#   cx$narrative$text                 the report's written text (open.yml)
#
# The open view never contains treatment assignment, so a module cannot
# reveal it by mistake.
#
# Messages: return a message from check() when there is nothing to show yet,
# e.g. list(kind = "info", text = "No deaths have been reported."), or
# list(kind = "fix", text = "...") when the user needs to change something.
# =============================================================================

module <- list(
  # One sentence shown under the tab title and in the report's contents.
  description = "What this section shows, in one sentence.",

  # Data this module needs. If a dataset is not configured, the module is
  # skipped; if it has no records in this version, the tab says so.
  needs = list(
    datasets = c("adsl"),
    columns  = list(adsl = c("USUBJID"))
  ),

  # Optional: display choices for this tab, shown in the Display options panel
  # on the right (see R/app_options.R). The values reach compute() and report()
  # as cx$opts, and the Word download uses the values on screen. Example:
  #   options = list(title = "My display", groups = list(
  #     list(label = "Tables", items = list(
  #       opt_check("by_site", "By site", default = TRUE),
  #       opt_choice("stat", "Numbers", c("Mean (SD)" = "mean", "Median (IQR)" = "median")))))),
  # Then use cx$opts$by_site and cx$opts$stat (o <- opts_or_defaults(module$options,
  # cx$opts) fills in defaults if compute() is called directly). The outcome tabs share one set:
  # options = OUTCOME_OPTIONS.

  # Optional extra check: TRUE to go ahead, or a message.
  check = function(cx) TRUE,

  # Do the work once. Return anything report() (and server(), if used) needs.
  compute = function(cx) {
    adsl <- cx$data$adsl
    list(n = nrow(adsl))
  },

  # What appears on screen and in the Word report: a list of blocks.
  #   block_table(data.frame, title, note, listing = FALSE)
  #   block_plot(ggplot, title, note, width, height)
  #   block_text("Markdown text", title)
  #   block_text(..., screen_only = TRUE)   on screen only (e.g. a reminder to write text)
  #   block_title("Large centred title", lines = c("smaller line", ...))
  #   block_pagebreak()                      new page in the Word report
  #   block_kpis(list(list(value, label, sub), ...))   a row of headline figures
  # Plots: ggplot2 is loaded; use theme_dsmb() and DSMB_COLOURS so plots match.
  # Functions in R/app_functions.R: fmt_n_pct(), fmt_date(), group_col(cx),
  # breakdown_cols() + xtab() for counts by site or group (with the open-report
  # small-cell rule), site_name(), value_labels(), var_label(), indent(),
  # ntext(cx, "key", ...) for report text, text_or_reminder().
  report = function(cx, result) {
    list(
      block_text(paste0("This data version has **", result$n, "** participants."), title = "Example")
    )
  }

  # Optional, for interactive tabs (e.g. a dropdown). If given, these replace
  # the automatic drawing on screen; report() is still used for the download.
  # ui = function(id) { ns <- NS(id); tagList(...) },
  # server = function(id, cx, result) moduleServer(id, function(input, output, session) { ... })
)
