# =============================================================================
# Module 0 - Info (app only; not in the downloaded report).
#
# Shows the how-to guide and disclaimers from config/info.md (edit that file,
# not this one), the confidentiality notice, which sections are shown or
# switched off, the settings in use, and the software versions.
# =============================================================================

module <- list(
  # One sentence shown under the tab title.
  description = "How to use this app, disclaimers, and what this app is designed to complete.",
  # Needs no data: the tab always shows, even before any data are loaded.
  needs = list(datasets = character(0)),

  compute = function(cx) {
    # ### The how-to guide ####
    # The Markdown file named by app: info_file in study_config.yml
    # (config/info.md by default), or a reminder to create it.
    root <- cx$study$root
    f <- cx$cfg$app$info_file
    if (is.null(f) || !nzchar(f)) f <- "config/info.md"
    path <- abs_path(root, f)
    guide <- if (file.exists(path)) paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n") else
      paste0("*No guide found. Create `", f, "` (Markdown), or set `app: info_file` in config/study_config.yml.*")

    # ### Sections ####
    # Every row of the module list, with its status in this view.
    ml <- read_module_list(root)
    mods <- if (!is.null(cx$modules)) cx$modules else load_modules(cx$study, root)
    # Status of each section in the current view: switched off in
    # module_list.csv, not built yet, broken, missing its data, limited to
    # the open or closed report, or shown.
    status <- vapply(seq_len(nrow(ml)), function(i) {
      r <- ml[i, ]; e <- mods[[r$id]]
      if (toupper(r$enabled) != "Y") return("Switched off")
      if (is.null(e)) return("Not built yet (hidden)")
      switch(e$state,
        planned = "Not built yet",
        broken  = "Could not be loaded",
        skipped = "Needs data not listed in study_config.yml",
        if (!cx$closed && toupper(r$open) != "Y") "Closed report only"
        else if (cx$closed && toupper(r$closed) != "Y") "Open report only"
        else if (length(e$mod$needs$datasets) && any(vapply(e$mod$needs$datasets, function(d) is.null(cx$data[[d]]) || !nrow(cx$data[[d]]), TRUE)))
          "Shown; no data yet in this version"
        else "Shown")
    }, "")
    # One row per section, as listed in modules/module_list.csv
    modules <- data.frame(`#` = ml$order, Section = ml$section, Section_title = ml$title, Status = status,
                          `In full report` = ifelse(toupper(ml$in_report) == "Y", "Yes", "No"),
                          File = paste0("modules/", ml$file), check.names = FALSE)
    names(modules)[3] <- "Module"

    # ### Settings in use ####
    # The main settings from R/settings.R, with the name of each setting so
    # users know where to change it.
    s <- c(`Data version used (REPORT_DATA_VERSION)` = paste0(cx$version$id, " - ", cx$version$label),
           `Data as of` = fmt_date(cx$data_as_of, "%d %B %Y"),
           `Report view` = cx$view_label,
           `Smallest count shown in open breakdowns (MIN_CELL_SIZE)` = as.character(MIN_CELL_SIZE),
           `Open report broken down by (OPEN_GROUP_BY)` = if (nzchar(OPEN_GROUP_BY)) var_name(cx, "adsl", OPEN_GROUP_BY) else "(none)",
           `Outlier method (OUTLIER_METHOD)` = outlier_rule_text(OUTLIER_METHOD, OUTLIER_CUTOFF[[OUTLIER_METHOD]]),
           `Show sections not built yet (SHOW_PLANNED_MODULES)` = as.character(SHOW_PLANNED_MODULES))
    settings <- data.frame(Setting = names(s), Value = unname(s))

    # ### Software ####
    # Versions of R and the packages the app uses (only those installed).
    pk <- c("shiny", "bslib", "DT", "ggplot2", "survival", "officer", "flextable", "markdown", "yaml", "zip", "jsonlite")
    pk <- pk[vapply(pk, function(p) nzchar(system.file(package = p)), TRUE)]
    software <- data.frame(Software = c("This app (DSMB template)", "R", pk),
                           Version = c(APP_VERSION, paste(R.version$major, R.version$minor, sep = "."),
                                       vapply(pk, function(p) as.character(utils::packageVersion(p)), "")))
    list(guide = guide, notice = cx$cfg$app$confidentiality_notice, modules = modules,
         settings = settings, software = software)
  },

  # Blocks shown on the tab, in order: guide, confidentiality notice,
  # sections, settings, software.
  report = function(cx, result) {
    list(
      block_text(result$guide),
      block_text(if (is.null(result$notice)) "*No notice set (app: confidentiality_notice in config/study_config.yml).*" else result$notice,
                 title = "Confidentiality notice"),
      block_table(result$modules, title = "Sections in this app",
                  note = "Turn sections on or off in modules/module_list.csv (enabled = Y or N).",
                  listing = FALSE),
      block_table(result$settings, title = "Settings in use", note = "Change these in R/settings.R."),
      block_table(result$software, title = "Software versions",
                  note = "Every report downloaded from the Report tab also includes session_info.txt and renv.lock with the full list.")
    )
  }
)
