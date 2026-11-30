# =============================================================================
# Module 18 - Data checks.
#
# The results of the data checker (tools/validate_data.R) for this data
# version, in plain language: which checks ran, whether each passed, and for
# any problem, the file, what is wrong, how many records, and how to fix it.
#   - the data files against config/data_dictionary.csv (files, columns,
#     conditional rules, allowed values and types, keys and links, dates,
#     internal consistency) and the dictionaries themselves
#   - study_config.yml and the report text files
#   - consistency with the previous data version (a later version should only
#     add to an earlier one)
# The same checks run from the command line: Rscript tools/validate_data.R
# =============================================================================

# Check areas, in order: label, what is checked, how to fix a problem.
CHECK_AREAS <- data.frame(
  area = c("dictionaries", "files", "columns", "conditional", "values", "keys", "dates", "consistency", "versions", "settings"),
  label = c("Dictionaries", "Files present", "Required columns", "Conditional rules", "Allowed values and types",
            "Keys and links", "Dates", "Internal consistency", "Previous data version", "Study settings"),
  what = c("The data, dataset, and endpoint dictionaries are complete and agree with each other",
           "Every file listed under files: in study_config.yml is in this version's folder",
           "Required columns are present and filled in",
           "Columns required only in some situations (e.g., a reason when someone stopped) are filled in",
           "Values are among those allowed in the data dictionary, with the right type and format",
           "No duplicate records; every participant ID in other files is in the adsl (subject level) data set",
           "Dates are valid, on or before the data date, and not before randomization",
           "Fields agree with each other (disposition, deaths, serious AEs, ...)",
           "Nothing from the previous version was dropped or changed that should not change",
           "study_config.yml dates and order, and the report text files"),
  fix = c("Fix the dictionary file named (config/).",
          "Put the file in this version's folder, or correct its name under files: in config/study_config.yml.",
          "Add the column, or map your column name to the template name in config/variable_map.csv.",
          "Fill in the column for the records named, or check the value that makes it required.",
          "Use the values listed in config/data_dictionary.csv (map yours in config/value_map.csv); dates as YYYY-MM-DD.",
          "Remove duplicate records; make sure every participant ID appears in the adsl (subject level) data set.",
          "Correct the dates named; dates after the data date belong in the next data version.",
          "Correct the records named; the message says which fields disagree.",
          "Ask the data manager: later versions should only add records and update ongoing ones.",
          "Correct config/study_config.yml or the report text file named."),
  stringsAsFactors = FALSE)

# check_area(): the check area (CHECK_AREAS$area) of each problem the
# checker reports, from the file (dataset) and kind of check
check_area <- function(dataset, check) {
  dict <- c("data_dictionary", "dataset_dictionary", "endpoint_dictionary", "sites", "arms")
  ifelse(dataset == "study_config", "settings",
  ifelse(dataset == "previous_version", "versions",
  ifelse(dataset %in% dict | check %in% c("dictionary", "label", "naming"), "dictionaries",
  ifelse(check == "file", "files",
  ifelse(check %in% c("required column", "required value"), "columns",
  ifelse(check == "conditional", "conditional",
  ifelse(check %in% c("allowed values", "type"), "values",
  ifelse(check %in% c("key", "link"), "keys",
  ifelse(check %in% c("dates", "cutoff"), "dates", "consistency")))))))))
}

# explain_columns(): adds the data dictionary label after the first mention of
# each column name in a problem message, e.g. "SCRNDT" becomes
# "SCRNDT (Screening Outcome Date)". A name already followed by a description
# in brackets is left as it is. Outcome codes (PARAMCD) get their name from
# the endpoint dictionary.
explain_columns <- function(msg, dataset, dd, endpts = NULL) {
  # lab(): the label of column v, preferring its row for data set ds
  lab <- function(v, ds) {
    l <- dd$label[dd$variable == v & dd$dataset == ds]
    if (!length(l)) l <- dd$label[dd$variable == v]
    if (!length(l) && !is.null(endpts)) l <- endpts$PARAM[endpts$PARAMCD == v]
    l <- l[!is.na(l) & nzchar(l)]
    if (length(l)) l[1] else NA_character_
  }
  vapply(seq_along(msg), function(i) {
    m <- msg[i]
    if (is.na(m)) return(m)
    for (v in unique(regmatches(m, gregexpr("\\b[A-Z][A-Z0-9_]{2,}\\b", m))[[1]])) {
      l <- lab(v, dataset[i])
      if (is.na(l) || toupper(l) == v) next
      m <- sub(paste0("\\b", v, "\\b(?! ?\\()"), paste0(v, " (", gsub("\\", "\\\\", l, fixed = TRUE), ")"), m, perl = TRUE)
    }
    m
  }, "")
}

module <- list(
  description = "The data checker's results for this data version: which checks ran, whether they passed, and what to fix.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID"))),

  compute = function(cx) {
    # The app checks each version as it loads; run the checks here if it did not.
    ch <- cx$checks
    if (is.null(ch)) {
      ep <- cx$endpts; ep[ep == ""] <- NA
      raw <- read_version_raw(cx$study, cx$version$id, with_key = cx$closed)
      ch <- tryCatch(validate_snapshot(raw, cx$cfg, cx$dd, cx$arms, ep, cx$data_as_of),
                     error = function(e) data.frame(dataset = "app", check = "error", n = NA, message = conditionMessage(e)))
      # The open report never reads the key, so its absence is not a problem
      if (!cx$closed) ch <- ch[!(ch$dataset == "randomization_key" & ch$check == "file"), , drop = FALSE]
    }
    # Add the checks on study_config.yml and the comparison with the
    # previous data version, then sort every problem into its check area
    cfg_ch <- tryCatch(validate_config(cx$cfg), error = function(e) NULL)
    ver <- if (!is.null(cx$prior)) compare_versions(cx$prior, cx$data) else character(0)
    all <- rbind(ch[, c("dataset", "check", "n", "message")],
                 if (!is.null(cfg_ch) && nrow(cfg_ch)) cfg_ch[, c("dataset", "check", "n", "message")],
                 if (length(ver)) data.frame(dataset = "previous_version", check = "versions", n = NA, message = paste0("Compared with ", cx$prior_version$label, ": ", ver)))
    all$area <- check_area(all$dataset, all$check)
    # Name each column the first time a message mentions it
    all$message <- explain_columns(all$message, all$dataset, cx$dd, cx$endpts)

    # One row per check area
    ran <- CHECK_AREAS
    if (is.null(cx$prior)) ran <- ran[ran$area != "versions", ]
    res <- vapply(ran$area, function(a) { k <- sum(all$area == a)
      if (!k) "Passed" else paste0(k, " issue", if (k > 1) "s") }, "")
    areas <- data.frame(Check = ran$label, `What is checked` = ran$what, Result = res, check.names = FALSE, stringsAsFactors = FALSE)
    rownames(areas) <- NULL

    # The issues, in check order, with a plain description of the file
    # ds_label(): a readable name for the file each problem is in
    ds_label <- function(x) { lab <- cx$study$datasets$label[match(x, cx$study$datasets$dataset)]
      cfgf <- c(data_dictionary = "Data dictionary", dataset_dictionary = "Dataset dictionary", endpoint_dictionary = "Endpoint dictionary",
                sites = "Sites", arms = "Study groups (arms)")
      ifelse(x %in% names(cfgf), paste0(cfgf[x], " (config/)"),
      ifelse(x == "study_config", "Study settings (study_config.yml)", ifelse(x == "previous_version", "All files",
      ifelse(is.na(lab) | !nzchar(lab), x, paste0(lab, " (", x, ")"))))) }
    all <- all[order(match(all$area, CHECK_AREAS$area)), , drop = FALSE]
    issues <- data.frame(Check = CHECK_AREAS$label[match(all$area, CHECK_AREAS$area)], File = ds_label(all$dataset),
                         Problem = all$message, Records = ifelse(is.na(all$n), "", format(all$n, big.mark = ",")),
                         `How to fix` = CHECK_AREAS$fix[match(all$area, CHECK_AREAS$area)], check.names = FALSE, stringsAsFactors = FALSE)
    rownames(issues) <- NULL
    list(areas = areas, issues = issues, n_issues = nrow(all), n_areas = nrow(ran), n_bad = sum(res != "Passed"),
         n_rows = sum(vapply(cx$data, function(x) if (is.data.frame(x)) nrow(x) else 0L, 1L)), n_files = sum(vapply(cx$data, is.data.frame, TRUE)))
  },

  report = function(cx, result) {
    # Headline figures, the list of check areas, then the issues (or a
    # sentence saying all passed)
    ok <- result$n_issues == 0
    out <- list(block_kpis(list(
      list(value = if (ok) "Passed" else format(result$n_issues), label = if (ok) "All checks" else "Issues to fix",
           sub = if (ok) "No problems found" else paste0("In ", result$n_bad, " of ", result$n_areas, " check areas")),
      list(value = paste0(result$n_areas - result$n_bad, " of ", result$n_areas), label = "Check areas passed", sub = "See the list below"),
      list(value = format(result$n_files), label = "Data files checked", sub = paste0(format(result$n_rows, big.mark = ","), " records")),
      list(value = fmt_date(cx$data_as_of, "%d %b %Y"), label = "Data as of", sub = cx$version$label)),
      note = "The same checks run from the command line: Rscript tools/validate_data.R (all data versions at once)."))
    out <- c(out, list(block_table(result$areas, title = "Checks run",
      note = paste("Checked against config/data_dictionary.csv and the rules in tools/validate_data.R.",
                   if (is.null(cx$prior)) "This is the first data version, so there is no previous version to compare with." else
                     paste0("Previous data version: ", cx$prior_version$label, "."),
                   if (!cx$closed) "The randomization key is not read for the open report, so it is checked only in the closed views." else ""))))
    if (ok) out <- c(out, list(block_text("**All checks passed.** Nothing needs to be fixed in this data version.", title = "Issues to fix")))
    else out <- c(out, list(block_table(result$issues, title = "Issues to fix", listing = TRUE, page_length = 15,
      note = "Records: how many rows the problem affects. Fix the data or the configuration, then reload the app: the checks run each time a data version is loaded.")))
    out
  }
)
