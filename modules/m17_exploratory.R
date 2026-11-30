# =============================================================================
# Module 17 - Exploratory outcomes.
#
# Every outcome with LEVEL = EXPLORATORY in config/endpoint_dictionary.csv,
# summarized the same way as the primary outcomes (R/app_outcomes.R), but
# descriptive only: no comparisons between groups and no p-values.
# =============================================================================

module <- list(
  description = "Exploratory outcomes, summarized like the primary outcomes but descriptive only: no comparisons between groups and no p-values.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),
  # Display options panel (by site, by study group, p-values, curve): R/app_outcomes.R.
  options = OUTCOME_OPTIONS,
  options_note = "Exploratory outcomes are descriptive only, so this tab never shows p-values.",
  # The tab needs at least one outcome at this level in the endpoint
  # dictionary
  check = function(cx) {
    if (is.null(cx$endpts) || !any(toupper(cx$endpts$LEVEL) == "EXPLORATORY"))
      return(list(kind = "info", text = "No outcome has LEVEL = EXPLORATORY in config/endpoint_dictionary.csv."))
    TRUE
  },
  # All the work is done in report(): outcome_report() in R/app_outcomes.R
  # summarizes every outcome at this level, by its TYPE.
  compute = function(cx) list(),
  report = function(cx, result) outcome_report(cx, "EXPLORATORY")
)
