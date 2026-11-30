# =============================================================================
# Module 16 - Secondary outcomes.
#
# Every outcome with LEVEL = SECONDARY in config/endpoint_dictionary.csv,
# summarized the same way as the primary outcomes (R/app_outcomes.R).
# Exploratory outcomes have their own tab (module 17).
# =============================================================================

module <- list(
  description = "Secondary outcomes, summarized like the primary outcomes.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),
  # Display options panel (by site, by study group, p-values, curve): R/app_outcomes.R.
  options = OUTCOME_OPTIONS,
  # The tab needs at least one outcome at this level in the endpoint
  # dictionary
  check = function(cx) {
    if (is.null(cx$endpts) || !any(toupper(cx$endpts$LEVEL) == "SECONDARY"))
      return(list(kind = "info", text = "No outcome has LEVEL = SECONDARY in config/endpoint_dictionary.csv."))
    TRUE
  },
  # All the work is done in report(): outcome_report() in R/app_outcomes.R
  # summarizes every outcome at this level, by its TYPE.
  compute = function(cx) list(),
  report = function(cx, result) outcome_report(cx, "SECONDARY")
)
