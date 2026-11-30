# =============================================================================
# Module 14 - Primary outcomes.
#
# Every outcome with LEVEL = PRIMARY in config/endpoint_dictionary.csv,
# summarized by its type (tte, continuous, binary; see R/app_outcomes.R).
# Open report: all participants pooled. Closed report: by planned group, with
# each group compared with the reference group (REFFL = Y in config/arms.csv).
# =============================================================================

module <- list(
  description = "Primary outcomes, summarized by type: pooled in the open report, by study group with comparisons in the closed report.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),
  # Display options panel (by site, by study group, p-values, curve): R/app_outcomes.R.
  options = OUTCOME_OPTIONS,
  # The tab needs at least one outcome at this level in the endpoint
  # dictionary
  check = function(cx) {
    if (is.null(cx$endpts) || !any(toupper(cx$endpts$LEVEL) == "PRIMARY"))
      return(list(kind = "fix", text = "No outcome has LEVEL = PRIMARY in config/endpoint_dictionary.csv."))
    TRUE
  },
  # All the work is done in report(): outcome_report() in R/app_outcomes.R
  # summarizes every outcome at this level, by its TYPE.
  compute = function(cx) list(),
  report = function(cx, result) outcome_report(cx, "PRIMARY")
)
