# =============================================================================
# Module 1 - Cover page and protocol synopsis.
#
# Cover: study details from config/study_config.yml (study:) and the data version
# (data_versions:). Synopsis: planned milestones (milestones:) against what has
# happened. Dates that can be worked out from the data are calculated here;
# the rest come from the actual_ entries in milestones:. Comments come from
# milestone_comments: in the report text (reports/<version>/open.yml).
# =============================================================================

module <- list(
  # One sentence shown under the tab title.
  description = "Report cover and protocol synopsis: planned milestones compared with progress so far.",
  is_cover = TRUE,     # the Word report uses this as its first page instead of a plain title
  # Needs adsl with participant IDs and randomization dates.
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),

  compute = function(cx) {
    # study: and milestones: from config/study_config.yml
    st <- cx$cfg$study; ms <- cx$cfg$milestones; if (is.null(ms)) ms <- list()
    # d8(): a date from the config, or NA if missing or not a date
    d8 <- function(x) { if (is.null(x) || !length(x) || is.na(x) || !nzchar(as.character(x))) return(as.Date(NA))
                        tryCatch(as.Date(as.character(x)), error = function(e) as.Date(NA)) }
    # val(): a config value as text ("" if missing)
    val <- function(x) if (is.null(x) || !nzchar(as.character(x))) "" else as.character(x)
    # fd(): a date as 05 Mar 2026
    fd <- function(x) fmt_date(x, "%d %b %Y")
    adsl <- cx$data$adsl; scr <- cx$data$screening

    ### Cover ####
    # Cover table: study details from the config and the data version.
    # Rows with nothing filled in are dropped.
    cover <- data.frame(Item = c("Protocol number", "Protocol version", "Grant / award number", "Principal investigator",
                                 "Sponsor", "Study design", "DSMB chair", "DSMB meeting date", "Report date",
                                 "Data as of", "Prepared by"),
                        Detail = c(val(st$protocol_number), val(st$protocol_version), val(st$grant_number),
                                   val(st$principal_investigator), val(st$sponsor), val(st$design), val(st$dsmb_chair),
                                   fd(d8(cx$version$meeting_date)), fd(d8(cx$version$report_date)), fd(cx$data_as_of), val(cx$version$prepared_by)))
    cover <- cover[nzchar(cover$Detail), ]

    ### Synopsis ####
    # Numbers worked out from the data: randomized so far, first
    # screening and randomization dates, and when the target was reached.
    n_rand <- sum(!is.na(adsl$RANDDT))
    target_n <- suppressWarnings(as.integer(cx$cfg$enrollment$target_n))
    first_scr  <- if (!is.null(scr) && "SCRNDT" %in% names(scr) && any(!is.na(scr$SCRNDT))) min(scr$SCRNDT, na.rm = TRUE) else as.Date(NA)
    first_rand <- if (n_rand) min(adsl$RANDDT, na.rm = TRUE) else as.Date(NA)
    rd <- sort(adsl$RANDDT[!is.na(adsl$RANDDT)])
    enr_end <- if (!is.na(target_n) && length(rd) >= target_n) paste0(fd(rd[target_n]), " (target reached)")
               else if (!is.na(target_n)) paste0("Not yet reached (", n_rand, " of ", target_n, ")") else ""
    # Last visit: the last end-of-study date once nobody is ongoing;
    # otherwise the number still on study.
    ongoing <- if ("EOSSTT" %in% names(adsl)) sum(adsl$EOSSTT %in% "ONGOING" | (is.na(adsl$EOSDT) & !is.na(adsl$RANDDT))) else NA
    last_visit <- if (is.na(ongoing)) "" else if (ongoing == 0 && n_rand) paste0(fd(max(adsl$EOSDT, na.rm = TRUE)), " (all participants have ended the study)")
                  else paste0("Follow-up ongoing (", ongoing, " participants still on study)")
    # Follow-up so far: randomization to end of study or the data date,
    # whichever is first, in months.
    fu_end <- if ("EOSDT" %in% names(adsl)) pmin(ifelse(is.na(adsl$EOSDT), cx$data_as_of, adsl$EOSDT), cx$data_as_of) else rep(cx$data_as_of, nrow(adsl))
    fu_mo <- as.numeric(as.Date(fu_end, origin = "1970-01-01") - adsl$RANDDT) / (365.25 / 12)
    fu_txt <- if (n_rand) sprintf("Median follow-up so far: %.1f months (range %.1f to %.1f)", stats::median(fu_mo, na.rm = TRUE),
                                  min(fu_mo, na.rm = TRUE), max(fu_mo, na.rm = TRUE)) else ""
    # actual(): the actual date of milestone k, or "Not yet"
    actual <- function(k) { x <- d8(ms[[paste0("actual_", k)]]); if (is.na(x)) "Not yet" else fd(x) }
    # Planned values for the synopsis
    period <- if (!is.na(d8(ms$project_period_start))) paste(fd(d8(ms$project_period_start)), "to", fd(d8(ms$project_period_end))) else ""
    fu_plan <- if (!is.null(cx$cfg$followup$months_per_participant)) paste(cx$cfg$followup$months_per_participant, "months per participant") else ""

    # Synopsis: one row per milestone, planned against actual. `key`
    # matches the entries under milestone_comments: in the report text.
    syn <- data.frame(
      key = c("project_period", "study_commencement", "planned_enrollment", "enrollment_definition", "enrollment_end",
              "last_visit", "on_protocol_duration", "intervention_duration", "database_lock", "primary_analysis", "study_closeout"),
      Item = c("Project period", "Study start", "Planned enrollment", "Enrollment definition", "Enrollment end",
               "Last participant's last visit", "Time on study", "Intervention duration", "Database lock",
               "Primary analysis", "Study closeout"),
      Planned = c(period, fd(d8(cx$cfg$enrollment$start_date)), if (is.na(target_n)) "" else format(target_n, big.mark = ","),
                  val(st$enrollment_definition), fd(d8(ms$target_enrollment_end)), fd(d8(ms$target_last_visit)), fu_plan,
                  val(st$intervention_duration), fd(d8(ms$target_database_lock)), fd(d8(ms$target_primary_analysis)),
                  fd(d8(ms$target_study_closeout))),
      Actual = c("", paste0("First screened ", if (is.na(first_scr)) "-" else fd(first_scr), "; first randomized ", fd(first_rand)),
                 paste0(format(n_rand, big.mark = ","), " randomized", if (!is.na(target_n) && target_n > 0) sprintf(" (%.1f%% of target)", 100 * n_rand / target_n) else ""),
                 "", enr_end, last_visit, fu_txt, "", actual("database_lock"), actual("primary_analysis"), actual("study_closeout")),
      stringsAsFactors = FALSE)
    # Comments column: the study team's text for each milestone
    syn$Comments <- vapply(syn$key, function(k) ntext(cx, "milestone_comments", k), "")
    list(cover = cover, synopsis = syn)
  },

  report = function(cx, result) {
    st <- cx$cfg$study
    # Synopsis with display column names (the key column is dropped)
    syn <- result$synopsis; syn$key <- NULL
    names(syn) <- c("Item", "Planned / target", "Actual / to date", "Comments")
    # Word layout: title page (title, view, data date) with the cover
    # table, then the synopsis on its own page. narrative_notice() adds a
    # reminder on screen when the report text has not been written yet.
    out <- list(
      block_title(st$title, lines = c(cx$view_label, paste0("Data as of ", fmt_date(cx$data_as_of, "%d %B %Y")))),
      block_table(result$cover),
      block_pagebreak(),
      narrative_notice(cx),
      block_table(syn, title = "Protocol synopsis", heading = 1,
                  note = paste("Actual dates for study start, enrollment end, and last visit are calculated from the data.",
                               "Other dates come from milestones: in config/study_config.yml; comments from milestone_comments: in the report text.")),
      block_pagebreak())
    # Drop the notice when it is not needed
    Filter(Negate(is.null), out)
  }
)
