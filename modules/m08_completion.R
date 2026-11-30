# =============================================================================
# Module 8 - Visit and outcome completion.
#
# Three tables, each giving the number expected (due) and the percentage
# completed, for the total and for each site (open report) or planned group
# (closed views):
#   Visits:   for each planned visit (visit_schedule: in
#             config/study_config.yml), due = the visit window has closed by
#             the data date (randomization date + target_day + window_after)
#             and the participant had not left the study before the window
#             opened; completed = a visit record with SVOCCUR = Y (sv.csv).
#   Forms:    each data file with records by visit (AVISITN, and AVISIT if
#             given, matching a scheduled visit's VISITNUM and VISIT), e.g.
#             questionnaires, labs, vital signs. Expected = completed visits
#             at which that file is collected; received = at least one
#             record in the file for the participant at that visit.
#   Outcomes: primary and secondary outcomes in
#             config/endpoint_dictionary.csv, at each visit they are measured.
#             Expected = due for the visit; received = a non-missing value.
#             Time-to-event outcomes: participants with a record for the
#             outcome, over the whole follow-up.
# =============================================================================

module <- list(
  description = "Percentage of visits, forms, and primary and secondary outcome assessments completed so far.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),
  # The tab needs visit_schedule: in study_config.yml
  check = function(cx) {
    if (!length(cx$cfg$visit_schedule)) return(list(kind = "fix", text = "No visit_schedule: is set in config/study_config.yml."))
    TRUE
  },

  compute = function(cx) {
    # Randomized participants, the data date, and each one's end-of-study
    # date (NA while still on study)
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    asof <- cx$data_as_of
    eos <- if ("EOSDT" %in% names(adsl)) adsl$EOSDT else as.Date(rep(NA, nrow(adsl)))
    # Visit schedule as a data frame (visit, target day, window before
    # and after), in time order
    sched <- do.call(rbind, lapply(cx$cfg$visit_schedule, function(v) data.frame(
      VISITNUM = as.numeric(v$VISITNUM), VISIT = v$VISIT, day = as.numeric(v$target_day),
      before = as.numeric(if (is.null(v$window_before)) 0 else v$window_before),
      after = as.numeric(if (is.null(v$window_after)) 0 else v$window_after), stringsAsFactors = FALSE)))
    sched <- sched[order(sched$day), ]
    due_for <- function(k) {   # logical over adsl: due for schedule row k
      s <- sched[k, ]
      adsl$RANDDT + s$day + s$after <= asof & (is.na(eos) | eos >= adsl$RANDDT + s$day - s$before)
    }
    # Columns: sites (open report) or planned groups (closed views), and Total
    cols <- breakdown_cols(cx, adsl)
    # rate(): one table row: label, the number expected in total, then the
    # percentage received in each column ("-" where none were expected).
    # expected and got are logical over adsl, or lists of them (summed).
    rate <- function(label, expected, got) {
      if (!is.list(expected)) { expected <- list(expected); got <- list(got) }
      d_of <- function(i) sum(vapply(expected, function(e) sum(e & i), 1))
      c(label, format(d_of(rep(TRUE, nrow(adsl))), big.mark = ","), vapply(cols, function(i) {
        d <- d_of(i); n <- sum(vapply(seq_along(got), function(k) sum(got[[k]] & expected[[k]] & i), 1))
        if (d == 0) "-" else sprintf("%.1f%%", 100 * n / d)
      }, ""))
    }
    # as_table(): rows from rate() as a data frame: first column `label`, then
    # the count column `count`, then one column per site or group
    as_table <- function(rows, label, count) {
      out <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
      names(out) <- c(label, count, names(cols)); rownames(out) <- NULL
      out
    }

    ### Visits ####
    # Completed (SVOCCUR = Y) out of due, for each planned visit and all
    # visits together. done[[k]]: completed visit k (used for forms below).
    sv <- cx$data$sv
    visits <- NULL; visit_counts <- NULL; done <- NULL
    if (!is.null(sv) && nrow(sv) && all(c("VISITNUM", "SVOCCUR") %in% names(sv))) {
      due <- lapply(seq_len(nrow(sched)), due_for)
      done <- lapply(seq_len(nrow(sched)), function(k)
        due[[k]] & adsl$USUBJID %in% sv$USUBJID[sv$VISITNUM == sched$VISITNUM[k] & sv$SVOCCUR %in% "Y"])
      visits <- as_table(c(lapply(seq_len(nrow(sched)), function(k) rate(sched$VISIT[k], due[[k]], done[[k]])),
                           list(rate("All visits", due, done))), "Visit", "Due")
      visit_counts <- data.frame(Visit = sched$VISIT, Due = vapply(due, sum, 1), Completed = vapply(done, sum, 1))
    }

    ### Forms ####
    # Each data file with records by visit at scheduled visits: AVISITN
    # matches the visit number and, if the file has AVISIT, the visit name
    # too (so numbered intervention contacts are not taken for visits).
    # Expected: completed visits (or, with no visit records, due visits) at
    # which the file has any records; received: a record for the participant.
    form_rows <- list(); fe <- list(); fg <- list()
    for (ds in names(cx$data)) {
      d <- cx$data[[ds]]
      if (!is.data.frame(d) || !all(c("USUBJID", "AVISITN") %in% names(d))) next
      # at(): records at schedule row k
      at <- function(k) d$AVISITN %in% sched$VISITNUM[k] &
        (if ("AVISIT" %in% names(d)) tolower(trimws(d$AVISIT)) %in% tolower(trimws(sched$VISIT[k])) else TRUE)
      ks <- which(vapply(seq_len(nrow(sched)), function(k) any(at(k)), TRUE))
      if (!length(ks)) next
      ex <- lapply(ks, function(k) if (is.null(done)) due_for(k) else done[[k]])
      gt <- lapply(ks, function(k) adsl$USUBJID %in% d$USUBJID[at(k)])
      form_rows[[length(form_rows) + 1]] <- rate(dataset_label(cx$study, ds), ex, gt)
      fe <- c(fe, ex); fg <- c(fg, gt)
    }
    forms <- if (length(form_rows)) as_table(c(form_rows, list(rate("All forms", fe, fg))), "Form", "Expected") else NULL

    ### Primary and secondary outcomes ####
    # Assessments expected and received, from the endpoint dictionary,
    # primary first
    ep <- cx$endpts
    outcomes <- NULL
    if (!is.null(ep) && nrow(ep)) {
      ep <- ep[toupper(ep$LEVEL) %in% c("PRIMARY", "SECONDARY"), , drop = FALSE]
      ep <- ep[order(match(toupper(ep$LEVEL), c("PRIMARY", "SECONDARY")), suppressWarnings(as.numeric(ep$ORDER))), , drop = FALSE]
      orows <- list()
      for (e in seq_len(nrow(ep))) {
        d <- cx$data[[ep$SOURCE[e]]]
        if (is.null(d) || !"PARAMCD" %in% names(d)) next
        d <- d[d$PARAMCD %in% ep$PARAMCD[e], , drop = FALSE]
        # A value counts as received when AVAL or AVALC is filled in
        has_val <- if ("AVAL" %in% names(d)) !is.na(d$AVAL) else rep(TRUE, nrow(d))
        if ("AVALC" %in% names(d)) has_val <- has_val | !is.na(blank_na(d$AVALC))
        # Visits at which this outcome is measured (VISITS in the dictionary)
        vis <- if (is.na(ep$VISITS[e]) || !nzchar(ep$VISITS[e])) NA else as.numeric(strsplit(ep$VISITS[e], "|", fixed = TRUE)[[1]])
        lab <- paste0(ep$PARAM[e], " (", tolower(ep$LEVEL[e]), ")")
        # Time-to-event outcomes (or no visits listed): one row for the whole
        # follow-up. Otherwise one row per visit, expected = due for that visit.
        if (toupper(ep$TYPE[e]) == "TTE" || all(is.na(vis))) {
          orows[[length(orows) + 1]] <- rate(paste0(lab, ": whole follow-up"), rep(TRUE, nrow(adsl)), adsl$USUBJID %in% d$USUBJID[has_val])
        } else for (v in vis) {
          k <- match(v, sched$VISITNUM)
          if (is.na(k)) next
          orows[[length(orows) + 1]] <- rate(paste0(lab, ": ", sched$VISIT[k]), due_for(k),
                                             adsl$USUBJID %in% d$USUBJID[has_val & d$AVISITN %in% v])
        }
      }
      if (length(orows)) outcomes <- as_table(orows, "Outcome", "Expected")
    }
    list(visits = visits, visit_counts = visit_counts, forms = forms, outcomes = outcomes)
  },

  report = function(cx, result) {
    # Tables in order: visits, forms, primary and secondary outcomes
    by <- if (cx$closed) "Columns show the planned (randomized) group." else "Columns show sites."
    out <- list()
    if (!is.null(result$visits)) out <- c(out, list(block_table(result$visits, title = "Visit completion",
      note = paste("Due: number of visits due in total; the visit window closed by the data date and the participant was still in the study when it opened.",
                   "Other columns: percentage of due visits completed.", by))))
    else out <- c(out, list(block_text("*No visit records in this data version (sv.csv, the visits data set).*", title = "Visits")))
    if (!is.null(result$forms)) out <- c(out, list(block_table(result$forms, title = "Form completion",
      note = paste("Percentage of expected forms received. A form is a data file with records by visit.",
                   if (is.null(result$visits)) "Expected: visits due at which the form is collected." else "Expected: completed visits at which the form is collected.",
                   "Received: at least one record in the form for the participant at that visit.", by))))
    if (!is.null(result$outcomes)) out <- c(out, list(block_table(result$outcomes, title = "Primary and secondary outcome completion",
      note = paste("Percentage of expected assessments received. Expected: participants due for that visit. Received: a non-missing value at that visit.",
                   "Time-to-event outcomes: participants with a record for the outcome. From config/endpoint_dictionary.csv.", by))))
    out
  }
)
