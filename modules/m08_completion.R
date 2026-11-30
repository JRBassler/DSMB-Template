# =============================================================================
# Module 8 - Visit and outcome completion.
#
# Visits: for each planned visit (visit_schedule: in config/study_config.yml),
#   due   = the visit window has closed by the data date (randomization date +
#           target_day + window_after), and the participant had not left the
#           study before the window opened;
#   done  = a visit record with SVOCCUR = Y (sv.csv);
#   in window = done within target_day - window_before to target_day + window_after.
# Outcomes: for each outcome in config/endpoint_dictionary.csv, primary first,
#   assessments expected (participants due for that visit) vs. received (a
#   non-missing value at that visit). Time-to-event outcomes: participants
#   with a record for the outcome.
# Closed views: by planned group. Open report: total, and by site for visits.
# =============================================================================

module <- list(
  description = "Planned visits due and completed, and outcome assessments expected and received, primary outcome first.",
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
    # Visit records (sv.csv) and the columns to break down by
    sv <- cx$data$sv
    cols <- breakdown_cols(cx, adsl)
    # cnt(): a count, with the small-cell rule applied
    cnt <- function(n) if (is_small(n, cx)) paste0("<", MIN_CELL_SIZE) else format(n, big.mark = ",")

    ### Visits ####
    visits <- NULL; by_col <- NULL
    if (!is.null(sv) && nrow(sv) && all(c("VISITNUM", "SVOCCUR") %in% names(sv))) {
      # For each planned visit: due, completed (SVOCCUR = Y), completed
      # within the window (if visit dates are given), and missed with reasons
      # (SVREASOC)
      rows <- list(); bc <- list()
      for (k in seq_len(nrow(sched))) {
        s <- sched[k, ]; due <- due_for(k)
        rec <- sv[sv$VISITNUM == s$VISITNUM, , drop = FALSE]
        done_ids <- rec$USUBJID[rec$SVOCCUR %in% "Y"]
        done <- due & adsl$USUBJID %in% done_ids
        inwin <- rep(NA, nrow(adsl))
        if ("SVSTDTC" %in% names(rec)) {
          dt <- rec[rec$SVOCCUR %in% "Y", ]$SVSTDTC[match(adsl$USUBJID, rec$USUBJID[rec$SVOCCUR %in% "Y"])]
          inwin <- done & !is.na(dt) & dt >= adsl$RANDDT + s$day - s$before & dt <= adsl$RANDDT + s$day + s$after
        }
        missed <- due & !done
        why <- if ("SVREASOC" %in% names(rec)) blank_na(rec$SVREASOC[match(adsl$USUBJID[missed], rec$USUBJID)]) else rep(NA, sum(missed))
        why[is.na(why)] <- "No reason recorded"
        t <- sort(table(why), decreasing = TRUE)
        rows[[k]] <- data.frame(Visit = s$VISIT, `Target day` = paste0(s$day, if (s$before + s$after > 0) paste0(" (-", s$before, "/+", s$after, ")") else ""),
          Due = format(sum(due), big.mark = ","), Completed = fmt_n_pct(sum(done), sum(due)),
          `In window` = if (all(is.na(inwin))) "" else fmt_n_pct(sum(inwin, na.rm = TRUE), sum(done)),
          Missed = format(sum(missed), big.mark = ","),
          `Reasons missed` = if (sum(missed)) paste0(sentence_case(names(t)), " (", vapply(as.integer(t), cnt, ""), ")", collapse = "; ") else "",
          check.names = FALSE, stringsAsFactors = FALSE)
        # Completed / due by group (closed) or by site (open)
        bc[[k]] <- c(Visit = s$VISIT, vapply(names(cols), function(cn) {
          i <- cols[[cn]]; d <- sum(due & i); n <- sum(done & i)
          if (d == 0) "-" else paste0(format(n, big.mark = ","), "/", format(d, big.mark = ","), " (", sprintf("%.1f%%", 100 * n / d), ")")
        }, ""))
      }
      visits <- do.call(rbind, rows)
      by_col <- as.data.frame(do.call(rbind, bc), stringsAsFactors = FALSE, check.names = FALSE)
    }

    ### Outcomes ####
    # Outcome assessments expected and received, from the endpoint
    # dictionary, primary outcomes first. Group columns in closed views.
    ep <- cx$endpts
    outcomes <- NULL
    if (!is.null(ep) && nrow(ep)) {
      lvl_order <- c("PRIMARY", "SECONDARY", "EXPLORATORY", "SAFETY")
      ep <- ep[order(match(toupper(ep$LEVEL), lvl_order, nomatch = 9), suppressWarnings(as.numeric(ep$ORDER))), ]
      g <- group_col(cx, "efficacy")
      gcols <- if (is.null(g)) list() else breakdown_cols(cx, adsl, by = g, total = FALSE)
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
        # mk(): one row: outcome, visit, number expected, number received (n, %),
        # and received by group
        mk <- function(vlabel, expected, got) {
          r <- data.frame(Outcome = ep$PARAM[e], Level = sentence_case(ep$LEVEL[e]), Visit = vlabel,
                          Expected = format(sum(expected), big.mark = ","), Received = fmt_n_pct(sum(got & expected), sum(expected)),
                          check.names = FALSE, stringsAsFactors = FALSE)
          for (gn in names(gcols)) r[[paste0(gn, ": received")]] <- fmt_n_pct(sum(got & expected & gcols[[gn]]), sum(expected & gcols[[gn]]))
          r
        }
        # Time-to-event outcomes (or no visits listed): one row for the whole
        # follow-up. Otherwise one row per visit, expected = due for that visit.
        if (toupper(ep$TYPE[e]) == "TTE" || all(is.na(vis))) {
          got <- adsl$USUBJID %in% d$USUBJID[has_val]
          orows[[length(orows) + 1]] <- mk("Whole follow-up", rep(TRUE, nrow(adsl)), got)
        } else for (v in vis) {
          k <- match(v, sched$VISITNUM)
          if (is.na(k)) next
          expected <- due_for(k)
          got <- adsl$USUBJID %in% d$USUBJID[has_val & d$AVISITN %in% v]
          orows[[length(orows) + 1]] <- mk(sched$VISIT[k], expected, got)
        }
      }
      if (length(orows)) outcomes <- do.call(rbind, orows)
    }
    list(visits = visits, by_col = by_col, outcomes = outcomes)
  },

  report = function(cx, result) {
    # Tables in order: visits, visits by column, outcome assessments
    out <- list()
    if (!is.null(result$visits)) {
      out <- c(out, list(block_table(result$visits, title = "Visits due and completed",
        note = paste("Due: the visit window closed by the data date and the participant was still in the study when it opened.",
                     "In window: percentage of completed visits. Target day: days from randomization (window before/after).", small_note(cx)))))
      out <- c(out, list(
        block_table(result$by_col, title = if (cx$closed) "Visits completed by study group" else "Visits completed by site",
                    note = "Completed / due (%).")))
    } else out <- c(out, list(block_text("*No visit records (sv.csv) in this data version.*", title = "Visits")))
    if (!is.null(result$outcomes)) out <- c(out, list(block_table(result$outcomes, title = "Outcome assessments expected and received",
      note = paste("Expected: participants due for that visit (as above). Received: a non-missing value at that visit.",
                   "Time-to-event outcomes: participants with a record for the outcome.",
                   "Outcomes are listed by level (primary first), from config/endpoint_dictionary.csv."))))
    out
  }
)
