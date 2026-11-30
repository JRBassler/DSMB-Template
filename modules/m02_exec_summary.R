# =============================================================================
# Module 2 - Executive summary.
#
# Study status, safety, and protocol deviations in brief, each compared with
# the previous report, plus the written summary from the report text
# (executive_summary: in reports/<version>/open.yml). Closed views add results by
# study group and the closed-report text (reports/<version>/closed/closed.yml).
#
# Totals are never suppressed. Results by group appear only in the closed
# report, which the DSMB alone receives.
# =============================================================================

module <- list(
  description = "Study status, safety, and protocol deviations at a glance, with changes since the last report.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),

  compute = function(cx) {
    # Group columns: planned arm (efficacy) and actual arm (safety) in closed
    # views; NULL in the open report.
    g_eff <- group_col(cx, "efficacy"); g_saf <- group_col(cx, "safety")
    # has(): does df have rows and all these columns?
    has <- function(df, cols) !is.null(df) && nrow(df) > 0 && all(cols %in% names(df))

    ### Study status: one function, run on this version and on the previous one ####
    # status_counts(): one count per measure (sites active, screened,
    # consented, randomized, on study, completed, ...) for the data `d`
    # as of `cutoff`. Measures whose column is missing are left out.
    status_counts <- function(d, cutoff) {
      adsl <- d$adsl; scr <- d$screening; s <- list()
      if (!is.null(cx$sites) && nrow(cx$sites) && "ACTIVDT" %in% names(cx$sites))
        s[["Sites activated"]] <- sum(as.Date(cx$sites$ACTIVDT) <= cutoff, na.rm = TRUE)
      if (has(scr, "SCRNDT")) s[["Screened"]] <- nrow(scr)
      if (has(scr, "RFICDT")) s[["Consented"]] <- sum(!is.na(scr$RFICDT))
      s[["Randomized"]] <- sum(!is.na(adsl$RANDDT))
      if ("TRTRCVFL" %in% names(adsl)) s[["Received any intervention"]] <- sum(adsl$TRTRCVFL %in% "Y")
      if ("EOSSTT" %in% names(adsl)) {
        s[["On study"]] <- sum(adsl$EOSSTT %in% "ONGOING")
        s[["Completed study"]] <- sum(adsl$EOSSTT %in% "COMPLETED")
        s[["Discontinued study"]] <- sum(adsl$EOSSTT %in% "DISCONTINUED")
      }
      if ("EOTSTT" %in% names(adsl)) s[["Stopped intervention early"]] <- sum(adsl$EOTSTT %in% "DISCONTINUED")
      if ("DTHFL" %in% names(adsl)) s[["Deaths"]] <- sum(adsl$DTHFL %in% "Y")
      unlist(s)
    }
    # This version, and the previous one for the "Change" column
    now <- status_counts(cx$data, cx$data_as_of)
    before <- if (!is.null(cx$prior)) status_counts(cx$prior, cx$prior_version$data_as_of) else NULL
    adsl <- cx$data$adsl
    n_rand <- now[["Randomized"]]
    # Measures counted after randomization: shown as n (%) of randomized
    post <- c("Received any intervention", "On study", "Completed study", "Discontinued study", "Stopped intervention early", "Deaths")
    status <- data.frame(Measure = names(now), stringsAsFactors = FALSE)
    if (!is.null(g_eff)) {   # closed views: participants by planned group
      # Each measure as a logical vector over adsl, to split by group
      rule <- list(`Received any intervention` = adsl$TRTRCVFL %in% "Y", `On study` = adsl$EOSSTT %in% "ONGOING",
                   `Completed study` = adsl$EOSSTT %in% "COMPLETED", `Discontinued study` = adsl$EOSSTT %in% "DISCONTINUED",
                   `Stopped intervention early` = adsl$EOTSTT %in% "DISCONTINUED", `Deaths` = adsl$DTHFL %in% "Y")
      for (g in group_levels(adsl[[g_eff]])) {
        inc <- adsl[[g_eff]] %in% g; ng <- sum(inc)
        status[[paste0(g, " (N=", ng, ")")]] <- vapply(names(now), function(m)
          if (m == "Randomized") as.character(ng) else if (m %in% names(rule) && m %in% post) fmt_n_pct(sum(rule[[m]] & inc), ng) else "", "")
      }
    }
    # Total column, then the previous report and the change since it
    status[["Total"]] <- vapply(names(now), function(m) if (m %in% post) fmt_n_pct(now[[m]], n_rand) else format(now[[m]], big.mark = ","), "")
    if (!is.null(before)) {
      prev <- before[names(now)]
      status[["Previous report"]] <- ifelse(is.na(prev), "", format(prev, big.mark = ","))
      ch <- now - prev
      status[["Change"]] <- ifelse(is.na(ch), "", ifelse(ch > 0, paste0("+", format(ch, big.mark = ",", trim = TRUE)), format(ch, big.mark = ",", trim = TRUE)))
    }

    ### Safety: participants with an event (n, %) and number of events ####
    safety <- NULL
    ae <- cx$data$adae
    grp_list <- function(g) {   # named list of logical vectors over adsl: groups, then Total
      out <- list()
      if (!is.null(g)) for (lv in group_levels(adsl[[g]])) out[[lv]] <- adsl[[g]] %in% lv
      out[["Total"]] <- rep(TRUE, nrow(adsl)); out
    }
    if (!is.null(ae)) {
      # Columns: actual group (closed views) and Total. Rows: any AE, any
      # serious AE, and deaths. Cells: participants n (%) [events].
      cols <- grp_list(g_saf)
      ae_rows <- list(`Any adverse event` = rep(TRUE, nrow(ae)))
      if ("AESER" %in% names(ae)) ae_rows[["Any serious adverse event"]] <- ae$AESER %in% "Y"
      safety <- data.frame(Event = c(names(ae_rows), if ("DTHFL" %in% names(adsl)) "Death"), stringsAsFactors = FALSE)
      for (cn in names(cols)) {
        ids <- adsl$USUBJID[cols[[cn]]]; N <- length(ids)
        v <- vapply(ae_rows, function(r) { sel <- r & ae$USUBJID %in% ids
          paste0(fmt_n_pct(length(unique(ae$USUBJID[sel])), N), " [", sum(sel), "]") }, "")
        if ("DTHFL" %in% names(adsl)) v <- c(v, fmt_n_pct(sum(adsl$DTHFL[cols[[cn]]] %in% "Y"), N))
        safety[[paste0(cn, " (N=", N, ")")]] <- v
      }
      # New since the last report: participants [events] flagged NEWFL
      if ("NEWFL" %in% names(ae) && !is.null(cx$prior)) {
        v <- vapply(ae_rows, function(r) { sel <- r & ae$NEWFL %in% "Y"
          paste0(length(unique(ae$USUBJID[sel])), " [", sum(sel), "]") }, "")
        if ("DTHFL" %in% names(adsl)) v <- c(v, as.character(sum(adsl$DTHNEWFL %in% "Y")))
        safety[["New since last report"]] <- v
      }
    }

    ### Protocol deviations ####
    deviations <- NULL
    dv <- cx$data$addv
    if (!is.null(dv)) {
      # Columns: planned group (closed views) and Total. Rows: all
      # deviations, then one row per category (DVCAT).
      cols <- grp_list(g_eff)
      dv_rows <- list(`All deviations` = rep(TRUE, nrow(dv)))
      if ("DVCAT" %in% names(dv)) for (k in sort(unique(stats::na.omit(dv$DVCAT)))) dv_rows[[paste0(sentence_case(k), " deviations")]] <- dv$DVCAT %in% k
      deviations <- data.frame(Deviations = names(dv_rows), stringsAsFactors = FALSE)
      for (cn in names(cols)) {
        ids <- adsl$USUBJID[cols[[cn]]]; N <- length(ids)
        deviations[[paste0(cn, " (N=", N, ")")]] <- vapply(dv_rows, function(r) { sel <- r & dv$USUBJID %in% ids
          paste0(fmt_n_pct(length(unique(dv$USUBJID[sel])), N), " [", sum(sel), "]") }, "")
      }
      if ("NEWFL" %in% names(dv) && !is.null(cx$prior))
        deviations[["New since last report"]] <- vapply(dv_rows, function(r) { sel <- r & dv$NEWFL %in% "Y"
          paste0(length(unique(dv$USUBJID[sel])), " [", sum(sel), "]") }, "")
    }
    ### Headline figures (all participants) ####
    # big(): a number with thousands separators
    big <- function(x) format(x, big.mark = ",")
    # pct(): x as a percentage of d, one decimal
    pct <- function(x, d) if (d > 0) sprintf("%.1f%%", 100 * x / d) else ""
    # Headline figures: randomized (and % of target), on study or
    # completed, participants with an AE and an SAE, and deaths.
    target_n <- suppressWarnings(as.integer(cx$cfg$enrollment$target_n))
    kpis <- list(list(value = big(n_rand), label = "Randomized",
                      sub = if (!is.na(target_n)) paste0(sprintf("%.0f%%", 100 * n_rand / target_n), " of the target (", big(target_n), ")") else NULL))
    if ("On study" %in% names(now)) kpis[[length(kpis) + 1]] <- if (now[["On study"]] > 0)
      list(value = big(now[["On study"]]), label = "On study", sub = paste0(big(now[["Completed study"]]), " completed, ", big(now[["Discontinued study"]]), " discontinued"))
      else list(value = big(now[["Completed study"]]), label = "Completed study", sub = paste0(pct(now[["Completed study"]], n_rand), "; ", big(now[["Discontinued study"]]), " discontinued"))
    if (!is.null(ae)) {
      new_ae <- if ("NEWFL" %in% names(ae)) sum(ae$NEWFL %in% "Y") else NA
      kpis[[length(kpis) + 1]] <- list(value = big(length(unique(ae$USUBJID))), label = "Participants with an AE",
        sub = paste0(big(nrow(ae)), " events", if (!is.na(new_ae)) paste0(", ", big(new_ae), " new")))
      if ("AESER" %in% names(ae)) kpis[[length(kpis) + 1]] <- list(value = big(length(unique(ae$USUBJID[ae$AESER %in% "Y"]))),
        label = "Participants with an SAE", sub = paste0(big(sum(ae$AESER %in% "Y")), " events"))
    }
    if ("Deaths" %in% names(now)) kpis[[length(kpis) + 1]] <- list(value = big(now[["Deaths"]]), label = "Deaths",
      sub = if ("DTHNEWFL" %in% names(adsl)) paste0(sum(adsl$DTHNEWFL %in% "Y"), " since the last report") else NULL)

    # Everything report() needs, plus a sentence saying what "change" is
    # compared with
    list(kpis = kpis, status = status, safety = safety, deviations = deviations,
         prior_text = if (is.null(cx$prior_version)) "This is the first report; there is no previous report to compare with."
                      else paste0("Changes are since the previous report (", cx$prior_version$label, ", data as of ",
                                  fmt_date(cx$prior_version$data_as_of, "%d %B %Y"), ")."))
  },

  report = function(cx, result) {
    # Notes shared by several tables
    by_grp <- if (cx$closed) " Columns by study group show planned (randomized) group." else ""
    nev <- "n (%) = participants with at least one; [ ] = number of events."
    # Open session: headline figures, then each table followed by the
    # study team's comments (text_or_reminder() shows a reminder on screen
    # when the text has not been written).
    out <- list(
      narrative_notice(cx),
      block_kpis(result$kpis, note = paste0("All participants, data as of ", fmt_date(cx$data_as_of, "%d %B %Y"), ". ", result$prior_text)),
      text_or_reminder(cx, "Overview since the last meeting", "executive_summary", "overview_since_last_meeting"),
      block_table(result$status, title = "Study status",
                  note = paste0("Percentages are of participants randomized.", by_grp, " Sites activated: by the data date, from config/sites.csv.")),
      if (!is.null(result$safety)) block_table(result$safety, title = "Safety summary",
                  note = paste0(nev, " All adverse events reported in the adae data set.", if (cx$closed) " Columns show the group participants actually received (safety analysis)." else "",
                                " New since last report: events first reported after the previous data version.")),
      text_or_reminder(cx, "Summary", "executive_summary", "safety_summary_comment"),
      if (!is.null(result$deviations)) block_table(result$deviations, title = "Protocol deviations", note = paste0(nev, by_grp)),
      text_or_reminder(cx, "Deviations: action taken", "executive_summary", "deviations_action_taken"),
      text_or_reminder(cx, "Protocol changes since the last meeting", "executive_summary", "protocol_changes"),
      text_or_reminder(cx, "Stopping rules and interim monitoring", "executive_summary", "stopping_rules"))
    # Closed views also show the closed-session text (closed/closed.yml).
    if (cx$closed) out <- c(out, list(
      narrative_notice(cx, closed = TRUE),
      text_or_reminder(cx, "Closed report summary", "closed_summary", closed = TRUE),
      text_or_reminder(cx, "Safety by study group: comments", "safety_comments", closed = TRUE),
      text_or_reminder(cx, "Efficacy by study group: comments", "efficacy_comments", closed = TRUE),
      text_or_reminder(cx, "Notes for the DSMB", "notes_for_board", closed = TRUE)))
    Filter(Negate(is.null), out)
  }
)
