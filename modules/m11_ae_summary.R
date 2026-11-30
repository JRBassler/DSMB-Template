# =============================================================================
# Module 11 - Adverse event summary.
#
# Participants with any AE, a serious AE, a severe AE, a related AE, an AE
# that led to stopping or pausing the intervention, and a fatal AE, with the
# number of events and the number new since the last report; and
# exposure-adjusted event rates (events per 100 participant-years of
# follow-up, from randomization to the end of study, death, or the data date).
# Closed views: by the group participants actually received (TRTA), including
# anyone never treated. Open report: total and by site.
# All AEs in adae are counted (use TRTEMFL upstream to restrict to
# treatment-emergent events if the protocol requires).
# =============================================================================

module <- list(
  description = "Adverse events at a glance: participants and events by type, new since the last report, and rates per 100 participant-years.",
  needs = list(datasets = c("adsl", "adae"), columns = list(adae = c("USUBJID"), adsl = c("USUBJID", "RANDDT"))),

  compute = function(cx) {
    # Randomized participants and their AEs; AE categories (any, serious,
    # severe, related, ...) from ae_categories() in R/app_functions.R
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    ae <- cx$data$adae[cx$data$adae$USUBJID %in% adsl$USUBJID, ]
    cats <- ae_categories(ae, cx$cfg)
    # Columns: actual group received (closed views) or site (open), and Total
    cols <- breakdown_cols(cx, adsl, "safety")
    has_new <- "NEWFL" %in% names(ae) && !is.null(cx$prior)

    ### Participants and events ####
    # Cells: participants n (%) [events]. Site or group cells with a small
    # number of participants are masked in the open report.
    tab <- data.frame(Category = names(cats), stringsAsFactors = FALSE)
    for (cn in names(cols)) {
      ids <- adsl$USUBJID[cols[[cn]]]; N <- length(ids)
      tab[[paste0(cn, " (N=", format(N, big.mark = ","), ")")]] <- vapply(cats, function(sel) {
        s <- sel & ae$USUBJID %in% ids; n <- length(unique(ae$USUBJID[s]))
        if (cn != "Total" && is_small(n, cx)) paste0("<", MIN_CELL_SIZE) else paste0(fmt_n_pct(n, N), " [", format(sum(s), big.mark = ","), "]")
      }, "")
    }
    if (has_new) tab$`New since last report` <- vapply(cats, function(sel) {
      s <- sel & ae$NEWFL %in% "Y"; paste0(length(unique(ae$USUBJID[s])), " [", sum(s), "]") }, "")

    ### Exposure-adjusted event rates ####
    # Events per 100 participant-years. Follow-up: randomization to end of
    # study, death, or the data date.
    fy <- followup_years(adsl, cx$data_as_of)
    py <- vapply(cols, function(i) sum(fy[i]), 1)
    rates <- data.frame(Category = c("Participant-years of follow-up", names(cats)), stringsAsFactors = FALSE)
    for (cn in names(cols)) {
      ids <- adsl$USUBJID[cols[[cn]]]
      rates[[cn]] <- c(formatC(py[[cn]], format = "f", digits = 1, big.mark = ","),
        vapply(cats, function(sel) { e <- sum(sel & ae$USUBJID %in% ids)
          if (cn != "Total" && is_small(e, cx)) paste0("(<", MIN_CELL_SIZE, " events)")   # a rate would reveal a small count
          else if (py[[cn]] > 0) formatC(100 * e / py[[cn]], format = "f", digits = 1) else "-" }, ""))
    }

    ### Plot data: % of participants with each type, by column ####
    # Percentage of participants with each type of AE, by column
    plot_df <- do.call(rbind, lapply(names(cols), function(cn) {
      ids <- adsl$USUBJID[cols[[cn]]]
      data.frame(Column = cn, Category = names(cats),
                 pct = vapply(cats, function(sel) 100 * length(unique(ae$USUBJID[sel & ae$USUBJID %in% ids])) / max(1, length(ids)), 1))
    }))
    # Open report: all participants only. Closed: one bar per group (no Total bar).
    plot_df <- if (cx$closed) plot_df[plot_df$Column != "Total", ] else plot_df[plot_df$Column == "Total", ]
    plot_df$Column <- factor(plot_df$Column, levels = rev(intersect(names(cols), plot_df$Column)))
    plot_df$Category <- factor(plot_df$Category, levels = rev(names(cats)))

    # part(): number of participants with at least one AE in `sel`
    part <- function(sel) length(unique(ae$USUBJID[sel]))
    # kp(): one headline figure for AE category `key` (if present)
    kp <- function(lbl, key) if (!is.null(cats[[key]])) list(value = format(part(cats[[key]]), big.mark = ","), label = lbl,
      sub = paste0(sprintf("%.1f%%", 100 * part(cats[[key]]) / nrow(adsl)), " of randomized; ", format(sum(cats[[key]]), big.mark = ","), " events"))
    kpis <- Filter(Negate(is.null), list(kp("Participants with an AE", "Any adverse event"), kp("With a serious AE", "Serious adverse event"),
      kp("With a severe AE", "Severe adverse event"), kp("With a related AE", "Related adverse event"),
      if (has_new) list(value = format(sum(ae$NEWFL %in% "Y"), big.mark = ","), label = "New AEs since the last report",
                        sub = if (!is.null(cats[["Serious adverse event"]])) paste0(sum(ae$NEWFL %in% "Y" & cats[["Serious adverse event"]]), " serious") else NULL)))
    list(kpis = kpis, tab = tab, rates = rates, plot_df = plot_df)
  },

  report = function(cx, result) {
    by <- if (cx$closed) "Columns show the group participants actually received; Not treated: randomized but never received the intervention." else "Columns show sites."
    # Bar chart: one bar per category (per group in closed views)
    d <- result$plot_df
    p <- ggplot(d, aes(pct, Category, fill = Column)) +
      geom_col(position = position_dodge(width = 0.8), width = 0.75) +
      scale_fill_manual(values = setNames(c(DSMB_COLOURS, DSMB_COLOURS)[seq_along(levels(d$Column))], rev(levels(d$Column))),
                        breaks = rev(levels(d$Column))) +
      scale_x_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.05))) +
      labs(x = "Participants with at least one (%)", y = NULL) + theme_dsmb() + theme(panel.grid.major.y = element_blank())
    if (!cx$closed) p <- p + theme(legend.position = "none")
    list(
      block_kpis(result$kpis, note = paste0("All randomized participants, data as of ", fmt_date(cx$data_as_of, "%d %B %Y"), ".")),
      block_table(result$tab, title = "Participants with adverse events",
        note = paste("n (%) = participants with at least one; [ ] = number of events.", by,
                     ae_rules_text(cx$cfg),
                     "New since last report: events first reported after the previous data version.", small_note(cx))),
      block_plot(p, title = if (cx$closed) "Participants with adverse events by group" else "Participants with adverse events", height = if (cx$closed) 4.2 else 3),
      block_table(result$rates, title = "Adverse events per 100 participant-years",
        note = paste("Events per 100 participant-years of follow-up. Follow-up runs from randomization to the end of study, death, or the data date, whichever came first.", by,
                     if (!cx$closed) paste0("Site rates based on fewer than ", MIN_CELL_SIZE, " events are not shown.") else "")))
  }
)
