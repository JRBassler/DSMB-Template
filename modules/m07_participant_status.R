# =============================================================================
# Module 7 - Participant status.
#
# Study status (on study, completed, discontinued, with reasons) and
# intervention status (never started, ongoing, completed, stopped early, with
# reasons), including people who stopped the intervention but stay in
# follow-up; and expected vs. actual completion of follow-up.
# Closed views: by planned group. Open report: total and by site.
#
# "Expected to have finished follow-up": randomized at least (last scheduled
# visit's target day + its window) days before the data date (visit_schedule:
# in config/study_config.yml).
# =============================================================================

module <- list(
  description = "Where participants are in the study and in the intervention, with reasons, and completion of follow-up so far.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT", "EOSSTT"))),

  compute = function(cx) {
    # Randomized participants only
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    # has(): is column v in adsl?
    has <- function(v) v %in% names(adsl)
    # Columns: planned group (closed views) or site (open report), and Total
    cols <- breakdown_cols(cx, adsl)
    rsn <- function(var, sel) {   # one row per recorded reason, most common first
      if (!has(var)) return(list())
      r <- blank_na(adsl[[var]]); r[sel & is.na(r)] <- "Reason not recorded"
      t <- sort(table(r[sel]), decreasing = TRUE)
      setNames(lapply(names(t), function(k) sel & r %in% k), indent(sentence_case(names(t))))
    }
    ### Study status ####
    # End-of-study status (EOSSTT), with the reasons for discontinuing
    # (DCSREAS) under it. Small counts are masked for the reasons only.
    on <- adsl$EOSSTT %in% "ONGOING"; cm <- adsl$EOSSTT %in% "COMPLETED"; dc <- adsl$EOSSTT %in% "DISCONTINUED"
    srows <- c(list(`On study` = on, `Completed the study` = cm, `Discontinued the study` = dc), rsn("DCSREAS", dc))
    study <- xtab(srows, cols, cx, label = "Study status", small = c(FALSE, FALSE, FALSE, rep(TRUE, length(srows) - 3)))

    ### Intervention status ####
    interv <- NULL
    if (has("EOTSTT")) {
      # Intervention status (EOTSTT) among those who received it
      # (TRTRCVFL), with reasons for never starting (TRTNRRS) and for stopping
      # early (DCTREAS)
      rcv <- if (has("TRTRCVFL")) adsl$TRTRCVFL %in% "Y" else rep(TRUE, nrow(adsl))
      never <- !rcv
      ongo <- rcv & adsl$EOTSTT %in% "ONGOING"; comp <- rcv & adsl$EOTSTT %in% "COMPLETED"
      stop_ <- rcv & adsl$EOTSTT %in% "DISCONTINUED"
      irows <- c(if (has("TRTRCVFL")) c(list(`Never started the intervention` = never), rsn("TRTNRRS", never)),
                 list(`Receiving the intervention` = ongo, `Completed the intervention` = comp, `Stopped the intervention early` = stop_),
                 rsn("DCTREAS", stop_),
                 list(`Stopped early but stayed in follow-up` = stop_ & !dc))
      # Rows not masked by the small-cell rule (the reasons are)
      top <- c("Never started the intervention", "Receiving the intervention", "Completed the intervention",
               "Stopped the intervention early", "Stopped early but stayed in follow-up")
      interv <- xtab(irows, cols, cx, label = "Intervention status", small = !names(irows) %in% top)
    }

    ### Expected vs. actual completion ####
    completion <- NULL
    # Who should have finished follow-up by now: randomized at least the
    # last visit's target day plus its window before the data date
    vs <- cx$cfg$visit_schedule
    if (length(vs)) {
      last <- vs[[which.max(vapply(vs, function(v) as.numeric(v$target_day), 1))]]
      fu_days <- as.numeric(last$target_day) + as.numeric(if (is.null(last$window_after)) 0 else last$window_after)
      exp_end <- adsl$RANDDT + fu_days <= cx$data_as_of
      # mk(): one table row: label, then f() for each column
      mk <- function(label, f) c(label, vapply(cols, f, ""))
      tab <- rbind(
        mk("Randomized", function(i) format(sum(i), big.mark = ",")),
        mk("Expected to have finished follow-up", function(i) fmt_n_pct(sum(i & exp_end), sum(i))),
        mk(indent("Completed the study"), function(i) fmt_n_pct(sum(i & exp_end & cm), sum(i & exp_end))),
        mk(indent("Discontinued the study"), function(i) fmt_n_pct(sum(i & exp_end & dc), sum(i & exp_end))),
        mk(indent("Still on study after the expected end"), function(i) fmt_n_pct(sum(i & exp_end & on), sum(i & exp_end))))
      completion <- as.data.frame(tab, stringsAsFactors = FALSE); names(completion) <- c("", names(cols)); rownames(completion) <- NULL
      completion <- list(table = completion, last = last$VISIT, fu_days = fu_days)
    }

    ### Status over the groups/sites, for the plot ####
    # Percentage on study, completed and discontinued in each column
    grp <- names(cols)
    plot_df <- do.call(rbind, lapply(grp, function(cn) {
      i <- cols[[cn]]; n <- sum(i)
      data.frame(Column = cn, Status = c("On study", "Completed", "Discontinued"),
                 n = c(sum(on & i), sum(cm & i), sum(dc & i)), N = n)
    }))
    plot_df$Column <- factor(plot_df$Column, levels = rev(grp))
    plot_df$Status <- factor(plot_df$Status, levels = c("Discontinued", "On study", "Completed"))
    # Headline figures: on study, completed, discontinued, and stopped the
    # intervention but still followed
    list(study = study, interv = interv, completion = completion, plot_df = plot_df,
         kpis = list(list(value = format(sum(on), big.mark = ","), label = "On study", sub = sprintf("%.1f%% of randomized", 100 * mean(on))),
                     list(value = format(sum(cm), big.mark = ","), label = "Completed the study", sub = sprintf("%.1f%% of randomized", 100 * mean(cm))),
                     list(value = format(sum(dc), big.mark = ","), label = "Discontinued the study", sub = sprintf("%.1f%% of randomized", 100 * mean(dc))),
                     if (has("EOTSTT")) list(value = format(sum(adsl$EOTSTT %in% "DISCONTINUED" & !dc & (if (has("TRTRCVFL")) adsl$TRTRCVFL %in% "Y" else TRUE)), big.mark = ","),
                                             label = "Stopped intervention, still followed", sub = "Stopped the intervention early but stayed in the study")))
  },

  report = function(cx, result) {
    # Stacked bars: status as a percentage of each column
    by <- if (cx$closed) "Columns show the planned (randomized) group." else "Columns show sites."
    d <- result$plot_df; d$pct <- ifelse(d$N > 0, 100 * d$n / d$N, 0)
    p <- ggplot(d, aes(pct, Column, fill = Status)) + geom_col(width = 0.65) +
      scale_fill_manual(values = c(Completed = DSMB_COLOURS[1], `On study` = "#9DBCC6", Discontinued = DSMB_COLOURS[2]),
                        breaks = c("Completed", "On study", "Discontinued")) +
      scale_x_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0.03))) +
      labs(x = "Participants randomized", y = NULL) + theme_dsmb() + theme(panel.grid.major.y = element_blank())
    # Screen and Word layout: headline figures, plot, then the tables
    out <- list(
      block_kpis(Filter(Negate(is.null), result$kpis), note = paste0("All participants, data as of ", fmt_date(cx$data_as_of, "%d %B %Y"), ".")),
      block_plot(p, title = "Study status", height = max(1.8, 0.45 * length(levels(d$Column)) + 1)),
      block_table(result$study, title = "Study status and reasons for discontinuing", note = paste(by, small_note(cx))))
    if (!is.null(result$interv)) out <- c(out, list(block_table(result$interv, title = "Intervention status",
      note = paste("Stopped early but stayed in follow-up: stopped the intervention early and did not discontinue the study.", by, small_note(cx)))))
    if (!is.null(result$completion)) out <- c(out, list(block_table(result$completion$table, title = "Expected and actual completion of follow-up",
      note = paste0("Expected to have finished: randomized at least ", result$completion$fu_days, " days before the data date (the ",
                    result$completion$last, " visit's target day plus its window). Indented rows: percentages of those expected to have finished. ", by))))
    out
  }
)
