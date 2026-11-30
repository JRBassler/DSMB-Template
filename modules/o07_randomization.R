# =============================================================================
# Optional module O7 - Randomization balance (closed views).
#
# Participants randomized by site and by each stratification factor (strata:
# in config/study_config.yml). Closed views add the study groups, so the DSMB
# can check balance within sites and strata; in the open report it would show
# pooled counts only. The number randomized, total and by site, is on the
# Participant status tab. Switched on with enabled = Y in
# modules/module_list.csv.
# =============================================================================

module <- list(
  description = "Participants randomized by site and stratification factor; in the closed report, balance between study groups.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "SITEID", "RANDDT"))),

  compute = function(cx) {
    # Randomized participants only
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    # Stratification factors: strata: in study_config.yml, always with site
    strata <- intersect(unlist(cx$cfg$strata), names(adsl))
    if (!"SITEID" %in% strata) strata <- c("SITEID", strata)
    # Planned group in closed views; NULL in the open report
    g <- group_col(cx, "efficacy")
    cols <- if (is.null(g)) list(Total = rep(TRUE, nrow(adsl))) else breakdown_cols(cx, adsl, by = g)   # groups + Total, or Total only
    # One table per factor: rows = levels, columns = groups; row percentages in closed views
    tabs <- lapply(strata, function(v) {
      lv <- group_levels(adsl[[v]])
      labs <- if (v == "SITEID") site_name(cx, lv) else value_labels(cx, "adsl", v, lv)
      rows <- setNames(lapply(lv, function(l) adsl[[v]] %in% l), labs)
      out <- data.frame(x = labs, check.names = FALSE, stringsAsFactors = FALSE); names(out) <- var_label(cx, "adsl", v)
      if (v == "SITEID") names(out) <- "Site"
      for (cn in names(cols)) {
        hdr <- if (cn == "Total") paste0("Total (N=", format(nrow(adsl), big.mark = ","), ")") else paste0(cn, " (N=", sum(cols[[cn]]), ")")
        out[[hdr]] <- vapply(rows, function(r) {
          n <- sum(r & cols[[cn]])
          if (cn == "Total") fmt_n_pct(n, nrow(adsl)) else fmt_n_pct(n, sum(r))   # group cells: % of the row
        }, "")
      }
      out
    })
    names(tabs) <- strata

    # Combined strata cells (every stratification factor together)
    cells <- NULL
    if (length(strata) > 1) {
      key <- do.call(paste, c(lapply(strata, function(v) if (v == "SITEID") site_name(cx, adsl[[v]]) else value_labels(cx, "adsl", v, adsl[[v]])), sep = " / "))
      lv <- sort(unique(key))
      cells <- data.frame(Stratum = lv, stringsAsFactors = FALSE)
      names(cells) <- paste(vapply(strata, function(v) if (v == "SITEID") "Site" else var_label(cx, "adsl", v), ""), collapse = " / ")
      if (!is.null(g)) {
        for (gl in group_levels(adsl[[g]])) cells[[gl]] <- vapply(lv, function(k) sum(key == k & adsl[[g]] %in% gl), 1)
        gm <- as.matrix(cells[, -1, drop = FALSE])
        cells$Total <- rowSums(gm)
        cells$`Largest difference` <- apply(gm, 1, function(r) max(r) - min(r))
      } else cells$Randomized <- vapply(lv, function(k) sum(key == k), 1)
    }

    # Cumulative randomized by group over time (closed views)
    over_time <- NULL
    if (!is.null(g)) {
      d <- sort(unique(adsl$RANDDT))
      over_time <- do.call(rbind, lapply(group_levels(adsl[[g]]), function(gl)
        data.frame(date = d, Group = gl, n = vapply(d, function(x) sum(adsl$RANDDT <= x & adsl[[g]] %in% gl), 1))))
      over_time$Group <- factor(over_time$Group, levels = group_levels(adsl[[g]]))
    }
    list(tabs = tabs, strata = strata, cells = cells, over_time = over_time,
         max_diff = if (!is.null(cells) && "Largest difference" %in% names(cells)) max(cells$`Largest difference`) else NA)
  },

  report = function(cx, result) {
    # One table per factor, then the combined strata, then the plot
    note_pct <- if (cx$closed) "Group columns: n (% of the row). Total: n (% of all randomized)." else "n (% of all randomized). Study groups are not shown in the open report."
    out <- lapply(result$strata, function(v) block_table(result$tabs[[v]],
      title = paste("Randomized by", if (v == "SITEID") "site" else tolower(names(result$tabs[[v]])[1])), note = note_pct))
    if (!is.null(result$cells)) out <- c(out, list(block_table(result$cells, title = "Randomized by stratum (all factors combined)",
      note = if (cx$closed) paste0("Largest difference: the gap between the largest and smallest group within the stratum. ",
                                   "The largest gap in any stratum is ", result$max_diff, ".") else NULL)))
    if (!is.null(result$over_time)) {
      # Cumulative randomized by group: lines should rise together if
      # allocation is balanced over time
      p <- ggplot(result$over_time, aes(date, n, colour = Group)) + geom_step(linewidth = 0.8) +
        scale_colour_manual(values = DSMB_COLOURS) + labs(x = NULL, y = "Randomized (cumulative)") + theme_dsmb()
      out <- c(out, list(block_plot(p, title = "Randomized over time by study group", height = 3.4)))
    }
    out
  }
)
