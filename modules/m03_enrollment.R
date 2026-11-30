# =============================================================================
# Module 3 - Enrollment (open report only).
#
# Participants randomized over time against the plan, overall and by site.
#   Overall plan: a straight line from the planned start (enrollment:
#     start_date) to the target (enrollment: target_n) at the target enrollment
#     end date (milestones: target_enrollment_end).
#   Site plan: from each site's activation date (config/sites.csv ACTIVDT) to
#     its own target (TARGETN) at the same target end date.
# =============================================================================

module <- list(
  description = "Participants randomized over time compared with the plan, overall and by site.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "SITEID", "RANDDT"))),

  compute = function(cx) {
    # Randomized participants only
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    asof <- cx$data_as_of
    # The plan: target number, start date, and target end date (from
    # milestones:, or the start plus planned_months)
    en <- cx$cfg$enrollment; ms <- cx$cfg$milestones
    target_n <- suppressWarnings(as.numeric(en$target_n))
    start <- as.Date(as.character(if (!is.null(en$start_date)) en$start_date else min(adsl$RANDDT)))
    end_t <- if (!is.null(ms$target_enrollment_end) && nzchar(as.character(ms$target_enrollment_end)))
      as.Date(as.character(ms$target_enrollment_end)) else start + round(as.numeric(en$planned_months) * 30.4375)
    # ramp(): planned cumulative enrollment on date d, rising linearly from 0
    # at `from` to n at `to`
    ramp <- function(d, from, to, n) n * pmin(1, pmax(0, as.numeric(d - from) / max(1, as.numeric(to - from))))

    ### Overall: actual vs planned, weekly ####
    # Plot to the data date, or to a little after enrollment ended once the target is reached
    plot_end <- if (!is.na(target_n) && nrow(adsl) >= target_n) min(asof, max(max(adsl$RANDDT), end_t) + 45) else asof
    # One point per week: cumulative randomized and planned
    days <- seq(min(start, min(adsl$RANDDT)), plot_end, by = "week"); if (tail(days, 1) < plot_end) days <- c(days, plot_end)
    curve <- data.frame(date = days, Actual = vapply(days, function(d) sum(adsl$RANDDT <= d), 1),
                        Planned = if (is.na(target_n)) NA_real_ else ramp(days, start, end_t, target_n))
    # Randomized so far, and how many the plan expected by the data date
    n_now <- nrow(adsl)
    planned_now <- if (is.na(target_n)) NA else round(ramp(asof, start, end_t, target_n))

    ### Sites ####
    # Sites from config/sites.csv (or the sites seen in the data)
    st <- cx$sites; if (is.null(st)) st <- data.frame(SITEID = sort(unique(adsl$SITEID)))
    st <- st[st$SITEID %in% unique(c(adsl$SITEID, st$SITEID)), , drop = FALSE]
    has_act <- "ACTIVDT" %in% names(st); has_tgt <- "TARGETN" %in% names(st)
    by_site <- data.frame(Site = site_name(cx, st$SITEID), stringsAsFactors = FALSE)
    if (has_act) by_site$Activated <- fmt_date(st$ACTIVDT)
    if (has_tgt) by_site$Target <- format(st$TARGETN, big.mark = ",")
    n_site <- vapply(st$SITEID, function(s) sum(adsl$SITEID == s), 1)
    by_site$Randomized <- format(n_site, big.mark = ",")
    # Expected by now: each site's target spread evenly from its activation
    # date to the target end date (0 for sites not yet active)
    exp_site <- if (has_act && has_tgt) round(ramp(asof, st$ACTIVDT, end_t, st$TARGETN)) else rep(NA, nrow(st))
    exp_site[has_act & !is.na(st$ACTIVDT) & st$ACTIVDT > asof] <- 0
    if (has_tgt) by_site$`% of target` <- ifelse(st$TARGETN > 0, sprintf("%.0f%%", 100 * n_site / st$TARGETN), "")
    if (has_act && has_tgt) {
      by_site$`Expected by now` <- format(exp_site, big.mark = ",")
      dif <- n_site - exp_site
      by_site$Difference <- ifelse(dif > 0, paste0("+", dif), as.character(dif))
    }
    by_site$`First randomized` <- vapply(st$SITEID, function(s) fmt_date(suppressWarnings(min(adsl$RANDDT[adsl$SITEID == s]))), "")
    # "All sites" row at the bottom
    tot <- by_site[1, , drop = FALSE]; tot[1, ] <- ""
    tot$Site <- "All sites"; tot$Randomized <- format(n_now, big.mark = ",")
    if (has_tgt) { tot$Target <- format(sum(st$TARGETN), big.mark = ","); tot$`% of target` <- sprintf("%.0f%%", 100 * n_now / sum(st$TARGETN)) }
    if (has_act && has_tgt) { tot$`Expected by now` <- format(sum(exp_site), big.mark = ","); d <- n_now - sum(exp_site); tot$Difference <- ifelse(d > 0, paste0("+", d), as.character(d)) }
    tot$`First randomized` <- fmt_date(min(adsl$RANDDT))
    by_site <- rbind(by_site, tot)

    # Weekly curves per site, starting at its activation date
    site_curves <- do.call(rbind, lapply(seq_len(nrow(st)), function(i) {
      s <- st$SITEID[i]; d0 <- if (has_act && !is.na(st$ACTIVDT[i])) st$ACTIVDT[i] else min(days)
      dd <- days[days >= min(d0, min(days))]
      data.frame(Site = site_name(cx, s), date = dd, Actual = vapply(dd, function(d) sum(adsl$SITEID == s & adsl$RANDDT <= d), 1),
                 Planned = if (has_act && has_tgt) ramp(dd, d0, end_t, st$TARGETN[i]) else NA_real_)
    }))

    ### By month ####
    # Randomized per calendar month: one row per site, then All sites (the
    # month's total) and Cumulative (the running total); one column per month,
    # then Cumulative (each row's total to date)
    mon <- format(adsl$RANDDT, "%Y-%m")
    months <- format(seq(as.Date(paste0(min(mon), "-01")), as.Date(paste0(max(mon), "-01")), by = "month"), "%Y-%m")
    # cnt: sites x months
    cnt <- t(matrix(vapply(st$SITEID, function(s) vapply(months, function(m) sum(mon == m & adsl$SITEID == s), 1), numeric(length(months))),
                    nrow = length(months)))
    all_sites <- colSums(cnt)
    by_month <- data.frame(Site = c(site_name(cx, st$SITEID), "All sites", "Cumulative"), stringsAsFactors = FALSE)
    for (j in seq_along(months))
      by_month[[format(as.Date(paste0(months[j], "-01")), "%b %Y")]] <- c(cnt[, j], all_sites[j], sum(all_sites[seq_len(j)]))
    by_month$Cumulative <- c(rowSums(cnt), sum(all_sites), sum(all_sites))

    ### Headline figures ####
    # Recent pace: randomizations per month over the last ENROLL_RATE_DAYS days
    # (R/settings.R)
    last_n <- sum(adsl$RANDDT > asof - ENROLL_RATE_DAYS)
    rate <- last_n / (ENROLL_RATE_DAYS / 30.4375)
    # Projected end: the date the target was reached, or the date it would
    # be reached at the recent pace
    reached <- !is.na(target_n) && n_now >= target_n
    end_txt <- if (reached) list(value = fmt_date(sort(adsl$RANDDT)[target_n]), label = "Target reached",
                                 sub = paste0("Target date ", fmt_date(end_t)))
      else if (rate > 0 && !is.na(target_n)) list(value = fmt_date(asof + ceiling((target_n - n_now) / (rate / 30.4375))),
                                 label = "Projected to reach target", sub = paste0("At the last ", ENROLL_RATE_DAYS, " days' pace; target date ", fmt_date(end_t)))
      else list(value = "-", label = "Projected to reach target", sub = paste0("No randomizations in the last ", ENROLL_RATE_DAYS, " days"))
    # Sites active on the data date (activated and not yet closed)
    active <- if (has_act) sum(!is.na(st$ACTIVDT) & st$ACTIVDT <= asof & (if ("CLOSEDT" %in% names(st)) is.na(st$CLOSEDT) | st$CLOSEDT > asof else TRUE)) else NA
    kpis <- list(
      list(value = format(n_now, big.mark = ","), label = "Randomized",
           sub = if (!is.na(target_n)) paste0(sprintf("%.0f%%", 100 * n_now / target_n), " of the target (", format(target_n, big.mark = ","), ")")),
      list(value = if (is.na(planned_now)) "-" else { d <- n_now - planned_now; if (d >= 0) paste0("+", d) else as.character(d) },
           label = "Compared with plan", sub = if (!is.na(planned_now)) paste0(format(planned_now, big.mark = ","), " planned by the data date")),
      if (reached) list(value = sprintf("%.1f", as.numeric(sort(adsl$RANDDT)[target_n] - min(adsl$RANDDT)) / 30.4375), label = "Months to reach the target",
                        sub = paste0("From the first randomization (", fmt_date(min(adsl$RANDDT)), ")"))
      else list(value = sprintf("%.0f", rate), label = paste0("Per month, last ", ENROLL_RATE_DAYS, " days"), sub = paste0(last_n, " randomized in the last ", ENROLL_RATE_DAYS, " days")),
      end_txt)
    if (!is.na(active)) kpis <- append(kpis, list(list(value = paste0(active, " of ", nrow(st)), label = "Sites active",
                                                       sub = "Activated on or before the data date")), 1)
    list(kpis = kpis, curve = curve, by_site = by_site, site_curves = site_curves, by_month = by_month,
         target_n = target_n, end_t = end_t, asof = asof)
  },

  report = function(cx, result) {
    cv <- result$curve
    # Cumulative enrollment: actual (steps) against planned (dashed), with
    # the target as a horizontal line
    long <- rbind(data.frame(date = cv$date, n = cv$Actual, what = "Randomized"),
                  if (!all(is.na(cv$Planned))) data.frame(date = cv$date, n = cv$Planned, what = "Planned"))
    p1 <- ggplot(long, aes(date, n, colour = what, linetype = what)) +
      geom_step(data = long[long$what == "Randomized", ], linewidth = 0.9) +
      geom_line(data = long[long$what == "Planned", ], linewidth = 0.6) +
      scale_colour_manual(values = c(Randomized = DSMB_COLOURS[1], Planned = "#8592A1")) +
      scale_linetype_manual(values = c(Randomized = "solid", Planned = "22")) +
      scale_y_continuous(labels = function(x) format(x, big.mark = ",")) +
      labs(x = NULL, y = "Participants randomized (cumulative)") + theme_dsmb()
    if (!is.na(result$target_n)) p1 <- p1 + geom_hline(yintercept = result$target_n, colour = "#B9C2CD", linewidth = 0.4) +
      annotate("text", x = min(cv$date), y = result$target_n, label = paste("Target", format(result$target_n, big.mark = ",")),
               hjust = 0, vjust = -0.5, size = 3, colour = "#5A6574")

    # The same, one small panel per site
    sc <- result$site_curves
    sl <- rbind(data.frame(Site = sc$Site, date = sc$date, n = sc$Actual, what = "Randomized"),
                if (!all(is.na(sc$Planned))) data.frame(Site = sc$Site, date = sc$date, n = sc$Planned, what = "Planned"))
    p2 <- ggplot(sl, aes(date, n, colour = what, linetype = what)) +
      geom_step(data = sl[sl$what == "Randomized", ], linewidth = 0.8) +
      geom_line(data = sl[sl$what == "Planned", ], linewidth = 0.5) +
      facet_wrap(~ Site, scales = "free_y") +
      scale_colour_manual(values = c(Randomized = DSMB_COLOURS[1], Planned = "#8592A1")) +
      scale_linetype_manual(values = c(Randomized = "solid", Planned = "22")) +
      scale_x_date(date_labels = "%b %y") + labs(x = NULL, y = "Randomized (cumulative)") + theme_dsmb(9)

    # Screen and Word layout: headline figures, the overall curve, the
    # site table and panels, and counts by month
    list(
      block_kpis(result$kpis, note = paste0("Data as of ", fmt_date(cx$data_as_of, "%d %B %Y"), ".")),
      block_plot(p1, title = "Cumulative enrollment",
                 note = paste0("Planned: a straight line from the planned start to the target by the target enrollment end date (",
                               fmt_date(result$end_t), "), from config/study_config.yml.")),
      block_table(result$by_site, title = "Enrollment by site",
                  note = "Expected by now: each site's target spread evenly from its activation date to the target enrollment end date (config/sites.csv)."),
      block_plot(p2, title = "Enrollment by site", height = 4.5, note = "Dashed: the site's expected enrollment, as in the table above."),
      # One column per month: scrolls sideways on screen; in Word, landscape
      # pages and at most 13 columns after Site per table
      block_table(result$by_month, title = "Randomized by month", landscape = ncol(result$by_month) > 8, split_cols = 13,
                  note = "All sites: randomized that month. Cumulative row: randomized up to the end of that month. Cumulative column: each row's total to date."))
  }
)
