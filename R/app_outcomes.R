# =============================================================================
# app_outcomes.R - summaries of outcomes
#
# Used by the Primary, Secondary and Exploratory outcomes modules through
# outcome_report(). One function per outcome type in
# config/endpoint_dictionary.csv (TYPE = tte, continuous, binary,
# categorical, ordinal); each returns report blocks.
#
# Every outcome is shown for all participants, then (when switched on in the
# Display options panel, or by the defaults in R/settings.R) by site and, in
# the closed report, by study group. The open report never shows study groups.
#
#   Time to event: summary table with the Kaplan-Meier median (Kaplan & Meier,
#     1958); a Kaplan-Meier or a cumulative incidence curve (panel /
#     TTE_CURVE) with the number at risk lined up under its time axis; 
#     log-rank test across sites or groups.
#   Continuous: n, mean, SD, median, IQR by visit; violin plots; mean with
#     95% CI by visit when assessed at more than one visit; t-test (two
#     groups; Welch, 1947) or one-way linear model F test (three or more).
#   Binary, categorical, ordinal: counts and percentages by visit; percentage
#     with 95% Wilson CI by visit when assessed at more than one visit;
#     Pearson chi-square test, or for ordinal outcomes the
#     Cochran-Mantel-Haenszel mean score test.
#   P-values appear only when switched on (SHOW_P_VALUES / panel), inside
#   tables already shown: the comparison table when there is one, otherwise
#   a p-value column of the summary table.
#
# Closed report, by study group: each group is also compared with the
# reference group (REFFL = Y in config/arms.csv; in the coded view, the first
# coded group, so the reference never hints at which code is the control
# arm): hazard ratio, difference in mean change from baseline
# (Welch 95% CI), risk difference. Exploratory outcomes are descriptive only:
# no comparisons and no p-values. CIs and p-values are nominal: not adjusted 
# for repeated looks at the data or for multiple outcomes.
#
# =============================================================================

### Display options (shared by the Primary, Secondary and Exploratory tabs) ####
# Shown in the Display options panel on those tabs (R/app_options.R); defaults
# from R/settings.R. A module uses them with `options = OUTCOME_OPTIONS`.
OUTCOME_OPTIONS <- list(
  set = "outcomes", title = "Outcome display",
  lead = "For the outcome tabs only. Reports built in the Report tab use the same choices.",
  groups = list(
    list(label = "Show each outcome", items = list(
      opt_fixed("For all participants (always)"),
      opt_check("by_site", "By site", 
                default = OUTCOME_BY_SITE),
      opt_check("by_group", "By study group", 
                default = OUTCOME_BY_GROUP,
                sub = "Closed report only; the open report is always pooled.", 
                closed_only = TRUE))),
    list(label = "Statistics", tab_notes = TRUE, items = list(
      opt_check("p_values", "Show p-values", 
                default = SHOW_P_VALUES, sub = "Nominal, added to the tables already shown."))),
    list(items = list(
      opt_choice("curve", "Time-to-event curve", c("Kaplan-Meier" = "km", "Cumulative incidence" = "cif"),
                 default = if (identical(TTE_CURVE, "cif")) "cif" else "km", style = "segmented")))))

### Small statistical helpers ####
# wilson_ci(): Wilson score 95% interval for x events out of n (as a proportion).
wilson_ci <- function(x, n, z = stats::qnorm(0.975)) {
  if (n == 0) return(c(NA_real_, NA_real_))
  p <- x / n; den <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / den; half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  c(max(0, ctr - half), min(1, ctr + half))
  }

# Newcombe (1998) method 10: difference p1 - p2 with hybrid score limits.
newcombe_rd <- function(x1, n1, x2, n2) {
  p1 <- x1 / n1; p2 <- x2 / n2; a <- wilson_ci(x1, n1); b <- wilson_ci(x2, n2); d <- p1 - p2
  c(d, d - sqrt((p1 - a[1])^2 + (b[2] - p2)^2), d + sqrt((a[2] - p1)^2 + (p2 - b[1])^2))
  }

# welch_diff(): difference in means y1 - y2 with a Welch (unequal variance)
# t-test: c(difference, lower, upper, p-value); NA when a group has < 2 values.
welch_diff <- function(y1, y2) {
  y1 <- stats::na.omit(y1); y2 <- stats::na.omit(y2)
  if (length(y1) < 2 || length(y2) < 2) return(c(NA, NA, NA, NA))
  t <- stats::t.test(y1, y2, var.equal = FALSE)
  c(mean(y1) - mean(y2), t$conf.int[1], t$conf.int[2], t$p.value)
  }

# CMH mean score statistic for one stratum (Landis, Heyman & Koch, 1978):
# Q = (n - 1) * between-group sum of squares / total sum of squares of the
# category scores; chi-square with (groups - 1) df.
cmh_mean_score <- function(score, group) {
  ok <- !is.na(score) & !is.na(group); score <- score[ok]; group <- droplevels(factor(group[ok]))
  n <- length(score); g <- nlevels(group)
  sst <- sum((score - mean(score))^2)
  if (g < 2 || sst == 0) return(list(stat = NA, df = g - 1, p = NA))
  ssb <- sum(tapply(score, group, function(s) length(s) * (mean(s) - mean(score))^2))
  q <- (n - 1) * ssb / sst
  list(stat = q, df = g - 1, p = stats::pchisq(q, g - 1, lower.tail = FALSE))
  }

# f1(): a number with d decimals ("-" if missing).
f1 <- function(x, d = 1) ifelse(is.na(x), "-", formatC(x, format = "f", digits = d, big.mark = ","))

# fmt_p(): a p-value with 3 decimals, "<0.001" below that, "-" if missing.
fmt_p <- function(p) if (is.na(p)) "-" else if (p < 0.001) "<0.001" else formatC(p, format = "f", digits = 3)

# ci_txt(): "estimate (lower to upper)"; pct = TRUE multiplies by 100 first.
ci_txt <- function(est, lo, hi, d = 1, pct = FALSE) {
  k <- if (pct) 100 else 1
  if (is.na(est)) "-" else paste0(f1(k * est, d), " (", f1(k * lo, d), " to ", f1(k * hi, d), ")")
  }

# mean_ci(): mean with a t-based 95% CI: c(mean, lower, upper).
mean_ci <- function(y) { y <- stats::na.omit(y); n <- length(y)
  if (n < 2) return(c(mean(y), NA, NA)); h <- stats::qt(.975, n - 1) * stats::sd(y) / sqrt(n); c(mean(y), mean(y) - h, mean(y) + h) }

### Breakdowns: all participants, by site, by study group ####
# outcome_breakdowns(): the breakdowns shown for every outcome, in order:
# all participants; by site (if switched on); by study group (closed views, if
# switched on). Each breakdown: label, groups (named list of logical vectors
# over adsl), ref (reference group name, study groups only), treatment
# (TRUE for study groups).
outcome_breakdowns <- function(cx, adsl) {
  opts <- if (is.null(cx$opts)) list(by_site = FALSE, by_group = TRUE, p_values = FALSE, curve = "km") else cx$opts
  out <- list(list(label = "All participants", groups = list(`All participants` = rep(TRUE, nrow(adsl))), ref = NULL, treatment = FALSE))
  if (isTRUE(opts$by_site) && "SITEID" %in% names(adsl)) {
    lv <- group_levels(adsl$SITEID)
    out[[length(out) + 1]] <- list(label = "By site", groups = setNames(lapply(lv, function(l) adsl$SITEID %in% l), site_name(cx, lv)),
                                   ref = NULL, treatment = FALSE)
    }
  g <- group_col(cx, "efficacy")
  if (isTRUE(opts$by_group) && !is.null(g)) {
    lv <- group_levels(adsl[[g]])
    ref_arm <- cx$arms[toupper(cx$arms$REFFL) == "Y", , drop = FALSE]
    ref <- intersect(c(ref_arm$ARM, ref_arm$ARMCODED), lv)
    if (identical(cx$view, "coded")) ref <- lv[1]
    out[[length(out) + 1]] <- list(label = "By study group", groups = setNames(lapply(lv, function(l) adsl[[g]] %in% l), lv),
                                   ref = if (length(ref)) ref[1] else NULL, treatment = TRUE)
    }
  out
  }

# show_p(): are p-values switched on for this tab?
show_p <- function(cx) isTRUE(cx$opts$p_values)

# group_colours(): a named colour per group (one series: the first colour).
group_colours <- function(names) if (length(names) == 1) setNames(DSMB_COLOURS[1], names) else
  setNames(rep(DSMB_COLOURS, length.out = length(names)), names)

# visit_label(): visit numbers -> visit names from visit_schedule: in
# config/study_config.yml (e.g. 3 -> "Month 3").
visit_label <- function(cx, v) {
  vs <- cx$cfg$visit_schedule
  vapply(v, function(x) { k <- Filter(function(s) as.numeric(s$VISITNUM) == x, vs); 
  if (length(k)) k[[1]]$VISIT else paste("Visit", x) }, "")
  }

# assign_group(): which group each record belongs to (NA if none), as a factor
# in breakdown order.
assign_group <- function(ids, adsl, groups) {
  g <- rep(NA_character_, length(ids))
  for (gn in names(groups)) g[ids %in% adsl$USUBJID[groups[[gn]]]] <- gn
  factor(g, levels = names(groups))
  }

# p_note: the sentence added to every table note that shows p-values.
p_note <- "Nominal p-values, not adjusted for repeated looks at the data or for multiple outcomes."

# Which time-to-event curve to draw: "km" (Kaplan-Meier, event-free) or "cif"
# (cumulative incidence). Set in the Display options panel (default: TTE_CURVE
# in R/settings.R).
curve_type <- function(cx) if (identical(cx$opts$curve, "cif")) "cif" else "km"

# A p-value placed in an existing table: the value on one row, blank elsewhere.
p_col <- function(n, at, p) { x <- rep("", n); x[at] <- p; x }

# Turns points of a step function into the corners of the steps, so a
# confidence band drawn with geom_ribbon follows the steps of the curve.
stepify <- function(df) do.call(rbind, lapply(split(df, df$group, drop = TRUE), function(g) {
  g <- g[order(g$time), ]; n <- nrow(g); g$k <- 2 * seq_len(n) - 1
  if (n < 2) return(g)
  prev <- g[-n, ]; prev$time <- g$time[-1]; prev$k <- 2 * seq_len(n - 1)
  r <- rbind(g, prev); r[order(r$k), ]
  }))

### Two plots stacked on one x-axis (a curve with its number-at-risk table) ####
# Both plots must use the same x scale. The bottom panel gets a fixed height
# (bottom_in, inches); the top panel takes the rest. Prints like a ggplot, on
# screen and in Word; `parts` keeps the two ggplots for checks.
stack_plots <- function(top, bottom, bottom_in) {
  g1 <- ggplot2::ggplotGrob(top); g2 <- ggplot2::ggplotGrob(bottom)
  if (length(g1$widths) != length(g2$widths)) return(NULL)
  w <- grid::unit.pmax(g1$widths, g2$widths); g1$widths <- w; g2$widths <- w
  pr <- unique(g2$layout$t[grepl("^panel", g2$layout$name)])
  g2$heights[pr] <- grid::unit(bottom_in, "in")
  structure(list(grob = rbind(g1, g2, size = "first"), 
                 parts = list(top, bottom)), class = "dsmb_stack")
  }

# Printing a stacked plot draws it (on screen and when saved for Word).
print.dsmb_stack <- function(x, ...) { grid::grid.newpage(); grid::grid.draw(x$grob); invisible(x) }
registerS3method("print", "dsmb_stack", print.dsmb_stack)

# The ggplots inside a plot block (one, or the parts of a stacked plot).
plot_parts <- function(p) if (inherits(p, "dsmb_stack")) p$parts else list(p)

### Time to event ####
# outcome_tte(): one time-to-event outcome for one breakdown.
#   ep       the outcome's row of the endpoint dictionary
#   compare  show the comparison with the reference group (closed, not exploratory)
#   bd       one breakdown from outcome_breakdowns()
#   adsl     randomized participants
#   tests    show p-values (switched on, and not an exploratory outcome)
# Data: adtte-style rows (PARAMCD, AVAL = time in ep$UNIT, CNSR = 0 for an event).
# Blocks: summary table; curve with number at risk; hazard ratio table.
outcome_tte <- function(cx, ep, compare, bd, adsl, tests = FALSE) {
  d <- cx$data[[ep$SOURCE]]
  d <- d[d$PARAMCD %in% ep$PARAMCD & d$USUBJID %in% adsl$USUBJID & !is.na(d$AVAL), ]
  if (!nrow(d)) return(list(block_text(paste0("*No data yet for ", ep$PARAM, ".*"))))
  d$event <- as.integer(d$CNSR == 0)
  d$group <- assign_group(d$USUBJID, adsl, bd$groups); d <- d[!is.na(d$group), ]
  # Time unit of AVAL; curves are drawn in months, summaries at half and all
  # of the planned follow-up (followup: months_per_participant in study_config.yml).
  unit <- tolower(if (nzchar(ep$UNIT)) ep$UNIT else "days")
  per_day <- switch(unit, days = 1, weeks = 7, months = 30.4375, years = 365.25, 1); to_m <- per_day / 30.4375
  fu_m <- suppressWarnings(as.numeric(cx$cfg$followup$months_per_participant)); if (is.na(fu_m)) fu_m <- 12
  tpts <- unique(round(c(fu_m / 2, fu_m) * 30.4375 / per_day))
  site_bd <- identical(bd$label, "By site")
  small <- function(n) site_bd && is_small(n, cx)   # small-cell rule for site breakdowns
  multi <- length(bd$groups) > 1
  cif <- curve_type(cx) == "cif"
  # p-values go in the comparison table when there is one, otherwise in the summary table
  has_cmp <- compare && bd$treatment && !is.null(bd$ref) && multi
  across <- if (bd$treatment) "study groups" else "sites"

  # Kaplan-Meier fit by group; summary table, one column per group
  fit <- survival::survfit(survival::Surv(AVAL, event) ~ group, data = d)
  sname <- function(s) sub("^group=", "", as.character(s))
  sm <- summary(fit, times = tpts, extend = TRUE)
  med <- summary(fit)$table; if (is.null(dim(med))) med <- matrix(med, 
                                                                  nrow = 1, 
                                                                  dimnames = list(paste0("group=", 
                                                                                         names(bd$groups)[1]), 
                                                                                  names(med)))
  at_lbl <- if (cif) "Cumulative incidence" else "Event-free"
  tab <- data.frame(Measure = c("Participants", "Events", "Participant-years", "Events per 100 participant-years",
                                paste0(at_lbl, " at ", round(tpts * to_m), " months, % (95% CI)"),
                                "Kaplan-Meier median time (95% CI)"), stringsAsFactors = FALSE)
  for (gn in names(bd$groups)) {
    di <- d[d$group %in% gn, ]; if (!nrow(di)) next
    py <- sum(di$AVAL) * per_day / 365.25; ne <- sum(di$event)
    at <- vapply(tpts, function(t) { k <- which(sname(sm$strata) == gn & sm$time == t); if (is.null(sm$strata)) k <- which(sm$time == t)
      if (!length(k) || small(ne)) "-" else if (cif) ci_txt(1 - sm$surv[k], 1 - sm$upper[k], 1 - sm$lower[k], pct = TRUE)
      else ci_txt(sm$surv[k], sm$lower[k], sm$upper[k], pct = TRUE) }, "")
    row <- which(sname(rownames(med)) == gn)[1]
    m <- if (!is.na(row)) med[row, c("median", "0.95LCL", "0.95UCL")] else c(NA, NA, NA)
    tab[[paste0(gn, " (N=", format(nrow(di), big.mark = ","), ")")]] <- c(format(nrow(di), big.mark = ","),
      if (small(ne)) paste0("<", MIN_CELL_SIZE) else fmt_n_pct(ne, nrow(di)), f1(py),
      if (small(ne)) "-" else if (py > 0) f1(100 * ne / py) else "-", at,
      if (is.na(m[1])) "Not reached" else paste0(f1(m[1], 0), " ", unit, " (", f1(m[2], 0), " to ", ifelse(is.na(m[3]), "not reached", f1(m[3], 0)), ")"))
  }
  
  # logrank_p(): log-rank test across the groups present in dd.
  logrank_p <- function(dd) {
    dd$group <- droplevels(dd$group); if (nlevels(dd$group) < 2) return(NA)
    lr <- tryCatch(survival::survdiff(survival::Surv(AVAL, event) ~ group, data = dd), error = function(e) NULL)
    if (is.null(lr)) NA else stats::pchisq(lr$chisq, length(lr$n) - 1, lower.tail = FALSE)
  }
  
  p_in_tab <- tests && multi && !has_cmp
  if (p_in_tab) tab$`p-value` <- p_col(nrow(tab), nrow(tab), fmt_p(logrank_p(d)))   # on the median row

  ### Curve (Kaplan-Meier or cumulative incidence) with the number at risk below ####
  # Bands are drawn only for one or two groups, where they stay readable.
  s <- summary(fit, censored = TRUE)
  km <- data.frame(time = s$time * to_m, surv = s$surv, lo = s$lower, hi = s$upper,
                   group = if (is.null(s$strata)) names(bd$groups)[1] else sname(s$strata))
  km <- rbind(data.frame(time = 0, surv = 1, lo = 1, hi = 1, group = unique(km$group)), km)
  km$group <- factor(km$group, levels = names(bd$groups))
  if (cif) { km$y <- 100 * (1 - km$surv); km$ylo <- 100 * (1 - km$hi); km$yhi <- 100 * (1 - km$lo) }
  else     { km$y <- 100 * km$surv;       km$ylo <- 100 * km$lo;       km$yhi <- 100 * km$hi }
  km <- stepify(km)
  xmax <- max(d$AVAL) * to_m; brk <- seq(0, xmax, by = 3)
  xsc <- scale_x_continuous(breaks = brk, limits = c(0, max(xmax, brk)), expand = expansion(mult = c(0.03, 0.03)))
  cols <- group_colours(names(bd$groups))
  bands <- length(bd$groups) <= 2
  p <- ggplot(km, aes(time, y, colour = group, fill = group)) +
    (if (bands) geom_ribbon(aes(ymin = ylo, ymax = yhi), colour = NA, alpha = 0.12)) +
    geom_path(linewidth = 0.75) +
    scale_colour_manual(values = cols) + scale_fill_manual(values = cols, guide = "none") + xsc +
    scale_y_continuous(labels = function(x) paste0(x, "%")) +
    labs(x = "Months since randomization", y = if (cif) "Cumulative incidence" else "Event-free (Kaplan-Meier)") + theme_dsmb()
  if (!multi) p <- p + theme(legend.position = "none")
  
  # Number at risk at each tick of the time axis (every 3 months)
  risk <- summary(fit, times = brk / to_m, extend = TRUE)
  rt <- data.frame(group = if (is.null(risk$strata)) names(bd$groups)[1] else sname(risk$strata),
                   time = risk$time * to_m, n = risk$n.risk)
  rt$label <- ifelse(site_bd & !cx$closed & rt$n > 0 & rt$n < MIN_CELL_SIZE, paste0("<", MIN_CELL_SIZE), format(rt$n, big.mark = ","))
  rt$group <- factor(rt$group, levels = rev(names(bd$groups)))
  
  # Same x scale as the curve, so each number sits under its time on the axis.
  pr <- ggplot(rt, aes(time, group, label = label, colour = group)) +
    geom_text(size = 3, show.legend = FALSE) + xsc +
    scale_colour_manual(values = if (multi) cols else setNames("#1F2A37", names(cols)), guide = "none") +
    scale_y_discrete(labels = function(x) if (!multi) "Participants" else x) + coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL, title = "Number at risk") + theme_dsmb() +
    theme(panel.grid.major = element_blank(), axis.text.x = element_blank(), axis.text.y = element_text(colour = "#1F2A37"),
          plot.title = element_text(size = 9, face = "bold", colour = "#5A6574"), plot.margin = margin(2, 5.5, 4, 5.5))
  risk_in <- 0.2 * length(bd$groups) + 0.05
  pc <- stack_plots(p, pr, risk_in)
  what <- if (cif) "cumulative incidence" else "Kaplan-Meier"
  note <- paste(if (cif) "Cumulative incidence: 1 minus the Kaplan-Meier estimate." else "Kaplan-Meier estimate of the percentage still event-free.",
                if (bands) "Shaded bands: 95% confidence intervals." else "",
                "Number at risk: participants still followed and event-free at each time on the axis.",
                if (site_bd && !cx$closed) paste0("Numbers below ", MIN_CELL_SIZE, " show as <", MIN_CELL_SIZE, ".") else "")
  out <- list(block_table(tab, title = paste0(ep$PARAM, ": summary (", tolower(bd$label), ")"),
                          note = paste("Kaplan-Meier estimates (Kaplan & Meier, 1958).", if (cif) "Cumulative incidence is 1 minus the Kaplan-Meier estimate." else "",
                                       "Participant-years: time from randomization to the event or censoring.",
                                       if (p_in_tab) paste0("p-value: log-rank test across ", across, " (Mantel, 1966). ", p_note) else "",
                                       if (site_bd) small_note(cx) else "")))
  
  if (is.null(pc)) {   # could not align the two panels: show the number at risk as a table
    rtab <- stats::reshape(data.frame(Group = rt$group, time = round(rt$time), n = rt$label), idvar = "Group", timevar = "time", direction = "wide")
    names(rtab) <- c("Number at risk", paste("Month", brk)); rownames(rtab) <- NULL
    out <- c(out, list(block_plot(p, title = paste0(ep$PARAM, ": ", what, " (", tolower(bd$label), ")"), height = 3.2, note = note),
                       block_table(rtab, title = "Number at risk")))
  } else out <- c(out, list(block_plot(pc, title = paste0(ep$PARAM, ": ", what, " (", tolower(bd$label), ")"), height = 3.2 + risk_in + 0.35, note = note)))

  # Closed report, by study group: hazard ratio of each group vs the reference
  if (has_cmp) {
    d$group <- stats::relevel(droplevels(d$group), ref = bd$ref)
    fitc <- tryCatch(survival::coxph(survival::Surv(AVAL, event) ~ group, data = d), error = function(e) NULL)
    if (!is.null(fitc)) {
      ci <- exp(stats::confint(fitc)); hr <- exp(stats::coef(fitc))
      gns <- sub("^group", "", names(hr))
      cmp <- data.frame(Comparison = paste(gns, "vs", bd$ref),
                        `Hazard ratio (95% CI)` = vapply(seq_along(hr), function(k) ci_txt(hr[k], ci[k, 1], ci[k, 2], d = 2), ""),
                        check.names = FALSE, stringsAsFactors = FALSE)
      if (tests) cmp$`p-value` <- vapply(gns, function(gn) fmt_p(logrank_p(d[d$group %in% c(gn, bd$ref), ])), "")
      out <- c(out, list(block_table(cmp, title = paste0(ep$PARAM, ": comparison with ", bd$ref),
        note = paste("Hazard ratio from a Cox proportional hazards model with study group as the only term (Cox, 1972). Below 1: fewer events than in the reference group. Nominal 95% CI.",
                     if (tests) paste("p-value: log-rank test of each group against the reference group (Mantel, 1966).", p_note) else ""))))
    }
  }
  out
}

### Continuous ####
# outcome_continuous(): one continuous outcome for one breakdown (arguments as
# for outcome_tte()). Data: one row per participant and visit (PARAMCD,
# AVISITN, AVAL; ABLFL = Y marks the baseline). Blocks: summary statistics by
# visit; violin plots; mean with 95% CI by visit; difference in mean change
# from baseline.
outcome_continuous <- function(cx, ep, compare, bd, adsl, tests = FALSE) {
  d <- cx$data[[ep$SOURCE]]
  d <- d[d$PARAMCD %in% ep$PARAMCD & d$USUBJID %in% adsl$USUBJID & !is.na(d$AVAL), ]
  if (!nrow(d)) return(list(block_text(paste0("*No data yet for ", ep$PARAM, ".*"))))
  d$group <- assign_group(d$USUBJID, adsl, bd$groups); d <- d[!is.na(d$group), ]
  vis <- if (nzchar(ep$VISITS)) as.numeric(strsplit(ep$VISITS, "|", fixed = TRUE)[[1]]) else sort(unique(d$AVISITN))
  vis <- vis[vis %in% d$AVISITN]; d <- d[d$AVISITN %in% vis, ]
  d$visit <- factor(visit_label(cx, d$AVISITN), levels = visit_label(cx, vis))
  unit <- if (nzchar(ep$UNIT)) paste0(" (", ep$UNIT, ")") else ""
  dirn <- switch(ep$DIRECT, higher_better = "Higher values are better.", lower_better = "Lower values are better.", "")
  site_bd <- identical(bd$label, "By site")
  # few(): open report, by site: too few values to show a summary
  few <- function(y) site_bd && !cx$closed && length(y) < MIN_CELL_SIZE

  # Summary statistics: one row per visit x statistic, one column per group
  rows <- list()
  for (v in vis) {
    r <- data.frame(Visit = visit_label(cx, v), Statistic = c("n", "Mean (SD)", "Median (IQR)"), stringsAsFactors = FALSE)
    for (gn in names(bd$groups)) {
      y <- d$AVAL[d$AVISITN == v & d$group %in% gn]
      q <- if (length(y)) stats::quantile(y, c(.5, .25, .75), names = FALSE) else rep(NA, 3)
      r[[gn]] <- if (!length(y)) c("0", "-", "-") else if (few(y)) c(as.character(length(y)), "-", "-") else
        c(format(length(y), big.mark = ","), paste0(f1(mean(y)), " (", f1(stats::sd(y)), ")"),
          paste0(f1(q[1]), " (", f1(q[2]), " to ", f1(q[3]), ")"))
    }
    rows[[length(rows) + 1]] <- r
  }
  tab <- do.call(rbind, rows); tab$Visit[duplicated(tab$Visit)] <- ""
  cols <- group_colours(names(bd$groups))
  multi <- length(bd$groups) > 1
  has_cmp <- compare && bd$treatment && !is.null(bd$ref) && multi
  # p-values: in the comparison table when there is one, otherwise a column of
  # this table, on each visit's "Mean (SD)" row. Two groups: Welch t-test;
  # three or more: F test from a one-way linear model.
  p_in_tab <- tests && multi && !has_cmp
  if (p_in_tab) {
    pv <- vapply(vis, function(v) {
      dv <- d[d$AVISITN == v, ]; dv$group <- droplevels(dv$group)
      if (nlevels(dv$group) < 2 || any(table(dv$group) < 2)) return("-")
      if (nlevels(dv$group) == 2) fmt_p(stats::t.test(AVAL ~ group, data = dv)$p.value)
      else fmt_p(stats::anova(stats::lm(AVAL ~ group, data = dv))$`Pr(>F)`[1])
    }, "")
    tab$`p-value` <- p_col(nrow(tab), 3 * seq_along(vis) - 1, pv)
  }
  across <- if (bd$treatment) "study groups" else "sites"

  # Violin plots by visit (and group)
  vd <- d
  vd <- vd[ave(vd$AVAL, vd$AVISITN, vd$group, FUN = length) >= (if (site_bd && !cx$closed) MIN_CELL_SIZE else 2), ]   # a violin needs 2+ values
  pv <- ggplot(vd, aes(visit, AVAL, fill = group)) +
    geom_violin(position = position_dodge(width = 0.85), colour = NA, alpha = 0.55, scale = "width", width = 0.8) +
    geom_boxplot(aes(group = interaction(visit, group)), position = position_dodge(width = 0.85), width = 0.1,
                 outlier.shape = NA, colour = "#1F2A37", fill = "white", linewidth = 0.3) +
    scale_fill_manual(values = cols) + labs(x = NULL, y = paste0(ep$PARAM, unit)) + theme_dsmb()
  if (!multi) pv <- pv + theme(legend.position = "none")
  out <- list(block_table(tab, title = paste0(ep$PARAM, unit, ": summary statistics (", tolower(bd$label), ")"),
                          note = paste("IQR: first to third quartile.", dirn, if (site_bd && !cx$closed) paste("Site summaries of fewer than", MIN_CELL_SIZE, "values are not shown.") else "",
                                       if (p_in_tab) paste0("p-value: comparison of values across ", across, " at each visit; Welch t-test for two (Welch, 1947), F test from a one-way linear model for three or more. ", p_note) else "")),
              block_plot(pv, title = paste0(ep$PARAM, ": distribution by visit (", tolower(bd$label), ")"), height = 3.2,
                         note = "Violin: distribution of values; box: median and IQR."))
  
  # Mean with 95% CI by visit (longitudinal outcomes)
  if (length(vis) > 1) {
    md <- do.call(rbind, lapply(vis, function(v) do.call(rbind, lapply(names(bd$groups), function(gn) {
      y <- d$AVAL[d$AVISITN == v & d$group %in% gn]; if (length(y) < 2 || few(y)) return(NULL); m <- mean_ci(y)
      data.frame(visit = visit_label(cx, v), group = gn, mean = m[1], lo = m[2], hi = m[3]) }))))
    md$visit <- factor(md$visit, levels = visit_label(cx, vis)); md$group <- factor(md$group, levels = names(bd$groups))
    pm <- ggplot(md, aes(visit, mean, colour = group, group = group)) +
      geom_line(position = position_dodge(width = 0.3), linewidth = 0.7) +
      geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.3), size = 0.35) +
      scale_colour_manual(values = cols) + labs(x = NULL, y = paste0("Mean", unit, " with 95% CI")) + theme_dsmb()
    if (!multi) pm <- pm + theme(legend.position = "none")
    out <- c(out, list(block_plot(pm, title = paste0(ep$PARAM, ": mean by visit (", tolower(bd$label), ")"), height = 3)))
  }
  
  # Closed report, by study group: difference in mean change from baseline
  if (has_cmp) {
    base_v <- if ("ABLFL" %in% names(d) && any(d$ABLFL %in% "Y")) unique(d$AVISITN[d$ABLFL %in% "Y"])[1] else min(vis)
    base <- d[d$AVISITN == base_v, c("USUBJID", "AVAL")]; names(base)[2] <- "BASE"
    dc <- merge(d, base, by = "USUBJID"); dc$CHG <- dc$AVAL - dc$BASE
    cmp <- do.call(rbind, lapply(setdiff(vis, base_v), function(v) do.call(rbind, lapply(setdiff(names(bd$groups), bd$ref), function(gn) {
      w <- welch_diff(dc$CHG[dc$AVISITN == v & dc$group %in% gn], dc$CHG[dc$AVISITN == v & dc$group %in% bd$ref])
      r <- data.frame(Visit = visit_label(cx, v), Comparison = paste(gn, "vs", bd$ref), `Difference in mean change from baseline (95% CI)` = ci_txt(w[1], w[2], w[3], d = 2),
                 check.names = FALSE, stringsAsFactors = FALSE)
      if (tests) r$`p-value` <- fmt_p(w[4]); r }))))
    if (!is.null(cmp) && nrow(cmp)) out <- c(out, list(block_table(cmp, title = paste0(ep$PARAM, ": comparison with ", bd$ref),
      note = paste("Difference in mean change from baseline with a Welch 95% CI (Welch, 1947), among participants with a value at both visits. Nominal CI.",
                   if (tests) paste("p-value: Welch t-test of the change from baseline, the same test as the CI.", p_note) else ""))))
  }
  out
}

### Binary, categorical, ordinal ####
# outcome_categorical(): one binary, categorical, or ordinal outcome for one
# breakdown (arguments as for outcome_tte()). Data: one row per participant and
# visit with the category in AVALC (or AVAL). Category order comes from
# CATEGORIES in the endpoint dictionary; values not listed there follow,
# sorted. Blocks: counts and percentages by visit; percentage with 95% CI by
# visit; risk difference (binary).
outcome_categorical <- function(cx, ep, compare, bd, adsl, tests = FALSE) {
  d <- cx$data[[ep$SOURCE]]
  d <- d[d$PARAMCD %in% ep$PARAMCD & d$USUBJID %in% adsl$USUBJID, ]
  val <- if ("AVALC" %in% names(d)) blank_na(d$AVALC) else as.character(d$AVAL)
  d <- d[!is.na(val), ]; val <- val[!is.na(val)]
  if (!nrow(d)) return(list(block_text(paste0("*No data yet for ", ep$PARAM, ".*"))))
  d$cat <- val
  type <- tolower(ep$TYPE)
  declared <- if (!is.null(ep$CATEGORIES) && nzchar(ep$CATEGORIES)) strsplit(ep$CATEGORIES, "|", fixed = TRUE)[[1]] else character(0)
  lv <- c(declared, sort(setdiff(unique(d$cat), declared)))
  d$cat <- factor(d$cat, levels = lv)
  d$group <- assign_group(d$USUBJID, adsl, bd$groups); d <- d[!is.na(d$group), ]
  vis <- if (nzchar(ep$VISITS)) as.numeric(strsplit(ep$VISITS, "|", fixed = TRUE)[[1]]) else sort(unique(d$AVISITN))
  vis <- vis[vis %in% d$AVISITN]
  site_bd <- identical(bd$label, "By site")
  multi <- length(bd$groups) > 1
  
  # "Yes" level for binary outcomes: AVAL = 1, or the last declared category
  yes <- if (type == "binary") { y <- unique(as.character(d$cat[d$AVAL %in% 1])); if (length(y)) y[1] else tail(lv, 1) } else NULL

  # Counts and percentages: rows visit x category, columns groups
  rows <- list()
  for (v in vis) {
    r <- data.frame(Visit = visit_label(cx, v), Category = c(sentence_case(lv), "Assessed"), stringsAsFactors = FALSE)
    for (gn in names(bd$groups)) {
      x <- d$cat[d$AVISITN == v & d$group %in% gn]; n <- length(x)
      r[[gn]] <- c(vapply(lv, function(l) { k <- sum(x == l); if (site_bd && is_small(k, cx)) paste0("<", MIN_CELL_SIZE) else fmt_n_pct(k, n) }, ""),
                   format(n, big.mark = ","))
    }
    rows[[length(rows) + 1]] <- r
  }
  tab <- do.call(rbind, rows); tab$Visit[duplicated(tab$Visit)] <- ""
  
  # p-values: in the risk difference table when there is one (closed report,
  # binary outcomes, by study group), otherwise a column of this table, on the
  # first row of each visit. Pearson chi-square, or for ordered categories the
  # Cochran-Mantel-Haenszel mean score test (ORDINAL_TEST in R/settings.R).
  has_cmp <- compare && bd$treatment && !is.null(bd$ref) && multi && type == "binary"
  p_in_tab <- tests && multi && !has_cmp
  use_cmh <- type == "ordinal" && identical(tolower(ORDINAL_TEST), "cmh")
  low_exp <- FALSE   # set when any chi-square test has expected counts below 5
  
  # chisq_p(): Pearson chi-square p-value, marked with a dagger when expected
  # counts are small.
  chisq_p <- function(cat, grp) {
    tb <- table(droplevels(factor(cat)), droplevels(factor(grp))); if (nrow(tb) < 2 || ncol(tb) < 2) return("-")
    ct <- suppressWarnings(stats::chisq.test(tb, correct = FALSE))
    if (min(ct$expected) < 5) { low_exp <<- TRUE; paste0(fmt_p(ct$p.value), "\u2020") } else fmt_p(ct$p.value)
  }
  if (p_in_tab) {
    pv <- vapply(vis, function(v) {
      dv <- d[d$AVISITN == v, ]
      if (length(unique(dv$group)) < 2) return("-")
      if (use_cmh) fmt_p(cmh_mean_score(as.integer(dv$cat), dv$group)$p) else chisq_p(dv$cat, dv$group)
    }, "")
    tab$`p-value` <- p_col(nrow(tab), (length(lv) + 1) * (seq_along(vis) - 1) + 1, pv)
  }
  test_txt <- if (use_cmh) "Cochran-Mantel-Haenszel mean score test with integer scores for the ordered categories (Landis, Heyman & Koch, 1978)" else
    "Pearson chi-square test without continuity correction (Pearson, 1900)"
  low_txt <- "\u2020 Some expected counts are below 5, so the chi-square approximation may be poor."
  dirn <- switch(ep$DIRECT, higher_better = paste0("Higher is better", if (type == "ordinal") " (later categories)" else "", "."),
                 lower_better = paste0("Lower is better", if (type == "ordinal") " (earlier categories)" else "", "."), "")
  out <- list(block_table(tab, title = paste0(ep$PARAM, ": counts and percentages (", tolower(bd$label), ")"),
    note = paste("n (% of those assessed at that visit).", if (type == "ordinal") paste0("Categories in order: ", paste(sentence_case(lv), collapse = " < "), ".") else "",
                 dirn, if (site_bd) small_note(cx) else "",
                 if (p_in_tab) paste0("p-value: ", test_txt, " across ", if (bd$treatment) "study groups" else "sites", " at each visit. ", if (low_exp) paste0(low_txt, " ") else "", p_note) else "")))

  # Percentages with 95% CI by visit (longitudinal outcomes)
  if (length(vis) > 1) {
    show_lv <- if (type == "binary") yes else lv
    pd <- do.call(rbind, lapply(vis, function(v) do.call(rbind, lapply(names(bd$groups), function(gn) {
      x <- d$cat[d$AVISITN == v & d$group %in% gn]; n <- length(x); if (!n) return(NULL)
      do.call(rbind, lapply(show_lv, function(l) { k <- sum(x == l); ci <- wilson_ci(k, n)
        if (site_bd && (is_small(k, cx) || is_small(n - k, cx))) return(NULL)
        data.frame(visit = visit_label(cx, v), group = gn, level = sentence_case(l), p = k / n, lo = ci[1], hi = ci[2]) })) }))))
    if (!is.null(pd) && nrow(pd)) {
      pd$visit <- factor(pd$visit, levels = visit_label(cx, vis)); pd$group <- factor(pd$group, levels = names(bd$groups))
      pd$level <- factor(pd$level, levels = sentence_case(show_lv))
      pp <- ggplot(pd, aes(visit, 100 * p, colour = group, group = group)) +
        geom_line(position = position_dodge(width = 0.3), linewidth = 0.7) +
        geom_pointrange(aes(ymin = 100 * lo, ymax = 100 * hi), position = position_dodge(width = 0.3), size = 0.35) +
        scale_colour_manual(values = group_colours(names(bd$groups))) + scale_y_continuous(labels = function(x) paste0(x, "%")) +
        labs(x = NULL, y = if (type == "binary") paste0(sentence_case(yes), " (%) with 95% CI") else "Participants (%) with 95% CI") + theme_dsmb()
      if (type != "binary") pp <- pp + facet_wrap(~ level, nrow = 1)
      if (!multi) pp <- pp + theme(legend.position = "none")
      out <- c(out, list(block_plot(pp, title = paste0(ep$PARAM, ": percentage by visit (", tolower(bd$label), ")"),
                                    height = if (type == "binary") 3 else 3.2, width = REPORT_FIG_WIDTH,
                                    note = paste("95% CIs: Wilson score intervals (as used in Newcombe, 1998).",
                                                 if (site_bd && !cx$closed) paste("Points based on fewer than", 
                                                                                  MIN_CELL_SIZE, "participants are not shown.") else ""))))
      }
    }
  
  # Closed report, by study group, binary outcomes: risk difference
  if (has_cmp) {
    cmp <- do.call(rbind, lapply(vis, function(v) do.call(rbind, lapply(setdiff(names(bd$groups), bd$ref), function(gn) {
      x1 <- d$cat[d$AVISITN == v & d$group %in% gn]; x0 <- d$cat[d$AVISITN == v & d$group %in% bd$ref]
      rd <- if (length(x1) && length(x0)) newcombe_rd(sum(x1 == yes), length(x1), sum(x0 == yes), length(x0)) else c(NA, NA, NA)
      r <- data.frame(Visit = visit_label(cx, v), Comparison = paste(gn, "vs", bd$ref),
                 `Risk difference, percentage points (95% CI)` = ci_txt(rd[1], rd[2], rd[3], pct = TRUE), check.names = FALSE, stringsAsFactors = FALSE)
      if (tests) { two <- d$AVISITN == v & d$group %in% c(gn, bd$ref); r$`p-value` <- chisq_p(d$cat[two] == yes, d$group[two]) }
      r }))))
    out <- c(out, list(block_table(cmp, title = paste0(ep$PARAM, ": comparison with ", bd$ref),
      note = paste0("Difference in the percentage '", sentence_case(yes), "', with the Newcombe hybrid score 95% CI (Newcombe, 1998, method 10). Nominal CI.",
                    if (tests) paste0(" p-value: Pearson chi-square test of each group against the reference group, without continuity correction (Pearson, 1900). ",
                                      if (low_exp) paste0(low_txt, " ") else "", p_note) else ""))))
  }
  out
}

### All outcomes at the given levels ####
# outcome_report(): every outcome at the given levels (e.g. "PRIMARY"), in
# ORDER from the endpoint dictionary. For each outcome: a header line, then
# each breakdown in turn. Exploratory outcomes are never compared between
# groups. An outcome that fails to summarize gets a message; the others are
# not affected.
outcome_report <- function(cx, levels) {
  ep <- cx$endpts
  ep <- ep[toupper(ep$LEVEL) %in% levels, , drop = FALSE]
  ep <- ep[order(match(toupper(ep$LEVEL), levels), suppressWarnings(as.numeric(ep$ORDER))), , drop = FALSE]
  ep[is.na(ep)] <- ""
  adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
  bds <- outcome_breakdowns(cx, adsl)
  out <- list()
  for (i in seq_len(nrow(ep))) {
    e <- ep[i, ]
    if (is.null(cx$data[[e$SOURCE]])) { out <- c(out, list(block_text(paste0("*", e$PARAM, ": ", e$SOURCE, " is not in this data version.*"), title = e$PARAM))); next }
    dd <- cx$data[[e$SOURCE]]
    if (!"PARAMCD" %in% names(dd) || !any(dd$PARAMCD %in% e$PARAMCD & dd$USUBJID %in% adsl$USUBJID)) {
      out <- c(out, list(block_text(paste0("*No data yet for ", e$PARAM, " in this data version.*"), title = e$PARAM))); next
    }
    compare <- cx$closed && toupper(e$LEVEL) != "EXPLORATORY"
    tests <- show_p(cx) && toupper(e$LEVEL) != "EXPLORATORY"   # exploratory outcomes: descriptive only
    out <- c(out, list(block_text(paste0("**", sentence_case(e$LEVEL), " outcome** (", tolower(e$TYPE), "). ",
      if (toupper(e$LEVEL) == "EXPLORATORY") "Descriptive only: no comparisons or p-values. " else "",
      "Shown for ", paste(tolower(vapply(bds, `[[`, "", "label")), collapse = ", "), ".",
      if (cx$closed) " Study groups: planned (randomized) group, intention to treat." else ""), title = e$PARAM)))
    for (bd in bds) {
      body <- tryCatch(switch(tolower(e$TYPE),
        tte = outcome_tte(cx, e, compare, bd, adsl, tests),
        continuous = outcome_continuous(cx, e, compare, bd, adsl, tests),
        binary = , categorical = , ordinal = outcome_categorical(cx, e, compare, bd, adsl, tests),
        list(block_text(paste0("*Outcome type '", e$TYPE, "' is not summarized automatically. Write a module for it (modules/_template.R).*")))),
        error = function(err) list(block_text(paste0("*", e$PARAM, " (", tolower(bd$label), ") could not be summarized: ", conditionMessage(err), "*"))))
      out <- c(out, body)
    }
  }
  out
}
