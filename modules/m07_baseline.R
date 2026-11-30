# =============================================================================
# Module 7 - Baseline characteristics.
#
# Every adsl variable whose role includes BASELINE in
# config/data_dictionary.csv, summarized for all randomized participants:
#   numbers:     n, mean (SD), median (Q1, Q3), min to max, missing
#   categories:  n (%) for each value (labels from value_labels), missing
# Two tables: by site (both reports), and by planned (randomized) group with a
# total (closed report; as in CONSORT 2025
# item 25, Hopewell et al., 2025), or all participants pooled (open report).
# No significance tests are shown: CONSORT 2025 (item 25) advises against
# testing baseline differences (Hopewell et al., 2025, explanation and
# elaboration).
#
# Display options (panel on the right; defaults BASELINE_* in R/settings.R):
# the table by site on or off; numbers as mean (SD), median (Q1, Q3), or both;
# min to max; Missing rows.
#
# To add a characteristic: add the column to adsl.csv and give it role
# BASELINE in config/data_dictionary.csv (docs/USING_YOUR_OWN_DATA.md, 4a).
# =============================================================================

module <- list(
  description = "Characteristics of participants at enrollment, by site and by study group (pooled in the open report).",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),
  # Display options panel for this tab (see R/app_options.R)
  options = list(
    title = "Baseline display",
    lead = "For this tab only. Reports built in the Report tab use the same choices.",
    groups = list(
      list(label = "Tables", items = list(
        opt_fixed("By study group, always (pooled in the open report)"),
        opt_check("by_site", "Also by site", default = BASELINE_BY_SITE))),
      list(label = "Numbers (e.g., age)", items = list(
        opt_choice("numeric", "Summary", c("Both" = "both", "Mean (SD)" = "mean", "Median (Q1, Q3)" = "median"),
                   default = BASELINE_NUMERIC),
        opt_check("range", "Min to max", default = BASELINE_RANGE))),
      list(label = "Missing values", items = list(
        opt_check("missing", "Show a Missing row", default = BASELINE_MISSING,
                  sub = "Only for characteristics with missing values."))),
      list(items = list(
        opt_note("No p-values: CONSORT 2025 advises against testing baseline differences between randomized groups."))))),
  # The tab needs at least one adsl column with role BASELINE
  check = function(cx) {
    v <- cx$dd$variable[cx$dd$dataset == "adsl" & grepl("BASELINE", cx$dd$role)]
    if (!length(intersect(v, names(cx$data$adsl))))
      return(list(kind = "fix", text = "No column of the adsl (subject level) data set has role BASELINE in config/data_dictionary.csv."))
    TRUE
  },

  compute = function(cx) {
    # Randomized participants, and the characteristics to show: adsl
    # columns with role BASELINE in the data dictionary, in dictionary order
    adsl <- cx$data$adsl[!is.na(cx$data$adsl$RANDDT), ]
    dd <- cx$dd[cx$dd$dataset == "adsl" & grepl("BASELINE", cx$dd$role) & cx$dd$variable %in% names(adsl), ]
    # f1(): a number with one decimal
    f1 <- function(x) formatC(x, format = "f", digits = 1, big.mark = ",")
    o <- opts_or_defaults(module$options, cx$opts)
    # Display options in use (the panel, or the BASELINE_* defaults)
    show_mean <- !identical(o$numeric, "median"); show_median <- !identical(o$numeric, "mean")

    # One table for a set of columns (named list of logical vectors over adsl).
    # `skip`: a variable not shown as rows (the one the columns are split by).
    summarize <- function(cols, skip = NULL) {
      d <- dd[!dd$variable %in% skip, ]
      hdr <- vapply(names(cols), function(cn) paste0(cn, " (N=", format(sum(cols[[cn]]), big.mark = ","), ")"), "")
      # row(): one table row: label, then a cell per column
      row <- function(label, cells) as.data.frame(as.list(c(label, cells)), col.names = c("Characteristic", hdr),
                                                  check.names = FALSE, stringsAsFactors = FALSE)
      # Pooled columns are never masked by the small-cell rule
      pooled <- names(cols) %in% c("Total", "Overall")
      out <- list()
      for (i in seq_len(nrow(d))) {
        v <- d$variable[i]; x <- adsl[[v]]
        # A heading row for the characteristic (label and units)
        lab <- if (v == "SITEID") "Site" else paste0(d$label[i], if (nzchar(d$units[i])) paste0(" (", d$units[i], ")") else "")
        out[[length(out) + 1]] <- row(lab, rep("", length(cols)))
        if (is.numeric(x)) {
          # st(): f() applied to the variable within each column ("-" when there
          # are no values, or too few for a site in the open report)
          st <- function(f) vapply(seq_along(cols), function(k) {
            y <- x[cols[[k]] & !is.na(x)]
            if (!length(y) || (!cx$closed && !pooled[k] && length(y) < MIN_CELL_SIZE)) "-" else f(y)
          }, "")
          out[[length(out) + 1]] <- row(indent("n"), vapply(cols, function(inc) format(sum(inc & !is.na(x)), big.mark = ","), ""))
          if (show_mean) out[[length(out) + 1]] <- row(indent("Mean (SD)"), st(function(y) paste0(f1(mean(y)), " (", f1(stats::sd(y)), ")")))
          if (show_median) out[[length(out) + 1]] <- row(indent("Median (Q1, Q3)"), st(function(y) { q <- stats::quantile(y, c(.5, .25, .75), type = 7, names = FALSE)
                                                                          paste0(f1(q[1]), " (", f1(q[2]), ", ", f1(q[3]), ")") }))
          whole <- all(stats::na.omit(x) == round(stats::na.omit(x)))   # e.g. age in years: range without decimals
          if (isTRUE(o$range)) out[[length(out) + 1]] <- row(indent("Min to max"), st(function(y) if (whole) paste0(format(min(y), big.mark = ","), " to ", format(max(y), big.mark = ","))
                                                                else paste0(f1(min(y)), " to ", f1(max(y)))))
        } else {
          # Categories: values in the dictionary's order first, then any others;
          # each as n (% of the column), small counts masked in the open report
          xv <- blank_na(x)
          declared <- if (nzchar(d$values[i])) strsplit(d$values[i], "|", fixed = TRUE)[[1]] else character(0)
          lv <- c(declared[declared %in% xv], sort(setdiff(unique(stats::na.omit(xv)), declared)))
          labs <- if (v == "SITEID") site_name(cx, lv) else value_labels(cx, "adsl", v, lv)
          if (!nzchar(d$value_labels[i]) && v != "SITEID") labs <- sentence_case(labs)   # add value_labels for nicer wording
          for (k in seq_along(lv)) out[[length(out) + 1]] <- row(indent(labs[k]), vapply(cols, function(inc) {
            n <- sum(inc & xv %in% lv[k])
            if (is_small(n, cx)) paste0("<", MIN_CELL_SIZE) else fmt_n_pct(n, sum(inc))
          }, ""))
        }
        # Missing row, when switched on and anything is missing
        miss <- is.na(if (is.numeric(x)) x else blank_na(x))
        if (isTRUE(o$missing) && any(miss)) out[[length(out) + 1]] <- row(indent("Missing"), vapply(cols, function(inc) {
          n <- sum(inc & miss); if (is_small(n, cx)) paste0("<", MIN_CELL_SIZE) else format(n, big.mark = ",") }, ""))
      }
      do.call(rbind, out)
    }

    # Table 1: by site, both reports. Table 2: by study group (closed), or all
    # participants pooled (open).
    by_site <- if (isTRUE(o$by_site) && "SITEID" %in% names(adsl)) summarize(breakdown_cols(cx, adsl, by = "SITEID"), skip = "SITEID") else NULL
    g <- group_col(cx, "efficacy")
    # (Site is left out of this table: the first table already shows it.)
    by_group <- if (is.null(g)) summarize(list(Overall = rep(TRUE, nrow(adsl))), skip = "SITEID")
                else summarize(breakdown_cols(cx, adsl, by = g), skip = c(g, "SITEID"))

    # Age distribution for the plot (closed: by group; open: all participants)
    # Age for the histogram
    age <- if ("AGE" %in% names(adsl) && is.numeric(adsl$AGE)) {
      g <- if (cx$closed) as.character(adsl[[group_col(cx, "efficacy")]]) else rep("All participants", nrow(adsl))
      data.frame(AGE = adsl$AGE, Group = factor(g, levels = unique(c(group_levels(g)))))
    } else NULL
    list(by_site = by_site, by_group = by_group, n_vars = nrow(dd), age = age)
  },

  report = function(cx, result) {
    o <- opts_or_defaults(module$options, cx$opts)
    # Table notes say which summaries are shown
    nums <- c(if (!identical(o$numeric, "median")) "mean (SD)", if (!identical(o$numeric, "mean")) "median (Q1, Q3)", if (isTRUE(o$range)) "min to max")
    common <- paste("All randomized participants.",
                    paste0("Numbers: ", paste(nums, collapse = ", "), "; categories: n (% of the column)."),
                    if (!isTRUE(o$missing)) "Missing values are not shown." else "",
                    "Characteristics are the columns of the adsl (subject level) data set with role BASELINE in config/data_dictionary.csv. No significance tests are shown.")
    out <- list()
    if (!is.null(result$by_site)) out <- c(out, list(block_table(result$by_site, title = "Baseline characteristics by site",
      note = paste(common, if (!cx$closed) paste(small_note(cx), "Site summaries of fewer than", MIN_CELL_SIZE, "values are shown as -.") else ""))))
    out <- c(out, list(block_table(result$by_group,
      title = if (cx$closed) "Baseline characteristics by study group" else "Baseline characteristics, all participants",
      note = paste(common, if (cx$closed) "Columns show the planned (randomized) group." else
                             paste("Study groups are pooled in the open report.", small_note(cx))))))
    if (!is.null(result$age)) {
      # Age histogram in 5-year bins; closed views overlay the groups
      d <- result$age[!is.na(result$age$AGE), ]
      p <- ggplot(d, aes(AGE, fill = Group)) +
        geom_histogram(binwidth = 5, boundary = 0, colour = "white", linewidth = 0.2, position = "identity", alpha = if (cx$closed) 0.6 else 1) +
        scale_fill_manual(values = DSMB_COLOURS) + labs(x = "Age (years)", y = "Participants") + theme_dsmb()
      if (!cx$closed) p <- p + theme(legend.position = "none")
      out <- c(out, list(block_plot(p, title = "Age at enrollment", height = 3)))
    }
    out
  }
)
