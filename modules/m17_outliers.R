# =============================================================================
# Module 17 - Outlier review.
#
# Potential outliers in every continuous variable: numeric adsl columns in
# config/data_dictionary.csv and continuous outcomes in
# config/endpoint_dictionary.csv. Values are only flagged for review; nothing
# is changed or removed. The rule (R/outliers.R) is computed within each
# parameter and visit with study groups pooled, so the check itself never uses
# treatment assignment:
#   modified z-score |M| > 3.5 (Iglewicz & Hoaglin, 1993; NIST/SEMATECH
#   e-Handbook 1.3.5.17; Leys et al., 2013), Tukey's fences (Tukey, 1977), or
#   the adjusted boxplot for skewed data (Hubert & Vandervieren, 2008).
#
# Display options (panel on the right; defaults in R/settings.R): which
# variable, the method and cutoff, and the scale (log for right-skewed values).
# With all variables: a summary, an overview plot, and every flagged value.
# With one variable: its plot with the limits at each visit, and its flagged
# values.
# =============================================================================

module <- list(
  description = "Potential outliers in continuous variables, for review: values far from the rest at the same visit. Nothing is changed or removed.",
  needs = list(datasets = "adsl", columns = list(adsl = c("USUBJID", "RANDDT"))),
  # Display options panel: variable, rule (method and cutoff), and scale.
  # The cutoff follows the method chosen (`follow`).
  options = list(
    title = "Outlier review",
    lead = "For this tab only. Values are only flagged for review. Reports built in the Report tab use the same choices.",
    groups = list(
      list(items = list(
        opt_select("variable", "Variable", choices = outlier_variable_choices, default = OUTLIER_VARIABLE))),
      list(label = "Rule", items = list(
        opt_choice("method", "Method", c("Modified z-score" = "modz", "Tukey's fences" = "tukey",
                                         if (requireNamespace("robustbase", quietly = TRUE)) c("Adjusted boxplot (skewed data)" = "adjbox")),
                   default = OUTLIER_METHOD),
        opt_number("cutoff", "Cutoff", default = OUTLIER_CUTOFF[[OUTLIER_METHOD]], min = 0.5, max = 20, step = 0.5,
                   follow = list(option = "method", values = as.list(OUTLIER_CUTOFF)),
                   sub = "Standard: 3.5 for the modified z-score; 1.5 for Tukey's fences and the adjusted boxplot."))),
      list(label = "Scale", items = list(
        opt_choice("scale", "Check values on", c("The scale set for each variable" = "dictionary", "Original units" = "linear", "Log scale" = "log"),
                   default = OUTLIER_SCALE_MODE,
                   sub = "Log suits right-skewed values such as many lab results (OUTLIER_SCALE in the endpoint dictionary)."))))),
  # A message instead of the tab when there is nothing to check
  check = function(cx) {
    if (!nrow(outlier_variables(cx)))
      return(list(kind = "info", text = "No continuous variables found: no numeric columns of the adsl (subject level) data set in config/data_dictionary.csv and no TYPE = continuous outcomes with data."))
    TRUE
  },

  compute = function(cx) {
    # The rule in use: from the panel, or the OUTLIER_* defaults in
    # R/settings.R
    o <- opts_or_defaults(module$options, cx$opts)
    method <- if (o$method %in% names(OUTLIER_CUTOFF)) o$method else OUTLIER_METHOD
    cutoff <- suppressWarnings(as.numeric(o$cutoff)); if (is.na(cutoff) || cutoff <= 0) cutoff <- OUTLIER_CUTOFF[[method]]
    # Every continuous variable, checked with the rule (R/outliers.R).
    # res: one row per value checked, with its limits and OUTLIER = Y
    # when flagged.
    vars <- outlier_variables(cx); vars$name <- outlier_variable_label(vars)
    res <- outlier_scan(cx, vars, method, cutoff, o$scale)
    sel <- if (o$variable %in% vars$key) o$variable else "all"
    adsl <- cx$data$adsl
    res$Variable <- vars$name[match(res$key, vars$key)]
    res$Visit <- ifelse(is.na(res$AVISITN), "Enrollment", visit_label(cx, ifelse(is.na(res$AVISITN), 0, res$AVISITN)))
    # flag: flagged values; checked: values in groups large enough to check
    flag <- res$OUTLIER %in% "Y"; checked <- is.na(res$CHECK_NOTE)

    # Summary: every variable
    summ <- do.call(rbind, lapply(seq_len(nrow(vars)), function(i) {
      k <- res$key == vars$key[i]; n <- sum(k & checked); nf <- sum(k & flag)
      data.frame(Variable = vars$name[i], Scale = if (any(res$SCALE[k] == "LOG")) "Log" else "Original",
                 `Values checked` = format(n, big.mark = ","), `Values flagged` = fmt_n_pct(nf, n),
                 `Participants flagged` = format(length(unique(res$USUBJID[k & flag])), big.mark = ","),
                 `Not checked` = format(sum(k & !checked), big.mark = ","), check.names = FALSE, stringsAsFactors = FALSE)
    }))

    # The selection: one variable, or all
    s <- if (sel == "all") res else res[res$key == sel, , drop = FALSE]
    # Flagged values, by variable and visit, furthest from the centre first
    sf <- s[s$OUTLIER %in% "Y", , drop = FALSE]
    sf <- sf[order(match(sf$key, vars$key), sf$AVISITN, -abs(ifelse(is.na(sf$SCORE), 0, sf$SCORE)), -sf$VALUE), , drop = FALSE]
    # num(): a number with one decimal ("" if missing)
    num <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", digits = 1, big.mark = ","))
    # Listing of flagged values with the limits they fell outside
    lst <- data.frame(Variable = sf$Variable, Visit = sf$Visit, Participant = sf$USUBJID, check.names = FALSE, stringsAsFactors = FALSE)
    if ("SITEID" %in% names(adsl)) lst$Site <- site_name(cx, adsl$SITEID[match(sf$USUBJID, adsl$USUBJID)])
    g <- group_col(cx, "efficacy"); if (!is.null(g)) lst$Group <- as.character(adsl[[g]][match(sf$USUBJID, adsl$USUBJID)])
    lst$Value <- num(sf$VALUE); lst$`Lower limit` <- num(sf$LOWER); lst$`Upper limit` <- num(sf$UPPER)
    if (method == "modz") lst$`Modified z` <- num(sf$SCORE)
    if (sel != "all") lst$Variable <- NULL
    rownames(lst) <- NULL

    # kp(): a count with thousands separators
    kp <- function(x) format(x, big.mark = ",")
    # Headline figures: variables, values checked, values and participants
    # flagged
    kpis <- list(
      list(value = if (sel == "all") kp(nrow(vars)) else "1", label = "Variables checked",
           sub = if (sel == "all") "Numeric baseline columns and continuous outcomes" else vars$name[vars$key == sel]),
      list(value = kp(sum(is.na(s$CHECK_NOTE))), label = "Values checked", sub = "Randomized participants, every visit"),
      list(value = kp(nrow(sf)), label = "Values flagged", sub = sprintf("%.1f%% of values checked", 100 * nrow(sf) / max(1, sum(is.na(s$CHECK_NOTE))))),
      list(value = kp(length(unique(sf$USUBJID))), label = "Participants flagged", sub = "With at least one flagged value"))
    list(summ = summ, s = s, lst = lst, kpis = kpis, sel = sel, vars = vars, method = method, cutoff = cutoff,
         log_vars = unique(res$Variable[res$SCALE == "LOG"]), notes = unique(stats::na.omit(s$CHECK_NOTE)))
  },

  report = function(cx, result) {
    s <- result$s
    # The rule in words, for the notes
    rule <- outlier_rule_text(result$method, result$cutoff)
    rule <- sub(" Computed within each parameter and visit, arms pooled.", " Computed within each variable and visit, with study groups pooled.", rule, fixed = TRUE)
    scale_txt <- if (length(result$log_vars)) paste0("Checked on the log scale (limits shown in original units): ", paste(result$log_vars, collapse = "; "), ".") else ""
    review <- "Flagged values are for review (for example, data entry or unit errors); they are not removed or changed."
    out <- list(block_kpis(result$kpis, note = paste(rule, review)))
    out <- c(out, list(block_table(result$summ, title = "Outlier check, all continuous variables",
      note = paste(rule, scale_txt, "Not checked: values in a visit with fewer than", OUTLIER_MIN_N, "values, or zero or negative values on the log scale."))))

    # Plot: every value by visit, flagged values highlighted, limits as dashed lines
    if (nrow(s)) {
      s$visit_f <- factor(s$Visit, levels = unique(s$Visit[order(ifelse(is.na(s$AVISITN), -1, s$AVISITN))]))
      # Spread the points sideways within each visit so they do not overlap
      s$x <- as.numeric(s$visit_f) + ((stats::ave(seq_len(nrow(s)), s$key, s$visit_f, FUN = seq_along) * 0.618) %% 1 - 0.5) * 0.5
      s$flag <- s$OUTLIER %in% "Y"
      lim <- unique(s[!is.na(s$LOWER), c("Variable", "visit_f", "LOWER", "UPPER")])
      lim$x <- as.numeric(lim$visit_f)
      one <- result$sel != "all"
      s$Variable <- factor(s$Variable, levels = intersect(result$vars$name, s$Variable))   # panels in dictionary order
      lim$Variable <- factor(lim$Variable, levels = levels(s$Variable))
      # Short visit names when several panels share the width ("Month 3" -> "M3")
      vlab <- if (one) levels(s$visit_f) else sub("^Baseline$", "Base", sub("^Enrollment$", "Enrol.", sub("^Month ", "M", levels(s$visit_f))))
      # Grey points within the limits, red points flagged, dashed limits; one
      # panel per variable when showing all
      p <- ggplot(s, aes(x, VALUE)) +
        geom_point(data = s[!s$flag, ], colour = "#8592A1", alpha = 0.3, size = if (one) 1 else 0.6, stroke = 0) +
        geom_segment(data = lim, aes(x = x - 0.38, xend = x + 0.38, y = LOWER, yend = LOWER), colour = "#1F2A37", linetype = "22", linewidth = 0.45) +
        geom_segment(data = lim, aes(x = x - 0.38, xend = x + 0.38, y = UPPER, yend = UPPER), colour = "#1F2A37", linetype = "22", linewidth = 0.45) +
        geom_point(data = s[s$flag, ], colour = "#B5553C", size = if (one) 2.2 else 1.4) +
        scale_x_continuous(breaks = seq_along(levels(s$visit_f)), labels = vlab, expand = expansion(add = 0.5)) +
        labs(x = NULL, y = if (one) result$vars$name[result$vars$key == result$sel] else NULL) + theme_dsmb() +
        theme(panel.grid.major.x = element_blank())
      if (one && any(s$SCALE == "LOG")) p <- p + scale_y_log10()
      n_v <- length(unique(s$key))
      if (!one) p <- p + facet_wrap(~ Variable, scales = "free", ncol = 3) +
        theme(axis.text.x = element_text(size = 7), strip.text = element_text(size = 8))
      out <- c(out, list(block_plot(p, title = if (one) paste0(result$vars$name[result$vars$key == result$sel], ": values by visit") else "All continuous variables: values by visit",
        height = if (one) 3.6 else 2.3 * ceiling(n_v / 3) + 0.3,
        note = paste("Grey: values within the limits. Red: flagged values. Dashed lines: lower and upper limits at each visit.",
                     if (one && any(s$SCALE == "LOG")) "Log axis." else if (!one) "Each panel has its own axes; M3 = month 3, Base = baseline, Enrol. = enrollment." else ""))))
    }
    out <- c(out, list(block_table(result$lst, listing = TRUE, page_length = 15,
      title = if (result$sel == "all") "Flagged values, all variables" else "Flagged values",
      note = paste("Ordered by variable, visit, and distance from the centre.",
                   if (result$method == "modz") "Modified z: the value's modified z-score (on the log scale when the variable is checked on the log scale)." else "",
                   if (cx$closed) "Group: planned (randomized) group." else ""))))
    # Nothing flagged: a sentence instead of an empty listing
    if (!nrow(result$lst)) out[[length(out)]] <- block_text("*No values were flagged with this rule.*", title = "Flagged values")
    out
  }
)
