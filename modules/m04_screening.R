# =============================================================================
# Module 4 - Screening and eligibility (open report only).
#
# From the screening log (one row per person screened): how many were
# screened, consented, and randomized, overall and by site, and why people
# were not randomized (EXCLCAT = CONSORT category, EXCLREAS = reason).
# =============================================================================

module <- list(
  description = "People screened, consented, and randomized, overall and by site, and why people were not randomized.",
  needs = list(datasets = "screening", columns = list(screening = c("SCRNID", "SITEID", "SCRNDT"))),

  compute = function(cx) {
    # One row per person screened. Randomized: RANDFL = Y (or a
    # participant ID filled in). Consented: a consent date. Category
    # (EXCLCAT) and reason (EXCLREAS) for those not randomized.
    s <- cx$data$screening
    rand <- if ("RANDFL" %in% names(s)) s$RANDFL %in% "Y" else !is.na(blank_na(s$USUBJID))
    cons <- if ("RFICDT" %in% names(s)) !is.na(s$RFICDT) else NULL
    cat_ <- if ("EXCLCAT" %in% names(s)) blank_na(s$EXCLCAT) else rep(NA, nrow(s))
    rea  <- if ("EXCLREAS" %in% names(s)) blank_na(s$EXCLREAS) else rep(NA, nrow(s))
    cat_[!rand & is.na(cat_)] <- "REASON NOT RECORDED"
    # Columns: each site and Total
    cols <- breakdown_cols(cx, s, by = "SITEID")

    ### Flow ####
    # Screened, consented, randomized, not randomized, as n (%) of screened.
    # The Screened row is always 100%, so its percentages are dropped.
    rows <- list(Screened = rep(TRUE, nrow(s)))
    if (!is.null(cons)) rows$Consented <- cons
    rows$Randomized <- rand
    rows$`Not randomized` <- !rand
    flow <- xtab(rows, cols, cx, label = "")
    names(flow)[1] <- " "
    flow[1, -1] <- sub(" \\(100\\.0%\\)$", "", unlist(flow[1, -1]))

    ### Reasons not randomized (percent of those not randomized) ####
    # Each category, then its reasons indented under it; percentages are of
    # those not randomized at each site, and small counts are masked in the
    # open report
    nr <- !rand
    cats <- sort(unique(cat_[nr]))
    rrows <- list(); small <- logical(0)
    for (k in cats) {
      rrows[[sentence_case(k)]] <- nr & cat_ %in% k; small <- c(small, TRUE)
      for (r in sort(unique(stats::na.omit(rea[nr & cat_ %in% k])))) { rrows[[indent(r)]] <- nr & cat_ %in% k & rea %in% r; small <- c(small, TRUE) }
    }
    denom <- lapply(cols, function(inc) sum(inc & nr))
    reasons <- if (length(rrows)) xtab(rrows, lapply(cols, function(inc) inc & nr), cx, label = "Reason", small = small, denom = denom) else NULL

    # Counts by reason and category for the bar chart (all sites)
    plot_df <- if (any(nr & !is.na(rea))) {
      t <- as.data.frame(table(Reason = rea[nr], Category = cat_[nr]), stringsAsFactors = FALSE)
      t <- t[t$Freq > 0, ]; t$Category <- sentence_case(t$Category); t
    } else NULL

    # Headline figures: screened, consented, randomized, and screened per
    # randomized
    n_s <- nrow(s); n_r <- sum(rand)
    kpis <- list(list(value = format(n_s, big.mark = ","), label = "Screened",
                      sub = paste0("From ", fmt_date(min(s$SCRNDT, na.rm = TRUE)), " to ", fmt_date(max(s$SCRNDT, na.rm = TRUE)))))
    if (!is.null(cons)) kpis[[2]] <- list(value = format(sum(cons), big.mark = ","), label = "Consented",
                                          sub = sprintf("%.1f%% of those screened", 100 * sum(cons) / n_s))
    kpis[[length(kpis) + 1]] <- list(value = format(n_r, big.mark = ","), label = "Randomized",
                                     sub = sprintf("%.1f%% of those screened", 100 * n_r / n_s))
    kpis[[length(kpis) + 1]] <- list(value = if (n_r) sprintf("%.1f", n_s / n_r) else "-", label = "Screened per randomized",
                                     sub = "Lower is more efficient")
    list(kpis = kpis, flow = flow, reasons = reasons, plot_df = plot_df)
  },

  report = function(cx, result) {
    out <- list(
      block_kpis(result$kpis),
      block_table(result$flow, title = "Screening by site", note = "Percentages are of those screened at each site."))
    if (!is.null(result$reasons)) out <- c(out, list(block_table(result$reasons, title = "Reasons not randomized",
      note = paste("N: people not randomized. Categories follow the CONSORT flow diagram (column EXCLCAT of the screening log); reasons are as recorded (column EXCLREAS). Percentages are of those not randomized.", small_note(cx)))))
    if (!is.null(result$plot_df)) {
      d <- result$plot_df
      # Bars ordered by category, then by count
      d$Reason <- factor(d$Reason, levels = unique(d$Reason[order(d$Category, d$Freq)]))
      # Open report: bars for counts under MIN_CELL_SIZE are drawn at that length, faded, labelled "<5".
      sm <- is_small(d$Freq, cx)
      d$shown <- ifelse(sm, MIN_CELL_SIZE, d$Freq); d$lab <- ifelse(sm, paste0("<", MIN_CELL_SIZE), d$Freq)
      p <- ggplot(d, aes(shown, Reason, fill = Category)) + geom_col(aes(alpha = sm), width = 0.7) +
        scale_alpha_manual(values = c(`FALSE` = 1, `TRUE` = 0.35), guide = "none") +
        geom_text(aes(label = lab), hjust = -0.2, size = 3, colour = "#1F2A37") +
        scale_fill_manual(values = DSMB_COLOURS) + scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
        labs(x = "People not randomized", y = NULL) + theme_dsmb() + theme(panel.grid.major.y = element_blank())
      out <- c(out, list(block_plot(p, title = "Reasons not randomized", height = 3.6,
        note = paste("All sites combined.", if (!cx$closed) paste0("Faded bars are counts under ", MIN_CELL_SIZE, ", drawn at ", MIN_CELL_SIZE, ".") else ""))))
    }
    out
  }
)
