# =============================================================================
# Module 9 - Protocol deviations.
#
# Deviations by type (DVDECOD) and category (DVCAT, e.g. major/minor), with
# the number new since the last report (NEWFL); participants with a deviation
# by site (open) or by planned group (closed); deviations over time; and a
# listing with the description (DVTERM).
# =============================================================================

module <- list(
  description = "Protocol deviations by type and severity, by site or study group, new since the last report, and a full listing.",
  needs = list(datasets = c("adsl", "addv"), columns = list(addv = c("USUBJID", "ASTDT"))),

  compute = function(cx) {
    dv <- cx$data$addv; adsl <- cx$data$adsl
    # has(): is column v in addv?
    has <- function(v) v %in% names(dv)
    # Type (DVDECOD), category (DVCAT, e.g. major or minor), and whether
    # each deviation is new since the last report (NEWFL)
    type <- if (has("DVDECOD")) sentence_case(blank_na(dv$DVDECOD)) else rep("Deviation", nrow(dv))
    type[is.na(type)] <- "Type not recorded"
    catg <- if (has("DVCAT")) sentence_case(blank_na(dv$DVCAT)) else rep(NA, nrow(dv))
    new <- if (has("NEWFL")) dv$NEWFL %in% "Y" else rep(NA, nrow(dv))
    has_prior <- !is.null(cx$prior)
    cat_lv <- sort(unique(stats::na.omit(catg)))

    ### By type ####
    # One row per type, most common first: counts by category, total,
    # participants, and new; then an "All deviations" row
    tl <- names(sort(table(type), decreasing = TRUE))
    by_type <- data.frame(Type = tl, stringsAsFactors = FALSE)
    for (k in cat_lv) by_type[[k]] <- vapply(tl, function(t) sum(type == t & catg %in% k), 1)
    by_type$Total <- vapply(tl, function(t) sum(type == t), 1)
    by_type$Participants <- vapply(tl, function(t) length(unique(dv$USUBJID[type == t])), 1)
    if (has_prior && has("NEWFL")) by_type$`New since last report` <- vapply(tl, function(t) sum(type == t & new), 1)
    tot <- by_type[1, ]; tot$Type <- "All deviations"
    for (k in setdiff(names(by_type), "Type")) tot[[k]] <- if (k == "Participants") length(unique(dv$USUBJID)) else sum(by_type[[k]])
    by_type <- rbind(by_type, tot)

    ### Participants with a deviation, by site (open) or group (closed) ####
    cols <- breakdown_cols(cx, adsl)
    # ids(): logical over adsl: participants with a deviation in `sel`
    ids <- function(sel) adsl$USUBJID %in% dv$USUBJID[sel]
    rows <- c(list(`Any deviation` = ids(rep(TRUE, nrow(dv)))),
              setNames(lapply(cat_lv, function(k) ids(catg %in% k)), indent(paste(cat_lv, "deviation"))),
              if (has_prior && has("NEWFL")) list(`New deviation since the last report` = ids(new)))
    by_col <- xtab(rows, cols, cx, label = "Participants with")
    # Last row: number of deviations (events) in each column
    ev <- c("Deviations (events)", vapply(cols, function(i) format(sum(dv$USUBJID %in% adsl$USUBJID[i]), big.mark = ","), ""))
    by_col <- rbind(by_col, setNames(as.list(ev), names(by_col)))

    ### Over time (month of the deviation) ####
    # Deviations per calendar month and category, for the bar chart
    m <- format(dv$ASTDT, "%Y-%m")
    over <- as.data.frame(table(Month = m, Category = ifelse(is.na(catg), "Not categorized", catg)), stringsAsFactors = FALSE)
    over$Month <- as.Date(paste0(over$Month, "-01"))

    ### Listing ####
    # One row per deviation, most recent first. Group column in closed
    # views only.
    lst <- data.frame(`Participant` = dv$USUBJID, check.names = FALSE, stringsAsFactors = FALSE)
    if ("SITEID" %in% names(adsl)) lst$Site <- site_name(cx, adsl$SITEID[match(dv$USUBJID, adsl$USUBJID)])
    g <- group_col(cx, "efficacy")
    if (!is.null(g)) lst$Group <- as.character(adsl[[g]][match(dv$USUBJID, adsl$USUBJID)])
    lst$Date <- fmt_date(dv$ASTDT, "%Y-%m-%d")
    if (has("ASTDY")) lst$`Study day` <- dv$ASTDY
    lst$Type <- type
    if (has("DVCAT")) lst$Category <- catg
    if (has("DVTERM")) lst$Description <- dv$DVTERM
    if (has_prior && has("NEWFL")) lst$New <- ifelse(new, "New", "")
    lst <- lst[order(dv$ASTDT, decreasing = TRUE), ]; rownames(lst) <- NULL

    # Headline figures: deviations, participants with one, and one
    # figure per category
    n_new <- if (has_prior && has("NEWFL")) sum(new) else NA
    kpis <- list(list(value = format(nrow(dv), big.mark = ","), label = "Deviations",
                      sub = if (!is.na(n_new)) paste0(n_new, " new since the last report") else "First report"),
                 list(value = format(length(unique(dv$USUBJID)), big.mark = ","), label = "Participants with a deviation",
                      sub = sprintf("%.1f%% of randomized", 100 * length(unique(dv$USUBJID)) / nrow(adsl))))
    for (k in cat_lv) kpis[[length(kpis) + 1]] <- list(value = format(sum(catg %in% k), big.mark = ","), label = paste(k, "deviations"),
      sub = if (!is.na(n_new)) paste0(sum(catg %in% k & new), " new") else NULL)
    list(kpis = kpis, by_type = by_type, by_col = by_col, over = over, listing = lst)
  },

  # A message instead of the tab when no deviations are recorded
  check = function(cx) if (is.null(cx$data$addv) || !nrow(cx$data$addv)) list(kind = "info", text = "No protocol deviations have been recorded in this data version.") else TRUE,

  report = function(cx, result) {
    # Bar chart of deviations by month, coloured by category
    o <- result$over
    p <- ggplot(o, aes(Month, Freq, fill = Category)) + geom_col(width = 25) +
      scale_fill_manual(values = DSMB_COLOURS[c(2, 1, 5)]) + scale_x_date(date_labels = "%b %y") +
      labs(x = NULL, y = "Deviations") + theme_dsmb()
    list(
      block_kpis(result$kpis),
      block_table(result$by_type, title = "Deviations by type", note = "Counts of deviations (events); Participants: participants with at least one of that type."),
      block_table(result$by_col, title = if (cx$closed) "Participants with a deviation, by study group" else "Participants with a deviation, by site",
                  note = paste(if (cx$closed) "Columns show the planned (randomized) group." else "", small_note(cx))),
      block_plot(p, title = "Deviations by month", height = 3),
      block_table(result$listing, title = "Listing of protocol deviations", listing = TRUE, page_length = 10,
                  note = "Most recent first. Description: as recorded in the addv (protocol deviations) data set, column DVTERM."))
  }
)
