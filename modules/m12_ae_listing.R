# =============================================================================
# Module 12 - Adverse event listing.
#
# Every adverse event: participant, site, study group (closed views only),
# study day, onset and resolution dates, preferred term and body system,
# seriousness, severity, relatedness, action taken with the intervention,
# outcome, and the description; events new since the last report are flagged.
# Ordered by participant and onset date. Printed on landscape pages in Word.
# =============================================================================

module <- list(
  description = "Every adverse event, with dates, coding, seriousness, severity, relatedness, action taken, outcome, and description.",
  needs = list(datasets = c("adsl", "adae"), columns = list(adae = c("USUBJID"))),

  compute = function(cx) {
    ae <- cx$data$adae; adsl <- cx$data$adsl
    # has(): is column v in adae?
    has <- function(v) v %in% names(ae)
    # col(): column v of adae, passed through f (NULL if absent)
    col <- function(v, f = identity) if (has(v)) f(ae[[v]]) else NULL
    # yn(): Y/N codes as Yes/No; other codes (e.g. PROBABLE) as recorded
    yn <- function(x) ifelse(x %in% "Y", "Yes", ifelse(x %in% "N", "No", ifelse(is.na(x), "", as.character(x))))
    # Group (closed views only): the group the participant actually received
    g <- group_col(cx, "safety")
    m <- match(ae$USUBJID, adsl$USUBJID)
    # One row per AE; columns are added only when present in adae
    lst <- data.frame(Participant = ae$USUBJID, check.names = FALSE, stringsAsFactors = FALSE)
    if ("SITEID" %in% names(adsl)) lst$Site <- site_name(cx, adsl$SITEID[m])
    if (!is.null(g)) lst$Group <- as.character(adsl[[g]][m])
    # add(): add a column to the listing if present
    add <- function(name, v) if (!is.null(v)) lst[[name]] <<- v
    add("Study day", col("ASTDY"))
    add("Onset", col("ASTDT", function(x) fmt_date(x, "%Y-%m-%d")))
    add("Resolved", col("AENDT", function(x) fmt_date(x, "%Y-%m-%d")))
    add("Preferred term", col("AEDECOD"))
    add("Body system", col("AEBODSYS"))
    add("Serious", col("AESER", yn))
    add("Severity", col("AESEV", sentence_case))
    add("Grade", col("AETOXGR"))
    add("Related", col("AEREL", yn))
    add("Action taken", col("AEACN", sentence_case))
    add("Outcome", col("AEOUT", sentence_case))
    add("Description", col("AEDESC"))
    if (has("NEWFL") && !is.null(cx$prior)) lst$New <- ifelse(ae$NEWFL %in% "Y", "New", "")
    # Ordered by participant, then onset; missing values shown as blanks
    ord <- order(ae$USUBJID, if (has("ASTDT")) ae$ASTDT else seq_len(nrow(ae)))
    lst <- lst[ord, , drop = FALSE]; rownames(lst) <- NULL
    lst[] <- lapply(lst, function(x) { x <- as.character(x); x[is.na(x) | x == "NA"] <- ""; x })
    list(listing = lst, n = nrow(lst), n_new = if ("New" %in% names(lst)) sum(lst$New == "New") else NA,
         n_part = length(unique(ae$USUBJID)))
  },

  report = function(cx, result) {
    list(
      block_text(paste0("**", format(result$n, big.mark = ","), "** adverse events in **", format(result$n_part, big.mark = ","), "** participants",
                        if (!is.na(result$n_new)) paste0("; **", result$n_new, "** new since the last report") else "", ".")),
      block_table(result$listing, title = "Listing of adverse events", listing = TRUE, page_length = 15, landscape = TRUE,
        note = paste("Ordered by participant and onset date. Study day: days from randomization (day 0).",
                     if (cx$closed) "Group: the group the participant actually received." else "",
                     "Search the listing by term, participant, or site. In Word the listing is printed on landscape pages.")))
  }
)
