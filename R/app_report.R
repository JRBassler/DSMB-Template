# =============================================================================
# app_report.R - the downloaded report
#
# Every report built in the Report tab is a .zip holding:
#   report.docx        the report, editable in Word
#   session_info.txt   R version, packages, data version, view, settings
#   renv.lock          package versions, so the report can be reproduced
#   report_selection.json / draft_comments.json
#                      the tabs chosen (and comments), to load back later
#
# The Word file is written from the same blocks the app shows on screen
# (R/app_modules.R), so the two cannot disagree. Main entry points:
#   make_report_zip()     the whole .zip
#   build_report_docx()   the Word file
#   add_block_docx()      one block (table, figure, text, ...) in Word
# =============================================================================

# a %||0% b: a, unless it is NULL or a single NA, then b.
`%||0%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

### Reproducibility files ####

# write_lockfile(): package versions in renv's lockfile format. Uses the
# project's renv.lock if there is one; otherwise records the versions loaded
# in this session.
write_lockfile <- function(path, root = ".") {
  proj <- file.path(root, "renv.lock")
  if (file.exists(proj)) return(invisible(file.copy(proj, path, overwrite = TRUE)))
  pk <- sort(unique(c(loadedNamespaces(), "shiny", "bslib", "ggplot2", "DT", "officer", "flextable", "survival", "yaml")))
  pk <- pk[vapply(pk, function(p) nzchar(system.file(package = p)), TRUE)]
  base <- rownames(utils::installed.packages(priority = "base"))
  pk <- setdiff(pk, base)
  pkgs <- lapply(pk, function(p) list(Package = p, Version = as.character(utils::packageVersion(p)),
                                      Source = "Repository", Repository = "CRAN"))
  names(pkgs) <- pk
  lock <- list(R = list(Version = paste(R.version$major, R.version$minor, sep = "."),
                        Repositories = list(list(Name = "CRAN", URL = "https://cloud.r-project.org"))),
               Packages = pkgs)
  writeLines(jsonlite::toJSON(lock, auto_unbox = TRUE, pretty = TRUE), path)
}

# write_session_info(): session_info.txt: when and how the report was made
# (app and data version, view, report type, sections, display options,
# settings) and the R session (R version and packages).
write_session_info <- function(path, cx, included, mods = NULL, plan = NULL) {
  s <- c("DSMB report: session information",
         paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
         paste("Study:", cx$cfg$study$id, "-", cx$cfg$study$title),
         paste("App version:", APP_VERSION),
         paste("Data version:", cx$version$id, "| data as of", format(cx$data_as_of), "| folder", cx$version$folder),
         paste("Report view:", cx$view_label),
         paste("Report type:", if (identical(plan$mode, "draft")) "Report Draft (for internal review)" else "Full report",
               if (!is.null(plan)) "- sections chosen in the Report tab" else ""),
         if (identical(plan$mode, "draft")) paste0("Reviewer: ", plan$reviewer %||0% "", "; review date: ", plan$review_date %||0% ""),
         paste("Sections included:", paste(included, collapse = ", ")),
         "Display options (from the app's Display options panel, or the defaults in R/settings.R):",
         if (!is.null(mods)) options_text(mods, cx),
         paste0("  Ordinal test = ", ORDINAL_TEST),
         "", "Report settings (R/settings.R):",
         paste0("  MIN_CELL_SIZE = ", MIN_CELL_SIZE, "; OPEN_GROUP_BY = ", OPEN_GROUP_BY,
                "; OUTLIER_METHOD = ", OUTLIER_METHOD, "; OUTLIER_CUTOFF = ", OUTLIER_CUTOFF[[OUTLIER_METHOD]]),
         "", "R session:", utils::capture.output(print(utils::sessionInfo())))
  writeLines(s, path)
}

### Word: column widths and page orientation ####
# listing_widths(): column widths (inches) for a table that must fit `maxw`: short columns (codes, dates, Yes/No)
# keep room for their longest word so they never wrap letter by letter; long
# text columns (descriptions) give up space first when the page is too narrow.
# `cw` is the width of one character in inches and `pad` the cell padding.
listing_widths <- function(df, maxw, cw = 0.066, pad = 0.12) {
  # words(): length of the longest word in x
  words <- function(x) { x <- unlist(strsplit(as.character(x), " +")); if (length(x)) max(nchar(x), na.rm = TRUE) else 0 }
  want <- minw <- natural <- numeric(ncol(df))
  for (j in seq_along(df)) {
    v <- as.character(df[[j]]); v[is.na(v)] <- ""; n <- nchar(v)
    q <- if (length(n)) stats::quantile(n, 0.9, names = FALSE) else 0
    minw[j] <- max(words(names(df)[j]), if (!any(grepl(" ", v))) max(n, 0) else min(words(v), 12), 3) * cw + pad
    natural[j] <- max(minw[j], nchar(names(df)[j]) * cw * 0.7 + pad, q * cw + pad)
    want[j] <- min(2.4, natural[j])
  }
  # minw: never narrower than the longest word (or the whole value, for codes)
  # natural: wide enough for 90% of the values on one line
  if (sum(want) <= maxw) {   # room to spare: give it to columns whose text would still wrap
    short <- pmax(0, natural - want)
    if (sum(short) > 0) want <- want + short * min(1, (maxw - sum(want)) / sum(short))
    return(want)
  }
  # Too wide: take the excess from the columns with room above their minimum
  slack <- want - minw; need <- sum(want) - maxw
  if (need <= sum(slack)) want - slack * need / sum(slack) else minw * maxw / sum(minw)
}

# page_section(): end the current section of the Word file with the given
# orientation and start type. A wide table goes on its own landscape pages:
# page_section(portrait, continuous) before it, page_section(landscape,
# nextPage) after it. Report Drafts repeat their draft header in every section.
page_section <- function(doc, orient, type) {
  d <- officer::docx_dim(doc)$page
  w <- min(d[["width"]], d[["height"]]); h <- max(d[["width"]], d[["height"]])
  officer::body_end_block_section(doc, officer::block_section(officer::prop_section(
    page_size = officer::page_size(width = w, height = h, orient = orient), type = type,
    header_default = .docx_inserts$header)))
}

### Report Drafts: the page header and comment boxes ####
# The page header of every Report Draft (see the Report tab).
DRAFT_HEADER <- "DRAFT FOR INTERNAL REVIEW - NOT FOR DISTRIBUTION"
# draft_header(): DRAFT_HEADER as a Word page header (centred, garnet, bold).
draft_header <- function() officer::block_list(officer::fpar(
  officer::ftext(DRAFT_HEADER, officer::fp_text(color = "#8C2B36", bold = TRUE, font.size = 9, font.family = "Calibri")),
  fp_p = officer::fp_par(text.align = "center")))

# comment_box_docx(): a reviewer's comment, in a shaded box with an amber rule
# on the left. Nothing is added when the comment is empty.
comment_box_docx <- function(doc, text, width = 6.5, label = "Review comment") {
  if (is.null(text) || !nzchar(trimws(text))) return(doc)
  ft <- flextable::flextable(data.frame(x = paste0(label, ": ", trimws(text))))
  ft <- flextable::delete_part(ft, part = "header")
  ft <- flextable::bg(ft, bg = "#FFF4D6", part = "body")
  ft <- flextable::border_remove(ft)
  ft <- flextable::border(ft, border.left = officer::fp_border(color = "#C08A2E", width = 3), part = "body")
  ft <- flextable::fontsize(ft, size = 9, part = "body"); ft <- flextable::italic(ft, part = "body")
  ft <- flextable::padding(ft, padding.top = 4, padding.bottom = 4, padding.left = 8, padding.right = 6, part = "body")
  ft <- flextable::width(ft, j = 1, width = width)
  doc <- flextable::body_add_flextable(doc, ft, align = "left")
  officer::body_add_par(doc, "", style = "Normal")
}

# report_items(): the items of a tab a reviewer can pick: headline figures, tables, figures,
# and text blocks (not titles, page breaks, or screen-only notes). `key` stays
# the same as long as the titles do. Returns a data frame: index (position in
# blocks), key, label, kind (Table, Listing, Figure, Text, Headline figures).
report_items <- function(blocks) {
  lab <- vapply(blocks, function(b) {
    if (isTRUE(b$screen_only) || b$type %in% c("title", "pagebreak")) return(NA_character_)
    if (b$type == "kpis") return(if (!is.null(b$title)) b$title else "Headline figures")
    if (!is.null(b$title) && nzchar(b$title)) return(b$title)
    if (b$type == "text") { t <- gsub("[*#_`>]", "", b$text); t <- trimws(gsub("\\s+", " ", t))
      return(paste0("Text: ", if (nchar(t) > 60) paste0(substr(t, 1, 57), "...") else t)) }
    paste(sentence_case(b$type))
  }, "")
  kind <- vapply(blocks, function(b) switch(b$type, kpis = "Headline figures", table = if (isTRUE(b$listing)) "Listing" else "Table",
                                             plot = "Figure", text = "Text", ""), "")
  keep <- !is.na(lab)
  data.frame(index = which(keep), key = make.unique(lab[keep], sep = " #"), label = lab[keep], kind = kind[keep], stringsAsFactors = FALSE)
}

### Word: one block ####
# md_fpar(): one paragraph of Markdown as a Word paragraph. Emphasis marks
# (* _ ` #) are dropped, and links written as [text](address) become working
# links.
md_fpar <- function(para) {
  clean <- function(x) gsub("[*_`#]", "", x)
  link <- gregexpr("\\[[^]]*\\]\\([^) ]+\\)", para)
  hits <- regmatches(para, link)[[1]]; rest <- regmatches(para, link, invert = TRUE)[[1]]
  runs <- list(officer::ftext(clean(rest[1])))
  for (i in seq_along(hits)) runs <- c(runs, list(
    officer::hyperlink_ftext(clean(sub("^\\[([^]]*)\\].*$", "\\1", hits[i])), href = sub("^.*\\]\\(([^)]*)\\)$", "\\1", hits[i])),
    officer::ftext(clean(rest[i + 1]))))
  do.call(officer::fpar, runs)
}

# add_block_docx(): write one block to the Word file: its title (as a heading),
# an optional review comment (b$comment), the content, then its note.
#   table   small tables with flextable; tables over 40 rows (and listings with
#           a Description) as Word markup inserted after saving (table_wml())
#   kpis    a small Measure / Value / Detail table
#   plot    a ggplot, or a stacked plot drawn to PNG first
#   text    one paragraph per blank-line-separated paragraph, without Markdown
#           marks; links stay as working links (md_fpar())
#   title / pagebreak   the report cover's title and page breaks
# Screen-only blocks are skipped.
add_block_docx <- function(doc, b) {
  if (isTRUE(b$screen_only)) return(doc)
  if (b$type == "table" && isTRUE(b$landscape)) {
    doc <- page_section(doc, "portrait", "continuous")
    b$landscape <- FALSE; b$max_width <- 9
    doc <- add_block_docx(doc, b)
    return(page_section(doc, "landscape", "nextPage"))
  }
  # A table wider than b$split_cols columns (after the first) is written as
  # several tables, each repeating the first column: the title and comment go
  # with the first part and the note with the last. An empty line between the
  # parts keeps Word from joining them into one table.
  if (b$type == "table" && !is.null(b$split_cols) && ncol(b$data) - 1 > b$split_cols) {
    rest <- seq(2, ncol(b$data)); parts <- split(rest, ceiling(seq_along(rest) / b$split_cols))
    for (k in seq_along(parts)) {
      bk <- b; bk$split_cols <- NULL; bk$data <- b$data[, c(1, parts[[k]]), drop = FALSE]
      if (k > 1) { bk$title <- NULL; bk$comment <- NULL }
      if (k < length(parts)) bk$note <- NULL
      doc <- add_block_docx(doc, bk)
      if (k < length(parts)) doc <- officer::body_add_par(doc, "", style = "Normal")
    }
    return(doc)
  }
  if (b$type == "pagebreak") return(officer::body_add_break(doc))
  if (b$type == "title") {
    ctr <- officer::fp_par(text.align = "center", padding.top = 6, padding.bottom = 6, line_spacing = 1.3)
    doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(b$text, officer::fp_text(font.size = 20, bold = TRUE)), fp_p = ctr))
    for (l in b$lines) doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(l, officer::fp_text(font.size = 13)), fp_p = ctr))
    return(doc)
  }
  if (!is.null(b$title)) doc <- officer::body_add_par(doc, b$title, style = paste("heading", if (is.null(b$heading)) 3 else b$heading))
  if (!is.null(b$comment)) doc <- comment_box_docx(doc, b$comment, width = if (is.null(b$max_width)) 6.5 else b$max_width)
  if (b$type == "kpis") {
    txt <- function(k, f) if (is.null(k[[f]])) "" else as.character(k[[f]])
    df <- data.frame(Measure = vapply(b$items, txt, "", "label"), Value = vapply(b$items, txt, "", "value"),
                     Detail = vapply(b$items, txt, "", "sub"))
    b$type <- "table"; b$data <- df
  }
  if (b$type == "text") {
    for (para in strsplit(b$text, "\n\n", fixed = TRUE)[[1]])
      doc <- officer::body_add_fpar(doc, md_fpar(para), style = "Normal")
  } else if (b$type == "table") {
    df <- b$data
    if (!nrow(df)) { doc <- officer::body_add_par(doc, "No records.", style = "Normal") }
    else {
      df[] <- lapply(df, function(x) if (inherits(x, "Date")) format(x) else x)
      blank <- !nzchar(trimws(names(df)))            # flextable needs a name for every column
      names(df)[blank] <- strrep(" ", seq_len(sum(blank)))
      names(df) <- make.unique(names(df), sep = " ")
      ft <- flextable::flextable(df)
      ft <- flextable::theme_booktabs(ft)
      ft <- flextable::fontsize(ft, size = if (isTRUE(b$listing)) 7.5 else 9, part = "all")
      # Fit the page width by wrapping long text, not by shrinking the font:
      # cap very wide columns, then scale all columns to the page if needed.
      # Long listings: widths from text length (measuring every cell is slow).
      maxw <- if (is.null(b$max_width)) 6.5 else b$max_width
      # In Word, a listing's Description goes on its own full-width line under each row.
      below <- if (isTRUE(b$listing) && "Description" %in% names(df)) "Description" else NULL
      # (character widths: 7 pt text in long tables written as Word markup, 9 pt otherwise)
      small_font <- nrow(df) > 40 || !is.null(below)
      if (isTRUE(b$listing)) w <- listing_widths(df[setdiff(names(df), below)], maxw, cw = if (small_font) 0.062 else 0.076)
      else {
        w <- pmin(flextable::dim_pretty(ft)$widths, 2.6)
        # Too wide: narrow the columns with room to spare first, so short words never break
        if (sum(w) > maxw) w <- listing_widths(df, maxw, cw = 0.076)
      }
      if (nrow(df) > 40 || !is.null(below)) {
        # Large tables are written as plain Word table markup and dropped into
        # the finished file: flextable and officer slow down sharply on big tables.
        token <- paste0("DSMBINSERT", length(.docx_inserts$tables) + 1, "X")
        .docx_inserts$tables[[token]] <- table_wml(df, w, font_pt = if (isTRUE(b$listing)) 7 else 9, below = below)
        doc <- officer::body_add_par(doc, token, style = "Normal")
      } else {
        ft <- flextable::width(ft, width = w)
        ft <- flextable::set_table_properties(ft, layout = "fixed")
        doc <- flextable::body_add_flextable(doc, ft)
      }
    }
  } else if (b$type == "plot") {
    if (inherits(b$plot, "gg")) doc <- officer::body_add_gg(doc, value = b$plot, width = b$width, height = b$height, res = 200)
    else {   # a stacked plot (curve with its number at risk): drawn the same way
      f <- tempfile(fileext = ".png")
      ragg::agg_png(f, width = b$width, height = b$height, units = "in", res = 200, background = "transparent")
      print(b$plot); grDevices::dev.off()
      doc <- officer::body_add_img(doc, src = f, width = b$width, height = b$height)
    }
  }
  if (!is.null(b$note)) doc <- officer::body_add_par(doc, b$note, style = "Normal")
  doc
}

# State shared while one Word file is built: large tables waiting to be
# placed (see add_block_docx and fix_line_spacing), and the page header.
.docx_inserts <- new.env()

# table_wml(): a plain Word table (header repeated on each page; rules above
# and below the header and below the table), as WordprocessingML text. Much
# faster than flextable for long listings. Rows never split across pages.
#   widths: column widths in inches;  font_pt: font size in points
#   below: a column printed on its own full-width line under each row
table_wml <- function(df, widths, font_pt = 7.5, below = NULL) {
  extra <- if (!is.null(below)) as.character(df[[below]]) else NULL
  df <- df[setdiff(names(df), below)]
  # esc(): escape &, <, > for XML
  esc <- function(x) { x <- as.character(x); x[is.na(x)] <- ""
    x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
  tw <- round(widths * 1440); sz <- round(font_pt * 2)   # twips; half-points
  # rule(): one border line
  rule <- function(side, w = 8) sprintf('<w:%s w:val="single" w:sz="%d" w:space="0" w:color="1F2A37"/>', side, w)
  # cell(): one table cell
  cell <- function(txt, k, header = FALSE, last = FALSE) paste0(
    '<w:tc><w:tcPr><w:tcW w:w="', tw[k], '" w:type="dxa"/>',
    if (header) paste0('<w:tcBorders>', rule("top", 12), rule("bottom", 8), '</w:tcBorders>')
    else if (last) paste0('<w:tcBorders>', rule("bottom", 12), '</w:tcBorders>'),
    '<w:tcMar><w:top w:w="30" w:type="dxa"/><w:left w:w="45" w:type="dxa"/><w:bottom w:w="30" w:type="dxa"/><w:right w:w="45" w:type="dxa"/></w:tcMar></w:tcPr>',
    '<w:p><w:pPr><w:spacing w:before="0" w:after="0"/></w:pPr><w:r><w:rPr>', if (header) '<w:b/>',
    '<w:sz w:val="', sz, '"/><w:szCs w:val="', sz, '"/></w:rPr><w:t xml:space="preserve">', txt, '</w:t></w:r></w:p></w:tc>')
  hdr <- paste0('<w:tr><w:trPr><w:tblHeader/></w:trPr>',
                paste(vapply(seq_along(df), function(k) cell(esc(names(df)[k]), k, header = TRUE), ""), collapse = ""), '</w:tr>')
  body <- matrix(esc(as.matrix(df)), nrow = nrow(df)); n <- nrow(df)
  extra <- if (!is.null(extra)) esc(extra) else NULL
  # sub(): the full-width line under row i (e.g. a listing's Description)
  sub <- function(i) if (is.null(extra) || !nzchar(extra[i])) "" else paste0(
    '<w:tr><w:trPr><w:cantSplit/></w:trPr><w:tc><w:tcPr><w:tcW w:w="', sum(tw), '" w:type="dxa"/><w:gridSpan w:val="', length(tw), '"/>',
    if (i == n) paste0('<w:tcBorders>', rule("bottom", 12), '</w:tcBorders>'),
    '<w:tcMar><w:left w:w="200" w:type="dxa"/><w:bottom w:w="50" w:type="dxa"/></w:tcMar></w:tcPr>',
    '<w:p><w:pPr><w:spacing w:before="0" w:after="0"/></w:pPr><w:r><w:rPr><w:i/><w:color w:val="3A4654"/><w:sz w:val="', sz, '"/><w:szCs w:val="', sz,
    '"/></w:rPr><w:t xml:space="preserve">', esc(below), ': ', extra[i], '</w:t></w:r></w:p></w:tc></w:tr>')
  rows <- vapply(seq_len(n), function(i) { has_sub <- !is.null(extra) && nzchar(extra[i])
    paste0('<w:tr><w:trPr><w:cantSplit/></w:trPr>',
      paste(vapply(seq_along(df), function(k) cell(body[i, k], k, last = i == n && !has_sub), ""), collapse = ""), '</w:tr>', sub(i)) }, "")
  paste0('<w:tbl><w:tblPr><w:tblW w:w="', sum(tw), '" w:type="dxa"/><w:tblLayout w:type="fixed"/></w:tblPr><w:tblGrid>',
         paste0('<w:gridCol w:w="', tw, '"/>', collapse = ""), '</w:tblGrid>', hdr, paste(rows, collapse = ""), '</w:tbl>')
}

### Word: the whole report ####
# build_report_docx(): write the Word report to `path` for context `cx`.
# `plan` (from the Report tab) says which tabs to include, and for a Report
# Draft, which items of each tab and the reviewer's comments:
#   list(mode = "full" or "draft", tabs = module ids,
#        items = list(<id> = item keys, or NULL for the whole tab),
#        comments = list(<id> = text), item_comments = list(<id> = list(<key> = text)),
#        reviewer = "", review_date = "YYYY-MM-DD")
# Without a plan: every module marked in_report = Y (or just `only`).
#
# `progress`, if given, is called as progress(fraction, text) while the report
# is built (the Report tab shows it as a progress bar).
# Layout: confidentiality tag; cover page (if chosen) or a title; for Report
# Drafts, the review summary; then each tab as a numbered section, with page
# breaks as set by REPORT_PAGE_BREAKS. Returns the titles of the sections
# included (invisibly).
build_report_docx <- function(path, cx, mods, only = NULL, plan = NULL, progress = NULL) {
  last <- 0   # never step backwards (rounding)
  say <- function(f, txt) if (is.function(progress)) { last <<- max(last, f); progress(last, txt) }
  .docx_inserts$tables <- list()
  draft <- identical(plan$mode, "draft")
  .docx_inserts$header <- if (draft) draft_header() else NULL
  doc <- officer::read_docx()
  if (draft) doc <- officer::body_set_default_section(doc, officer::prop_section(header_default = .docx_inserts$header))
  tag <- if (draft) paste(DRAFT_HEADER, if (cx$closed) "(CLOSED REPORT)" else "(OPEN REPORT)")
         else if (cx$closed) "CLOSED REPORT - CONFIDENTIAL" else "OPEN REPORT - CONFIDENTIAL"
  doc <- officer::body_add_par(doc, tag, style = "centered")
  # The tabs to include, in module order
  chosen <- if (!is.null(plan)) Filter(function(e) e$id %in% plan$tabs, mods)
            else Filter(function(e) (is.null(only) && toupper(e$row$in_report) == "Y") || identical(e$id, only), mods)
  has_cover <- any(vapply(chosen, function(e) isTRUE(e$mod$is_cover), TRUE))
  if (!has_cover || draft) {   # a simple title when no cover page module is included
    doc <- officer::body_add_par(doc, cx$cfg$study$title, style = "heading 1")
    doc <- officer::body_add_par(doc, paste0(cx$view_label, " | Data version ", cx$version$label, " | Data as of ",
                                             format(cx$data_as_of, "%d %B %Y")), style = "Normal")
  }
  if (draft) doc <- draft_summary_docx(doc, cx, chosen, plan)
  # First work out every section (quick), then write them, weighting each table
  # and figure by how long it takes to write, so the progress bar moves evenly.
  say(0.01, "Preparing the sections")
  runs <- lapply(seq_along(chosen), function(k) { say(0.01 + 0.04 * (k - 1) / length(chosen), paste0("Preparing: ", chosen[[k]]$title))
                                                  run_module(chosen[[k]], cx) })
  weight <- function(b) { if (isTRUE(b$screen_only)) return(0)
    switch(b$type, plot = 1, kpis = 0.2, text = 0.05, title = 0.05, pagebreak = 0,
           table = 0.25 + if (is.data.frame(b$data)) nrow(b$data) / 150 else 0, 0.1) }
  w_mod <- vapply(runs, function(r) if (r$ok) 0.1 + sum(vapply(r$blocks, weight, 1)) else 0, 1)
  w_done <- c(0, cumsum(w_mod)); w_all <- max(sum(w_mod), 1e-9)
  included <- character(0); section <- ""
  # Page breaks (REPORT_PAGE_BREAKS in R/settings.R). `fresh` is TRUE when the
  # next thing written starts a page, so no break is added there (no blank pages).
  pb <- if (exists("REPORT_PAGE_BREAKS") && REPORT_PAGE_BREAKS %in% c("none", "section", "item")) REPORT_PAGE_BREAKS else "section"
  fresh <- draft      # the review summary ends with a page break
  title_only <- !has_cover && !draft   # page 1 so far holds only the report title
  # new_page(): a page break, unless already at the top of a page
  new_page <- function(doc) { if (!fresh && !title_only) doc <- officer::body_add_break(doc); fresh <<- TRUE; doc }
  # wide(): a table on landscape pages?
  wide <- function(b) b$type == "table" && isTRUE(b$landscape)
  ended_wide <- FALSE
  for (k in seq_along(chosen)) {
    e <- chosen[[k]]; r <- runs[[k]]
    if (!r$ok) next
    say(0.05 + 0.79 * w_done[k] / w_all, paste0("Writing: ", e$title, " (", k, " of ", length(chosen), ")"))
    blocks <- r$blocks
    keys <- plan$items[[e$id]]
    if (draft) {   # only the items picked, each with its comment
      it <- report_items(blocks)
      if (!is.null(keys)) it <- it[it$key %in% keys, , drop = FALSE]
      ic <- plan$item_comments[[e$id]]
      blocks <- lapply(seq_len(nrow(it)), function(k) { b <- blocks[[it$index[k]]]
        if (!is.null(ic[[it$key[k]]])) b$comment <- ic[[it$key[k]]]
        if (is.null(b$title) && !is.null(b$comment)) b$title <- it$label[k]; b })
    }
    if (!isTRUE(e$mod$is_cover) || draft) {
      # A tab that opens with a wide table starts on its landscape page, heading
      # included (so the heading is not left alone on a portrait page).
      first_wide <- length(blocks) > 0 && wide(blocks[[1]])
      if (first_wide) {
        doc <- page_section(doc, "portrait", "continuous")
        blocks[[1]]$landscape <- FALSE; blocks[[1]]$max_width <- 9; blocks[[1]]$close_landscape <- TRUE
      } else if (pb != "none") doc <- new_page(doc)
      title_only <- FALSE; fresh <- FALSE
      if (e$section != section) { doc <- officer::body_add_par(doc, e$section, style = "heading 1"); section <- e$section }
      doc <- officer::body_add_par(doc, e$title, style = "heading 2")
      if (!is.null(e$mod$description)) doc <- officer::body_add_par(doc, e$mod$description, style = "Normal")
      if (draft) doc <- comment_box_docx(doc, plan$comments[[e$id]], label = "Review comment on this tab")
    }
    done <- w_done[k] + 0.1
    for (j in seq_along(blocks)) {
      b <- blocks[[j]]
      # "item": every titled table or figure after the first starts a page
      # (a wide table starts its own landscape page anyway).
      if (pb == "item" && j > 1 && !is.null(b$title) && b$type %in% c("table", "plot", "kpis") && !wide(b) && !isTRUE(b$screen_only))
        doc <- new_page(doc)
      doc <- add_block_docx(doc, b)
      if (isTRUE(b$close_landscape)) doc <- page_section(doc, "landscape", "nextPage")
      if (!isTRUE(b$screen_only)) { fresh <- wide(b) || isTRUE(b$close_landscape) || b$type == "pagebreak"; title_only <- FALSE
                                    ended_wide <- wide(b) || isTRUE(b$close_landscape) }
      done <- done + weight(b)
      say(0.05 + 0.79 * done / w_all, paste0("Writing: ", e$title, " (", k, " of ", length(chosen), ")"))
    }
    included <- c(included, e$title)
  }
  if (!length(included)) doc <- officer::body_add_par(doc, "No sections could be included for this data version and view.", style = "Normal")
  # Ending on a wide table: make the (empty) last section landscape and
  # continuous, so Word does not add a blank page at the end.
  if (ended_wide) {
    d <- officer::docx_dim(doc)$page; w <- min(d[["width"]], d[["height"]]); h <- max(d[["width"]], d[["height"]])
    doc <- officer::body_set_default_section(doc, officer::prop_section(
      page_size = officer::page_size(width = w, height = h, orient = "landscape"), type = "continuous", header_default = .docx_inserts$header))
  }
  say(0.84, "Saving the Word file")
  print(doc, target = path)
  say(0.96, "Finishing the Word file")
  fix_line_spacing(path, inserts = .docx_inserts$tables)
  .docx_inserts$tables <- list(); .docx_inserts$header <- NULL
  invisible(included)
}

# draft_summary_docx(): first page of a Report Draft: who reviewed, when, and
# every comment in one table.
draft_summary_docx <- function(doc, cx, chosen, plan) {
  doc <- officer::body_add_par(doc, "Review summary", style = "heading 1")
  info <- data.frame(Item = c("Reviewer", "Review date", "Data version", "Report view", "Created"),
    Detail = c(if (nzchar(plan$reviewer %||0% "")) plan$reviewer else "(not given)",
               if (nzchar(plan$review_date %||0% "")) format(as.Date(plan$review_date), "%d %B %Y") else "(not given)",
               paste0(cx$version$label, " (data as of ", format(cx$data_as_of, "%d %B %Y"), ")"), cx$view_label,
               format(Sys.time(), "%d %B %Y %H:%M")), stringsAsFactors = FALSE)
  doc <- add_block_docx(doc, block_table(info, title = NULL))
  rows <- list()
  for (e in chosen) {
    rows[[length(rows) + 1]] <- data.frame(Tab = e$title, Item = "Whole tab", Comment = plan$comments[[e$id]] %||0% "", stringsAsFactors = FALSE)
    ic <- plan$item_comments[[e$id]]
    for (k in names(ic)) if (nzchar(trimws(ic[[k]]))) rows[[length(rows) + 1]] <- data.frame(Tab = e$title, Item = k, Comment = ic[[k]], stringsAsFactors = FALSE)
  }
  tab <- if (length(rows)) do.call(rbind, rows) else data.frame(Tab = character(0), Item = character(0), Comment = character(0))
  tab$Comment[!nzchar(trimws(tab$Comment))] <- "(no comment)"
  doc <- add_block_docx(doc, block_table(tab, title = "Items to review", heading = 2,
    note = "Each comment also appears in a shaded box with its tab or item below. Whole tab: the comment on the tab as a whole."))
  officer::body_add_break(doc)
}
# fix_line_spacing(): officer writes line spacing without w:lineRule. Word then reads it as
# proportional, but LibreOffice reads it as exact, so large text overlaps.
# Adding lineRule="auto" makes both read it the same way.
# It also replaces each placeholder paragraph with its large table (`inserts`).
fix_line_spacing <- function(path, inserts = list()) {
  tmp <- tempfile("docx_"); dir.create(tmp)
  utils::unzip(path, exdir = tmp)
  f <- file.path(tmp, "word", "document.xml")
  x <- paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  for (token in names(inserts)) {
    k <- regexpr(token, x, fixed = TRUE)
    if (k < 0) next
    starts <- gregexpr("<w:p[ >]", substr(x, 1, k))[[1]]; p0 <- tail(starts, 1)
    p1 <- k + regexpr("</w:p>", substr(x, k, nchar(x)), fixed = TRUE) - 1 + nchar("</w:p>") - 1
    x <- paste0(substr(x, 1, p0 - 1), inserts[[token]], substr(x, p1 + 1, nchar(x)))
  }
  x <- gsub('(<w:spacing (?![^>]*lineRule)[^>]*w:line="[0-9]+")', '\\1 w:lineRule="auto"', x, perl = TRUE)
  writeLines(x, f, useBytes = TRUE)
  files <- list.files(tmp, recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
  unlink(path)
  zip::zip(path, files = files, root = tmp)
  invisible(path)
}

### The download ####
# make_report_zip(): the .zip every report download produces (see the top of
# this file). With a plan (Report tab), the zip also holds the selection and comments as a
# file that can be loaded back into the Report tab (report_plan_json()).
make_report_zip <- function(file, cx, mods, only = NULL, root = ".", plan = NULL, progress = NULL) {
  tmp <- tempfile("dsmb_"); dir.create(tmp)
  included <- build_report_docx(file.path(tmp, "report.docx"), cx, mods, only, plan, progress)
  if (is.function(progress)) progress(0.98, "Adding session information and package versions")
  write_session_info(file.path(tmp, "session_info.txt"), cx, included, mods, plan)
  write_lockfile(file.path(tmp, "renv.lock"), root)
  files <- c("report.docx", "session_info.txt", "renv.lock")
  if (!is.null(plan)) {
    pf <- if (identical(plan$mode, "draft")) "draft_comments.json" else "report_selection.json"
    writeLines(report_plan_json(plan, cx, mods), file.path(tmp, pf), useBytes = TRUE); files <- c(files, pf)
  }
  zip::zipr(file, file.path(tmp, files))
  invisible(file)
}

# report_plan_json(): the Report tab's selection as JSON (to save and load back
# later): mode, data version, view, reviewer, tabs with their items and
# comments, and the display options in use.
report_plan_json <- function(plan, cx, mods) {
  tabs <- lapply(plan$tabs, function(id) {
    e <- mods[[id]]
    list(id = id, title = if (!is.null(e)) e$title else id, comment = plan$comments[[id]] %||0% "",
         items = if (is.null(plan$items[[id]])) NULL else as.list(plan$items[[id]]),
         item_comments = if (is.null(plan$item_comments[[id]])) NULL else plan$item_comments[[id]])
  })
  x <- list(file = "DSMB report selection", app_version = APP_VERSION, created = format(Sys.time(), "%Y-%m-%d %H:%M"),
            mode = plan$mode, data_version = cx$version$id, view = cx$view,
            reviewer = plan$reviewer %||0% "", review_date = plan$review_date %||0% "",
            tabs = tabs, display_options = cx$options)
  jsonlite::toJSON(x, auto_unbox = TRUE, pretty = TRUE, null = "null")
}
# read_report_plan(): read such a file back into a plan (as used by
# build_report_docx()), with its display options. Stops with a readable
# message if the file was not made by this app.
read_report_plan <- function(path) {
  x <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  if (!identical(x$file, "DSMB report selection")) stop("This is not a report selection or comments file from this app.", call. = FALSE)
  ids <- vapply(x$tabs, function(t) t$id, "")
  # Files saved before Report Drafts had that name call the mode "review"
  list(mode = if (identical(x$mode, "review")) "draft" else x$mode, data_version = x$data_version, view = x$view, reviewer = x$reviewer %||0% "", review_date = x$review_date %||0% "",
       tabs = ids,
       comments = stats::setNames(lapply(x$tabs, function(t) t$comment %||0% ""), ids),
       items = stats::setNames(lapply(x$tabs, function(t) if (is.null(t$items)) NULL else unlist(t$items)), ids),
       item_comments = stats::setNames(lapply(x$tabs, function(t) if (is.null(t$item_comments)) NULL else t$item_comments), ids),
       display_options = x$display_options)
}
