# =============================================================================
# find_user_inputs.R - list every place where the template needs your input
#
# Lines that need a decision are marked in the code and configuration with
#   %USER:SET%     must be changed for your trial
#   %USER:CHECK%   a working default: confirm it against your protocol, SAP or
#                  DSMB charter
#   %USER:OPTION%  optional: change it if you want to
# followed by a short reason. This tool finds them all and prints a checklist.
#
# Run from the DSMB-Template folder:
#   Rscript tools/find_user_inputs.R                 # print the checklist
#   Rscript tools/find_user_inputs.R --update-docs   # also refresh the list in
#                                                    # docs/MAKE_IT_YOURS.md
# In RStudio, Edit > Find in Files for "%USER" finds the same lines.
# =============================================================================

# Where to look: the app, its settings and modules, the configuration, the
# report text template, and the stylesheet. Data, docs, tests and this file are
# left out (they mention the markers without being inputs).
USER_INPUT_FILES <- c("app.R", "R", "modules", "config", "reports/_template", "www", "tools")
USER_INPUT_CATEGORIES <- c(SET = "Must change", CHECK = "Check", OPTION = "Optional")

# find_user_inputs(): one row per marker: category, file, line, item (the
# setting or key on that line), reason, and the line itself. Lines that
# mention %USER but are not well-formed are returned with category "BAD".
find_user_inputs <- function(root = ".") {
  paths <- file.path(root, USER_INPUT_FILES)
  files <- unlist(lapply(paths, function(p)
    if (dir.exists(p)) list.files(p, pattern = "\\.(R|ya?ml|css)$", recursive = TRUE, full.names = TRUE)
    else if (file.exists(p)) p))
  files <- files[basename(files) != "find_user_inputs.R"]
  out <- list()
  for (f in files) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    hit <- grep("%USER", lines, fixed = TRUE)
    for (i in hit) {
      l <- sub("\r$", "", lines[i])
      m <- regmatches(l, regexec("%USER:(SET|CHECK|OPTION)%[[:space:]]*(.*)$", l))[[1]]
      cat_ <- if (length(m)) m[2] else "BAD"
      reason <- if (length(m)) trimws(sub("\\*/[[:space:]]*$", "", m[3])) else ""
      if (!nzchar(reason)) cat_ <- "BAD"
      out[[length(out) + 1]] <- data.frame(category = cat_, file = sub(paste0("^", root, "/"), "", f), line = i,
                                           item = user_input_item(l), reason = reason, text = trimws(l),
                                           stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(category = character(0), file = character(0), line = integer(0),
                                      item = character(0), reason = character(0), text = character(0)))
  res <- do.call(rbind, out)
  res[order(match(res$category, c("SET", "CHECK", "OPTION", "BAD")), res$file, res$line), , drop = FALSE]
}

# user_input_item(): a short name for what the line sets: the R variable
# (NAME <- ...), the YAML key (key: ...), the CSS variable (--name: ...), or
# the start of the line.
user_input_item <- function(l) {
  code <- trimws(sub("[[:space:]]*(#|/\\*)[[:space:]]*%USER.*$", "", l))
  code <- trimws(sub("^#[[:space:]]*", "", code))
  if (grepl("^[A-Za-z_.][A-Za-z0-9_.]*[[:space:]]*<-", code)) return(sub("[[:space:]]*<-.*$", "", code))
  if (grepl("^--[A-Za-z-]+:", code)) return(sub(":.*$", "", code))
  if (grepl("^-?[[:space:]]*[A-Za-z_][A-Za-z0-9_]*:", code)) return(sub(":.*$", "", sub("^-[[:space:]]*", "", code)))
  if (!nzchar(code)) return("(see the comment)")
  if (nchar(code) > 40) paste0(substr(code, 1, 37), "...") else code
}

# user_inputs_markdown(): the checklist as Markdown tables, one per category.
user_inputs_markdown <- function(x) {
  md <- character(0)
  for (k in names(USER_INPUT_CATEGORIES)) {
    y <- x[x$category == k, , drop = FALSE]
    if (!nrow(y)) next
    md <- c(md, "", paste0("### ", USER_INPUT_CATEGORIES[[k]], " (`%USER:", k, "%`, ", nrow(y), ")"), "",
            "| File | Line | Item | Why |", "| --- | --- | --- | --- |",
            sprintf("| `%s` | %d | `%s` | %s |", y$file, y$line, y$item, gsub("|", "\\|", y$reason, fixed = TRUE)))
  }
  md
}

# Command line: print the checklist; with --update-docs, also rewrite the
# generated part of docs/MAKE_IT_YOURS.md (between the BEGIN and END markers).
if (sys.nframe() == 0) {
  args <- commandArgs(trailingOnly = TRUE)
  x <- find_user_inputs(".")
  bad <- x[x$category == "BAD", , drop = FALSE]
  for (k in names(USER_INPUT_CATEGORIES)) {
    y <- x[x$category == k, , drop = FALSE]
    if (!nrow(y)) next
    cat(sprintf("\n== %s (%%USER:%s%%): %d\n", USER_INPUT_CATEGORIES[[k]], k, nrow(y)))
    for (r in seq_len(nrow(y))) cat(sprintf("  [ ] %s:%d  %s - %s\n", y$file[r], y$line[r], y$item[r], y$reason[r]))
  }
  if (nrow(bad)) {
    cat("\n== Markers to fix (use %USER:SET%, %USER:CHECK% or %USER:OPTION% followed by a reason)\n")
    for (r in seq_len(nrow(bad))) cat(sprintf("  %s:%d  %s\n", bad$file[r], bad$line[r], bad$text[r]))
  }
  cat("\nAlso fill in the CSV files in config/ and modules/module_list.csv (they cannot hold comments);",
      "see docs/MAKE_IT_YOURS.md.\n")
  if ("--update-docs" %in% args) {
    f <- "docs/MAKE_IT_YOURS.md"
    doc <- readLines(f, warn = FALSE, encoding = "UTF-8")
    b <- grep("<!-- BEGIN USER INPUTS", doc, fixed = TRUE); e <- grep("<!-- END USER INPUTS", doc, fixed = TRUE)
    if (length(b) != 1 || length(e) != 1 || e < b) stop("Could not find the BEGIN/END USER INPUTS markers in ", f, call. = FALSE)
    doc <- c(doc[seq_len(b)], user_inputs_markdown(x[x$category != "BAD", ]), "", doc[e:length(doc)])
    writeLines(doc, f, useBytes = TRUE)
    cat("Updated", f, "\n")
  }
}
