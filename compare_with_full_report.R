#!/usr/bin/env Rscript
# =============================================================================
# compare_with_full_report.R
#
# Compares the knitted discussion report with the knitted full report, section by
# section: every table cell, every sentence and caption, and the data behind every
# chart and web map, and checks this build's QA log against the full report's.
# The only differences allowed are the wording edits listed in
# build_discussion_rmd.R (section 3; checks/text_edits.csv) and the random internal
# names plotly gives a chart's data on each knit. Stops with an error on any other
# difference.
#
# Writes checks/parity_with_full_report.csv (one row per section and kind of content),
# checks/parity_differences.csv (every differing item, in full) and
# checks/parity_files_compared.csv (the two HTML files, with checksums).
#
# Usage, from this folder:
#   Rscript compare_with_full_report.R                               # ../adu_permit_pipeline.html
#   Rscript compare_with_full_report.R /path/to/adu_permit_pipeline.html
# =============================================================================
suppressPackageStartupMessages(library(xml2))
args <- commandArgs(trailingOnly = TRUE)
here <- tryCatch(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
                 error = function(e) getwd())
f_full  <- if (length(args) >= 1) args[1] else file.path(here, "..", "adu_permit_pipeline.html")
f_short <- if (length(args) >= 2) args[2] else file.path(here, "south_la_discussion.html")
stopifnot(file.exists(f_full), file.exists(f_short))
if (!grepl("UTF-8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE))
  for (loc in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_ALL", loc)))) break

full  <- read_html(f_full,  options = c("RECOVER", "NOERROR", "NOBLANKS", "HUGE"))
short <- read_html(f_short, options = c("RECOVER", "NOERROR", "NOBLANKS", "HUGE"))

# Sections of the short report to compare: its level-1 Citywide section, and every CPA section (level 2) under a region
sec_ids <- function(doc, level) xml_attr(xml_find_all(doc, sprintf("//div[contains(concat(' ', @class, ' '), ' section ') and contains(@class, 'level%d')]", level)), "id")
regions <- setdiff(sec_ids(short, 1), "citywide")
cpas <- unlist(lapply(regions, function(r) xml_attr(xml_find_all(short, sprintf("//div[@id='%s']/div[contains(@class, 'level2')]", r)), "id")))
sections <- c("citywide", cpas)
missing_in_full <- setdiff(sections, c(sec_ids(full, 1), sec_ids(full, 2)))
if (length(missing_in_full)) stop("Sections of the short report not found in the full report: ", paste(missing_in_full, collapse = ", "), call. = FALSE)

sq <- function(x) gsub("\\s+", " ", trimws(x))
# Planned wording edits inside the compared sections (the full report's wording -> this version's, as rendered),
# applied to the full report's text before comparing. They mirror section 3 of build_discussion_rmd.R; the
# definitions box sits outside the compared sections, so its edits are not needed here.
reworded <- list(
  c("The citywide section covers every Community Plan Area. Each project is assigned to the CPA of its parcel (APN, then City PIN, then coordinates), and to the permit\u2019s CPA text only when no parcel is found. The report counts ",
    "We identified "),
  c(" This matches what Crane found for 2010: most unpermitted housing is not where ADUs get permitted, and much of it is probably subdivided apartments and houses rather than backyard units.", ""),
  c("the 4,000 sq ft floor was added at the team\u2019s request and has no cited source yet.", "the 4,000 sq ft floor was added at the team\u2019s request."),
  c("(see [Likely unpermitted housing](#likely-unpermitted-housing-the-censusassessor-gap))",
    "(defined in the box at the top of this page; the method is in the full report)"),
  c("See the table of ADUs by tag under ADU identification.", "The table of ADUs by tag is in the full report."),
  c("the six-CPA rows under Decision points (decision 4) carry the finding.",
    "the six-CPA rows under Decision points (decision 4) in the full report carry the finding."))
apply_reworded <- function(x) { n <- 0L
  for (r in reworded) { hit <- grepl(r[1], x, fixed = TRUE); n <- n + sum(hit); x <- gsub(r[1], r[2], x, fixed = TRUE) }
  list(x = x, n = n) }

get_tables <- function(node) lapply(xml_find_all(node, ".//table"), function(t) {
  cap <- sq(xml_text(xml_find_first(t, "./caption")))
  rows <- xml_find_all(t, ".//tr")
  cells <- unlist(lapply(seq_along(rows), function(i) { c <- xml_find_all(rows[[i]], "./th|./td"); if (length(c)) paste0("r", i, "c", seq_along(c), ": ", sq(xml_text(c))) else character(0) }))
  c(paste0("caption: ", cap), cells) })
# Sentences and captions outside tables: paragraphs, list items, headings, the open/close line of the tract tables
get_text <- function(node) {
  n <- xml_find_all(node, ".//p[not(ancestor::table)]|.//li[not(ancestor::table)]|.//h1|.//h2|.//h3|.//h4|.//summary|.//label[not(ancestor::table)]")
  x <- sq(xml_text(n)); x[nzchar(x)] }
# plotly gives each chart's internal data frames a random name on every knit (x$visdat, x$attrs, x$cur_data).
# Those names carry no data, so they are replaced with their position before two charts are compared.
drop_random_ids <- function(js) {
  if (!grepl('"visdat":{"', js, fixed = TRUE)) return(js)
  ids <- names(jsonlite::fromJSON(js, simplifyVector = FALSE)$x$visdat)
  for (i in order(-nchar(ids))) js <- gsub(ids[i], sprintf("<id %d>", i), js, fixed = TRUE)
  js
}
get_widgets <- function(node) vapply(vapply(xml_find_all(node, ".//script[@type='application/json' and @data-for]"), xml_text, ""), drop_random_ids, "", USE.NAMES = FALSE)
get_imgs <- function(node) length(xml_find_all(node, ".//img"))

# Subsections of the full report's CPA sections that this version does not show (build_discussion_rmd.R, section 3).
# They are taken out of the full report's copy before the comparison, and counted in the result.
not_shown <- c("Working-class tracts")
n_not_shown <- 0L
for (s in cpas) for (d in xml_find_all(xml_find_first(full, sprintf("//div[@id='%s']", s)), "./div[contains(@class, 'level3')]")) {
  if (sq(xml_text(xml_find_first(d, "./h3"))) %in% not_shown) { xml_remove(d); n_not_shown <- n_not_shown + 1L }
}
if (any(vapply(cpas, function(s) any(sq(xml_text(xml_find_all(xml_find_first(short, sprintf("//div[@id='%s']", s)), "./div/h3"))) %in% not_shown), TRUE)))
  stop("A subsection listed as not shown is in the discussion report.", call. = FALSE)

rows <- list(); diffs <- list()
add <- function(section, content, n_full, n_short, n_same, note = "") rows[[length(rows) + 1]] <<- data.frame(
  section = section, content = content, in_full_report = n_full, in_discussion_report = n_short, identical = n_same, note = note, stringsAsFactors = FALSE)
for (s in sections) {
  a <- xml_find_first(full, sprintf("//div[@id='%s']", s)); b <- xml_find_first(short, sprintf("//div[@id='%s']", s))
  # tables, cell by cell
  ta <- get_tables(a); tb <- get_tables(b)
  ta <- lapply(ta, function(x) apply_reworded(x)$x)          # a planned wording edit can sit in a table note
  n_rw_tab <- apply_reworded(unlist(get_tables(a)))$n
  ca <- unlist(ta); cb <- unlist(tb)
  same <- length(ta) == length(tb) && all(lengths(ta) == lengths(tb))
  n_same <- if (same) sum(ca == cb) else NA_integer_
  add(s, "tables", length(ta), length(tb), if (same) sum(vapply(seq_along(ta), function(i) identical(ta[[i]], tb[[i]]), TRUE)) else NA_integer_)
  add(s, "table cells and captions", length(ca), length(cb), n_same, if (n_rw_tab) sprintf("%d planned wording edit(s)", n_rw_tab) else "")
  if (!same) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "tables", full_report = paste(length(ta), "tables"), discussion_report = paste(length(tb), "tables"))
  else if (any(ca != cb)) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "table cell", full_report = ca[ca != cb], discussion_report = cb[ca != cb])
  # sentences and captions
  xa <- get_text(a); xb <- get_text(b); rw <- apply_reworded(xa); xa2 <- rw$x
  same <- length(xa2) == length(xb)
  add(s, "sentences, captions, headings and control labels", length(xa), length(xb), if (same) sum(xa2 == xb) else NA_integer_,
      if (rw$n) sprintf("%d planned wording edit(s)", rw$n) else "")
  if (!same) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "text", full_report = paste(length(xa), "items"), discussion_report = paste(length(xb), "items"))
  else if (any(xa2 != xb)) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "text", full_report = xa2[xa2 != xb], discussion_report = xb[xa2 != xb])
  # chart and web-map data (the JSON each widget is drawn from)
  wa <- get_widgets(a); wb <- get_widgets(b); rw <- apply_reworded(wa); wa2 <- rw$x
  same <- length(wa2) == length(wb)
  add(s, "charts and web maps (data behind each)", length(wa), length(wb), if (same) sum(wa2 == wb) else NA_integer_,
      sprintf("%s characters of chart and map data%s", format(sum(nchar(wb)), big.mark = ","), if (rw$n) sprintf("; %d planned wording edit(s)", rw$n) else ""))
  if (!same) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "widgets", full_report = paste(length(wa), "widgets"), discussion_report = paste(length(wb), "widgets"))
  else if (any(wa2 != wb)) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "widget data", full_report = paste("widget", which(wa2 != wb), "differs;", nchar(wa2[wa2 != wb]), "characters"),
                                                                   discussion_report = paste(nchar(wb[wa2 != wb]), "characters"))
  # static figures: counted only (pixels can differ by machine). The tract outline map that opens each CPA
  # section in the full report is not shown in this version, so a CPA section has one fewer.
  fig_drop <- if (s %in% cpas) 1L else 0L
  add(s, "static figures (count only; pixels can differ by machine)", get_imgs(a), get_imgs(b), NA_integer_,
      if (fig_drop) "the tract outline map is left out on purpose" else "")
  if (get_imgs(a) - get_imgs(b) != fig_drop) diffs[[length(diffs) + 1]] <- data.frame(section = s, content = "static figures",
      full_report = paste(get_imgs(a), "figures"), discussion_report = paste(get_imgs(b), "figures;", fig_drop, "fewer expected"))
}
add("CPA sections", paste0("subsections of the full report not shown here: ", paste(not_shown, collapse = ", ")), n_not_shown, 0L, 0L,
    "left out on purpose; their chunks still run and their QA checks are in the log below")
# ---- QA log: every check this build ran is in the full report's QA log, with the same result ----
qa_short <- read.csv(file.path(here, "checks", "qa_log.csv"), colClasses = "character", na.strings = character(0), encoding = "UTF-8")
qa_node <- xml_find_first(full, "//div[@id='qa-log']//table")
qa_rows <- xml_find_all(qa_node, ".//tbody/tr")
qa_full <- as.data.frame(do.call(rbind, lapply(qa_rows, function(r) sq(xml_text(xml_find_all(r, "./td"))))), stringsAsFactors = FALSE)
names(qa_full) <- c("stage", "check", "expected", "observed", "result", "reason")
plain <- function(x) gsub("[\u2018\u2019]", "'", gsub("[\u201c\u201d]", "\"", sq(x)))   # the knitted page has typographic quotes; the saved log has plain ones
key <- function(d) paste(d$stage, plain(d$check), plain(d$expected), plain(d$observed), d$result, sep = " | ")
qa_hit <- key(qa_short) %in% key(qa_full)
add("QA log", "checks run for this page", nrow(qa_full), nrow(qa_short), sum(qa_hit),
    sprintf("%d pass, %d explained, %d fail; the full report's log has %d checks (it also checks the CPA sections and decision points not shown here)",
            sum(qa_short$result == "pass"), sum(qa_short$result == "explained"), sum(qa_short$result == "FAIL"), nrow(qa_full)))
if (any(!qa_hit)) diffs[[length(diffs) + 1]] <- data.frame(section = "QA log", content = "check not in the full report's log with the same values",
                                                          full_report = "", discussion_report = key(qa_short)[!qa_hit])

res <- do.call(rbind, rows)
dir.create(file.path(here, "checks"), showWarnings = FALSE)
write.csv(res, file.path(here, "checks", "parity_with_full_report.csv"), row.names = FALSE, na = "")
d <- if (length(diffs)) do.call(rbind, diffs) else data.frame(section = character(), content = character(), full_report = character(), discussion_report = character())
write.csv(d, file.path(here, "checks", "parity_differences.csv"), row.names = FALSE)
write.csv(data.frame(report = c("full report", "discussion report"), file = basename(c(f_full, f_short)),
                     md5 = unname(tools::md5sum(c(f_full, f_short))), bytes = file.size(c(f_full, f_short)),
                     file_modified = format(file.mtime(c(f_full, f_short)), "%Y-%m-%d %H:%M %Z")),
          file.path(here, "checks", "parity_files_compared.csv"), row.names = FALSE)
print(res[, 1:5], row.names = FALSE, right = FALSE)
chk <- res[!grepl("^static|^subsections", res$content), ]; sec <- chk[chk$section != "QA log", ]
ok <- all(sec$in_full_report == sec$in_discussion_report) && !anyNA(chk$identical) && all(chk$identical == chk$in_discussion_report)
ok <- ok && nrow(d) == 0
if (!ok) stop(sprintf("The discussion report differs from the full report in %d item(s): see checks/parity_differences.csv", nrow(d)), call. = FALSE)
cat("\nEvery table cell, sentence and chart or map dataset in these sections matches the full report, and every QA check this build ran is in the full report's log with the same result.\n")
