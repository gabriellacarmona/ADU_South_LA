#!/usr/bin/env Rscript
# =============================================================================
# build_discussion_rmd.R
#
# Writes the discussion version of the ADU report from the full report's own
# source files. Nothing is retyped: every line of analysis code is copied from
# adu_permit_pipeline.Rmd and cpa_section.Rmd, and the script stops if a copied
# chunk differs from the original outside the short list of edits in section 3.
#
# What it produces (in this folder):
#   south_la_discussion.Rmd      the short report
#   cpa_section_discussion.Rmd   the CPA subsection, called once per CPA shown
#   checks/code_identity.csv     every chunk, compared with the full report
#   checks/build_manifest.csv    the source files used, with checksums
#
# What the short report keeps and drops:
#   kept and shown    the definitions box (reworded for this audience), the Citywide
#                     section, and the CPA sections of the region(s) in params$regions
#   kept, not shown   every data and methods chunk (stages 0 to 7), the QA stage, and
#                     in each CPA section the static tract outline map and the two
#                     chunks of the Working-class tracts subsection: they run exactly
#                     as in the full report, so the same checks stop the knit, but
#                     they print nothing
#   dropped           the data and methods text, Decision points, the Appendix
#                     (its QA and session chunks still run, unseen)
#
# Usage, from this folder:
#   Rscript build_discussion_rmd.R                       # full project one level up
#   Rscript build_discussion_rmd.R /path/to/adu_permit_LA
#   Rscript build_discussion_rmd.R /path/to/adu_permit_LA "South LA" <commit>
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
project_dir <- if (length(args) >= 1) args[1] else ".."
region      <- if (length(args) >= 2) args[2] else "South LA"
src_commit  <- if (length(args) >= 3) args[3] else NA_character_

here <- tryCatch(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))),
                 error = function(e) getwd())
f_parent <- file.path(project_dir, "adu_permit_pipeline.Rmd")
f_child  <- file.path(project_dir, "cpa_section.Rmd")
stopifnot(file.exists(f_parent), file.exists(f_child))
out_main  <- file.path(here, "south_la_discussion.Rmd")
out_child <- file.path(here, "cpa_section_discussion.Rmd")
dir.create(file.path(here, "checks"), showWarnings = FALSE)

P <- readLines(f_parent, encoding = "UTF-8", warn = FALSE)
C <- readLines(f_child,  encoding = "UTF-8", warn = FALSE)

# ---- 1. Helpers --------------------------------------------------------------
one <- function(pattern, x = P, fixed = TRUE) {      # the single line matching a pattern
  i <- if (fixed) which(x == pattern) else grep(pattern, x)
  if (length(i) != 1) stop(sprintf("Expected exactly one line matching '%s'; found %d. The full report's layout has changed: review this script.", pattern, length(i)), call. = FALSE)
  i
}
chunks_of <- function(x) {                           # every R chunk: header line, last line, label, body
  st <- grep("^```\\{r", x)
  en <- vapply(st, function(s) { e <- which(x == "```"); e <- e[e > s]; if (!length(e)) stop("Unclosed chunk at line ", s); e[1] }, 1L)
  lab <- sub("^```\\{r\\s*([^,}]*).*$", "\\1", x[st])
  data.frame(start = st, end = en, label = trimws(lab), stringsAsFactors = FALSE)
}
add_opt <- function(header, opt) sub("\\}\\s*$", paste0(if (grepl("^```\\{r\\s*\\}", header)) " " else ", ", opt, "}"), header)
swap <- function(x, old, new, n_expected) {          # exact text replacement, with the count checked
  n <- sum(lengths(regmatches(x, gregexpr(old, x, fixed = TRUE))))
  if (n != n_expected) stop(sprintf("Edit not applied as planned: expected %d occurrence(s) of\n  %s\nfound %d. Review section 3 of this script.", n_expected, old, n), call. = FALSE)
  gsub(old, new, x, fixed = TRUE)
}

# ---- 2. Landmarks in the full report -----------------------------------------
pc <- chunks_of(P)
yaml_end   <- which(P == "---")[2]
i_setup    <- pc$start[pc$label == "setup"];  e_setup <- pc$end[pc$label == "setup"]
i_box      <- one('<div class="alert alert-info">')
e_box      <- which(P == "</div>"); e_box <- e_box[e_box > i_box][1]
i_methods  <- one("# Data and methods")
i_city     <- one("# Citywide")
i_helpers  <- pc$start[pc$label == "stage7-cpa-helpers"]
i_decision <- one("# Decision points")
i_qa       <- pc$start[pc$label == "stage9-qa"]
stopifnot(length(i_setup) == 1, length(i_helpers) == 1, length(i_qa) == 1,
          yaml_end < i_setup, e_setup < i_box, e_box < i_methods, i_methods < i_city, i_city < i_helpers, i_helpers < i_decision, i_decision < i_qa)
chunk_lines <- function(label, extra_opt = NULL) {
  k <- which(pc$label == label); stopifnot(length(k) == 1)
  x <- P[pc$start[k]:pc$end[k]]
  if (!is.null(extra_opt) && !grepl(extra_opt, x[1], fixed = TRUE)) x[1] <- add_opt(x[1], extra_opt)
  x
}

# ---- 3. The only edits to copied text ----------------------------------------
# Wording only: no edit touches a number or the code that computes one. `where` says whether
# the text sits in prose or inside a code chunk (a caption string). Edits marked "review" were
# asked for in the December 2, 2026 review of the page; the rest replace a pointer to a section
# this version does not carry, or tell the CPA loop which region to show. checks/text_edits.csv
# lists every one, old wording beside new.
edits <- list(
  # -- definitions box (review)
  list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, ADU project), review", n = 1,
       old = "- **ADU project**: one permitted job. An ADU job often has several permit records: the original building permit and any supplemental permits filed later to revise it. Together these are the project's **permit chain**, and each chain is counted once.",
       new = "- **ADU project**: one permitted job on a property. An ADU job often has several permit records: the original building permit and any supplemental permits filed later to revise it."),
  list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, ADU unit), review", n = 1,
       old = "- **ADU unit**: one ADU or junior ADU that the project adds. Most projects add one unit; status tables, charts and maps count units.",
       new = "- **ADU unit**: one ADU or junior ADU that the project adds."),
  list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, statuses), review", n = 1,
       old = "- **Statuses** (exclusive of each other): ",
       new = "- **ADU Status**: "),
  list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, ADU tags), review", n = 1,
       old = "the City's permit record, by ADU tag, ADU use type or work description.",
       new = "the City's permit record had ADU tag, ADU use type, or explicitly mentioned ADU in work description."),
  list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, ADU tags), review", n = 1,
       old = "records an ADU and no permit was found.",
       new = "records an ADU but no permit was found."),
  list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, ADU tags), review", n = 1,
       old = " All three are counted together in every table, chart and map; the table of ADUs by tag under [ADU identification](#adu-identification) shows how many each contributes in each CPA.",
       new = ""),
  # -- Citywide section (review)
  list(file = "adu_permit_pipeline.Rmd", where = "prose (Citywide, opening paragraph), review", n = 1,
       old = "The citywide section covers every Community Plan Area. Each project is assigned to the CPA of its parcel (APN, then City PIN, then coordinates), and to the permit's CPA text only when no parcel is found. The report counts ",
       new = "We identified "),
  list(file = "adu_permit_pipeline.Rmd", where = "prose (Citywide, gap and ADU development), review", n = 1,
       old = " This matches what Crane found for 2010: most unpermitted housing is not where ADUs get permitted, and much of it is probably subdivided apartments and houses rather than backyard units.",
       new = ""),
  # -- pointers to sections this version does not carry
  list(file = "adu_permit_pipeline.Rmd", where = "chunk c3-shares (map caption string)", n = 1,
       old = "(see [Likely unpermitted housing](#likely-unpermitted-housing-the-censusassessor-gap))",
       new = "(defined in the box at the top of this page; the method is in the full report)"),
  list(file = "cpa_section.Rmd", where = "prose (ADUs)", n = 1,
       old = "See the table of ADUs by tag under [ADU identification](#adu-identification).",
       new = "The table of ADUs by tag is in the full report."),
  # -- land use table note in each CPA section (review): the remark on the 4,000 sq ft floor's source is not carried
  list(file = "cpa_section.Rmd", where = "chunk 4 of cpa_section.Rmd (land use summary, table note string), review", n = 1,
       old = "the 4,000 sq ft floor was added at the team's request and has no cited source yet.",
       new = "the 4,000 sq ft floor was added at the team's request."),
  # -- which regions the CPA loop shows, and which child file it runs
  list(file = "adu_permit_pipeline.Rmd", where = "chunk cpa-sections (which regions, which child file)", n = 1,
       old = "for (this_region in unique(focus$region)) {",
       new = "for (this_region in intersect(unique(focus$region), params$regions)) {"),
  list(file = "adu_permit_pipeline.Rmd", where = "chunk cpa-sections (which regions, which child file)", n = 1,
       old = 'knitr::knit_child("cpa_section.Rmd", envir = environment(), quiet = TRUE)',
       new = 'knitr::knit_child(file.path(discussion_dir, "cpa_section_discussion.Rmd"), envir = environment(), quiet = TRUE)'))
P_ed <- P; C_ed <- C
for (e in edits) {
  if (e$file == "adu_permit_pipeline.Rmd") P_ed <- swap(P_ed, e$old, e$new, e$n) else C_ed <- swap(C_ed, e$old, e$new, e$n)
}
# The eligibility tiers entry of the definitions box is rewritten whole (review). The checksum is of the full
# report's line: if that line changes there, the build stops so the rewritten version can be checked against it.
# Checked against the code (stage 7): tier C = tier B lots not flagged hillside_fire, the flag being a lot in both
# layers outside the two exempt CPAs; tier D = tier A lots not in both layers, anywhere. "Restricted" and not
# "ineligible": a lot in both layers can still add an ADU that meets the ordinance's conditions.
i_tier <- one("^- \\*\\*Parcel-level ADU Eligibility Tiers\\*\\*", P_ed, fixed = FALSE)
tf <- tempfile(); writeLines(P_ed[i_tier], tf, useBytes = TRUE)
if (unname(tools::md5sum(tf)) != "ca1684937b3be28bd9bde02aaa684c1a")
  stop("The eligibility tiers entry of the full report's definitions box has changed: check the rewritten entry in section 3 against it.", call. = FALSE)
tier_new <- paste0(
  "- **Parcel-level ADU Eligibility Tiers**: **tier A** includes single-family and multi-family lots of 4,000 sq ft or more; ",
  "**tier B** includes single-family and multi-family lots of 4,500 sq ft or more; ",
  "**tier C** includes tier B lots but removes those restricted by [LAMC 12.22 A.33(c)(4), Ordinance No. 186,481, effective December 19, 2019](",
  "https://planning.lacity.gov/odocument/184600d8-71d7-4d74-baf1-1f9cd2603320/ZA_Memo_No_143.pdf",
  "): lots that lie in both a Very High Fire Hazard Severity Zone and a Hillside Area, except in the Northeast Los Angeles and Silver Lake - Echo Park - Elysian Valley CPAs, which the ordinance exempts; ",
  "**tier D** includes tier A lots minus all lots that lie in both a Very High Fire Hazard Severity Zone and a Hillside Area. ",
  "**The CPA sections use tier B for their headline figures**; the 4,000 sq ft floor is shown beside it.")
edits[[length(edits) + 1]] <- list(file = "adu_permit_pipeline.Rmd", where = "prose (definitions box, eligibility tiers, rewritten whole), review", n = 1,
                                   old = P_ed[i_tier], new = tier_new)
P_ed[i_tier] <- tier_new
# The "Working-class tracts" subsection of each CPA section is not shown (review). Its heading and its one
# sentence are dropped; its two chunks still run, unseen, so their QA checks stay in the build.
i_wc <- one("### Working-class tracts", C_ed)
cc_ed <- chunks_of(C_ed); k_wc <- which(cc_ed$start > i_wc)
stopifnot(length(k_wc) == 2, cc_ed$end[k_wc[2]] >= length(C_ed) - 1)       # the subsection is the last one, with two chunks
wc_text <- C_ed[setdiff(i_wc:length(C_ed), unlist(lapply(k_wc, function(k) cc_ed$start[k]:cc_ed$end[k])))]
edits[[length(edits) + 1]] <- list(file = "cpa_section.Rmd", where = "subsection Working-class tracts: heading and sentence dropped, its two chunks run but print nothing, review", n = 1,
                                   old = paste(wc_text[nzchar(wc_text)], collapse = " / "), new = "")
C_ed <- c(C_ed[seq_len(i_wc - 1)],
          unlist(lapply(k_wc, function(k) { x <- C_ed[cc_ed$start[k]:cc_ed$end[k]]; x[1] <- add_opt(x[1], "include=FALSE"); c(x, "") })))
# The static tract outline map that opens each CPA section's Land use subsection is not shown either (review):
# the interactive eligible-lots map sits right under it. Its chunk still runs, unseen, with its QA check.
cc_ed <- chunks_of(C_ed)
k_map <- which(vapply(seq_len(nrow(cc_ed)), function(k) any(grepl("# ---- Tract outline map: the CPA and its tracts", C_ed[cc_ed$start[k]:cc_ed$end[k]], fixed = TRUE)), TRUE))
stopifnot(length(k_map) == 1)
C_ed[cc_ed$start[k_map]] <- add_opt(C_ed[cc_ed$start[k_map]], "include=FALSE")
edits[[length(edits) + 1]] <- list(file = "cpa_section.Rmd", where = "subsection Land use: static tract outline map not shown, its chunk runs but prints nothing, review", n = 1,
                                   old = "(figure) [CPA] and its census tracts", new = "")
write.csv(do.call(rbind, lapply(edits, function(e) data.frame(file = e$file, where = e$where, occurrences = e$n,
                                                              full_report_wording = e$old, this_version = e$new, stringsAsFactors = FALSE))),
          file.path(here, "checks", "text_edits.csv"), row.names = FALSE, fileEncoding = "UTF-8")
P_orig <- P; P <- P_ed          # from here on, text is taken from the edited copy; P_orig is kept for the comparison

# ---- 4. Front matter ---------------------------------------------------------
yaml <- P[1:yaml_end]
yaml[one('^title: ', yaml, fixed = FALSE)] <- sprintf('title: "UCLA LPPI ADU Study (%s)"', region)
yaml <- yaml[-one('^author: ', yaml, fixed = FALSE)]     # no author line on this version (review)
yaml <- yaml[-one("    code_folding: hide", yaml)]       # code is not shown in this version
yaml <- append(yaml, sprintf('  regions: ["%s"]   # the region(s) whose CPA sections are shown; names as in the focus table', region),
               after = one('^  wc_rule_confirmed: ', yaml, fixed = FALSE))

note <- c("",
  "<!--",
  "  GENERATED FILE. Do not edit by hand: change build_discussion_rmd.R, or the full report, and rebuild.",
  sprintf("  Source: adu_permit_pipeline.Rmd and cpa_section.Rmd%s.", if (is.na(src_commit)) "" else paste0(" at commit ", src_commit, " of github.com/gabriellacarmona/ADU_Permits")),
  "  Every analysis chunk below is copied unchanged from the full report (checks/code_identity.csv lists them).",
  "  Knit with render_report.R, which runs this file inside the full project folder so it reads the same inputs.",
  "-->", "")

options_chunk <- c(
  "```{r discussion-options, include=FALSE}",
  "# Added for the discussion version. Code is not shown; the folder holding this file is where the CPA",
  "# subsection and the checks live (the knit itself runs in the full project folder).",
  "knitr::opts_chunk$set(echo = FALSE)",
  "discussion_dir <- dirname(knitr::current_input(dir = TRUE))",
  "shown_regions <- intersect(unique(focus$region), params$regions)",
  "if (!length(shown_regions)) stop(\"params$regions names no region of the focus table: \", paste(params$regions, collapse = \", \"), call. = FALSE)",
  "```", "")

# ---- 5. Data and methods: every chunk runs, nothing prints -------------------
# bm-embed is the one exception: it writes the basemap images the web maps read.
methods_labels <- pc$label[pc$start > i_methods & pc$start < i_city]
methods_block <- unlist(lapply(methods_labels, function(l) c(chunk_lines(l, if (l == "bm-embed") NULL else "include=FALSE"), "")))

# ---- 6. New text: two definitions the dropped sections carried ----------------
# The page opens on the definitions box and ends with the last CPA section: no introduction and
# no closing note (review).
box <- P[i_box:e_box]
new_defs <- c(
  "- **Likely unpermitted housing**: the number of housing units in a block group that are found in the 2020 Census but unaccounted for in the County Assessor's 2021 roll records. It covers all such housing, not only ADUs.",
  "- **Working-class tract**: a census tract where **A. Education**: at least 50% of adults 25 and over have no bachelor's degree. **B. Occupation**: at least 50% of employed civilians 16 and over work in service; sales and office; natural resources, construction and maintenance; or production, transportation and material moving occupations. **C. Income**: tract median family income is below the Los Angeles\u2013Long Beach\u2013Anaheim metro median, `r paste0(\"$\", fmt(metro_mfi))` in the 2020\u20132024 ACS.")
box <- append(box, new_defs, after = length(box) - 1)

checks_chunk <- c(
  "```{r discussion-checks, include=FALSE}",
  "# Added for the discussion version: save the QA log and the R session beside this file.",
  "dir.create(file.path(discussion_dir, \"checks\"), showWarnings = FALSE)",
  "write_csv(qa, file.path(discussion_dir, \"checks\", \"qa_log.csv\"))",
  "writeLines(capture.output(print(sessionInfo(), locale = FALSE)), file.path(discussion_dir, \"checks\", \"session_info.txt\"))",
  "```", "")

# ---- 7. Assemble ---------------------------------------------------------------
style <- P[(yaml_end + 1):(i_setup - 1)]                              # the <style> block
citywide <- P[i_city:(i_helpers - 1)]                                 # "# Citywide" through the year-slider map, text and chunks
out <- c(yaml, note, style,
         P[i_setup:e_setup], "", options_chunk,
         methods_block,
         box, "",
         citywide,
         chunk_lines("stage7-cpa-helpers", "include=FALSE"), "",
         chunk_lines("stage6-confirmed", "include=FALSE"), "",
         chunk_lines("cpa-sections"), "",
         chunk_lines("stage7-earlier-run"), "",
         chunk_lines("stage9-qa", "include=FALSE"), "",
         checks_chunk,
         chunk_lines("session-info-final", "include=FALSE"), "")   # frees the large objects before pandoc runs, as in the full report
writeLines(enc2utf8(out), out_main, useBytes = TRUE)

child_note <- c("",
  "<!-- GENERATED FILE: cpa_section.Rmd of the full report, with the edits listed in build_discussion_rmd.R, section 3 (checks/text_edits.csv). -->")
writeLines(enc2utf8(c(child_note, C_ed)), out_child, useBytes = TRUE)

# ---- 8. Check: every copied chunk is identical to the full report -------------
body <- function(x, ch, k) if (ch$end[k] - ch$start[k] > 1) x[(ch$start[k] + 1):(ch$end[k] - 1)] else character(0)
oc <- chunks_of(out)
cmp_main <- do.call(rbind, lapply(seq_len(nrow(oc)), function(k) {
  l <- oc$label[k]; j <- which(pc$label == l)
  if (!length(j)) return(data.frame(file = "south_la_discussion.Rmd", chunk = l, lines = oc$end[k] - oc$start[k] - 1, shown = NA,
                                    code = "added for this version", header = out[oc$start[k]], stringsAsFactors = FALSE))
  a <- body(out, oc, k); b <- body(P_orig, pc, j)
  n_diff <- if (length(a) == length(b)) sum(a != b) else NA_integer_
  data.frame(file = "south_la_discussion.Rmd", chunk = l, lines = length(a), shown = !grepl("include=FALSE", out[oc$start[k]], fixed = TRUE),
             code = if (identical(a, b)) "identical to the full report" else sprintf("edited: %s line(s) differ (see section 3 of build_discussion_rmd.R)", n_diff),
             header = out[oc$start[k]], stringsAsFactors = FALSE)
}))
cc0 <- chunks_of(C); cc1 <- chunks_of(c(child_note, C_ed)); stopifnot(nrow(cc0) == nrow(cc1))
cmp_child <- do.call(rbind, lapply(seq_len(nrow(cc0)), function(k) {
  a <- body(c(child_note, C_ed), cc1, k); b <- body(C, cc0, k)
  data.frame(file = "cpa_section_discussion.Rmd", chunk = sprintf("chunk %d of %d (line %d of cpa_section.Rmd)", k, nrow(cc0), cc0$start[k]),
             lines = length(a), shown = !grepl("include=FALSE", c(child_note, C_ed)[cc1$start[k]], fixed = TRUE),
             code = if (identical(a, b)) "identical to the full report" else sprintf("edited: %s line(s) differ (see section 3 of build_discussion_rmd.R)", if (length(a) == length(b)) sum(a != b) else NA),
             header = c(child_note, C_ed)[cc1$start[k]], stringsAsFactors = FALSE)
}))
cmp <- rbind(cmp_main, cmp_child)
write.csv(cmp, file.path(here, "checks", "code_identity.csv"), row.names = FALSE)

allowed_edited <- c("c3-shares", "cpa-sections", grep("^chunk 4 of ", cmp$chunk, value = TRUE))     # in the CPA subsection: the land use table note only
bad <- cmp$chunk[grepl("^edited", cmp$code) & !cmp$chunk %in% allowed_edited]
if (any(grepl("no cited source", c(out, C_ed), fixed = TRUE)))     # review: this remark is not carried anywhere in this version
  stop("The remark that the 4,000 sq ft floor has no cited source is still in this version: add an edit for it in section 3.", call. = FALSE)
if (length(bad)) stop("Chunks differ from the full report outside the planned edits: ", paste(bad, collapse = ", "), call. = FALSE)
dropped <- setdiff(pc$label, oc$label)

# No link may point at a section this version does not carry
anchors <- unique(unlist(regmatches(c(out, C_ed), gregexpr("\\]\\(#[^)]+\\)", c(out, C_ed)))))
if (length(anchors)) stop("Links to sections that are not in this version: ", paste(anchors, collapse = " "), call. = FALSE)

md5 <- function(f) unname(tools::md5sum(f))
manifest <- data.frame(
  item = c("Full report source", "CPA subsection source", "Source commit (github.com/gabriellacarmona/ADU_Permits)", "Region shown",
           "Discussion report", "Discussion CPA subsection", "Chunks copied unchanged", "Chunks with a planned edit", "Chunks added", "Chunks of the full report not carried"),
  value = c("adu_permit_pipeline.Rmd", "cpa_section.Rmd", if (is.na(src_commit)) "not given" else src_commit, region,
            basename(out_main), basename(out_child), sum(cmp$code == "identical to the full report"), sum(grepl("^edited", cmp$code)),
            sum(cmp$code == "added for this version"), paste(dropped, collapse = "; ")),
  md5 = c(md5(f_parent), md5(f_child), NA, NA, md5(out_main), md5(out_child), NA, NA, NA, NA), stringsAsFactors = FALSE)
write.csv(manifest, file.path(here, "checks", "build_manifest.csv"), row.names = FALSE, na = "")

cat(sprintf("Wrote %s (%d lines) and %s (%d lines).\n", basename(out_main), length(out), basename(out_child), length(C_ed) + length(child_note)))
cat(sprintf("Chunks: %d identical to the full report, %d with a planned edit (%s), %d added, %d of the full report not carried (%s).\n",
            sum(cmp$code == "identical to the full report"), sum(grepl("^edited", cmp$code)), paste(cmp$chunk[grepl("^edited", cmp$code)], collapse = ", "),
            sum(cmp$code == "added for this version"), length(dropped), paste(dropped, collapse = ", ")))
