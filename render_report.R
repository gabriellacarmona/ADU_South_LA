#!/usr/bin/env Rscript
# =============================================================================
# render_report.R
#
# Knits south_la_discussion.Rmd into south_la_discussion.html.
#
# The knit runs inside the full project folder (adu_permit_LA), so it reads the
# same geography files and the same saved stage results (data/derived) as the
# full report. With refresh = FALSE, the default, nothing in data/derived is
# recomputed except the tract-to-CPA crosswalk, which stage 1 always rewrites
# from the two shapefiles.
#
# Two steps, each in its own R session: (1) knit the R code to markdown;
# (2) turn the markdown into the HTML page with pandoc. Pandoc needs several GB
# of memory for a page this size, and running it after the knit's session has
# closed gives it the memory the knit was using.
#
# Usage, from this folder:
#   Rscript render_report.R                          # full project one level up
#   Rscript render_report.R /path/to/adu_permit_LA
# =============================================================================
args <- commandArgs(trailingOnly = TRUE)
step <- if (length(args) && args[1] %in% c("--knit", "--pandoc")) args[1] else "all"
if (step != "all") args <- args[-1]
this_file <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
here <- dirname(this_file)
project_dir <- normalizePath(if (length(args) >= 1) args[1] else file.path(here, ".."), mustWork = TRUE)
if (!grepl("UTF-8", Sys.getlocale("LC_CTYPE"), ignore.case = TRUE))      # the report's text is UTF-8
  for (loc in c("en_US.UTF-8", "C.UTF-8")) if (nzchar(suppressWarnings(Sys.setlocale("LC_ALL", loc)))) break

out_html <- file.path(here, "south_la_discussion.html")
f_md     <- file.path(here, "south_la_discussion.knit.md")
f_meta   <- file.path(here, "south_la_discussion.knit_meta.rds")
leftovers <- c(f_md, f_meta, file.path(here, c("south_la_discussion.utf8.md", "south_la_discussion_files", "south_la_discussion.knit_files")))

if (step == "--knit") {
  # knitr warns that the working directory changed: after each CPA subsection it resets the directory to
  # this folder, then moves back to the project folder for the next chunk. Every chunk runs in the project
  # folder, so that one warning is not shown; any other warning is.
  md <- withCallingHandlers(
    rmarkdown::render(file.path(here, "south_la_discussion.Rmd"), run_pandoc = FALSE, clean = FALSE,
                      knit_root_dir = project_dir, envir = new.env(), quiet = TRUE),
    warning = function(w) if (grepl("You changed the working directory", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning"))
  saveRDS(attr(md, "knit_meta"), f_meta)        # the web maps' and charts' scripts and styles, collected during the knit
  stopifnot(normalizePath(as.character(md)) == normalizePath(f_md))

} else if (step == "--pandoc") {
  rmarkdown::render(f_md, output_file = basename(out_html), output_dir = here, knit_meta = readRDS(f_meta), quiet = TRUE)

} else {
  need <- file.path(project_dir, c("data/derived/adu_projects_joined.rds", "Geographies/cpas/Community_Plan_Areas.shp"))
  if (!all(file.exists(need)))
    stop("This does not look like the full project folder (adu_permit_LA): ", project_dir, call. = FALSE)
  t0 <- Sys.time()
  unlink(leftovers, recursive = TRUE)
  run <- function(flag) system2(file.path(R.home("bin"), "Rscript"), shQuote(c(this_file, flag, project_dir)))
  if (!identical(run("--knit"), 0L)) stop("The knit stopped: see the message above. No page was written.", call. = FALSE)
  cat(sprintf("Knit finished in %.1f minutes; building the HTML page.\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  ok <- identical(run("--pandoc"), 0L) && file.exists(out_html) && file.mtime(out_html) >= t0
  unlink(leftovers, recursive = TRUE)
  if (!ok) stop("The HTML page was not built (pandoc step failed).", call. = FALSE)
  cat(sprintf("Wrote %s (%.1f MB) in %.1f minutes.\n", out_html, file.size(out_html) / 1e6, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
}
