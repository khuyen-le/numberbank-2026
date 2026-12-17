#!/usr/bin/env Rscript
# Process data and upload the result as a new version of a processed dataset,
# which the data page loads and switches between. All processing runs on this
# computer; only the processed tables are uploaded:
#
#   datapages/numberbank-processed           public; Numberbank data only
#   datapages/manynumbers-processed-private  not public, shared on Redivis with
#                                            the people checking the data;
#                                            ManyNumbers data only (the page
#                                            adds it to a Numberbank version)
#
# Uploads go to the dataset's unreleased "next" version (the draft), which
# stays on Redivis between runs until it's released. A new draft starts as a
# copy of the latest release.
#
# Usage, from the repo root (needs a Redivis login with edit access to
# datapages):
#
#   Public Numberbank data:
#     Rscript scripts/upload_processed.R [raw_version] [--release]
#
#   ManyNumbers data comes from the participant folders in MN_data
#   (MN_data/<SITE>/<PID>/). Simulated TESTSITE* sites are always skipped.
#
#   ManyNumbers data as it arrives: put the new folders in MN_data, then add
#   the participants that aren't in the draft yet (the others aren't
#   reprocessed or reuploaded)
#     Rscript scripts/upload_processed.R --private --add [--release]
#     Rscript scripts/upload_processed.R --private --remove-site=SITE_B [--release]
#     Rscript scripts/upload_processed.R --private --release      # release the draft as it is
#     Rscript scripts/upload_processed.R --private --list         # what's in the draft and the latest release
#
#   ManyNumbers data all at once: the draft becomes exactly the real sites in
#   MN_data (or the folders given with --mn-dir)
#     Rscript scripts/upload_processed.R --private --rebuild [--release]
#     Rscript scripts/upload_processed.R --private --mn-dir=MN_data/SITE_A [--mn-dir=...] [--release]
#
#   raw_version    version tag of datapages/numberbank to process, e.g. v2.1
#                  (default: latest). Public uploads only
#   --private      ManyNumbers data, to manynumbers-processed-private. Site
#                  exports in --mn-dir are processed on their own
#                  (process_manynumbers: no Numberbank data is read)
#   --add          append the participants in MN_data that aren't in the
#                  draft yet to the draft's tables. With --mn-dir, append
#                  those folders' participants instead, refused if any of
#                  them are already in the draft (--remove-site their site
#                  first)
#   --rebuild      replace the draft's tables with all the real sites in
#                  MN_data
#   --mn-dir       instead of MN_data: a folder of ManyNumbers site exports
#                  (searched with its subfolders; repeat for more folders).
#                  Only with --private, so ManyNumbers data can't end up
#                  public. Simulated TESTSITE folders are refused
#   --remove-site  take a site's participants (e.g. LADLAB) back out of the
#                  draft; repeat for more sites
#   --release      release the draft once the upload is done (or, on its
#                  own, release it as it is); without it, the draft stays
#                  unreleased
#   --list         show the participants in the draft and the latest release,
#                  by site, and change nothing
#
# Each release's notes record what it holds, e.g. "Processed from Numberbank
# v2.1" or "ManyNumbers data for 12 participants from 3 sites", which the data
# page shows next to the version. Tables that come out empty are not uploaded.

args <- commandArgs(trailingOnly = TRUE)
flag <- function(name) paste0("--", name) %in% args
values <- function(name) sub(paste0("^--", name, "="), "", grep(paste0("^--", name, "="), args, value = TRUE))
release <- flag("release")
private <- flag("private")
add <- flag("add")
rebuild <- flag("rebuild")
list_only <- flag("list")
mn_dir <- values("mn-dir")
remove_sites <- values("remove-site")
known <- c("--release", "--private", "--add", "--rebuild", "--list",
           grep("^--(mn-dir|remove-site)=", args, value = TRUE))
unknown <- setdiff(grep("^--", args, value = TRUE), known)
if (length(unknown)) stop("unknown option ", paste(unknown, collapse = ", "))
positional <- grep("^--", args, value = TRUE, invert = TRUE)
raw_version <- if (length(positional) >= 1) positional[[1]] else NULL

# ---- what this run does, and checks before anything is read or uploaded
if (!private && (length(mn_dir) || add || rebuild || length(remove_sites) || list_only)) {
  stop("--add, --rebuild, --mn-dir, --remove-site and --list are for ManyNumbers data: they need --private, ",
       "so ManyNumbers data only goes to manynumbers-processed-private")
}
if (private && length(positional)) {
  stop("--private uploads ManyNumbers data only, which isn't processed from a Numberbank version: leave out ", positional[[1]])
}
if (list_only && (add || rebuild || length(mn_dir) || length(remove_sites) || release)) {
  stop("--list only shows what's there; leave out the other options")
}
if (add && rebuild) stop("--add adds to the draft and --rebuild replaces it: use one")
if (rebuild && length(mn_dir)) stop("--rebuild uses all of MN_data; leave out --mn-dir (or use --mn-dir without --rebuild)")
if (length(remove_sites) && (add || rebuild || length(mn_dir))) {
  stop("--remove-site goes in its own run: remove the site first, then --add it")
}
mode <- if (!private) "public" else
  if (list_only) "list" else
  if (add) "add" else
  if (length(remove_sites)) "remove" else
  if (rebuild || length(mn_dir)) "replace" else
  if (release) "release" else
  stop("--private needs --add, --rebuild, --remove-site, --release or --list")
if (length(mn_dir)) {
  missing_dirs <- mn_dir[!dir.exists(mn_dir)]
  if (length(missing_dirs)) stop("no such folder: ", paste(missing_dirs, collapse = ", "))
  # simulated test subjects are for local checks only, never uploaded
  # (their site folders are TESTSITE1, TESTSITE2, ..., in MN_data next to the
  # real sites)
  simulated <- unique(grep("(^|/)TESTSITE[^/]*", unlist(lapply(mn_dir, list.dirs)), value = TRUE))
  if (length(simulated)) {
    stop("not uploading simulated test data: ", paste(simulated, collapse = ", "),
         "; pass the real site folders instead, e.g. --mn-dir=MN_data/LADLAB")
  }
}
if (any(grepl("^TESTSITE", remove_sites))) message("note: TESTSITE sites are never uploaded, so there's nothing of theirs to remove")

# where ManyNumbers site folders are kept: MN_data/<SITE>/<PID>/
mn_root <- "MN_data"

# the participant folders of the real sites in MN_data (those with CSV
# files), skipping the simulated TESTSITE* sites
participant_dirs <- function() {
  if (!dir.exists(mn_root)) stop("no ", mn_root, " folder here: run this from the repo root")
  sites <- list.dirs(mn_root, recursive = FALSE)
  test <- grepl("^TESTSITE", basename(sites))
  if (any(test)) message("skipping simulated sites: ", paste(basename(sites[test]), collapse = ", "))
  dirs <- unlist(lapply(sites[!test], list.dirs, recursive = FALSE))
  dirs[vapply(dirs, \(d) length(list.files(d, pattern = "\\.csv$", ignore.case = TRUE)) > 0, logical(1))]
}

# the participant a folder MN_data/<SITE>/<PID> holds, as in subject_id
folder_participant <- function(dirs) paste(basename(dirname(dirs)), basename(dirs), sep = "_")

source("data/process_numberbank.R")

table_descriptions <- c(
  hc = "Highest count per subject, as in the raw Numberbank highest count table.",
  kl_data = "One row per subject and session, with the final knower level (recalculated from trials for eligible studies) and recoded language/country.",
  trial_data = "One row per Give-N trial, with the final knower level and recoded language/country.",
  dataset_browser_data = "One row per dataset: sample sizes, ages, methods, languages, and curated descriptions.",
  ams_data = "ManyNumbers Dot Comparison trials (experimental trials only).",
  weber_data = "ManyNumbers Weber fraction per participant and testing age, from their Dot Comparison trials: the DeWind et al. (2015) model as in the sites' amstask_weberfraction_output files. w is NA when the number coefficient (beta_num) is not positive.",
  vm_data = "ManyNumbers Visual Memory trials (test items only). objects is the number of objects shown; clicks is the number to remember and click.",
  kl_check = "ManyNumbers knower levels: kl recalculated from the Give-N trials, kl_from_summary from the site's summary file, and whether they match."
)

# ManyNumbers tables with one or more rows per participant, which --add
# appends to and --remove-site filters; dataset_browser_data summarizes them
# all and is recomputed instead
mn_row_tables <- c("kl_data", "trial_data", "ams_data", "vm_data", "weber_data", "kl_check")

# the ManyNumbers tables of the site exports in mn_dir, processed here
process_mn_tables <- function(mn_dir) {
  processed <- process_manynumbers(mn_dir)
  tables <- processed$tables
  # whether each ManyNumbers knower level from the site's summary file matches
  # the one recalculated from the trials
  tables$kl_check <- processed$qc$mn_kl_qc
  stopifnot(all(unlist(lapply(tables, \(t) t$dataset_id)) %in% "ManyNumbers"))
  tables
}

# participants (subject_id) in any of the tables
participants_in <- function(tables) {
  sort(unique(unlist(lapply(tables[intersect(mn_row_tables, names(tables))], \(t) t$subject_id))))
}

site_of <- function(subject_id) sub("_.*", "", subject_id)

mn_release_notes <- function(tables) {
  ids <- participants_in(tables)
  sites <- unique(site_of(ids))
  sprintf("ManyNumbers data for %d participant%s from %d site%s",
          length(ids), if (length(ids) == 1) "" else "s",
          length(sites), if (length(sites) == 1) "" else "s")
}

# participants by site, one line per site
describe <- function(tables) {
  ids <- participants_in(tables)
  if (!length(ids)) return("  (no participants)")
  vapply(split(ids, site_of(ids)), \(x) sprintf("  %s: %d (%s)", site_of(x[1]), length(x), paste(x, collapse = ", ")), character(1))
}

dataset_name <- if (private) "manynumbers-processed-private" else "numberbank-processed"
dataset_description <- paste(
  if (private) {
    paste("NOT PUBLIC: processed ManyNumbers data that hasn't been released yet,",
          "for checking it in the Numberbank website, which adds it to the public",
          "Numberbank data. Share only with people working on the data.")
  } else {
    "Processed tables for the Numberbank website."
  },
  if (private) "Derived from ManyNumbers site exports by" else "Derived from the raw Numberbank dataset (datapages/numberbank) by",
  "data/process_numberbank.R in https://github.com/khuyen-le/numberbank-2026.",
  "Each version's release notes say what it holds."
)

org <- redivis::redivis$organization("datapages")

# all rows of each table of a version of the dataset, by name
read_tables <- function(version_dataset) {
  ts <- version_dataset$list_tables()
  stats::setNames(lapply(ts, \(t) t$to_tibble()), vapply(ts, \(t) t$name, character(1)))
}

# the dataset's draft (its unreleased "next" version), created if there's
# none yet; refuses a private dataset that has somehow become public
open_draft <- function() {
  dataset <- org$dataset(dataset_name)
  if (!dataset$exists()) {
    dataset$create(public_access_level = if (private) "none" else "data", description = dataset_description)
    message("created datapages.", dataset_name)
  } else {
    dataset$create_next_version(if_not_exists = TRUE)
    dataset$update(description = dataset_description)
  }
  if (private && dataset$get()$properties$publicAccessLevel != "none") {
    stop(dataset_name, " is publicly accessible -- not uploading ManyNumbers data to it")
  }
  org$dataset(dataset_name, version = "next")
}

# whether the dataset has a draft at the moment (without creating one)
has_draft <- function() {
  dataset <- org$dataset(dataset_name)
  dataset$exists() && !is.null(dataset$get()$properties$nextVersion)
}

# the latest released version, or NULL if there's none
latest_release <- function() {
  dataset <- org$dataset(dataset_name)
  if (!dataset$exists()) return(NULL)
  props <- lapply(dataset$list_versions(), \(v) v$get()$properties)
  released <- Filter(\(p) isTRUE(p$isReleased) && !isTRUE(p$isDeleted), props)
  if (!length(released)) return(NULL)
  latest <- released[[which.max(vapply(released, \(p) as.numeric(p$index), numeric(1)))]]
  org$dataset(dataset_name, version = latest$tag)
}

tmp <- tempfile("numberbank-processed-")
dir.create(tmp)

# uploads data as the draft's table `name`: "replace" makes the table exactly
# data, "append" adds data's rows to it. A table with no rows is deleted
# (replace) or left alone (append)
upload_table <- function(draft, name, data, strategy = c("replace", "append")) {
  strategy <- match.arg(strategy)
  table <- draft$table(name)
  if (is.null(data) || nrow(data) == 0) {
    if (strategy == "replace" && table$exists()) table$delete()
    message("skipped ", name, " (no rows)")
    return(invisible())
  }
  if (table$exists()) {
    table$update(description = table_descriptions[[name]], upload_merge_strategy = strategy)
  } else {
    table$create(description = table_descriptions[[name]], upload_merge_strategy = strategy)
  }
  # parquet keeps column types (glue strings and factors become plain strings)
  data <- dplyr::mutate(data, dplyr::across(dplyr::where(\(x) is.factor(x) || inherits(x, "glue")), as.character))
  path <- file.path(tmp, paste0(name, ".parquet"))
  arrow::write_parquet(data, path)
  table$upload(paste0(name, ".parquet"))$create(path, type = "parquet", progress = FALSE)
  message(if (strategy == "append") "appended " else "uploaded ", name, " (", nrow(data), " rows)")
}

# releases the draft with the given notes
release_draft <- function(draft, notes) {
  draft$release()
  version <- draft$get()$properties$version
  # release(release_notes = ...) doesn't set the notes (redivis 0.12.12 sends
  # them as release_notes, which the API ignores), so set them on the version
  redivis:::make_request(method = "PATCH", path = version$uri, payload = list(releaseNotes = notes))
  message("released ", dataset_name, " ", version$tag, ": ", notes)
}

# recounts ManyNumbers in the dataset browser from all the participants
# (dataset_browser_data has one ManyNumbers row, so it can't be appended to)
browser_table <- function(tables) {
  # a table the draft doesn't have (e.g. no site had Visual Memory) counts as
  # no rows
  or_empty <- function(t) if (is.null(t)) tibble(dataset_id = character(), subject_id = character(), query = integer()) else t
  if (is.null(tables$kl_data) || !nrow(tables$kl_data)) return(tibble())
  build_dataset_browser(tables$kl_data, or_empty(tables$trial_data), or_empty(tables$ams_data), or_empty(tables$vm_data))
}

# rows of `new` in the column types and order of `existing` (e.g. a column
# that's all NA for the new sites), so the appended rows match the table on
# Redivis
match_types <- function(new, existing) {
  new <- dplyr::mutate(new, dplyr::across(dplyr::where(\(x) is.factor(x) || inherits(x, "glue")), as.character))
  if (is.null(existing)) return(new)
  if (!setequal(names(new), names(existing))) {
    stop("the draft's table doesn't have the same columns as the new rows (",
         paste(union(setdiff(names(new), names(existing)), setdiff(names(existing), names(new))), collapse = ", "),
         "): it was made by another version of the pipeline. Upload all sites without --add instead")
  }
  dplyr::bind_rows(existing[0, ], new)[names(existing)]
}

# the draft's tables with the new sites' rows added: what --add makes the
# draft. Checks first that none of the new participants are already in it
add_to <- function(existing, new) {
  already <- intersect(participants_in(new), participants_in(existing))
  if (length(already)) {
    stop("already in the draft: ", paste(already, collapse = ", "), ". To replace their site, run --remove-site=",
         paste(unique(site_of(already)), collapse = " --remove-site="), " first, then --add it again")
  }
  # tables the draft has that aren't ManyNumbers tables (e.g. left over from
  # an older version) would be released along with it
  stray <- setdiff(names(existing), c(mn_row_tables, "dataset_browser_data"))
  if (length(stray)) stop("the draft has tables that aren't ManyNumbers tables (", paste(stray, collapse = ", "), "); upload all sites without --add instead")
  rows <- lapply(stats::setNames(nm = mn_row_tables), \(name) match_types(new[[name]], existing[[name]]))
  merged <- lapply(stats::setNames(nm = mn_row_tables), \(name) dplyr::bind_rows(existing[[name]], rows[[name]]))
  list(rows = rows, merged = merged)
}

# the draft's tables without the given sites' participants
remove_from <- function(existing, sites) {
  gone <- participants_in(existing)[site_of(participants_in(existing)) %in% sites]
  if (!length(gone)) stop("no participants from ", paste(sites, collapse = ", "), " in the draft")
  kept <- lapply(existing[intersect(mn_row_tables, names(existing))], \(t) t[!site_of(t$subject_id) %in% sites, ])
  list(gone = gone, kept = kept)
}

# (sourcing this file with upload_processed_dry_run set defines the functions
# above for testing, and stops here without reading or uploading anything)
if (exists("upload_processed_dry_run") && isTRUE(upload_processed_dry_run)) {
  message("dry run: mode ", mode)
} else if (mode == "list") {
  latest <- latest_release()
  message("latest release", if (!is.null(latest)) paste0(" (", latest$get()$properties$version$tag, ")"), ":")
  message(paste(if (is.null(latest)) "  (none)" else describe(read_tables(latest)), collapse = "\n"))
  message("draft (unreleased):")
  message(paste(if (has_draft()) describe(read_tables(org$dataset(dataset_name, version = "next"))) else
    "  (none: the next upload starts one from the latest release)", collapse = "\n"))

} else if (mode == "public") {
  processed <- process_numberbank(raw_version = raw_version)
  tables <- processed$tables
  message("processed raw Numberbank ", processed$source$version)
  draft <- open_draft()
  # a new version starts as a copy of the last one: remove tables this upload
  # doesn't have
  for (t in draft$list_tables()) if (!t$name %in% names(tables)) { t$delete(); message("removed ", t$name) }
  for (name in names(tables)) upload_table(draft, name, tables[[name]], "replace")
  if (release) release_draft(draft, paste("Processed from Numberbank", processed$source$version)) else
    message("uploaded to the draft of ", dataset_name, "; run with --release to release it")

} else if (mode == "replace") {
  if (rebuild) {
    mn_dir <- participant_dirs()
    if (!length(mn_dir)) stop("no participant folders of real sites in ", mn_root)
  }
  tables <- process_mn_tables(mn_dir)
  message("ManyNumbers to upload (replacing the draft's):\n", paste(describe(tables), collapse = "\n"))
  draft <- open_draft()
  for (t in draft$list_tables()) if (!t$name %in% names(tables)) { t$delete(); message("removed ", t$name) }
  for (name in names(tables)) upload_table(draft, name, tables[[name]], "replace")
  if (release) release_draft(draft, mn_release_notes(tables)) else
    message("uploaded to the draft of ", dataset_name, "; run with --release (on its own) to release it")

} else if (mode == "add") {
  draft <- open_draft()
  existing <- read_tables(draft)
  if (!length(mn_dir)) {
    # the participant folders in MN_data that aren't in the draft yet
    dirs <- participant_dirs()
    mn_dir <- dirs[!folder_participant(dirs) %in% participants_in(existing)]
    message(length(dirs) - length(mn_dir), " participant(s) in ", mn_root, " already in the draft")
  }
  if (!length(mn_dir)) {
    message("nothing new to add")
    if (release) release_draft(draft, mn_release_notes(existing))
    quit(save = "no")
  }
  new <- process_mn_tables(mn_dir)
  message("ManyNumbers to add:\n", paste(describe(new), collapse = "\n"))
  added <- add_to(existing, new)
  for (name in mn_row_tables) upload_table(draft, name, added$rows[[name]], "append")
  upload_table(draft, "dataset_browser_data", browser_table(added$merged), "replace")
  message("draft now:\n", paste(describe(added$merged), collapse = "\n"))
  if (release) release_draft(draft, mn_release_notes(added$merged)) else
    message("not released; run with --release (on its own) to release the draft")

} else if (mode == "remove") {
  draft <- open_draft()
  existing <- read_tables(draft)
  removed <- remove_from(existing, remove_sites)
  for (name in names(removed$kept)) {
    if (nrow(removed$kept[[name]]) < nrow(existing[[name]])) upload_table(draft, name, removed$kept[[name]], "replace")
  }
  upload_table(draft, "dataset_browser_data", browser_table(removed$kept), "replace")
  message("removed ", length(removed$gone), " participant(s): ", paste(removed$gone, collapse = ", "))
  message("draft now:\n", paste(describe(removed$kept), collapse = "\n"))
  if (release) release_draft(draft, mn_release_notes(removed$kept)) else
    message("not released; run with --release (on its own) to release the draft")

} else if (mode == "release") {
  if (!has_draft()) stop("there's no unreleased draft of ", dataset_name, " to release")
  draft <- org$dataset(dataset_name, version = "next")
  tables <- read_tables(draft)
  message("releasing:\n", paste(describe(tables), collapse = "\n"))
  release_draft(draft, mn_release_notes(tables))
}
