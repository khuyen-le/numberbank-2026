#!/usr/bin/env Rscript
# Loads the processed Numberbank tables -- the ones data.qmd plots -- from the
# datapages/numberbank-processed dataset on Redivis. That dataset is built from
# the raw Numberbank dataset by scripts/upload_processed.R (see
# data/process_numberbank.R); each of its versions' release notes say which
# raw Numberbank version it came from.
#
# Usage, from the repo root:
#   source("data/load_numberbank.R")
#   numberbank <- load_numberbank()          # latest released version
#   numberbank <- load_numberbank("v1.0")    # a specific version
#   kl_data <- numberbank$tables$kl_data
#
# Tables: hc, kl_data, trial_data, dataset_browser_data, ams_data, vm_data,
# weber_data. A
# table a version doesn't have (e.g. ams_data and vm_data, until ManyNumbers
# data is public) comes back as an empty tibble.

# the public data can be read without logging in; an empty token (e.g. from an
# unset GitHub secret) would be sent as is, so unset it to read anonymously
if (Sys.getenv("REDIVIS_API_TOKEN") == "") Sys.unsetenv("REDIVIS_API_TOKEN")

numberbank_processed_reference <- "numberbank_processed:6d3c"
numberbank_tables <- c("hc", "kl_data", "trial_data", "dataset_browser_data", "ams_data", "vm_data", "weber_data")

load_numberbank <- function(version = NULL) {
  dataset <- redivis::redivis$organization("datapages")$dataset(numberbank_processed_reference, version = version)
  props <- dataset$get()$properties
  present <- vapply(dataset$list_tables(), \(t) t$name, character(1))

  tables <- lapply(numberbank_tables, \(name) {
    if (name %in% present) dataset$table(name)$to_tibble() else tibble::tibble()
  })
  names(tables) <- numberbank_tables

  # redivis doesn't keep row order, so restore process_numberbank()'s (the
  # dataset filter lists datasets in table order). the data page sorts tables
  # it loads in the browser the same way
  if (nrow(tables$kl_data)) tables$kl_data <- dplyr::arrange(tables$kl_data, language, kl, age)
  if (nrow(tables$dataset_browser_data)) {
    tables$dataset_browser_data <- dplyr::arrange(tables$dataset_browser_data, title_override)
  }

  # the version's release notes say which raw Numberbank version it came from
  # (the dataset's own copy of its version leaves the notes out)
  version_props <- dataset$version(props$version$tag)$get()$properties

  list(
    tables = tables,
    source = list(
      name = props$name,
      version = props$version$tag,
      raw_version = sub(".*Numberbank (v[0-9.]+).*", "\\1", version_props$releaseNotes %||% ""),
      notes = version_props$releaseNotes %||% "",
      url = props$url
    )
  )
}
