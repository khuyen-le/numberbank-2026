#!/usr/bin/env Rscript
# Process one version of the raw Numberbank dataset and write the processed
# tables to CSV files, ready to upload as a version of a processed dataset on
# Redivis.
#
# Usage, from the repo root:
#   Rscript scripts/process_numberbank.R [raw_version] [out_dir]
#
#   raw_version  version tag of datapages/numberbank, e.g. v2.1 (default: latest)
#   out_dir      where to write the CSVs (default: processed/<raw_version>)
#
# ManyNumbers data (MN_data/) is never included here: it isn't public yet.

args <- commandArgs(trailingOnly = TRUE)
raw_version <- if (length(args) >= 1) args[[1]] else NULL

source("data/process_numberbank.R")
processed <- process_numberbank(raw_version = raw_version, mn_dir = NULL)

out_dir <- if (length(args) >= 2) args[[2]] else file.path("processed", processed$source$version)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

for (name in names(processed$tables)) {
  path <- file.path(out_dir, paste0(name, ".csv"))
  readr::write_csv(processed$tables[[name]], path, na = "")
  message("wrote ", path, " (", nrow(processed$tables[[name]]), " rows)")
}
