# Numberbank processing pipeline ---------------------------------------------
# Turns one version of the raw Numberbank dataset on Redivis
# (datapages/numberbank: "highest count", "knower level", "trials") into the
# processed tables that data.qmd plots:
#
#   hc                    raw highest count table, as is
#   kl_data               one row per subject x session, with final knower level
#   trial_data            one row per Give-N trial
#   dataset_browser_data  one row per dataset, for the dataset filter's preview
#   ams_data              ManyNumbers Dot Comparison trials
#   weber_data            ManyNumbers Weber fraction per participant
#   vm_data               ManyNumbers Visual Memory trials
#
# Following the LEVANTE datapage setup, these tables are meant to be uploaded
# as a version of a processed dataset on Redivis (see
# scripts/process_numberbank.R), so the site only loads finished tables and
# can switch between versions in the browser.
#
# ManyNumbers data are only included when mn_dir is given -- they are not
# public yet, so by default nothing from MN_data/ is read, and ams_data and
# vm_data come out empty.
#
# Only v2.0 and later of the raw dataset are supported: v1.0 has different
# tables (datasets/trials/subjects).
#
# Usage, from the repo root:
#   source("data/process_numberbank.R")
#   tables <- process_numberbank()                  # latest released version
#   tables <- process_numberbank(raw_version = "v2.0")
#   tables <- process_numberbank(mn_dir = "MN_data")  # all sites, incl. simulated TESTSITE*

library(dplyr)
library(stringr)
library(forcats)
library(glue)

source("data/kl_calc_mn.R")
source("data/helpers/mn_gn_knowerlevel_details.R")

numberbank_raw_reference <- "numberbank:d4xv"

# the raw dataset at a given version (NULL for the latest released version)
numberbank_raw_dataset <- function(raw_version = NULL) {
  redivis::redivis$organization("datapages")$dataset(numberbank_raw_reference, version = raw_version)
}

# ---- ManyNumbers import -----------------------------------------------------
# Site exports, one folder per participant (MN_data/<SITE>/<PID>/), named
#   <site>_<pid>_<qualtrics_id>_demographicsinfoV##.csv   (one row)
#   <site>_<pid>_<qualtrics_id>_longformgiventaskV##.csv  (one row per Give-N trial)
#   <site>_<pid>_<qualtrics_id>_summary_giventaskV##.csv  (per-query summary + KnowerLevel)
#   <site>_<pid>_<qualtrics_id>_highestcounttaskV##.csv   (one row)
#   <site>_<pid>_<version>_<time>_amstaskorganizedfileV##.csv  (one row per Dot Comparison trial)
#   <site>_<pid>_<version>_<time>_vmtaskorganizedfileV##.csv   (one row per Visual Memory trial)
# mn_dir can be one or more folders; files are found in any subfolder. Every
# file identifies its participant by <task>_siteid and <task>_pid columns
# (the "participant" column isn't reliable: it's <pid>_<site> in the Give-N
# trial file and <site>_<pid> elsewhere), and subjects are <site>_<pid>.
# Files in an older layout without those columns are skipped with a warning.
# With mn_dir = NULL every table below comes out empty, with the right columns.

mn_files <- function(mn_dir, pattern) {
  if (is.null(mn_dir)) return(character())
  sort(list.files(mn_dir, pattern = pattern, recursive = TRUE, full.names = TRUE))
}

# read files of one kind, skipping (with a warning) any without the columns
# they need, and bind the results of `read` on each
read_mn_files <- function(paths, required, read, empty) {
  rows <- lapply(paths, function(path) {
    data <- read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
    missing <- setdiff(required, names(data))
    if (length(missing)) {
      warning("skipping ", path, ": no ", paste(missing, collapse = ", "), " column", call. = FALSE)
      return(NULL)
    }
    read(data)
  })
  bind_rows(empty, rows)
}

mn_subject <- function(site, pid) paste(trimws(site), trimws(pid), sep = "_")

demographics_empty <- tibble(subject_id = character(), qualtrics_id = character(), age = integer(),
                             gender = character(), language = character(), country = character())

# age in whole months from Dem_Agem (decimal months at testing), truncated
# like the PsychoPy files' age so a child's age agrees across tasks
read_mn_demographics <- function(data) {
  tibble(
    subject_id = mn_subject(data$Dem_siteid, data$Dem_pid),
    qualtrics_id = trimws(data$Dem_qualtrics_id),
    age = as.integer(floor(suppressWarnings(as.numeric(data$Dem_Agem)))),
    gender = as.character(data$Dem_Gender),
    language = as.character(data$Dem_Language),
    country = as.character(data$Dem_CountryName)
  )
}

longform_empty <- tibble(dataset_id = character(), subject_id = character(), method = character(),
                         query = numeric(), response = numeric())

read_mn_longform <- function(data) {
  tibble(
    dataset_id = "ManyNumbers",
    subject_id = mn_subject(data$gn_siteid, data$gn_pid),
    method = "non-titrated", # fixed give-n protocol
    query = suppressWarnings(as.numeric(data$gn_Query)),
    response = suppressWarnings(as.numeric(data$gn_Response))
  ) |>
    filter(!is.na(query), !is.na(response)) |>
    mutate(response = pmin(response, 10)) # cap at 10, matching trial_data convention
}

# Reshape KL labels into numberbank convention
label_to_kl <- function(label, cp_threshold = 6) {
  kl_numeric <- suppressWarnings(as.numeric(gsub("-knower", "", label, ignore.case = TRUE)))
  kl_numeric[tolower(label) == "pre-knower"] <- 0
  if_else(is.na(kl_numeric), NA_character_,
          if_else(kl_numeric >= cp_threshold, "CP-knower", paste0(kl_numeric, "-knower")))
}

label_to_kl_subset <- function(label, cp_threshold = 6) {
  kl <- label_to_kl(label, cp_threshold)
  case_when(
    is.na(kl) ~ NA_character_,
    kl == "CP-knower" ~ "CP-knower",
    kl == "0-knower" ~ "Pre-knower",
    .default = "Subset-knower"
  )
}

summary_empty <- tibble(subject_id = character(), KnowerLevel = character())

read_mn_summary <- function(data) {
  tibble(subject_id = mn_subject(data$gn_siteid, data$gn_pid), KnowerLevel = as.character(data$KnowerLevel))
}

hc_empty <- tibble(subject_id = character(), hc = numeric())

read_mn_hc <- function(data) {
  tibble(
    subject_id = mn_subject(data$hc_siteid, data$hc_pid),
    hc = suppressWarnings(as.numeric(data$hc_highestcount))
  ) |>
    filter(!is.na(hc))
}

# age in months from the PsychoPy files: age_years plus age_months, the
# months beyond the whole years (5 years 11 months = 71)
psychopy_age <- function(data) {
  suppressWarnings(as.numeric(data$age_years) * 12 + as.numeric(data$age_months))
}

ams_empty <- tibble(dataset_id = character(), subject_id = character(), age = numeric(),
                    language = character(), numRatio = numeric(), accuracy = numeric(), rt = numeric(),
                    choice = character(), Num_1 = numeric(), Num_2 = numeric(), isa_1 = numeric(),
                    isa_2 = numeric(), ConvHull_1 = numeric(), ConvHull_2 = numeric())

# experimental trials only, without the sample/practice ones. numRatio is
# larger / smaller. The choice and stimulus columns (1 = left array, 2 =
# right) are only used to fit the Weber fraction, then dropped
ams_stimulus_columns <- c("choice", "Num_1", "Num_2", "isa_1", "isa_2", "ConvHull_1", "ConvHull_2")

read_mn_ams <- function(data) {
  num <- function(col) suppressWarnings(as.numeric(data[[col]]))
  tibble(
    dataset_id = "ManyNumbers",
    subject_id = mn_subject(data$ams_siteid, data$ams_pid),
    age = psychopy_age(data),
    language = as.character(data$Language),
    block = data$block,
    numRatio = num("numRatio"),
    accuracy = num("accuracy"),
    rt = num("rt"),
    choice = as.character(data$choice),
    Num_1 = num("Num_1"), Num_2 = num("Num_2"),
    isa_1 = num("isa_1"), isa_2 = num("isa_2"),
    ConvHull_1 = num("ConvHull_1"), ConvHull_2 = num("ConvHull_2")
  ) |>
    filter(block %in% c("block1", "block2", "block3"), !is.na(accuracy)) |>
    select(-block)
}

# Weber fraction per participant (and testing age) from their Dot Comparison
# trials, as the ManyNumbers sites' own amstask_weberfraction_output files
# compute it (this reproduces them exactly): the DeWind et al. (2015) model, a
# probit regression of choosing the right-hand array on the log2 right/left
# ratios of number, size (ISA * TSA, with TSA = N * ISA -- not the recorded
# TotSurf) and spacing (FA * sparsity, with FA the convex hull and sparsity =
# FA / N); w = 1 / (sqrt(2) * the number coefficient). With 48 trials the
# number coefficient is often uncertain, and w is undefined (NA) when it isn't
# positive, i.e. number didn't predict the child's choices
fit_weber <- function(trials) {
  empty <- tibble(dataset_id = character(), subject_id = character(), age = numeric(),
                  n_trials = integer(), beta_num = numeric(), beta_num_se = numeric(), w = numeric())
  if (!nrow(trials)) return(empty)
  trials |>
    group_by(dataset_id, subject_id, age) |>
    group_modify(function(d, key) {
      x <- tibble(
        chose_right = as.numeric(d$choice == "l"),
        log_numRatio = log2(d$Num_2 / d$Num_1),
        log_sizeRatio = log2((d$Num_2 * d$isa_2^2) / (d$Num_1 * d$isa_1^2)),
        log_spaceRatio = log2((d$ConvHull_2^2 / d$Num_2) / (d$ConvHull_1^2 / d$Num_1))
      ) |>
        filter(!is.na(chose_right), if_all(starts_with("log_"), is.finite))
      fit <- tryCatch(
        suppressWarnings(glm(chose_right ~ log_numRatio + log_sizeRatio + log_spaceRatio,
                             family = binomial(link = "probit"), data = x)),
        error = function(e) NULL
      )
      coefs <- if (!is.null(fit) && fit$converged) summary(fit)$coefficients else NULL
      if (is.null(coefs) || !"log_numRatio" %in% rownames(coefs)) {
        return(tibble(n_trials = nrow(x), beta_num = NA_real_, beta_num_se = NA_real_, w = NA_real_))
      }
      beta <- coefs["log_numRatio", "Estimate"]
      tibble(n_trials = nrow(x), beta_num = beta, beta_num_se = coefs["log_numRatio", "Std. Error"],
             w = if (beta > 0) 1 / (sqrt(2) * beta) else NA_real_)
    }) |>
    ungroup()
}

vm_empty <- tibble(dataset_id = character(), subject_id = character(), age = numeric(),
                   language = character(), objects = numeric(), clicks = numeric(),
                   accuracy = numeric(), rt = numeric())

# test items only, without the sample ones. objects is the set size; clicks
# is how many of them were targets to remember
read_mn_vm <- function(data) {
  tibble(
    dataset_id = "ManyNumbers",
    subject_id = mn_subject(data$vm_siteid, data$vm_pid),
    age = psychopy_age(data),
    language = as.character(data$Language),
    item = data$item,
    objects = suppressWarnings(as.numeric(data$objects)),
    clicks = suppressWarnings(as.numeric(data$clicks)),
    accuracy = suppressWarnings(as.numeric(data$accuracy)),
    rt = suppressWarnings(as.numeric(data$rt))
  ) |>
    filter(!grepl("^sample", item), !is.na(accuracy)) |>
    select(-item)
}

# all ManyNumbers tables from the files in mn_dir (or empty ones)
import_manynumbers <- function(mn_dir = NULL) {
  demographics <- read_mn_files(
    mn_files(mn_dir, "_demographicsinfoV\\d+\\.csv$"),
    c("Dem_siteid", "Dem_pid", "Dem_qualtrics_id", "Dem_Agem", "Dem_Language", "Dem_CountryName"),
    read_mn_demographics, demographics_empty
  ) |>
    distinct(subject_id, .keep_all = TRUE)

  longform <- read_mn_files(
    mn_files(mn_dir, "_longformgiventaskV\\d+\\.csv$"),
    c("gn_siteid", "gn_pid", "gn_Query", "gn_Response"), read_mn_longform, longform_empty
  )

  # one KnowerLevel per participant (the summary file repeats it once per
  # query row, so take the first)
  summary_kl <- read_mn_files(
    mn_files(mn_dir, "_summary_giventaskV\\d+\\.csv$"),
    c("gn_siteid", "gn_pid", "KnowerLevel"), read_mn_summary, summary_empty
  ) |>
    group_by(subject_id) |>
    summarise(KnowerLevel = first(KnowerLevel), .groups = "drop")

  hc <- read_mn_files(
    mn_files(mn_dir, "_highestcounttaskV\\d+\\.csv$"),
    c("hc_siteid", "hc_pid", "hc_highestcount"), read_mn_hc, hc_empty
  )

  ams <- read_mn_files(
    mn_files(mn_dir, "_amstaskorganizedfileV\\d+\\.csv$"),
    c("ams_siteid", "ams_pid", "age_years", "age_months", "Language", "block", "numRatio", "accuracy", "rt"),
    read_mn_ams, ams_empty
  )

  vm <- read_mn_files(
    mn_files(mn_dir, "_vmtaskorganizedfileV\\d+\\.csv$"),
    c("vm_siteid", "vm_pid", "age_years", "age_months", "Language", "item", "objects", "clicks", "accuracy", "rt"),
    read_mn_vm, vm_empty
  )

  subject_demographics <- demographics |> select(subject_id, age, language, country)

  # kld-shaped table for ManyNumbers: every subject who has either a Give-N
  # summary or a Highest Count submission (or both), same as how Numberbank's
  # own kld can have kl-only, hc-only, or both -- with age/language/country
  # from their demographics
  kld <- full_join(summary_kl, hc, by = "subject_id") |>
    left_join(subject_demographics, by = "subject_id") |>
    transmute(
      dataset_id = "ManyNumbers",
      subject_id,
      age,
      language,
      country,
      method = "non-titrated",
      kl = label_to_kl(KnowerLevel),
      kl_subset = label_to_kl_subset(KnowerLevel),
      hc
    )

  # trial-level ManyNumbers rows also need kl/kl_subset attached (from kld
  # above) -- td's own kl/kl_subset columns are what the Plots -- Items tab
  # filters trials by, so without this every ManyNumbers trial silently fails
  # that filter and never renders there, no matter how much data exists
  td <- longform |>
    left_join(subject_demographics, by = "subject_id") |>
    left_join(kld |> select(subject_id, kl, kl_subset), by = "subject_id") |>
    select(dataset_id, subject_id, method, age, language, country, query, response, kl, kl_subset)

  # AMS/VM files carry their own age and language; country comes from the
  # subject's demographics (NA without one, so they won't match any
  # country/language sidebar filter)
  subject_country <- demographics |> distinct(subject_id, country)

  list(kld = kld, td = td, ams = ams, vm = vm, subject_country = subject_country)
}

# one row per dataset for the dataset browser (the preview panel in the
# "Datasets" filter), from the processed kl_data, the trial-level data and the
# Dot Comparison / Visual Memory trials. Built from kl_data (not kl_final) so
# it always matches exactly the set of datasets the filter offers. Also used
# by scripts/upload_processed.R --add to recount ManyNumbers after adding sites.
build_dataset_browser <- function(kl_data, trials, ams_data, vm_data,
                                  study_metadata_path = "study_metadata_template.csv") {
  dataset_kl_summary <- kl_data |>
    group_by(dataset_id) |>
    summarise(
      n_subjects = n(),
      age_min = { v <- suppressWarnings(min(age, na.rm = TRUE)); if (is.infinite(v)) NA_integer_ else v },
      age_max = { v <- suppressWarnings(max(age, na.rm = TRUE)); if (is.infinite(v)) NA_integer_ else v },
      methods = paste(sort(unique(method)), collapse = ", "),
      languages = paste(sort(unique(na.omit(language))), collapse = ", "),
      countries = paste(sort(unique(na.omit(country))), collapse = ", "),
      n_pre = sum(kl_subset == "Pre-knower", na.rm = TRUE),
      n_subset = sum(kl_subset == "Subset-knower", na.rm = TRUE),
      n_cp = sum(kl_subset == "CP-knower", na.rm = TRUE),
      n_classified = sum(!is.na(kl)),
      n_with_hc = sum(!is.na(hc)),
      .groups = "drop"
    )

  dataset_trial_summary <- trials |>
    group_by(dataset_id) |>
    summarise(
      has_trial_data = TRUE,
      n_trials = n(),
      numbers_tested = paste(sort(unique(query)), collapse = ", "),
      .groups = "drop"
    )

  # which datasets include which task, for the dataset filter's badges
  dataset_ams_summary <- ams_data |>
    group_by(dataset_id) |>
    summarise(n_with_ams = n_distinct(subject_id), .groups = "drop")

  dataset_vm_summary <- vm_data |>
    group_by(dataset_id) |>
    summarise(n_with_vm = n_distinct(subject_id), .groups = "drop")

  # curated description/citation/link, filled in by hand -- most rows are
  # still blank, which the preview panel shows as "no description on file yet"
  study_metadata <- read.csv(study_metadata_path, stringsAsFactors = FALSE, na.strings = "") |>
    rename(title_override = title)

  dataset_browser_data <- dataset_kl_summary |>
    left_join(dataset_trial_summary, by = "dataset_id") |>
    mutate(has_trial_data = coalesce(has_trial_data, FALSE)) |>
    left_join(dataset_ams_summary, by = "dataset_id") |>
    left_join(dataset_vm_summary, by = "dataset_id") |>
    mutate(n_with_ams = coalesce(n_with_ams, 0L), n_with_vm = coalesce(n_with_vm, 0L)) |>
    left_join(study_metadata, by = "dataset_id") |>
    arrange(title_override)

  dataset_browser_data
}

# ---- full pipeline ----------------------------------------------------------

# replacement language values
language_recode <- list(
  "Arabic" = "Saudi",
  "French" = "Français",
  "English" = c("Anglais", "English (India)", "English (US)", "English/Portugese", "English/Spanish"),
  "Slovenian (dual)" = "Slovenian_dual",
  "Slovenian (non-dual)" = c("Slovenian", "Slovenian_nonDual", "Serbian/Slovenian")
)

# raw_version: version tag of the raw Redivis dataset, e.g. "v2.1" (NULL for
# the latest released version). mn_dir: folder of ManyNumbers files to
# include, or NULL to leave ManyNumbers out. study_metadata_path: curated
# per-dataset descriptions for the dataset browser.
process_numberbank <- function(raw_version = NULL, mn_dir = NULL,
                               study_metadata_path = "study_metadata_template.csv",
                               numberbank = TRUE) {

  if (numberbank) {
    # ---- raw Numberbank tables from Redivis
    dataset <- numberbank_raw_dataset(raw_version)
    tables <- vapply(dataset$list_tables(), \(t) t$get()$properties$name, character(1))
    missing <- setdiff(c("highest count", "knower level", "trials"), tables)
    if (length(missing)) {
      stop("Raw Numberbank ", raw_version %||% "(latest)", " has no ",
           paste0('"', missing, '"', collapse = ", "),
           " table -- only v2.0 and later are supported")
    }
    hc <- dataset$table("highest count")$to_tibble()
    kld <- dataset$table("knower level")$to_tibble()
    td <- dataset$table("trials")$to_tibble()
  } else {
    # ManyNumbers only (process_manynumbers): no Numberbank rows, nothing
    # downloaded. Empty tables in the raw tables' shape, so everything below
    # runs the same
    hc <- tibble(dataset_id = character(), subject_id = character(), hc = integer())
    kld <- tibble(dataset_id = character(), language = character(), country = character(),
                  method = character(), subject_id = character(), age = integer(),
                  kl = character(), kl_subset = character(), hc = integer())
    td <- tibble(dataset_id = character(), language = character(), country = character(),
                 method = character(), subject_id = character(), age = integer(),
                 query = integer(), response = integer(), kl = character(), kl_subset = character())
  }

  # ---- ManyNumbers
  mn <- import_manynumbers(mn_dir)

  # combined trial-level data: Numberbank's own td plus the ManyNumbers
  # trials, in the same shape
  td_all <- bind_rows(td, mn$td)

  # datasets whose kl comes from their own files rather than the
  # recalculation below: currently just ManyNumbers.
  # td also has several older studies with no kld rows yet
  # (e.g. Krajcsi2018, Sarnecka2007, the Boni/Marchand/Wagner sets), we might
  # need to address that
  new_datasets <- c("ManyNumbers")

  # ---- recalculate kl
  # recalculate_kl_mn(_details) match trials into sessions by exact age, and
  # NA != NA, so give ManyNumbers rows a fake age for this call only
  # where their real (demographics-derived) age is still missing. Note
  # ManyNumbers' kl in kl_final comes from mn$kld (the summary file), not from
  # this recalculation -- this is only run so we have a from-raw-trials
  # cross-check (mn_kl_qc below) and so existing kld-tracked datasets keep
  # working exactly as before.
  td_for_recalc <- td_all |> mutate(age = if_else(dataset_id %in% new_datasets & is.na(age), -1L, age))
  kl_recalc <- recalculate_kl_mn(td_for_recalc, hc)

  # QC check: does recomputing kl from raw trial responses agree with the
  # KnowerLevel the site's own summary file already gives us?
  mn_kl_qc <- kl_recalc |>
    filter(dataset_id == "ManyNumbers") |>
    select(-age) |>
    left_join(mn$kld |> select(subject_id, kl_from_summary = kl), by = "subject_id") |>
    mutate(kl_match = kl == kl_from_summary)

  # ---- languages and countries
  languages_countries <- bind_rows(kld |> select(language, country), td_all |> select(language, country)) |>
    distinct() |>
    mutate(# recode + sort languages
           # (quietly: not every recoded language is in the data, e.g. in
           # ManyNumbers-only processing)
           lang = suppressWarnings(language |> fct_collapse(!!!language_recode)) |> fct_relevel(sort),
           # combination of language and country
           language_country = paste(lang, country, sep = "\n")) |>
    distinct(language, lang, country, language_country) |>
    group_by(lang) |>
    mutate(language_countries = paste(unique(country), collapse = ", "),
           language_countries = glue("{lang} – {language_countries}")) |>
    group_by(country) |>
    mutate(country_languages = paste(unique(lang), collapse = ", "),
           country_languages = glue("{country} – {country_languages}")) |>
    ungroup()

  # a study/method is eligible for the recalculated knower level only if it
  # uses a non-titrated method and tests all of the numbers 1 through 6
  kl_source_eligibility <- td_all |>
    group_by(dataset_id, method) |>
    summarise(tests_1_to_6 = all(1:6 %in% query), .groups = "drop") |>
    mutate(use_recalc = method == "non-titrated" & tests_1_to_6) |>
    select(dataset_id, method, use_recalc)

  # some older studies were uploaded to the "trials" table (td) but were never
  # given an official row in the "knower level" table (kld) at all -- so they
  # don't show up anywhere in the knower-level plots, even though we have their
  # raw trial data. Add them to kld here using the same recalculation already
  # computed above (kl_recalc), restricted to the same eligibility rule used
  # everywhere else (kl_source_eligibility): non-titrated, and testing all of
  # 1 through 6.
  kld_gap_datasets <- setdiff(unique(td$dataset_id), unique(kld$dataset_id))

  kld_gap_rows <- kl_recalc |>
    filter(dataset_id %in% kld_gap_datasets) |>
    semi_join(kl_source_eligibility |> filter(use_recalc), by = c("dataset_id", "method")) |>
    select(dataset_id, subject_id, age, language, country, method, kl, kl_subset, hc)

  kld <- bind_rows(kld, kld_gap_rows)

  # td's own kl/kl_subset should also reflect the recalculated classification
  # when eligible, so Plots -- Items (which reads straight from trial_data)
  # stays consistent with Plots -- Knower levels (which reads kl_data) for the
  # same trials. ManyNumbers is excluded here since it already got its
  # authoritative kl merged in from its own summary files -- recomputing it
  # from trial responses would override that on-purpose choice.
  recalc_cols <- kl_recalc |>
    select(dataset_id, subject_id, age, method, kl_recalc = kl, kl_subset_recalc = kl_subset)

  td_all <- td_all |>
    left_join(kl_source_eligibility, by = c("dataset_id", "method")) |>
    mutate(use_recalc = coalesce(use_recalc, FALSE) & !(dataset_id %in% new_datasets)) |>
    left_join(recalc_cols, by = c("dataset_id", "subject_id", "age", "method")) |>
    mutate(
      kl = if_else(use_recalc & !is.na(kl_recalc), kl_recalc, kl),
      kl_subset = if_else(use_recalc & !is.na(kl_recalc), kl_subset_recalc, kl_subset)
    ) |>
    select(-use_recalc, -kl_recalc, -kl_subset_recalc)

  # kl_final swaps in the recalculated kl/kl_subset only for eligible
  # study/methods, falling back to kld's values everywhere else
  # NOTE: this only affects Piantadosi & Gibson's data, because they only ask
  # each kid for 1 trial per number.
  kl_final <- bind_rows(
    kld |>
      left_join(kl_source_eligibility, by = c("dataset_id", "method")) |>
      mutate(use_recalc = coalesce(use_recalc, FALSE)) |>
      left_join(recalc_cols, by = c("dataset_id", "subject_id", "age", "method")) |>
      mutate(
        kl = if_else(use_recalc & !is.na(kl_recalc), kl_recalc, kl),
        kl_subset = if_else(use_recalc & !is.na(kl_recalc), kl_subset_recalc, kl_subset)
      ) |>
      select(-use_recalc, -kl_recalc, -kl_subset_recalc),
    # MN gets KL from own summary files
    mn$kld
  )

  kl_data <- kl_final |>
    filter(!is.na(kl) | !is.na(hc)) |> # remove rows with both kl and hc NA
    left_join(languages_countries, by = c("language", "country")) |>
    mutate(language = lang) |> select(-lang) |>
    arrange(language, kl, age)

  trial_data <- td_all |>
    mutate(response = if_else(response > 10, 10, response)) |> # cap responses at 10
    left_join(languages_countries, by = c("language", "country")) |>
    mutate(language = lang) |> select(-lang)

  # ---- ManyNumbers AMS + VM
  # split the (language, country) lookup in two so a subject with no country
  # still resolves a recoded language/language_countries -- language_countries
  # is aggregated per language across all its countries, so it doesn't need
  # country to be known. Only language_country/country_languages genuinely
  # require it and stay NA without one.
  mn_subject_kl <- mn$kld |> distinct(subject_id, kl, kl_subset)
  lang_lookup <- languages_countries |> distinct(language, lang, language_countries)
  country_lookup <- languages_countries |> distinct(language, country, language_country, country_languages)

  attach_mn_lookups <- function(df) {
    df |>
      left_join(mn$subject_country, by = "subject_id") |>
      left_join(mn_subject_kl, by = "subject_id") |>
      left_join(lang_lookup, by = "language") |>
      left_join(country_lookup, by = c("language", "country")) |>
      mutate(language = lang) |>
      select(-lang)
  }

  ams_data <- mn$ams |> attach_mn_lookups()
  vm_data <- mn$vm |> attach_mn_lookups()

  # one row per participant (and testing age) with their Weber fraction, and
  # the same demographics/knower level as their Dot Comparison trials
  weber_data <- fit_weber(mn$ams) |>
    left_join(ams_data |>
                distinct(subject_id, age, .keep_all = TRUE) |>
                select(-dataset_id, -any_of(c("numRatio", "accuracy", "rt", ams_stimulus_columns))),
              by = c("subject_id", "age"))
  ams_data <- ams_data |> select(-all_of(ams_stimulus_columns))

  # ---- dataset browser summary
  dataset_browser_data <- build_dataset_browser(kl_data, td_all, ams_data, vm_data, study_metadata_path)

  props <- if (numberbank) dataset$get()$properties else list(name = "ManyNumbers site exports", version = list(tag = NA), url = NA)

  list(
    tables = list(
      hc = hc,
      kl_data = kl_data,
      trial_data = trial_data,
      dataset_browser_data = dataset_browser_data,
      ams_data = ams_data,
      vm_data = vm_data,
      weber_data = weber_data
    ),
    # which raw dataset version these tables came from (none for
    # process_manynumbers)
    source = list(name = props$name, version = props$version$tag, url = props$url),
    # checks that aren't shown on the site
    qc = list(kl_recalc = kl_recalc, mn_kl_qc = mn_kl_qc, kld_gap_rows = kld_gap_rows)
  )
}

# ManyNumbers only: the same tables, from the site exports in mn_dir alone,
# processed on this computer without downloading or reading any Numberbank
# data. These are what go to the private manynumbers-processed-private
# dataset on Redivis (scripts/upload_processed.R --private); the website adds
# them to a public Numberbank version. hc (the raw Numberbank highest count
# table) is left out: ManyNumbers highest counts are in kl_data's hc column.
process_manynumbers <- function(mn_dir, study_metadata_path = "study_metadata_template.csv") {
  if (!length(mn_dir)) stop("process_manynumbers needs mn_dir: the ManyNumbers site folders")
  processed <- process_numberbank(mn_dir = mn_dir, study_metadata_path = study_metadata_path,
                                  numberbank = FALSE)
  processed$tables$hc <- NULL
  processed
}
