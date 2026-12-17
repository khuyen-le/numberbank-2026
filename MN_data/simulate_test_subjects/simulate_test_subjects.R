#!/usr/bin/env Rscript
# Simulate synthetic ManyNumbers Give-N, Highest Count and demographics files
# for the test subjects in test_subjects.R, in the same format as real site
# exports (see MN_data/LADLAB/VT20/), to validate data/process_numberbank.R.
# Give-N classification uses the real cumulative/specificity/knower-level
# criteria (data/helpers/) -- the same code that produces summary files for
# real submissions -- so the summary files are authentic, not hand-typed.
#
# Run from the repo root:
#   Rscript MN_data/simulate_test_subjects/simulate_test_subjects.R
# (writes into MN_data/<site>/<pid>/; see test_subjects.R)

library(dplyr)

source("MN_data/simulate_test_subjects/test_subjects.R")
source("data/helpers/mn_gn_cummulative.R")
source("data/helpers/mn_gn_specificity.R")
source("data/helpers/mn_gn_knowerlevel.R")

query_nums <- c(1, 2, 3, 4, 5, 6, 8, 10)
n_blocks <- 3
thr <- .66
thr_specificity <- 1

# testing date as the Qualtrics forms record it, e.g. 09/13/26
qualtrics_date <- function(d) format(d, "%m/%d/%y")

# ---- Give-N -----------------------------------------------------------------
# one participant's trial-level Give-N responses given their ability. wrong
# answers are always overcounts (a number above the child's mastered range)
# rather than a uniform random guess -- guessing with an already-mastered
# number would (correctly) trip the classifier's specificity check for that
# number, which isn't the point of this simulation
simulate_longform <- function(s) {
  set.seed(s$seed)
  trials <- expand.grid(query = query_nums, block = seq_len(n_blocks)) |> arrange(block, query)
  # queries are asked in a shuffled order within each block, as in the real
  # task; gn_trial numbers them in that order, and rows are listed by query
  # then block, as in the real exports
  trials <- trials |> group_by(block) |> slice_sample(prop = 1) |> ungroup()
  trials$trial_num <- seq_len(nrow(trials))
  trials$response <- vapply(trials$query, function(q) {
    if (q <= s$ability) q else sample(setdiff(query_nums[query_nums > s$ability], q), 1)
  }, numeric(1))
  trials <- trials |> arrange(query, block)

  if (!s$gn_complete) {
    trials$response[trials$block == max(trials$block)] <- NA
  }

  data.frame(
    # the real exports give participant as <pid>_<site> in this file only
    participant = paste(s$pid, s$site, sep = "_"),
    gn_pid = s$pid,
    gn_siteid = s$site,
    gn_qualtrics_id = s$qualtrics_id,
    gn_was.the.task.completed = "Yes (Please include date of testing)",
    gn_yes_date = qualtrics_date(s$test_date),
    gn_no_reason = NA,
    gn_trial = sprintf("GN%02d", trials$trial_num),
    gn_Query = trials$query,
    gn_Response_text = ifelse(is.na(trials$response), "NA (Not Administered)", as.character(trials$response)),
    gn_Response = trials$response,
    gn_accuracy = ifelse(is.na(trials$response), NA, as.numeric(trials$response == trials$query)),
    gn_complete = as.numeric(!any(is.na(trials$response))),
    gn_block = paste0("Block", trials$block),
    gn_blockcomplete = as.numeric(ave(!is.na(trials$response), trials$block, FUN = all)),
    stringsAsFactors = FALSE
  )
}

# mirrors gn_classifier() in mn_gn_classifier_082125.R, using the sourced
# cumulative/specificity/knower-level criteria above
classify_longform <- function(longform, s) {
  dummy <- longform
  names(dummy) <- gsub("gn_", "", names(dummy))

  dummy2_mean <- aggregate(accuracy ~ Query, dummy, mean, na.action = na.omit)
  dummy2_mean$Query <- as.factor(as.character(dummy2_mean$Query))
  dummy2_count <- as.data.frame(table(dummy$Query[!is.na(dummy$Response)]))
  names(dummy2_count) <- c("Query", "NumTrials")

  dummy_summary <- dummy2_mean |> left_join(dummy2_count, by = "Query")
  dummy_summary2 <- cumulative_criterion(dummy_summary, query_nums, thr)
  dummy_summary3 <- specificity_criterion(dummy, query_nums, dummy_summary2, thr_specificity)

  if (dummy$complete[1] == 1) {
    dummy_summary4 <- knower_level(dummy_summary3)
  } else {
    dummy_summary4 <- dummy_summary3
    dummy_summary4$KnowerLevel <- "not_calculated"
  }

  dummy_summary5 <- dummy_summary4
  dummy_summary5$AccPass <- as.numeric(dummy_summary5$accuracy > thr)
  dummy_summary5$SpecificityCumul <- NA
  for (xx in seq_len(nrow(dummy_summary5))) {
    if (dummy_summary5[xx, "Query"] == 1 && dummy_summary5[xx, "SpecificityPass"] == 1) {
      dummy_summary5$SpecificityCumul[xx] <- 1
    } else if (dummy_summary5[xx, "Query"] == 1 && dummy_summary5[xx, "SpecificityPass"] == 0) {
      dummy_summary5$SpecificityCumul[xx] <- 0
    } else {
      dummy_summary6 <- subset(dummy_summary5, Query <= query_nums[xx])
      dummy_summary5[xx, "SpecificityCumul"] <- as.numeric(mean(dummy_summary6$SpecificityPass) == 1)
    }
  }

  dummy_summary5$participant <- paste(s$site, s$pid, sep = "_")
  dummy_summary5$gn_pid <- s$pid
  dummy_summary5$gn_siteid <- s$site
  dummy_summary5[c("participant", "gn_pid", "gn_siteid", "Query", "NumTrials", "accuracy", "AccPass",
                   "SpecificityPass", "AccCumul", "SpecificityCumul", "KnowerLevel")]
}

# ---- Highest Count ----------------------------------------------------------
# one row per participant. hc_highestcount is set higher than the subject's
# Give-N ability -- rote counting typically outruns Give-N cardinality
# understanding in real children
simulate_highestcount <- function(s) {
  data.frame(
    participant = paste(s$site, s$pid, sep = "_"),
    hc_pid = s$pid,
    hc_siteid = s$site,
    hc_qualtrics_id = s$qualtrics_id,
    hc_was.the.task.completed = "Yes (Please include date of testing)",
    hc_yes_date = qualtrics_date(s$test_date),
    hc_no_reason = NA,
    hc_prompts = "None (started counting right away)",
    hc_highestcount = s$highestcount,
    hc_complete = 1,
    stringsAsFactors = FALSE
  )
}

# ---- demographics -----------------------------------------------------------
# one row per participant, with every column of the real demographicsinfo
# file. Only the ones the pipeline reads (and a few for realism) are filled
# in; the rest are left blank
demographics_columns <- c(
  "participant", "Dem_pid", "Dem_siteid", "Dem_qualtrics_id", "Dem_CountryName", "Dem_userlanguage",
  "Dem_Age", "Dem_Agem", "Dem_StartDate", "Dem_notes", "Dem_DOB", "Dem_DOT", "Dem_Gender", "Dem_Gendern",
  "Dem_Genders", "Dem_Early", "Dem_Early_1_TEXT", "Dem_Language", "Dem_Multilingual", "Dem_Multilingual_1_TEXT",
  "Dem_House", "Dem_Childcare", "Dem_Parent1Gender", "Dem_Parent1Gendern", "Dem_Parent1Genders",
  "Dem_Parent1EducationCat", "Dem_Parent1EducationYears", "Dem_Parent2Gender", "Dem_Parent2Gendern",
  "Dem_Parent2Genders", "Dem_Parent2EducationCat", "Dem_Parent2EducationYears", "Dem_MoreParent",
  "Dem_AttendsChildcare", "Dem_TotalMonthsChildcare", "Dem_ChildcareDetails", "Dem_DOFT", "Dem_DOFTs",
  "Dem_DOBs", "Dem_Disability", "Dem_Disability_2_TEXT", "Dem_Race", "Dem_Race_8_TEXT",
  "Dem_UnitedStates_race_aian", "Dem_UnitedStates_race_black", "Dem_UnitedStates_race_mena",
  "Dem_UnitedStates_race_white", "Dem_UnitedStates_race_asian", "Dem_UnitedStates_race_hispanic",
  "Dem_UnitedStates_race_nhpi", "Dem_UnitedStates_race_other", "Dem_Income", "Dem_DAYCARE",
  "Dem_DAYCARE_1_TEXT", "Dem_DAYCARE_2_TEXT", "Dem_DAYCARE_3_TEXT", "Dem_DAYCARE_4_TEXT",
  "Dem_DAYCARE_5_TEXT", "Dem_UnitedStates_Daycare_Months", "Dem_UnitedStates_Pre_kindergarten_Preschool_Months",
  "Dem_UnitedStates_Kindergarten_Months", "Dem_UnitedStates_Other_Months"
)

simulate_demographics <- function(s) {
  age <- subject_age(s)
  row <- setNames(as.list(rep(NA, length(demographics_columns))), demographics_columns)
  row[c("participant", "Dem_pid", "Dem_siteid", "Dem_qualtrics_id", "Dem_CountryName", "Dem_userlanguage",
        "Dem_Age", "Dem_Agem", "Dem_StartDate", "Dem_DOB", "Dem_DOT", "Dem_Gender", "Dem_Language",
        "Dem_Multilingual")] <- list(
    paste(s$site, s$pid, sep = "_"), s$pid, s$site, s$qualtrics_id, s$country, s$userlanguage,
    age$Dem_Age, age$Dem_Agem, format(s$test_date, "%Y-%m-%d"),
    format(s$dob, "%m/%d/%Y"), format(s$test_date, "%m/%d/%Y"), s$gender, s$language, "No"
  )
  as.data.frame(row, stringsAsFactors = FALSE, check.names = FALSE)
}

# ---- write files ------------------------------------------------------------
for (s in test_subjects) {
  written <- character()

  if ("demographics" %in% s$tasks) {
    path <- qualtrics_file(s, "demographicsinfoV01")
    write.csv(simulate_demographics(s), path, row.names = FALSE, na = "")
    written <- c(written, "demographics")
  }

  if ("givetask" %in% s$tasks) {
    longform <- simulate_longform(s)
    summary_df <- classify_longform(longform, s)
    write.csv(longform, qualtrics_file(s, "longformgiventaskV01"), row.names = FALSE, na = "NA")
    write.csv(summary_df, qualtrics_file(s, "summary_giventaskV01"), row.names = FALSE, na = "NA")
    written <- c(written, paste0("Give-N (", unique(summary_df$KnowerLevel), ")"))
  }

  if ("highestcount" %in% s$tasks) {
    write.csv(simulate_highestcount(s), qualtrics_file(s, "highestcounttaskV01"), row.names = FALSE, na = "NA")
    written <- c(written, paste0("highest count (", s$highestcount, ")"))
  }

  if (length(written)) cat(sprintf("%s_%s: %s\n", s$site, s$pid, paste(written, collapse = ", ")))
}
