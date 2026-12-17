# Synthetic ManyNumbers test subjects, shared by simulate_test_subjects.R
# (Give-N, Highest Count, demographics) and simulate_ams_vm_subjects.R (Dot
# Comparison, Visual Memory), so a subject's site, id, age and language agree
# across all their files.
#
# Output follows the layout of real site exports (e.g. MN_data/LADLAB/VT20/):
# one folder per participant, MN_data/<site>/<pid>/ (next to the real sites), holding
#   <site>_<pid>_<qualtrics_id>_demographicsinfoV01.csv
#   <site>_<pid>_<qualtrics_id>_longformgiventaskV01.csv
#   <site>_<pid>_<qualtrics_id>_summary_giventaskV01.csv
#   <site>_<pid>_<qualtrics_id>_highestcounttaskV01.csv
#   <site>_<pid>_<task_version>_<timestamp>_amstaskorganizedfileV01.csv
#   <site>_<pid>_<task_version>_<timestamp>_vmtaskorganizedfileV01.csv
# Sites are named TESTSITE* so the data are obviously synthetic.
#
# ability: highest number the child reliably gives in Give-N (0 = pre-knower,
# >= 10 = CP-knower). gn_complete = FALSE would leave the last Give-N block
# unfinished (KnowerLevel "not_calculated"), but every subject finishes, as
# ManyNumbers only includes children with all their Give-N trials.
# weber_fraction, capacity and
# highestcount scale loosely with age and ability, so performance tells a
# consistent developmental story across tasks. tasks lists which files the
# subject has.

sim_root <- "MN_data"
task_version <- "v2025.0301B"

all_tasks <- c("demographics", "givetask", "highestcount", "ams", "vm")

test_subjects <- list(
  list(site = "TESTSITE1", pid = "MNtest01", qualtrics_id = "R_TESTsim0001",
       dob = as.Date("2023-06-01"), test_date = as.Date("2026-09-13"),
       gender = "Male", language = "English", userlanguage = "EN", country = "United States",
       ability = 0, gn_complete = TRUE, highestcount = 10,
       weber_fraction = 0.35, capacity = 2.2, seed = 101, tasks = all_tasks), # pre-knower, ~3.3yo
  list(site = "TESTSITE1", pid = "MNtest02", qualtrics_id = "R_TESTsim0002",
       dob = as.Date("2022-03-15"), test_date = as.Date("2026-09-13"),
       gender = "Female", language = "English", userlanguage = "EN", country = "United States",
       ability = 2, gn_complete = TRUE, highestcount = 20,
       weber_fraction = 0.28, capacity = 3.2, seed = 102, tasks = all_tasks), # 2-knower, ~4.5yo
  list(site = "TESTSITE2", pid = "MNtest03", qualtrics_id = "R_TESTsim0003",
       dob = as.Date("2021-11-01"), test_date = as.Date("2026-09-13"),
       gender = "Female", language = "Japanese", userlanguage = "JA", country = "Japan",
       ability = 4, gn_complete = TRUE, highestcount = 31,
       weber_fraction = 0.24, capacity = 4.0, seed = 103, tasks = all_tasks), # 4-knower, ~4.9yo
  list(site = "TESTSITE2", pid = "MNtest04", qualtrics_id = "R_TESTsim0004",
       dob = as.Date("2020-02-20"), test_date = as.Date("2026-09-13"),
       gender = "Male", language = "English", userlanguage = "EN", country = "Singapore",
       ability = 10, gn_complete = TRUE, highestcount = 100,
       weber_fraction = 0.15, capacity = 5.5, seed = 104, tasks = all_tasks), # CP-knower, ~6.6yo
  list(site = "TESTSITE1", pid = "MNtest05", qualtrics_id = "R_TESTsim0005",
       dob = as.Date("2022-08-09"), test_date = as.Date("2026-09-13"),
       gender = "Female", language = "English", userlanguage = "EN", country = "United States",
       ability = 3, gn_complete = TRUE, highestcount = 15,
       weber_fraction = 0.30, capacity = 3.5, seed = 105, tasks = all_tasks), # 3-knower, ~4.1yo
  list(site = "TESTSITE3", pid = "MNtest06", qualtrics_id = "R_TESTsim0006",
       dob = as.Date("2021-03-12"), test_date = as.Date("2025-10-09"),
       gender = "Male", language = "English", userlanguage = "EN", country = "United States",
       ability = NA, gn_complete = NA, highestcount = NA,
       weber_fraction = 0.22, capacity = 4.0, seed = 106, tasks = c("ams", "vm")) # Dot Comparison/Visual Memory only, no demographics
)

subject_dir <- function(s) {
  dir <- file.path(sim_root, s$site, s$pid)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  dir
}

# file name for one of a subject's Qualtrics-based files (demographics,
# Give-N, Highest Count)
qualtrics_file <- function(s, suffix) {
  file.path(subject_dir(s), paste0(s$site, "_", s$pid, "_", s$qualtrics_id, "_", suffix, ".csv"))
}

# timestamp of a subject's PsychoPy session, as in real file names and the
# AMS/VM "date" column, e.g. 2026-09-13_10h47.22.085
psychopy_timestamp <- function(s) {
  set.seed(s$seed)
  sprintf("%s_%02dh%02d.%02d.%03d", format(s$test_date, "%Y-%m-%d"),
          sample(9:16, 1), sample(0:59, 1), sample(0:59, 1), sample(0:999, 1))
}

psychopy_file <- function(s, suffix) {
  file.path(subject_dir(s), paste0(s$site, "_", s$pid, "_", task_version, "_",
                                   psychopy_timestamp(s), "_", suffix, ".csv"))
}

# age as the real files give it: whole years plus remaining months (PsychoPy),
# and decimal years / months (Qualtrics demographics)
subject_age <- function(s) {
  days <- as.numeric(s$test_date - s$dob)
  years <- floor(days / 365.25)
  total_months <- floor(days / 30.4375)
  list(age_years = years, age_months = total_months - years * 12,
       Dem_Age = days / 365, Dem_Agem = days / 365 * 12)
}
