#!/usr/bin/env Rscript
# Simulate synthetic ManyNumbers Dot Comparison (AMS) and Visual Memory (VM)
# files for the test subjects in test_subjects.R, with the same columns,
# column order, trial structure and value formats as real site exports (see
# MN_data/LADLAB/VT20/), to validate data/process_numberbank.R.
#
# The trial design follows the real task; the responses come from simple
# psychophysical models rather than placeholder noise:
#   - AMS: the DeWind et al. (2015) model: the child chooses the right-hand
#     array with probability pnorm(log2(N_right / N_left) / (sqrt(2) * w)).
#     Smaller `weber_fraction` (w) = sharper numerical precision (improves
#     with age); fitting the model to the trials, as process_numberbank.R
#     does, recovers it up to noise from 48 trials.
#   - VM: a capacity-limited visual working-memory model. Each participant
#     has an item capacity K; a trial with `objects` objects and `clicks`
#     targets is correct with probability min(0.97, min(1, K / objects)^clicks).
# Stimulus measurements (dot sizes, surfaces, picture file names) are
# internally consistent stand-ins, NOT a re-implementation of the real
# PsychoPy stimulus generator.
#
# Not simulated: the amstask_weberfraction_output and amsvmtasksfile files
# that real exports also include (the pipeline doesn't read them).
#
# Run from the repo root:
#   Rscript MN_data/simulate_test_subjects/simulate_ams_vm_subjects.R
# (writes into MN_data/<site>/<pid>/; see test_subjects.R)

source("MN_data/simulate_test_subjects/test_subjects.R")

exp_name <- paste0("manynumbers_ams_visualmemory_", task_version)

# columns every AMS/VM row starts with: who, their age, and the session
session_columns <- function(s, prefix, n) {
  age <- subject_age(s)
  cols <- data.frame(
    participant = rep(paste(s$site, s$pid, sep = "_"), n),
    pid = s$pid,
    siteid = s$site,
    DayOfBirth = as.integer(format(s$dob, "%d")),
    MonthOfBirth = as.integer(format(s$dob, "%m")),
    YearOfBirth = as.integer(format(s$dob, "%Y")),
    age_years = age$age_years,
    age_months = age$age_months, # months beyond age_years, as in real exports
    AgeGroup = age$age_years,
    Language = s$language,
    RemoveDOB = "yes",
    date = psychopy_timestamp(s),
    expName = exp_name,
    psychopyVersion = "2023.2.3",
    stringsAsFactors = FALSE
  )
  names(cols)[2:3] <- paste0(prefix, c("_pid", "_siteid"))
  cols
}

# ---- Dot Comparison (AMS) ---------------------------------------------------
# 2 sample + 6 practice trials (easy ratios, no recorded dot counts), then
# three blocks of 16 experimental trials: 48 in all, 12 at each ratio
ams_ratios <- c(1.17, 1.25, 1.5, 2) # larger / smaller

simulate_ams_trials <- function(s) {
  set.seed(s$seed)

  # sample + practice
  warmup <- data.frame(
    block = rep(c("sample", "practice"), c(2, 6)),
    numRatio = sample(c(3.5, 4), 8, replace = TRUE),
    stringsAsFactors = FALSE
  )
  warmup$visual_stimuli <- c(paste0("sample", sample(1:10, 2), "_rect.png"),
                             paste0("Practice", sample(1:10, 6), "_rect.png"))
  warmup$block_displayed <- NA

  # experimental trials, each block with every ratio 4 times in shuffled order
  exp <- do.call(rbind, lapply(1:3, function(b) {
    data.frame(block = paste0("block", b), numRatio = sample(rep(ams_ratios, 4)),
               block_displayed = paste0("b", b), stringsAsFactors = FALSE)
  }))
  n <- nrow(exp)

  larger <- sample(20:40, n, replace = TRUE)
  smaller <- pmax(10, round(larger / exp$numRatio))
  exp$choice_right1 <- rbinom(n, 1, 0.5) # 1 = larger array on the right
  exp$Num_1 <- ifelse(exp$choice_right1 == 1, smaller, larger) # left array
  exp$Num_2 <- ifelse(exp$choice_right1 == 1, larger, smaller) # right array
  exp$visual_stimuli <- sprintf("%s_%02d_rect.png", exp$block_displayed, seq_len(n))

  # visual controls: one of average dot size, total surface or total
  # perimeter is equated between the arrays (threefeat), and convex hull is
  # equated on some trials independently of that (fourfeat), coded as in
  # the real files
  equated <- sample(c("avg_ind_Dot_size", "cum_Surf", "cum_perim"), n, replace = TRUE)
  hull_equated <- rbinom(n, 1, 0.4) == 1
  code <- function(x) ifelse(x, "equated", "0")
  exp$convex_hull <- code(hull_equated)
  exp$avg_ind_Dot_size <- code(equated == "avg_ind_Dot_size")
  exp$cum_Surf <- code(equated == "cum_Surf")
  exp$cum_perim <- code(equated == "cum_perim")
  exp$threefeat <- paste(exp$avg_ind_Dot_size, exp$cum_Surf, exp$cum_perim, sep = "_")
  exp$threefeat_num <- c(avg_ind_Dot_size = 3, cum_Surf = 2, cum_perim = 1)[equated]
  exp$fourfeat <- ifelse(hull_equated, paste0(exp$threefeat_num, "_equated"),
                         sprintf("%.1f", exp$threefeat_num * 10))

  # dot sizes consistent with which feature is equated
  diam1 <- runif(n, 20, 40)
  diam2 <- ifelse(equated == "avg_ind_Dot_size", diam1,
           ifelse(equated == "cum_Surf", diam1 * sqrt(exp$Num_1 / exp$Num_2),
                  diam1 * exp$Num_1 / exp$Num_2))
  exp$AvDiameter_1 <- round(diam1, 2)
  exp$AvDiameter_2 <- round(diam2, 2)
  exp$TotSurf_1 <- round(exp$Num_1 * pi * (diam1 / 2)^2, 1)
  exp$TotSurf_2 <- round(exp$Num_2 * pi * (diam2 / 2)^2, 1)
  exp$TotContour_1 <- round(exp$Num_1 * pi * diam1, 1)
  exp$TotContour_2 <- round(exp$Num_2 * pi * diam2, 1)
  exp$ConvHull_1 <- round(exp$TotSurf_1 * runif(n, 3, 6), 1)
  exp$ConvHull_2 <- ifelse(hull_equated, exp$ConvHull_1, round(exp$TotSurf_2 * runif(n, 3, 6), 1))
  exp$ADBD_1 <- round(exp$ConvHull_1 / exp$Num_1, 2)
  exp$ADBD_2 <- round(exp$ConvHull_2 / exp$Num_2, 2)
  exp$ADfC_1 <- round(sqrt(exp$ConvHull_1 / pi), 2)
  exp$ADfC_2 <- round(sqrt(exp$ConvHull_2 / pi), 2)
  exp$TS_CH_1 <- round(exp$TotSurf_1 / exp$ConvHull_1, 3)
  exp$TS_CH_2 <- round(exp$TotSurf_2 / exp$ConvHull_2, 3)
  exp$isa_1 <- round(exp$TotSurf_1 / exp$Num_1, 2)
  exp$isa_2 <- round(exp$TotSurf_2 / exp$Num_2, 2)

  trials <- dplyr::bind_rows(warmup, exp)
  n_all <- nrow(trials)
  trials$test_trials <- seq_len(n_all)

  # responses: warm-up trials are easy; on experimental ones the child chooses
  # the right-hand array with probability pnorm(log2(N_right / N_left) /
  # (sqrt(2) * w)) -- the DeWind et al. (2015) model the sites' Weber fraction
  # files are fitted with, so fitting it recovers weber_fraction
  right_larger <- ifelse(is.na(trials$choice_right1), rbinom(n_all, 1, 0.5), trials$choice_right1)
  p_right <- ifelse(is.na(trials$Num_1), ifelse(right_larger == 1, 0.9, 0.1),
                    pnorm(log2(trials$Num_2 / trials$Num_1) / (sqrt(2) * s$weber_fraction)))
  chose_right <- rbinom(n_all, 1, p_right)
  trials$corAns <- ifelse(right_larger == 1, "l", "s") # s = left key, l = right key
  trials$choice <- ifelse(chose_right == 1, "l", "s")
  trials$accuracy <- as.numeric(trials$choice == trials$corAns)
  trials$rt <- round(exp(rnorm(n_all, log(3.7), 0.5)), 6)
  trials$totaltime_exp <- round(cumsum(trials$rt + runif(n_all, 0.4, 0.9)), 3)

  cbind(
    session_columns(s, "ams", n_all),
    trials[c("visual_stimuli")],
    age_group = "all",
    trials[c("block", "block_displayed", "test_trials", "numRatio", "convex_hull", "avg_ind_Dot_size",
             "cum_Surf", "cum_perim", "Num_1", "Num_2", "ConvHull_1", "ConvHull_2", "TotSurf_1", "TotSurf_2",
             "ADBD_1", "ADBD_2", "AvDiameter_1", "AvDiameter_2", "TotContour_1", "TotContour_2", "ADfC_1",
             "ADfC_2", "TS_CH_1", "TS_CH_2", "isa_1", "isa_2", "threefeat", "threefeat_num", "fourfeat",
             "choice_right1", "totaltime_exp", "corAns", "choice", "accuracy", "rt")],
    filename = s$pid,
    version = "local"
  )
}

# ---- Visual Memory (VM) -----------------------------------------------------
# the real task's schedule: a sample trial, then items at 1 target among 2-5
# objects; a second sample, then items at 2, 3 and 4 targets among up to 10
# objects. 20 screen positions per trial (test_p#/corr_p#/P#T_rectangle)
vm_schedule <- data.frame(
  item = c("sample1", sprintf("item%02d", 1:9), "sample2", sprintf("item_%02d", 10:34)),
  clicks = c(1, rep(1, 9), 2, rep(2, 9), rep(3, 10), rep(4, 6)),
  objects = c(NA, 2, 2, 2, 3, 3, 3, 4, 4, 5,
              NA, 4, 4, 4, 4, 5, 5, 6, 6, 6,
              5, 5, 5, 6, 6, 6, 6, 6, 8, 8,
              6, 6, 8, 8, 10, 10),
  stringsAsFactors = FALSE
)

picture <- function(k) sprintf("colored PNG/PICTURE_%d.png", sample(1:800, k))

simulate_vm_trials <- function(s) {
  set.seed(s$seed + 1000) # so AMS and VM draws for a subject don't share a seed
  n_positions <- 20
  monitor <- "[1024, 768]"
  window <- "[3024 1964]"

  rows <- lapply(seq_len(nrow(vm_schedule)), function(t) {
    item <- vm_schedule$item[t]
    clicks <- vm_schedule$clicks[t]
    objects <- vm_schedule$objects[t]
    is_sample <- grepl("^sample", item)
    n_shown <- if (is_sample) clicks + 1 else objects

    occupied <- sort(sample(seq_len(n_positions), n_shown))
    targets <- sort(sample(occupied, clicks))
    test_p <- rep("blank.png", n_positions)
    test_p[occupied] <- picture(n_shown)
    probe_p <- rep("None", 7)
    probe_p[seq_len(min(clicks, 7))] <- test_p[targets][seq_len(min(clicks, 7))]

    p_correct <- if (is_sample) 0.95 else min(0.97, min(1, s$capacity / objects)^clicks)
    accuracy <- rbinom(1, 1, p_correct)
    # clicked positions: all targets when correct, otherwise some wrong ones
    clicked <- if (accuracy == 1) targets else sort(sample(occupied, clicks))
    corr <- as.integer(seq_len(n_positions) %in% intersect(clicked, targets))
    click_times <- rep(NA_real_, n_positions)
    click_times[clicked] <- round(cumsum(exp(rnorm(clicks, log(2), 0.4))), 3)

    c(
      list(
        item = item,
        clicks = clicks,
        objects = objects,
        target_pos = if (is_sample) NA else if (clicks == 1) paste0("test_p", targets) else paste(targets, collapse = ","),
        probe_obj = if (is_sample) NA else paste0("p", targets, collapse = "_")
      ),
      setNames(as.list(probe_p), paste0("probe_p", 1:7)),
      setNames(as.list(test_p), paste0("test_p", 1:20)),
      setNames(as.list(corr), paste0("corr_p", 1:20)),
      setNames(as.list(click_times), paste0("P", 1:20, "T_rectangle")),
      list(presented = 1, rt = max(click_times, na.rm = TRUE) + round(runif(1, 1, 3), 3), accuracy = accuracy)
    )
  })

  trials <- do.call(rbind, lapply(rows, \(r) as.data.frame(r, stringsAsFactors = FALSE)))
  trials$start <- round(600 + cumsum(c(0, head(trials$rt, -1) + runif(nrow(trials) - 1, 8, 14))), 4)
  trials$end <- round(trials$start + trials$rt, 4)
  trials$totaltime_exp <- trials$end

  cbind(
    session_columns(s, "vm", nrow(trials)),
    trials[c("item", "clicks", "objects", "target_pos", "probe_obj", paste0("probe_p", 1:7),
             paste0("test_p", 1:20), paste0("corr_p", 1:20), paste0("P", 1:20, "T_rectangle"),
             "presented", "start", "end", "rt", "accuracy")],
    version = "local",
    monitor_size = monitor,
    window_size = window,
    totaltime_exp = trials$totaltime_exp,
    filename = s$pid
  )
}

# ---- write files ------------------------------------------------------------
for (s in test_subjects) {
  written <- character()
  if ("ams" %in% s$tasks) {
    ams <- simulate_ams_trials(s)
    write.csv(ams, psychopy_file(s, "amstaskorganizedfileV01"), row.names = FALSE, na = "")
    written <- c(written, sprintf("Dot Comparison (accuracy %.2f)", mean(ams$accuracy[grepl("^block", ams$block)])))
  }
  if ("vm" %in% s$tasks) {
    vm <- simulate_vm_trials(s)
    write.csv(vm, psychopy_file(s, "vmtaskorganizedfileV01"), row.names = FALSE, na = "")
    written <- c(written, sprintf("Visual Memory (accuracy %.2f)", mean(vm$accuracy[!grepl("^sample", vm$item)])))
  }
  if (length(written)) cat(sprintf("%s_%s: %s\n", s$site, s$pid, paste(written, collapse = ", ")))
}
