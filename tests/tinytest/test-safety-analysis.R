safety_roundtrip <- function(analysis) {
  # Neither source records nor population subject identifiers belong in the
  # artifact, including subjects with no records.
  raw <- rawToChar(serialize(analysis, NULL, ascii = TRUE))
  expect_false(grepl("raw-safety-", raw, fixed = TRUE))
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(analysis, path)
  saved <- readRDS(path)
  expect_identical(saved, analysis)
  saved
}

safety_ard_parity <- function(actual, expected) {
  qc <- compare_ard(actual, expected, tolerance = 1e-10)
  expect_identical(unname(vapply(qc, nrow, integer(1))), c(0L, 0L, 0L))
}

safety_table_parity <- function(actual, expected) {
  expect_identical(actual$table_body, expected$table_body)
  expect_identical(actual$meta, expected$meta)
  safety_ard_parity(actual$ard, expected$ard)
}

safety_shuffle <- function(analysis) {
  # Deterministic permutation across contexts, arms, and statistics.
  i <- seq_len(nrow(analysis$ard))
  analysis$ard <- analysis$ard[c(rev(i[i %% 2L == 0L]), i[i %% 2L == 1L]), ]
  analysis
}

safety_values <- function(ard, arm, contexts, stat) {
  rows <- subset(ard, group_level == arm & stat_name == stat)
  i <- match(contexts, rows$context)
  expect_false(anyNA(i))
  rows$stat_value[i]
}

safety_missing_key <- function(analysis, arm, cell, stat) {
  key <- with(analysis$ard, which(
    group_var == "arm" & group_level == arm & context == cell &
      stat_name == stat
  ))
  expect_identical(length(key), 1L)
  analysis$ard <- analysis$ard[-key, ]
  expect_error(tbl_from_analysis(analysis), pattern = "[Mm]issing.*(statistic|result|key)")
}

ids <- paste0("raw-safety-subject-", 1:5)
safety_pop <- data.frame(
  id = ids[c(1, 1, 2:5)],
  arm = factor(c(rep("Active", 4L), "Control", "Control"),
    levels = c("Control", "Active", "Empty")
  )
)
arm_n <- c(Control = 2L, Active = 3L, Empty = 0L)

# Input is already restricted to treatment-emergent records. Four Rash
# records represent only two subjects; subject 1's maximum Rash grade is 3.
events <- data.frame(
  id = ids[c(1, 1, 1, 2, 2)],
  soc = "Skin",
  pt = factor(c(rep("Rash", 4L), "Itch"), levels = c("Itch", "Rash")),
  grade = c(1L, 3L, 3L, NA_integer_, 1L),
  note = paste0("raw-safety-event-", 1:5)
)
ae_args <- list(data = events, by = "arm", subject = "id", soc = "soc",
  pt = "pt", population = safety_pop, sort = "frequency", grade = "grade"
)
ae_legacy <- do.call(tbl_ae, ae_args)
ae_positional <- analyze_ae(
  events, safety_pop, "arm", "id", "soc", "pt", "frequency", "grade"
)
safety_ard_parity(ae_positional$ard, ae_legacy$ard)
ae_saved <- safety_roundtrip(do.call(analyze_ae, ae_args))
safety_ard_parity(ae_saved$ard, ae_legacy$ard)
safety_table_parity(tbl_from_analysis(ae_saved), ae_legacy)
ae_shuffled <- safety_shuffle(ae_saved)
ae_view <- tbl_from_analysis(ae_shuffled)
safety_table_parity(ae_view, ae_legacy)
expect_identical(unname(ae_view$meta$Ns), unname(arm_n))

rash <- "ae:pt:4:Skin4:Rash"
rash_grades <- paste0(rash, ":grade:", c("1:1", "1:3", "-"))
ae_cells <- c("ae:any", "ae:soc:4:Skin", rash, rash_grades)
expect_equal(safety_values(ae_saved$ard, "Active", ae_cells, "n"),
  c(2, 2, 2, 0, 1, 1)
)
expect_equal(safety_values(ae_saved$ard, "Active", ae_cells, "N"), rep(3, 6))
expect_equal(safety_values(ae_saved$ard, "Control", ae_cells, "n"), rep(0, 6))
expect_equal(safety_values(ae_saved$ard, "Control", ae_cells, "N"), rep(2, 6))
expect_equal(safety_values(ae_saved$ard, "Control", ae_cells, "p"), rep(0, 6))
expect_identical(safety_values(ae_saved$ard, "Empty", "ae:any", "p"), NA_real_)
expect_identical(ae_view$table_body$stat_1[[1L]], "0 (0.0%)")
expect_identical(ae_view$table_body$stat_3[[1L]], "0")
safety_missing_key(ae_shuffled, "Control", rash_grades[[2L]], "n")
expect_error(tbl_from_analysis(ae_saved, include = "Rash"),
  pattern = "Safety analyses accept only")

wrong_group <- ae_saved
wrong_group$ard$group_var[[1L]] <- "other_arm"
expect_error(tbl_from_analysis(wrong_group), pattern = "missing required statistic")

wrong_total <- ae_saved
i <- which(wrong_total$ard$stat_name == "N")[1L]
wrong_total$ard$stat_value[[i]] <- wrong_total$ard$stat_value[[i]] + 1
expect_error(tbl_from_analysis(wrong_total), pattern = "denominators do not match")

# Descriptive Wald risk differences need only the aggregate safety counts.
ae_diff <- add_difference(ae_view, reference = "Control")
safety_table_parity(ae_diff, add_difference(ae_legacy, reference = "Control"))
risk <- 1 / 3 # one Grade 3 Rash subject in Active, zero of two in Control
half <- stats::qnorm(0.975) * sqrt(risk * (1 - risk) / 3)
actual <- vapply(c("estimate", "conf.low", "conf.high"), function(stat) {
  safety_values(ae_diff$ard, "Active vs Control",
    paste0("difference:", rash_grades[[2L]]), stat
  )
}, numeric(1))
expect_true(all(abs(actual - 100 * c(risk, risk - half, risk + half)) <= 1e-10))

# Newcombe AE contrasts also use only saved aggregate subject counts.
ae_newcombe <- add_difference(ae_view, reference = "Control",
  method = "newcombe")
z <- qnorm(0.975)
wilson_ref <- function(n, N) {
  p <- n / N
  center <- (p + z^2 / (2 * N)) / (1 + z^2 / N)
  half <- z * sqrt(p * (1 - p) / N + z^2 / (4 * N^2)) /
    (1 + z^2 / N)
  c(p = p, low = max(0, center - half), high = min(1, center + half))
}
active_ci <- wilson_ref(1, 3)
control_ci <- wilson_ref(0, 2)
delta <- active_ci[["p"]] - control_ci[["p"]]
hybrid <- 100 * c(
  delta,
  delta - sqrt((active_ci[["p"]] - active_ci[["low"]])^2 +
    (control_ci[["high"]] - control_ci[["p"]])^2),
  delta + sqrt((active_ci[["high"]] - active_ci[["p"]])^2 +
    (control_ci[["p"]] - control_ci[["low"]])^2)
)
actual_newcombe <- vapply(c("estimate", "conf.low", "conf.high"), function(stat) {
  safety_values(ae_newcombe$ard, "Active vs Control",
    paste0("difference:", rash_grades[[2L]]), stat
  )
}, numeric(1))
expect_true(all(abs(actual_newcombe - hybrid) <= 1e-10))
expect_true(any(grepl("Newcombe hybrid score", ae_newcombe$meta$footnotes,
  fixed = TRUE)))
expect_false(grepl("raw-safety-", rawToChar(serialize(ae_newcombe, NULL,
  ascii = TRUE)), fixed = TRUE))
empty_ae <- subset(ae_newcombe$ard, group_level == "Empty vs Control" &
  context == "difference:ae:any" &
  stat_name %in% c("estimate", "conf.low", "conf.high"))
expect_true(nrow(empty_ae) == 3L && all(is.na(empty_ae$stat_value)))

# Use supplied categorical ranges and explicitly select the highest observed
# post-baseline category. Missing baseline and post-baseline are separate axes.
labs <- data.frame(
  id = ids[c(1, 1, 2:4)],
  param = "ALT",
  base = c("Normal", "Normal", "", "Normal", "Low"),
  post = c("Low", "High", "Low", NA_character_, "Normal"),
  note = paste0("raw-safety-lab-", 1:5)
)
categories <- c("Low", "Normal", "High")
lab_args <- list(data = labs, population = safety_pop, by = "arm",
  subject = "id", parameter = "param", baseline = "base",
  post_baseline = "post", categories = categories, post_rule = "max"
)
lab_legacy <- do.call(tbl_lab_shift, lab_args)
lab_saved <- safety_roundtrip(do.call(analyze_lab_shift, lab_args))
safety_ard_parity(lab_saved$ard, lab_legacy$ard)
safety_table_parity(tbl_from_analysis(lab_saved), lab_legacy)
lab_shuffled <- safety_shuffle(lab_saved)
lab_view <- tbl_from_analysis(lab_shuffled)
safety_table_parity(lab_view, lab_legacy)
expect_identical(unname(lab_view$meta$Ns), unname(arm_n))

# One known transition per population subject, including Control's subject
# with no ALT records. Check every transition, including structural zeros.
states <- c(categories, "Missing")
parts <- c("3:Low", "6:Normal", "4:High", "-")
lab_cells <- paste0("shift:3:ALT", rep(parts, each = 4L), rep(parts, 4L))
base <- factor(c("Normal", "Missing", "Normal", "Low", "Missing"), states)
post <- factor(c("High", "Low", "Missing", "Normal", "Missing"), states)
subject_arm <- c(rep("Active", 3L), "Control", "Control")
for (arm in names(arm_n)) {
  keep <- subject_arm == arm
  count <- as.vector(t(table(base[keep], post[keep])))
  N <- arm_n[[arm]]
  expect_equal(safety_values(lab_saved$ard, arm, lab_cells, "n"), count)
  expect_equal(safety_values(lab_saved$ard, arm, lab_cells, "N"), rep(N, 16))
  percent <- safety_values(lab_saved$ard, arm, lab_cells, "p")
  if (N == 0L) {
    expect_identical(percent, rep(NA_real_, 16))
  } else {
    expect_true(all(abs(percent - 100 * count / N) <= 1e-10))
  }
}
safety_missing_key(lab_shuffled, "Active", "shift:3:ALT6:Normal-", "p")

lab_args$data <- labs[FALSE, ]
empty_lab <- tbl_from_analysis(do.call(analyze_lab_shift, lab_args))
expect_identical(empty_lab$table_body$label, "No parameters to summarize")
expect_identical(unname(empty_lab$meta$Ns), unname(arm_n))
