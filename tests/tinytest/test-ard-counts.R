dat <- data.frame(
  arm = factor(c("A", "A", "A", "A", "B", "B", "B", NA),
    levels = c("A", "B", "Empty")),
  site = c("S", "S", "S", "S", "S", NA, NA, "ignored"),
  visit = c(1L, 1L, 1L, 1L, 1L, 2L, 2L, 3L),
  flag = factor(c("Y", "N", "N", NA, NA, "(Missing)", NA, "Y"), exclude = NULL),
  score = c(10, NaN, 30, 40, NA, 0, 12, 99)
)
strata <- c("site", "visit")
total <- ard_total_n(dat, "arm", strata)
miss <- ard_missing(dat, "arm", strata, c("flag", "score"))
flags <- ard_tabulate_value(dat, "arm", strata, "flag", "Y", missing = TRUE)

cell <- function(ard, arm, site, variable, context = "variable") {
  rows <- ard[ard$group1_level %in% arm & ard$strata1_level %in% site &
    ard$variable == variable & ard$context == context, , drop = FALSE]
  setNames(rows$stat_value, rows$stat_name)
}
expect_equal(subset(total, stat_name == "N")$stat_value, c(4, 1, 0, 0, 2, 0))
expect_identical(unique(total$strata2_level), c("1", "2"))
expect_equal(ard_total_n(dat)$stat_value, nrow(dat))
expect_identical(ard_total_n(dat[FALSE, ])$stat_value, 0)

# Independent base R reconciliation for every record/group/stratum cell.
for (arm in levels(dat$arm)) {
  for (site in c("S", NA_character_)) {
    in_cell <- dat$arm %in% arm & dat$site %in% site
    N <- sum(in_cell)
    expect_equal(cell(total, arm, site, "population"), c(N = N))
    for (variable in c("flag", "score")) {
      x <- dat[[variable]][in_cell]
      observed <- if (is.factor(x)) as.character(x) else x
      n_miss <- sum(is.na(observed))
      expect_equal(cell(miss, arm, site, variable),
        c(n_miss = n_miss, p_miss = if (N) 100 * n_miss / N else NA_real_,
          n_nonmiss = N - n_miss,
          p_nonmiss = if (N) 100 * (N - n_miss) / N else NA_real_,
          N_obs = N), tolerance = 1e-10)
    }
    flag <- as.character(dat$flag[in_cell])
    n <- sum(flag == "Y", na.rm = TRUE)
    nonmiss <- sum(!is.na(flag))
    expect_equal(cell(flags, arm, site, "flag", "Y"),
      c(n = n, p = if (nonmiss) 100 * n / nonmiss else NA_real_, N = nonmiss),
      tolerance = 1e-10)
    expect_identical(cell(flags, arm, site, "flag"), cell(miss, arm, site, "flag"))
  }
}
absent <- ard_tabulate_value(dat, "arm", strata, "flag", "X")
expect_identical(unique(subset(absent, variable == "flag")$context), "X")
expect_equal(cell(absent, "A", "S", "flag", "X"), c(n = 0, p = 0, N = 3))
expect_equal(cell(absent, "B", "S", "flag", "X"), c(n = 0, p = NA_real_, N = 0))
expect_equal(cell(absent, "Empty", "S", "flag", "X"), c(n = 0, p = NA_real_, N = 0))
expect_equal(cell(ard_tabulate_value(dat, "arm", strata, "score", 0),
  "B", NA_character_, "score", "0"), c(n = 1, p = 50, N = 2))
expect_equal(ard_tabulate_value(data.frame(x = TRUE), variables = "x",
  value = TRUE)$stat_value, c(1, 100, 1))
nearby <- c(1, 1 + .Machine$double.eps)
nearby_ards <- lapply(nearby, function(value) {
  ard_tabulate_value(data.frame(x = nearby), variables = "x", value = value)
})
nearby_counts <- subset(do.call(bind_ard, nearby_ards), stat_name == "n")
expect_identical(as.numeric(nearby_counts$context), nearby)
expect_identical(nearby_counts$stat_value, c(1, 1))
local({
  old <- options(OutDec = ",")
  on.exit(options(old))
  decimal <- ard_tabulate_value(data.frame(x = c(1.5, 2, NA)),
    variables = "x", value = 1.5)
  expect_identical(unique(decimal$context), "1.5")
  expect_identical(decimal$stat_value, c(1, 50, 2))
})
timestamps <- as.POSIXct(c(1730611800, 1730615400), origin = "1970-01-01",
  tz = "America/New_York")
timestamp_ards <- lapply(seq_along(timestamps), function(i) {
  ard_tabulate_value(data.frame(x = timestamps[c(1, 1, 2)]),
    variables = "x", value = timestamps[i])
})
timestamp_counts <- subset(do.call(bind_ard, timestamp_ards), stat_name == "n")
expect_identical(timestamp_counts$context, c("posix:1730611800", "posix:1730615400"))
expect_identical(timestamp_counts$stat_value, c(2, 1))
literal <- ard_tabulate_value(data.frame(x = c("variable", NA)), variables = "x",
  value = "variable", missing = TRUE)
expect_identical(unique(literal$context), "variable")
expect_identical(literal$stat_name, c("n", "p", "N", "n_miss", "p_miss", "n_nonmiss", "p_nonmiss", "N_obs"))
expect_error(ard_tabulate_value(dat, variables = "flag", value = NA), "non-missing")
expect_error(ard_tabulate_value(dat, variables = "flag", value = c("Y", "N")),
  "scalar")

# Exact external cell keys, even with reordered rows and missing strata.
keys <- subset(total, stat_name == "N",
  select = c(group1, group1_level, strata1, strata1_level, strata2, strata2_level))
den <- data.frame(keys, variable = "flag", N = c(10, 5, 0, 0, 8, 0))
supplied <- ard_tabulate_value(dat, "arm", strata, "flag", "Y",
  denominators = den[6:1, ], missing = TRUE)
expect_equal(cell(supplied, "A", "S", "flag", "Y"), c(n = 1, p = 10, N = 10))
expect_equal(cell(supplied, "B", "S", "flag", "Y"), c(n = 0, p = 0, N = 5))
expect_identical(cell(supplied, "B", "S", "flag"), cell(miss, "B", "S", "flag"))
expect_error(ard_tabulate_value(dat, "arm", strata, "flag", "Y",
  denominators = den[-1, ]), "exactly match")
expect_error(ard_tabulate_value(dat, "arm", strata, "flag", "Y",
  denominators = rbind(den, den[1, ])), "one row per matching cell key")
too_small <- den
too_small$N[1] <- 1 # Enough for the positive count, but not all observed responses.
expect_error(ard_tabulate_value(dat, "arm", strata, "flag", "Y",
  denominators = too_small), "cannot be smaller")

# Both missingness options can coexist without changing category results or Ns.
legacy <- ard_categorical(dat, "arm", strata, "flag", "row", TRUE)
extra <- ard_categorical(dat, "arm", strata, "flag", "row", TRUE, missing = TRUE)
new_stats <- c("n_miss", "p_miss", "n_nonmiss", "p_nonmiss", "N_obs")
expect_equal(subset(extra, !stat_name %in% new_stats), legacy,
  check.attributes = FALSE)
expect_equal(cell(extra, "A", "S", "flag"), c(n_miss = 1, p_miss = 25, n_nonmiss = 3, p_nonmiss = 75, N_obs = 4))
expect_equal(cell(extra, "A", "S", "flag", "(Missing) [NA]"),
  c(n = 1, p = 50, N = 2))
expect_equal(cell(extra, "A", "S", "flag", "(Missing)"), c(n = 0, p = NA_real_, N = 0))
expect_equal(cell(ard_categorical(dat, "arm", strata, "flag", denominators = den,
  missing = TRUE), "A", "S", "flag"), cell(extra, "A", "S", "flag"))
expect_error(ard_categorical(dat, variables = "flag", missing = NA), "missing")

all_missing <- data.frame(arm = factor("A", levels = c("A", "B")),
  response = NA_character_)
expect_equal(ard_categorical(all_missing, "arm", variables = "response",
  missing = TRUE)$stat_value, c(1, 100, 0, 0, 1, 0, NA_real_, 0, NA_real_, 0))
expect_equal(ard_tabulate_value(all_missing[FALSE, ], "arm", variables = "response",
  value = "Y")$stat_value, rep(c(0, NA_real_, 0), 2L))
expect_identical(nrow(ard_missing(dat[FALSE, ], "arm", strata, "flag")), 0L)
expect_identical(nrow(ard_total_n(dat[FALSE, ], "arm", strata)), 0L)

# Joint grouping and generic display, including selecting a missing stratum.
dat$cohort <- factor("C", levels = c("C", "Empty"))
joint <- ard_total_n(dat, c("cohort", "arm"), strata)
expect_identical(unique(joint$group1_level[joint$stat_name == "N"]), c("C", "Empty"))
expect_equal(sum(joint$stat_value[joint$stat_name == "N"]), 7)
joint_den <- subset(joint, stat_name == "N",
  select = c(group1, group1_level, group2, group2_level, strata1,
    strata1_level, strata2, strata2_level, stat_value))
names(joint_den)[names(joint_den) == "stat_value"] <- "N"
joint_den <- rbind(transform(joint_den, variable = "flag"),
  transform(joint_den, variable = "score", N = N + 1))
joint_value <- ard_tabulate_value(dat, c("cohort", "arm"), strata,
  c("score", "flag"), "Y", denominators = joint_den[nrow(joint_den):1L, ])
expect_identical(subset(joint_value, stat_name == "N" & variable == "flag")$stat_value,
  subset(joint_den, variable == "flag")$N)
expect_identical(subset(joint_value, stat_name == "N" & variable == "score")$stat_value,
  subset(joint_den, variable == "score")$N)
view <- tbl_from_ard(flags, by = "arm", rows = data.frame(
  variable = c("flag", "flag"), context = c("Y", "variable"),
  strata1 = "site", strata1_level = NA_character_,
  strata2 = "visit", strata2_level = "2",
  label = c("Yes", "Missing"), template = c("{n} / {N}", "{n_miss} / {N_obs}")
))
expect_true(methods::validObject(view))
expect_identical(view$table_body$result_2, c("0 / 1", "1 / 2"))
expect_identical(view$table_body$result_3, c("0 / 0", "0 / 0"))
summary_view <- tbl_summary(ard_summary(dat, "arm", variables = "flag"),
  missing = "always")
expect_identical(summary_view$table_body$stat_2[summary_view$table_body$row_type ==
  "missing"], "2")
