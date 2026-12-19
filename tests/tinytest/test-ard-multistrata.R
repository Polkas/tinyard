# Both the groups and the strata contain tuples whose joined labels collide.
dat <- data.frame(
  g1 = c(rep("A / B", 3), rep("A", 3), "A / B", "A / B", NA),
  g2 = c(rep("C", 3), rep("B / C", 3), "C", "C", "C"),
  arm = factor(rep(c("P", "T"), c(4, 5)), levels = c("P", "T", "empty")),
  s1 = factor(c(rep("S / T", 4), "S", "S", NA, "NA", "ignored"),
    levels = c("S / T", "S", "NA", "unused", "ignored")),
  s2 = c(rep("U", 4), "T / U", "T / U", "U", "U", "Z"),
  x = c(1, 2, 8, 4, 5, NA, 7, 0, Inf),
  y = factor(c("Yes", "No", NA, "Yes", "Yes", "Yes", NA, "No", "Other"))
)
by <- c("g1", "g2", "arm")
strata <- c("s1", "s2")
selectors <- c("group1", "group1_level", "group2", "group2_level",
  "group3", "group3_level", "strata1", "strata1_level",
  "strata2", "strata2_level")

cont <- ard_continuous(dat, by, variables = "x", quantile_type = 7, strata = strata)
tuples <- unique(cont[c("strata1_level", "strata2_level")])
expect_identical(tuples$strata1_level, c("S / T", "S", "NA", NA))
expect_identical(tuples$strata2_level, c("U", "T / U", "U", "U"))
expect_equal(nrow(unique(cont[cont$variable != "design", selectors])), 24L)
expect_identical(anyDuplicated(cont[c(selectors, "variable", "context",
  "stat_name")]), 0L)
expect_identical(cont, ard_continuous(dat[9:1, ], by, variables = "x",
  quantile_type = 7, strata = strata))

first <- subset(cont, group1_level == "A / B" & group2_level == "C" &
  group3_level == "P" & strata1_level == "S / T")
values <- setNames(first$stat_value, first$stat_name)
observed <- dat$x[1:3]
expect_true(abs(values[["mean"]] - mean(observed)) < 1e-10)
expect_true(max(abs(values[c("q25", "median", "q75")] -
  stats::quantile(observed, c(.25, .5, .75), type = 7))) < 1e-10)
expect_true(max(abs(values[c("mean_ci_low", "mean_ci_high")] -
  stats::t.test(observed)$conf.int)) < 1e-10)
expect_equal(subset(cont, group3_level == "empty" & stat_name == "N")$stat_value,
  rep(0, 8))
expect_true(all(is.na(subset(cont, group3_level == "empty" &
  stat_name == "mean")$stat_value)))
expect_equal(subset(cont, group3_level == "T" & strata1_level == "NA" &
  stat_name == "mean" & group1_level == "A / B")$stat_value, 0)

cat_ard <- ard_categorical(dat, by, variables = "y", include_na = TRUE, strata = strata)
expect_equal(nrow(unique(cat_ard[cat_ard$variable != "design", selectors])), 24L)
expect_identical(anyDuplicated(cat_ard[c(selectors, "variable", "context",
  "stat_name")]), 0L)
cell <- function(x, level = "Yes") {
  z <- subset(x, group1_level == "A / B" & group2_level == "C" &
    group3_level == "P" & strata1_level == "S / T" & context == level)
  setNames(z$stat_value, z$stat_name)
}
expect_equal(cell(cat_ard), c(n = 1, p = 100 / 3, N = 3))
expect_equal(cell(ard_categorical(dat, by, variables = "y", denom = "row", include_na = TRUE, strata = strata)),
  c(n = 1, p = 50, N = 2))
expect_equal(cell(ard_categorical(dat, by, variables = "y", denom = "all", include_na = TRUE, strata = strata)),
  c(n = 1, p = 25, N = 4))
expect_equal(subset(cat_ard, group3_level == "T" & is.na(strata1_level) &
  context == "(Missing)" & stat_name == "n")$stat_value |> sum(), 1)
expect_true(all(is.na(subset(cat_ard, group3_level == "empty" &
  stat_name == "p")$stat_value)))

keys <- unique(cat_ard[cat_ard$variable != "design", c(selectors, "variable")])
keys$N <- seq_len(nrow(keys)) + 10
den <- keys[rev(seq_len(nrow(keys))), ]
supplied <- ard_categorical(dat, by, variables = "y", include_na = TRUE,
  strata = strata, denominators = den)
expect_equal(subset(supplied, context == "Yes" & stat_name == "N")$stat_value,
  keys$N)
expect_equal(cell(supplied)[["p"]], 100 / cell(supplied)[["N"]])
expect_error(ard_categorical(dat, by, variables = "y", strata = strata,
  denominators = den[-1, ]), "exactly match")
expect_error(ard_categorical(dat, by, variables = "y", strata = strata,
  denominators = rbind(den, den[1, ])), "one row per matching cell key")
wrong <- den
wrong$strata2_level[1] <- "unmatched"
expect_error(ard_categorical(dat, by, variables = "y", strata = strata,
  denominators = wrong), "1 missing and 1 unmatched")
small <- den
small$N <- 0
expect_error(ard_categorical(dat, by, variables = "y", strata = strata,
  denominators = small), "cannot be smaller")
legacy_den <- data.frame(group_var = "arm", group_level = "A", variable = "y", N = 10)
expect_error(ard_categorical(dat, variables = "y", denominators = legacy_den),
  "uses legacy selectors")
reserved_category <- data.frame(arm = "A", site = "S", design = c("design:by", "other"))
reserved_results <- ard_categorical(reserved_category, c("arm", "site"), variables = "design")
expect_identical(sort(subset(reserved_results, stat_name == "p")$stat_value), c(50, 50))
factor_missing <- data.frame(arm = "A", site = "S",
  response = factor(c("yes", NA), exclude = NULL))
with_missing <- ard_categorical(factor_missing, "arm", variables = "response",
  strata = "site", include_na = TRUE)
expect_identical(subset(with_missing, stat_name == "N")$stat_value, c(2, 2))
missing_summary <- ard_summary(factor_missing, c("arm", "site"), variables = "response", n = TRUE)
expect_equal(subset(missing_summary, stat_name == "n_nonmiss")$stat_value, 1)

ungrouped <- ard_continuous(dat[1:8, ], variables = "x", strata = strata)
expect_false(any(grepl("^group", names(ungrouped))))
expect_equal(sum(ungrouped$stat_value[ungrouped$stat_name == "N"]), 8)
empty <- ard_categorical(dat[FALSE, ], by, variables = "y", strata = strata)
expect_identical(nrow(empty), 0L)
expect_identical(names(empty), names(cat_ard))
missing_tuple <- data.frame(s1 = c(NA_real_, NaN), s2 = NA_character_,
  x = 1:2, y = "yes")
missing_cont <- ard_continuous(missing_tuple, variables = "x", strata = strata)
expect_equal(subset(missing_cont, stat_name == "N")$stat_value, 2)
expect_true(all(is.na(missing_cont$strata1_level) &
  is.na(missing_cont$strata2_level)))
missing_cat <- ard_categorical(missing_tuple, variables = "y", strata = strata)
expect_equal(subset(missing_cat, stat_name == "n")$stat_value, 2)
expect_error(ard_continuous(dat, by, variables = "x", strata = c("s1", "s1")), "distinct")
expect_error(ard_categorical(dat, by, variables = "y", strata = c("s1", "arm")), "different")
