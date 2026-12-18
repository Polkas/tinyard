# Run one test through the public API: ard_summary(p = TRUE) |>
# tbl_summary(). Values and base-R names come from the test rows of the ARD;
# method and alternative from the footnote, which names the alternative only when not two-sided.
run_test <- function(data, by, variable, test = NULL,
                     continuous = is.numeric(data[[variable]])) {
  type <- stats::setNames(
    list(if (continuous) "continuous" else "categorical"),
    variable
  )
  if (!is.null(test)) test <- stats::setNames(list(test), variable)
  tab <- tbl_summary(ard_summary(data, by = by, variables = variable,
    type = type, p = TRUE, test = test))
  ard <- tab$ard[tab$ard$context == "test", , drop = FALSE]
  pick <- function(stat) grepl(sprintf("^%s(_[0-9]+)?$", stat), ard$stat_name)
  name <- function(stat) {
    i <- pick(stat)
    ifelse(ard$stat_label[i] == ard$stat_name[i], NA_character_,
      ard$stat_label[i]
    )
  }
  note <- regmatches(
    tab$meta$footnotes,
    regexec("^\\[1\\] (.*?)( \\(alternative: (.*)\\))?$", tab$meta$footnotes)
  )[[1L]]
  list(
    p.value = ard$stat_value[pick("p.value")],
    statistic = ard$stat_value[pick("statistic")],
    statistic_name = name("statistic"),
    parameter = ard$stat_value[pick("parameter")],
    parameter_name = name("parameter"),
    method = note[[2L]],
    alternative = if (nzchar(note[[4L]])) note[[4L]] else NA_character_
  )
}

fields <- c(
  "p.value", "statistic", "statistic_name", "parameter",
  "parameter_name", "method", "alternative"
)
expect_test <- function(actual, reference) {
  expect_identical(names(actual), fields)
  expect_true(abs(actual$p.value - reference$p.value) <= 1e-10)
  expect_identical(actual$method, reference$method)
  alternative <- reference$alternative
  expect_identical(
    actual$alternative,
    if (is.null(alternative) || alternative == "two.sided") {
      NA_character_
    } else {
      alternative
    }
  )
  for (stat in c("statistic", "parameter")) {
    value <- reference[[stat]]
    name <- paste0(stat, "_name")
    if (is.null(value) || all(is.na(value))) {
      # A statistic or parameter the test does not return has no ARD row.
      expect_identical(actual[[stat]], numeric())
      expect_identical(length(actual[[name]]), 0L)
    } else {
      expect_identical(actual[[name]], names(value))
      expect_identical(is.na(actual[[stat]]), is.na(unname(value)))
      expect_true(all(abs(actual[[stat]] - value) <= 1e-10, na.rm = TRUE))
    }
  }
}

capture_warnings <- function(expr) {
  warnings <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    warnings <<- c(warnings, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = warnings)
}

# Deliberately use nonalphabetical arms, an unused level and incomplete pairs.
dat <- data.frame(
  arm = factor(c("A", "B", "A", "B", "A", "B", "A", NA, "B", "C"),
    levels = c("B", "A", "C", "Unused")
  ),
  score = c(3, 5, 7, 9, 8, 11, 16, Inf, NaN, NA)
)
x <- c(5, 9, 11)
y <- c(3, 7, 8, 16)
expect_test(run_test(dat, "arm", "score"), stats::t.test(x, y))
expect_test(
  run_test(dat, "arm", "score", "student"),
  stats::t.test(x, y, var.equal = TRUE)
)
expect_test(
  run_test(
    dat, "arm", "score",
    list(
      method = "t.test", alternative = "greater", mu = 2,
      conf.level = 0.9
    )
  ),
  stats::t.test(x, y, alternative = "greater", mu = 2, conf.level = 0.9)
)
expect_test(
  run_test(dat, "arm", "score", list(method = "wilcox.test", exact = TRUE)),
  stats::wilcox.test(x, y, exact = TRUE)
)

tied <- dat
tied$score[1] <- 5
tied_result <- capture_warnings(run_test(tied, "arm", "score", "wilcox.test"))
tied_reference <- capture_warnings(stats::wilcox.test(x, c(5, 7, 8, 16)))
expect_test(tied_result$value, tied_reference$value)
expect_identical(tied_result$warnings, tied_reference$warnings)
expect_test(
  run_test(
    tied, "arm", "score",
    list(
      method = "wilcox.test", exact = FALSE, correct = FALSE,
      alternative = "less", digits.rank = 8
    )
  ),
  stats::wilcox.test(x, c(5, 7, 8, 16),
    exact = FALSE, correct = FALSE,
    alternative = "less", digits.rank = 8
  )
)

# Brunner-Munzel against brunnermunzel::brunnermunzel.test() on the
# Brunner and Munzel (2000) pain-score example.
bm <- data.frame(
  arm = rep(c("x", "y"), c(14, 11)),
  score = c(
    1, 2, 1, 1, 1, 1, 1, 1, 1, 1, 2, 4, 1, 1,
    3, 3, 4, 3, 1, 2, 3, 1, 1, 5, 4
  )
)
bm_ref <- c(two.sided = 0.0057862086661514597, less = 0.0028931043330757298,
  greater = 0.99710689566692423)
for (alt in names(bm_ref)) {
  res <- run_test(bm, "arm", "score",
    list(method = "brunner.munzel", alternative = alt))
  expect_equal(res$p.value, bm_ref[[alt]], tolerance = 1e-10)
  expect_equal(res$statistic, 3.1374674823029509, tolerance = 1e-10)
  expect_equal(res$parameter, 17.682841979481548, tolerance = 1e-10)
  expect_identical(res$method, "Brunner-Munzel test")
}
# Non-overlapping arms have zero variance; the error names the test.
expect_error(
  run_test(data.frame(arm = rep(c("a", "b"), each = 3), score = 1:6),
    "arm", "score", "brunner.munzel"),
  "^`brunner.munzel` for `score` by `arm`: Brunner-Munzel variance is zero"
)
expect_error(
  run_test(data.frame(arm = rep(c("a", "b"), each = 3), score = 1),
    "arm", "score", "brunner.munzel"),
  "Brunner-Munzel variance is zero"
)

# Missing responses and missing arms are dropped before the test.
bm_na <- rbind(bm, data.frame(
  arm = c("x", "y", NA, NA),
  score = c(NA, NA, 1, 5)
))
res <- run_test(bm_na, "arm", "score", "brunner.munzel")
expect_equal(res$p.value, bm_ref[["two.sided"]], tolerance = 1e-10)
expect_equal(res$statistic, 3.1374674823029509, tolerance = 1e-10)
expect_equal(res$parameter, 17.682841979481548, tolerance = 1e-10)

# Reversing the arm order swaps x and y; reference is
# brunnermunzel.test(y, x, alternative = "greater").
bm_rev <- transform(bm, arm = factor(arm, levels = c("y", "x")))
res <- run_test(bm_rev, "arm", "score",
  list(method = "brunner.munzel", alternative = "greater"))
expect_equal(res$p.value, 0.0028931043330757298, tolerance = 1e-10)
expect_equal(res$statistic, -3.1374674823029509, tolerance = 1e-10)
expect_equal(res$parameter, 17.682841979481548, tolerance = 1e-10)
expect_identical(res$alternative, "greater")

# One constant arm overlapping a varying arm stays finite; reference is
# brunnermunzel.test(c(2, 2, 2, 2), c(1, 2, 3, 4, 5, 3)).
bm_const <- data.frame(
  arm = rep(c("x", "y"), c(4, 6)),
  score = c(2, 2, 2, 2, 1, 2, 3, 4, 5, 3)
)
bm_const_ref <- c(two.sided = 0.20311066372005465,
  less = 0.10155533186002733, greater = 0.8984446681399727)
for (alt in names(bm_const_ref)) {
  res <- run_test(bm_const, "arm", "score",
    list(method = "brunner.munzel", alternative = alt))
  expect_equal(res$p.value, bm_const_ref[[alt]], tolerance = 1e-10)
  expect_equal(res$statistic, 1.4638501094228, tolerance = 1e-10)
  expect_equal(res$parameter, 5, tolerance = 1e-10)
}

# The internal estimate is P(X < Y) + P(X = Y) / 2 (brunnermunzel: 0.78896).
bm_htest <- tinyard:::.tlg_brunner_munzel(
  bm$score[bm$arm == "x"], bm$score[bm$arm == "y"]
)
expect_equal(unname(bm_htest$estimate), 0.78896103896103897,
  tolerance = 1e-10)

expect_error(
  run_test(bm, "arm", "score",
    list(method = "brunner.munzel", paired = TRUE, pair = "arm")),
  "Paired analyses are supported only"
)
expect_error(
  run_test(bm, "arm", "score", list(method = "brunner.munzel", exact = TRUE)),
  "Unsupported option\\(s\\): exact"
)
expect_error(
  run_test(data.frame(arm = c("x", "y", "y"), score = c(1, 2, 3)),
    "arm", "score", "brunner.munzel"),
  "Each arm needs at least two observations"
)

# Changing the arm order reverses x and y, not just the display columns.
reversed <- transform(dat,
  arm = factor(arm, levels = c("A", "B", "C", "Unused"))
)
character_arms <- transform(dat[nrow(dat):1, ], arm = as.character(arm))
for (d in list(reversed, character_arms)) {
  expect_test(
    run_test(
      d, "arm", "score",
      list(method = "t.test", alternative = "greater")
    ),
    stats::t.test(y, x, alternative = "greater")
  )
  expect_test(
    run_test(
      d, "arm", "score",
      list(method = "wilcox.test", alternative = "greater")
    ),
    stats::wilcox.test(y, x, alternative = "greater")
  )
}

# Directional tests must use the same deterministic arm and response order
# as displayed summaries, regardless of the process collation locale.
test_locale_order <- function() {
  saved_collate <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", saved_collate))
  locale <- ""
  for (candidate in c(
    "en_US.UTF-8", "en_US.utf8", "English_United States.1252", "en_US"
  )) {
    locale <- suppressWarnings(Sys.setlocale("LC_COLLATE", candidate))
    if (!is.na(locale) && nzchar(locale) &&
      !identical(sort(c("Zulu", "\u00c4ther")),
        sort(c("Zulu", "\u00c4ther"), method = "radix"))) {
      break
    }
  }
  if (is.na(locale) || !nzchar(locale) ||
    identical(sort(c("Zulu", "\u00c4ther")),
      sort(c("Zulu", "\u00c4ther"), method = "radix"))) {
    return(invisible(NULL))
  }
  unicode <- data.frame(
    arm = rep(c("Zulu", "\u00c4ther"), each = 4L),
    response = c(rep("Zulu", 3L), "\u00c4ther", rep("Zulu", 2L),
      rep("\u00c4ther", 2L)),
    score = c(1:4, 10:13)
  )
  expected_arms <- sort(unique(unicode$arm), method = "radix")
  expect_identical(expected_arms, c("Zulu", "\u00c4ther"))
  un <- ard_summary(unicode, by = "arm", variables = "score", p = TRUE,
    test = list(score = list(method = "t.test", alternative = "less")))
  score_p <- un$stat_value[un$stat_name == "p.value"]
  expect_equal(score_p, stats::t.test(
    unicode$score[unicode$arm == expected_arms[[1L]]],
    unicode$score[unicode$arm == expected_arms[[2L]]],
    alternative = "less"
  )$p.value)
  response <- run_test(unicode, "arm", "response",
    list(method = "fisher.test", alternative = "less"), continuous = FALSE)
  expected_counts <- table(
    response = factor(unicode$response,
      levels = sort(unique(unicode$response), method = "radix")),
    arm = factor(unicode$arm, levels = expected_arms)
  )
  expect_equal(response$p.value,
    stats::fisher.test(expected_counts, alternative = "less")$p.value)
}
test_locale_order()

# Sparse observed cells remain in the table; empty margins do not.
catdat <- data.frame(
  arm = factor(c(rep("Drug", 5), rep("Placebo", 4), "Empty", NA),
    levels = c("Drug", "Placebo", "Empty", NA), exclude = NULL
  ),
  status = factor(c("yes", "yes", "yes", "no", NA, rep("no", 4), NA, "yes"),
    levels = c("no", "yes", "unused", NA), exclude = NULL
  )
)
# Response rows (no, yes), arm columns (Drug, Placebo).
counts <- matrix(c(1, 3, 4, 0), nrow = 2)
expect_test(run_test(catdat, "arm", "status"), stats::fisher.test(counts))
expect_test(
  run_test(
    catdat, "arm", "status",
    list(method = "fisher.test", alternative = "less", or = 2)
  ),
  stats::fisher.test(counts, alternative = "less", or = 2)
)
coded <- transform(catdat, status = as.integer(factor(status)))
expect_test(
  run_test(coded, "arm", "status", continuous = FALSE),
  stats::fisher.test(counts)
)
for (correction in c(TRUE, FALSE)) {
  spec <- list(method = "chisq.test", correct = correction)
  actual <- capture_warnings(run_test(catdat, "arm", "status", spec))
  reference <- capture_warnings(stats::chisq.test(counts, correct = correction))
  expect_test(actual$value, reference$value)
  expect_identical(actual$warnings, reference$warnings)
}

# Use unequal, positive cell counts so flipping one axis inverts a finite
# odds ratio. Transposing both axes alone does not invert it.
odds_counts <- matrix(c(4, 1, 2, 6),
  nrow = 2,
  dimnames = list(
    status = c("yes", "no"),
    arm = c("Drug", "Placebo")
  )
)
expand_counts <- function(counts) {
  cells <- as.data.frame(as.table(counts))
  cells[rep(seq_len(nrow(cells)), cells$Freq), c("arm", "status")]
}
odds_data <- expand_counts(odds_counts)
directional <- list(method = "fisher.test", alternative = "greater", or = 2)
odds_ref <- stats::fisher.test(odds_counts, alternative = "greater", or = 2)
expect_true(unname(odds_ref$estimate) > 1)
expect_test(run_test(odds_data, "arm", "status", directional), odds_ref)
odds_ard <- tinyard::ard_summary(odds_data, by = "arm", p = TRUE,
  test = list(status = directional))
odds_test <- subset(odds_ard, context == "test")
expect_true(abs(odds_test$stat_value[odds_test$stat_name == "p.value"] -
  odds_ref$p.value) <= 1e-10)
# Fisher's exact test returns no statistic or parameter: no rows for them.
expect_identical(odds_test$stat_name, "p.value")
for (axis in c("status", "arm")) {
  flipped <- odds_data
  flipped[[axis]] <- factor(flipped[[axis]],
    levels = rev(levels(flipped[[axis]]))
  )
  flipped_counts <- if (axis == "status") {
    odds_counts[2:1, ]
  } else {
    odds_counts[, 2:1]
  }
  flipped_ref <- stats::fisher.test(flipped_counts,
    alternative = "greater",
    or = 2
  )
  expect_true(abs(unname(odds_ref$estimate * flipped_ref$estimate) - 1) <=
    1e-10)
  expect_true(abs(odds_ref$p.value - flipped_ref$p.value) > 0.1)
  expect_test(run_test(flipped, "arm", "status", directional), flipped_ref)
}

# A multiarm test uses all observed arms and keeps the selected method.
multi <- rbind(catdat, data.frame(
  arm = rep("Empty", 3),
  status = c("no", "no", "yes")
))
many_counts <- cbind(counts[, 1], c(2, 1), counts[, 2])
expect_test(run_test(multi, "arm", "status"), stats::fisher.test(many_counts))
expect_error(
  run_test(
    multi, "arm", "status",
    list(method = "fisher.test", or = 2)
  ),
  "apply only to a 2 x 2 table"
)
expect_error(
  run_test(
    multi, "arm", "status",
    list(method = "fisher.test", alternative = "less")
  ),
  "apply only to a 2 x 2 table"
)

# Seeded Pearson simulation can distinguish a table from its transpose,
# unlike the ordinary test or a 2 x 2 Fisher odds ratio.
sim_counts <- matrix(c(3, 3, 12, 3, 0, 4, 9, 7, 6),
  nrow = 3,
  dimnames = list(
    status = c("yes", "no", "other"),
    arm = c("Drug", "Placebo", "Other")
  )
)
set.seed(472)
reference <- stats::chisq.test(sim_counts, simulate.p.value = TRUE, B = 99)
set.seed(1)
before <- .Random.seed
sim_spec <- list(
  method = "chisq.test", simulate.p.value = TRUE, B = 99,
  seed = 472
)
expect_test(
  run_test(expand_counts(sim_counts), "arm", "status", sim_spec),
  reference
)
expect_identical(.Random.seed, before)
set.seed(9)
fisher_ref <- stats::fisher.test(sim_counts, simulate.p.value = TRUE, B = 99)
fisher_spec <- list(
  method = "fisher.test", simulate.p.value = TRUE, B = 99,
  seed = 9
)
expect_test(run_test(
  expand_counts(sim_counts), "arm", "status",
  fisher_spec
), fisher_ref)
rm(".Random.seed", envir = globalenv())
run_test(expand_counts(sim_counts), "arm", "status", sim_spec)
expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
for (seed in list(1.5, NA_real_, c(1, 2), "1")) {
  expect_error(
    run_test(
      expand_counts(sim_counts), "arm", "status",
      utils::modifyList(sim_spec, list(seed = seed))
    ),
    "must be one whole number"
  )
}
# Without `seed`, simulation draws from the session's random number stream.
unseeded <- sim_spec[names(sim_spec) != "seed"]
set.seed(472)
expect_test(
  run_test(expand_counts(sim_counts), "arm", "status", unseeded),
  reference
)
expect_error(
  run_test(
    catdat, "arm", "status",
    list(method = "chisq.test", seed = 1)
  ),
  "applies only with"
)
expect_error(
  run_test(dat, "arm", "score", list(method = "t.test", seed = 1)),
  "Unsupported option"
)

zero <- data.frame(arm = rep(c("A", "B"), each = 3), score = 1:6)
expect_test(
  run_test(zero, "arm", "score", "wilcox.test"),
  stats::wilcox.test(1:3, 4:6)
)
expect_identical(run_test(zero, "arm", "score", "wilcox.test")$statistic, 0)

small <- dat[c(2, 1, 3, 5, 7), ]
expect_test(
  run_test(small, "arm", "score", "student"),
  stats::t.test(5, y, var.equal = TRUE)
)
expect_error(run_test(small, "arm", "score"), "not enough")
# All-zero data give t = NaN; equal nonzero constants are caught by stats.
expect_error(
  run_test(transform(zero, score = 0), "arm", "score"),
  "No finite p-value"
)
# All-tied ranks: older R gives no p-value, newer R returns one; follow stats.
tied <- transform(zero, score = 0)
tied_ref <- suppressWarnings(stats::wilcox.test(score ~ arm, data = tied))
if (is.finite(tied_ref$p.value)) {
  expect_equal(
    suppressWarnings(run_test(tied, "arm", "score", "wilcox.test"))$p.value,
    tied_ref$p.value,
    tolerance = 1e-10
  )
} else {
  expect_error(
    suppressWarnings(run_test(tied, "arm", "score", "wilcox.test")),
    "No finite p-value"
  )
}
expect_error(run_test(
  transform(zero, score = score > 3), "arm", "score",
  "wilcox.test"
), "must be numeric")
expect_error(run_test(transform(zero, score = 1), "arm", "score"), "constant")
expect_error(
  run_test(transform(dat, score = NA_real_), "arm", "score"),
  "exactly two arms"
)
expect_error(
  run_test(subset(dat, arm == "B"), "arm", "score"),
  "exactly two arms"
)
expect_error(
  run_test(
    transform(dat, score = seq_len(nrow(dat))), "arm",
    "score", "t.test"
  ),
  "exactly two arms"
)
expect_error(
  run_test(
    transform(catdat, status = "yes"), "arm", "status",
    "chisq.test"
  ),
  "two response levels"
)
expect_error(
  run_test(transform(catdat, arm = "Drug"), "arm", "status"),
  "at least two arms"
)
expect_error(run_test(catdat, "arm", "status", "student"), "must be numeric")
expect_error(run_test(dat, "arm", "missing"), "`variables` must name")
expect_error(
  run_test(subset(dat, !is.na(arm)), NULL, "score"),
  "require a grouping column"
)
# The documented test IDs are exactly those accepted.
expect_error(
  run_test(dat, "arm", "score", "not-a-test"),
  paste(
    "Unknown test ID. Use one of: t.test, student, wilcox.test,",
    "brunner.munzel,",
    "kruskal.test, oneway.test, mantelhaen.test, chisq.test, fisher.test."
  ),
  fixed = TRUE
)
expect_error(
  run_test(
    dat, "arm", "score",
    list(method = "t.test", altern = "less")
  ),
  "Unsupported option"
)
expect_error(
  run_test(
    dat, "arm", "score",
    list(method = "t.test", paired = TRUE)
  ),
  "Requires a `pair` option"
)

# Paired tests match only explicitly keyed pairs, in treatment-level order.
paired_data <- data.frame(
  arm = factor(
    c("B", "A", "B", "A", "B", "A", "B", "A", "B", "A"),
    levels = c("A", "B")
  ),
  id = c("a", "a", "b", "b", "c", "c", "d", "d", "e", "e"),
  score = c(2, 1, 3, 2, 8, 4, NA, 8, 14, 9)
)
paired_a <- c(1, 2, 4, 9)
paired_b <- c(2, 3, 8, 14)
paired_t <- list(method = "t.test", paired = TRUE, pair = "id")
paired_w <- list(method = "wilcox.test", paired = TRUE, pair = "id")
expect_test(
  run_test(paired_data, "arm", "score", paired_t),
  stats::t.test(paired_a, paired_b, paired = TRUE)
)
paired_w_result <- capture_warnings(
  run_test(paired_data, "arm", "score", paired_w)
)
paired_w_reference <- capture_warnings(
  stats::wilcox.test(paired_a, paired_b, paired = TRUE)
)
expect_test(paired_w_result$value, paired_w_reference$value)
expect_identical(paired_w_result$warnings, paired_w_reference$warnings)
paired_result <- tinyard::tbl_summary(tinyard::ard_summary(
  paired_data, by = "arm", variables = "score", p = TRUE,
  test = list(score = paired_t)
))
paired_ard <- subset(paired_result$ard, variable == "score" &
  context == "test")
expect_true(abs(
  paired_ard$stat_value[paired_ard$stat_name == "p.value"] -
    stats::t.test(paired_a, paired_b, paired = TRUE)$p.value
) <= 1e-10)
expect_true(any(grepl("Paired t-test", paired_result$meta$footnotes,
  fixed = TRUE
)))
expect_error(
  run_test(paired_data[-10, ], "arm", "score", paired_t),
  "exactly one observation in each arm"
)
expect_error(
  run_test(subset(paired_data, arm == "A"), "arm", "score", paired_t),
  "exactly two arms"
)
expect_error(
  run_test(rbind(paired_data, paired_data[2, ]), "arm", "score", paired_t),
  "at most one observation per arm"
)
missing_pair <- paired_data
missing_pair$id[[1L]] <- NA_character_
expect_error(
  run_test(missing_pair, "arm", "score", paired_t),
  "Pair identifiers must be non-missing"
)
expect_error(
  run_test(paired_data, "arm", "score",
    list(method = "student", paired = TRUE, pair = "id")
  ),
  "does not define a paired test"
)
expect_error(
  run_test(paired_data, "arm", "score",
    list(method = "t.test", pair = "id")
  ),
  "requires `paired = TRUE`"
)
constant_pair <- data.frame(
  arm = rep(c("A", "B"), 2),
  id = rep(c("x", "y"), each = 2),
  score = c(1, 3, 2, 4)
)
expect_error(
  run_test(constant_pair, "arm", "score", paired_t),
  "essentially constant"
)
expect_error(
  run_test(
    dat, "arm", "score",
    list(method = "t.test", var.equal = TRUE)
  ),
  "conflicts"
)

# The var.equal hint names the ID that fixes the requested value.
expect_error(
  run_test(
    dat, "arm", "score",
    list(method = "t.test", var.equal = TRUE)
  ),
  "use `student`"
)
expect_error(
  run_test(
    dat, "arm", "score",
    list(method = "student", var.equal = FALSE)
  ),
  "use `t.test`"
)

# Kruskal-Wallis uses every observed arm in factor order; tied ranks,
# missing values, an empty arm and an unused level are handled as in base R.
kw <- data.frame(
  arm = factor(c(rep("C", 4), rep("A", 5), rep("B", 3), "Empty", NA),
    levels = c("C", "A", "B", "Empty", "Unused")
  ),
  score = c(2, 4, 4, 9, 1, 3, 3, NA, 5, 6, 7, 4, NA, 10)
)
kw_samples <- list(c(2, 4, 4, 9), c(1, 3, 3, 5), c(6, 7, 4))
kw_ref <- stats::kruskal.test(kw_samples)
expect_test(run_test(kw, "arm", "score", "kruskal.test"), kw_ref)
expect_identical(run_test(kw, "arm", "score", "kruskal.test")$parameter, 2)
expect_test(
  run_test(kw, "arm", "score", list(method = "kruskal.test")),
  stats::kruskal.test(score ~ arm, data = kw)
)
two_arm <- subset(kw, arm %in% c("C", "B"))
expect_test(
  run_test(two_arm, "arm", "score", "kruskal.test"),
  stats::kruskal.test(list(c(2, 4, 4, 9), c(6, 7, 4)))
)
expect_error(run_test(
  subset(kw, arm == "C"), "arm", "score",
  "kruskal.test"
), "at least two arms")
expect_error(run_test(
  transform(kw, score = 1), "arm", "score",
  "kruskal.test"
), "No finite p-value")
expect_error(
  run_test(catdat, "arm", "status", "kruskal.test"),
  "must be numeric"
)
expect_error(
  run_test(
    kw, "arm", "score",
    list(method = "kruskal.test", seed = 1)
  ),
  "Unsupported option"
)
expect_error(
  run_test(
    kw, "arm", "score",
    list(method = "kruskal.test", g = kw$arm)
  ),
  "Unsupported option"
)

# Tests with three arms: one footnote per method and keyed ARD rows.
kw_data <- transform(kw, grp = score > 4)
kw_p <- tinyard::tbl_summary(tinyard::ard_summary(kw_data, by = "arm",
  p = TRUE, test = list(score = "kruskal.test")))
kw_ard <- subset(kw_p$ard, context == "test" & variable == "score")
expect_identical(kw_ard$stat_name, c("p.value", "statistic", "parameter"))
expect_identical(
  kw_ard$stat_label,
  c("Kruskal-Wallis rank sum test", "Kruskal-Wallis chi-squared", "df")
)
expect_true(all(abs(kw_ard$stat_value -
  c(kw_ref$p.value, kw_ref$statistic, kw_ref$parameter))
<= 1e-10))
expect_true(any(grepl("Kruskal-Wallis rank sum test", kw_p$meta$footnotes,
  fixed = TRUE
)))
expect_true(any(grepl("Fisher's Exact Test", kw_p$meta$footnotes)))

# Welch one-way ANOVA: every observed arm, both degrees of freedom kept.
ow <- subset(kw, !is.na(arm) & arm != "Empty" & !is.na(score))
ow_ref <- stats::oneway.test(score ~ arm, data = ow)
ow_result <- run_test(kw, "arm", "score", "oneway.test")
expect_test(ow_result, ow_ref)
expect_identical(ow_result$parameter_name, c("num df", "denom df"))
expect_test(
  run_test(
    kw, "arm", "score",
    list(method = "oneway.test", var.equal = FALSE)
  ),
  ow_ref
)
expect_error(
  run_test(
    kw, "arm", "score",
    list(method = "oneway.test", var.equal = TRUE)
  ),
  "conflicts"
)
for (option in c("subset", "na.action", "data", "formula")) {
  expect_error(
    run_test(
      kw, "arm", "score",
      stats::setNames(
        list("oneway.test", 1),
        c("method", option)
      )
    ),
    "Unsupported option"
  )
}
expect_error(run_test(
  subset(kw, arm == "C"), "arm", "score",
  "oneway.test"
), "at least two arms")
expect_error(run_test(
  transform(ow, score = 1), "arm", "score",
  "oneway.test"
), "No finite p-value")
ow_p <- tinyard::tbl_summary(tinyard::ard_summary(kw_data, by = "arm",
  p = TRUE, test = list(score = "oneway.test")))
ow_ard <- subset(ow_p$ard, context == "test" & variable == "score")
expect_identical(
  ow_ard$stat_name,
  c("p.value", "statistic", "parameter_1", "parameter_2")
)
expect_identical(ow_ard$stat_label, c(
  "One-way analysis of means (not assuming equal variances)", "F",
  "num df", "denom df"
))
expect_true(all(abs(ow_ard$stat_value - c(
  ow_ref$p.value, ow_ref$statistic,
  ow_ref$parameter
)) <= 1e-10))
expect_true(any(grepl("not assuming equal variances", ow_p$meta$footnotes)))

# Cochran-Mantel-Haenszel: response x arm x stratum after dropping rows
# missing the arm, response or stratum, then unused levels.
cmh <- data.frame(
  arm = factor(rep(c("A", "B"), 20), levels = c("B", "A", "Unused")),
  resp = factor(c("no", "yes", "yes", "no", "yes")[c(1:5, 5:1)]),
  site = c(rep(c("s1", "s2", "s3"), length.out = 38), NA, NA)
)
cmh$resp[c(3, 11)] <- NA
use <- !is.na(cmh$resp) & !is.na(cmh$site)
cmh_counts <- table(
  cmh$resp[use], droplevels(cmh$arm[use]),
  droplevels(factor(cmh$site[use]))
)
for (opts in list(
  list(), list(correct = FALSE),
  list(exact = TRUE, alternative = "greater")
)) {
  expect_test(
    run_test(
      cmh, "arm", "resp",
      c(list(method = "mantelhaen.test", strata = "site"), opts)
    ),
    do.call(stats::mantelhaen.test, c(list(cmh_counts), opts))
  )
}
cmh3 <- transform(cmh,
  arm = rep(c("A", "B", "C", "D"), 10),
  resp = c("lo", "mid", "hi")[c(1:3, 1, 1:3, 3, 2, 2)]
)
use <- !is.na(cmh3$site)
expect_test(
  run_test(
    cmh3, "arm", "resp",
    list(method = "mantelhaen.test", strata = "site")
  ),
  stats::mantelhaen.test(table(
    cmh3$resp[use], cmh3$arm[use],
    cmh3$site[use]
  ))
)
expect_error(run_test(
  cmh3, "arm", "resp",
  list(
    method = "mantelhaen.test", strata = "site",
    exact = TRUE
  )
), "2 x 2 x K")
expect_error(
  run_test(cmh, "arm", "resp", "mantelhaen.test"),
  "Requires a `strata` option"
)
expect_error(
  run_test(
    cmh, "arm", "resp",
    list(method = "mantelhaen.test", strata = "nope")
  ),
  "Requires a `strata` option"
)
expect_error(
  run_test(
    transform(cmh, site = "s1"), "arm", "resp",
    list(method = "mantelhaen.test", strata = "site")
  ),
  "two arms, response levels and strata"
)
expect_error(run_test(
  cmh, "arm", "resp",
  list(
    method = "mantelhaen.test", strata = "site",
    z = 1
  )
), "Unsupported option")
expect_error(
  run_test(
    cmh, "arm", "resp",
    list(method = "chisq.test", strata = "site")
  ),
  "Unsupported option"
)

# Tests reach a strata column that is not summarized.
cmh_data <- data.frame(
  arm = rep(c("A", "B"), each = 12L),
  resp = factor(rep(c("Y", "N", "Y", "Y", "N", "N"), 4L)),
  site = rep(c("S1", "S2"), 12L)
)
cmh_tbl <- ard_summary(cmh_data, by = "arm", variables = "resp", p = TRUE,
  test = list(resp = list(
    method = "mantelhaen.test",
    strata = "site"
  ))) |>
  tbl_summary()
cmh_ref <- stats::mantelhaen.test(
  table(cmh_data$resp, cmh_data$arm, cmh_data$site)
)
expect_equal(
  cmh_tbl$ard$stat_value[cmh_tbl$ard$stat_name == "p.value"],
  cmh_ref$p.value,
  tolerance = 1e-10
)

# Default continuous test on ADSL's three arms is Welch one-way ANOVA.
adsl_p <- tinyard::tbl_summary(tinyard::ard_summary(adsl,
  by = "TRT01A",
  variables = "AGE", p = TRUE
))
adsl_ref <- stats::oneway.test(AGE ~ TRT01A, data = adsl)
adsl_ard <- subset(adsl_p$ard, context == "test")
expect_true(abs(adsl_ard$stat_value[adsl_ard$stat_name == "p.value"] -
  adsl_ref$p.value) <= 1e-10)
expect_true(grepl("not assuming equal variances", adsl_p$meta$footnotes))

# Exact Fisher enumeration is infeasible for this table; the error names the
# remedies, and a seeded simulated p-value matches base R.
set.seed(1)
big <- data.frame(
  arm = sample(c("A", "B", "C"), 600, TRUE),
  r = sample(letters[1:8], 600, TRUE)
)
expect_error(run_test(big, "arm", "r"), "simulate.p.value = TRUE")
simulated <- list(method = "fisher.test", simulate.p.value = TRUE, seed = 7)
set.seed(7)
expect_test(
  run_test(big, "arm", "r", simulated),
  stats::fisher.test(table(big$r, big$arm), simulate.p.value = TRUE)
)
