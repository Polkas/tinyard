dat <- data.frame(
  site = factor(c("East", "West", "West", "West", NA, "NA", "ignored"),
    levels = c("West", "East", "NA", "unused", "ignored")),
  period = c("L:1", "L:1", "L:1", "L:1", "L:1", "L:1", "L:2"),
  arm = factor(c("Overall", "T", "Overall", "T", "Overall", "Overall", NA),
    levels = c("Overall", "T", "empty")),
  sex = factor(rep("F", 7L)),
  x = c(0, 2, 1, 8, NA, -1, 1000),
  response = factor(c("No", "Yes", "Yes", "No", NA, "Yes", "No"))
)

arms <- ard_continuous(dat, c("arm", "sex"), variables = "x")
pooled <- ard_continuous(dat[!is.na(dat$arm), ], variables = "x")
stacked <- bind_ard(arms, pooled, arms)
expect_identical(stacked, bind_ard(arms, pooled))
expect_identical(stacked[seq_len(nrow(arms)), ], arms)
expect_true(all(is.na(stacked$group1[-seq_len(nrow(arms))])))
expect_true(all(is.na(stacked$group2_level[-seq_len(nrow(arms))])))
changed <- pooled
changed$stat_value[1L] <- -1
expect_error(bind_ard(pooled, changed), "differs in stat_value")
changed <- pooled
changed$fmt_fn[1L] <- "decimal"
expect_error(bind_ard(pooled, changed), "differs in fmt_fn")
expect_error(bind_ard(rbind(pooled, pooled)), "duplicate")
expect_error(bind_ard(), "one or more ARDs")

# Replicate the grouped analysis in strata without changing its numeric rows.
by <- c("arm", "sex")
strata <- c("site", "period")
composed <- ard_strata(data = dat, by = by, strata = strata,
  analysis = ard_continuous, variables = "x")
native <- ard_continuous(dat, by, strata, "x")
expect_identical(bind_ard(composed, native), composed)
expect_equal(nrow(composed), nrow(native))
expect_identical(composed, ard_strata(data = dat[7:1, ], by = by,
  strata = strata, analysis = ard_continuous, variables = "x"))
order_rows <- subset(composed, stat_name == "strata_order")
expect_identical(order_rows$strata1_level, c("West", "East", "NA", NA))
expect_identical(order_rows$strata2_level, rep("L:1", 4L))
expect_identical(order_rows$stat_value, as.numeric(1:4))
gap <- data.frame(arm = c("A", "A", "A"), site = c("x", "y", "z"),
  flag = c("Y", NA, "Y"))
gap_ard <- ard_strata(gap, by = "arm", strata = "site",
  analysis = ard_categorical, variables = "flag")
expect_equal(subset(gap_ard, stat_name == "strata_order")$stat_value, c(1, 3))
expect_identical(
  subset(bind_ard(ard_total_n(gap, "arm", "site"), gap_ard),
    stat_name == "strata_order")$strata1_level, c("x", "y", "z")
)
expect_error(ard_strata(gap, by = "arm", strata = "site",
  analysis = ard_ae, population = gap), "separate.*population.*native")
expect_identical(subset(composed, group1_level == "empty" &
  stat_name == "N")$stat_value, rep(0, 4))
expect_true(all(is.na(subset(composed, group1_level == "empty" &
  stat_name == "mean")$stat_value)))
expect_identical(subset(composed, strata1_level == "East" &
  group1_level == "Overall" & stat_name == "mean")$stat_value, 0)

# Pooled means are computed on records, not as the average of arm means.
overall <- ard_strata(data = dat, by = by, strata = strata,
  analysis = ard_continuous, variables = "x", overall = TRUE)
west <- subset(overall, strata1_level == "West" & stat_name == "mean")
expect_identical(west$group1_level, c("Overall", "T", "empty", NA))
expect_identical(west$group2_level, c("F", "F", "F", NA))
expect_equal(west$stat_value, c(1, 5, NA_real_, 11 / 3))
pooled_strata <- subset(overall, is.na(group1) & stat_name == "N")
expect_identical(pooled_strata$stat_value, c(3, 1, 1, 1))
expect_identical(subset(overall, is.na(group1) & stat_name == "n")$stat_value,
  c(3, 1, 1, 0))

layout <- data.frame(variable = "x", label = "Mean", template = "{mean}",
  strata1 = "site", strata1_level = "West",
  strata2 = "period", strata2_level = "L:1")
cells <- data.frame(row = 1L, column = c("control", "treatment", "pooled"),
  blank = FALSE, group1 = c("arm", "arm", NA),
  group1_level = c("Overall", "T", NA), group2 = c("sex", "sex", NA),
  group2_level = c("F", "F", NA))
table <- tbl_from_ard(overall, layout, cells = cells,
  column_labels = c(control = "Arm named Overall", treatment = "T",
    pooled = "Overall"))
expect_identical(table$ard$stat_value, west$stat_value[c(1L, 2L, 4L)])
expect_identical(table$ard$group1_level, c("Overall", "T", NA))

# Forward denominator rules, and use the same eligible records for each run.
counts <- ard_strata(data = dat, analysis = ard_categorical, variables = "response",
  include_na = TRUE, by = "arm", overall = TRUE)
eligible <- dat[!is.na(dat$arm), ]
expect_identical(counts, bind_ard(
  ard_categorical(eligible, by = "arm", variables = "response", include_na = TRUE),
  ard_categorical(eligible, variables = "response", include_na = TRUE)))
expect_equal(subset(counts, is.na(group1) & context == "Yes")$stat_value,
  c(3, 50, 6))
expect_equal(subset(counts, group1_level == "empty" &
  context == "Yes")$stat_value, c(0, NA_real_, 0))

# Keep fixed-layout compatibility when the callback owns the pooling/layout.
summary_data <- dat
levels(summary_data$arm)[1L] <- "Control"
summary <- ard_strata(data = summary_data, by = "arm", strata = "site",
  analysis = function(data, by) {
    ard_summary(data, by = by, variables = "x", overall = TRUE)
  })
expect_identical(tbl_summary(summary)$table_body, tbl_summary(ard_summary(summary_data,
  by = "arm", strata = "site", variables = "x", overall = TRUE))$table_body)

empty <- ard_strata(data = dat[7L, ], by = by, strata = strata,
  analysis = function(...) stop("not called"))
expect_identical(empty, composed[FALSE, ])
expect_identical(bind_ard(empty, pooled)[names(pooled)], pooled)
no_rows <- ard_strata(data = dat, strata = strata,
  analysis = function(data, by) pooled[FALSE, ])
expect_identical(nrow(no_rows), 0L)
expect_error(ard_strata(data = dat, strata = "site",
  analysis = ard_continuous, variables = "x", overall = TRUE), "requires `by`")
expect_error(ard_strata(data = dat, by = "arm", strata = "arm",
  analysis = ard_continuous, variables = "x"), "different columns")
expect_error(ard_strata(data = dat, strata = "site",
  analysis = function(data, by) NULL),
  'In stratum site = "West": .*ARD data frame')
expect_error(ard_strata(data = dat, strata = "site",
  analysis = function(data, by) {
    ard_continuous(data, strata = "period", variables = "x")
  }), "must not return stratum selectors")
expect_error(ard_strata(data = dat, by = "arm", strata = "site",
  analysis = function(data, by) {
    ard_continuous(data, by = "sex", variables = "x")
  }), "supplied `by` columns")
actual <- data.frame(arm = c("A", "B"), cohort = c("C", "D"),
  site = "East", x = c(1, 2))
for (invalid in c("Ghost", NA_character_)) {
  expect_error(ard_strata(actual, by = "arm", strata = "site",
    analysis = function(data, by) {
      ard_custom(data.frame(arm = invalid, m = mean(data$x)),
        by = by, variable = "x", stats = "m")
    }), "group level not available")
}
expect_error(ard_strata(actual, by = c("arm", "cohort"), strata = "site",
  analysis = function(data, by) {
    ard_custom(data.frame(arm = "A", cohort = "D", m = mean(data$x)),
      by = by, variable = "x", stats = "m")
  }), "group tuple not available")
padded <- ard_continuous(actual, by = "arm", variables = "x")[FALSE, ]
expect_identical(
  ard_strata(actual, by = "arm", strata = "site", overall = TRUE,
    analysis = function(data, by) {
      bind_ard(padded, ard_continuous(data, by = by, variables = "x"))
    }),
  ard_strata(actual, by = "arm", strata = "site", overall = TRUE,
    analysis = ard_continuous, variables = "x")
)
expect_error(ard_strata(data = dat, by = "arm", strata = "site", overall = TRUE,
  analysis = function(data, by) {
    if (is.null(by)) return(ard_continuous(data, variables = "x"))
    bind_ard(ard_continuous(data, by = by, variables = "x"),
      ard_continuous(data, variables = "x", conf.level = 0.8))
  }), "different rows")

expect_identical(ard_stack(list(grouped = arms, overall = pooled, repeat_ard = arms)),
  stacked)
expect_error(ard_stack(list()), "list of one or more ARD data frames")
expect_error(ard_stack(arms), "list of one or more ARD data frames")
expect_error(ard_stack(list(arms, stop_call = quote(stop("must not run")))), "ARD 2")
conflict <- pooled
conflict$stat_value[1L] <- conflict$stat_value[1L] + 1
expect_error(ard_stack(list(pooled, conflict)), "differs in stat_value")
