production <- ard_continuous(data.frame(x = c(1, 2, 6)), variables = "x")
reference <- production[c(
  "group_var", "group_level", "strata_var", "strata_level", "variable",
  "context", "stat_name", "stat_value"
)]
clean <- compare_ard(production, reference[rev(seq_len(nrow(reference))), ])
expect_true(all(vapply(clean[1:3], nrow, integer(1)) == 0L))
expect_true(clean$ok)
expect_identical(compare_ard(production[FALSE, ], reference)$missing, reference)

actual <- reference[reference$stat_name != "max", ]
actual$stat_value[actual$stat_name == "mean"] <- 4
actual$stat_value[actual$stat_name == "min"] <- 1 + 1e-11
extra <- actual[1L, ]
extra$stat_name <- "extra"
diff <- compare_ard(rbind(actual, extra), reference)
expect_identical(diff$missing$stat_name, "max")
expect_identical(diff$extra$stat_name, "extra")
expect_identical(diff$changed[c("stat_name", "actual", "expected")],
  data.frame(stat_name = "mean", actual = 4, expected = 3)
)
strict <- compare_ard(actual, reference, tolerance = 0)
expect_true(setequal(strict$changed$stat_name, c("mean", "min")))

edge <- data.frame(
  group_var = c(NA, "NA", rep("arm", 5L)),
  group_level = c(rep("Overall", 5L), "A\rb", "A"),
  strata_var = c(rep(NA_character_, 5L), "site", "site"),
  strata_level = c(rep(NA_character_, 5L), NA_character_, "North"),
  variable = c(rep("x", 5L), "c", "b\rc"), context = "variable",
  stat_name = c("n", "n", "missing", "infinite", "undefined", "p", "p"),
  stat_value = c(1, 2, NA_real_, Inf, NaN, 3, 4)
)
qc <- edge[nrow(edge):1L, ]
expect_identical(nrow(compare_ard(edge, qc)$changed), 0L)
qc$stat_value[qc$stat_name == "undefined"] <- NA_real_
qc$stat_value[qc$stat_name == "infinite"] <- -Inf
qc$stat_value[qc$group_var %in% "NA"] <- 1
expect_identical(
  compare_ard(edge, qc)$changed$stat_name, c("n", "infinite", "undefined")
)
large <- transform(edge[1L, ], stat_value = .Machine$integer.max)
small <- transform(large, stat_value = -.Machine$integer.max)
expect_identical(compare_ard(large, small)$changed$stat_name, "n")

expect_error(compare_ard(rbind(edge, edge[1L, ]), qc), "must be unique")
expect_error(compare_ard(edge, transform(qc, variable = NA_character_)),
  "must not be missing"
)
bad_strata <- edge
bad_strata$strata_level[1L] <- "North"
expect_error(compare_ard(bad_strata, qc), "strata_var and strata_level")
expect_error(compare_ard(edge, qc[-1L]), "missing required columns")
expect_error(compare_ard(edge, qc, tolerance = -1), "nonnegative")

# difference column, ok flag, and relative tolerance
expect_identical(diff$changed$difference, 1)
expect_false(diff$ok)
expect_identical(names(diff), c("missing", "extra", "changed", "ok"))
big <- transform(reference, stat_value = stat_value * 1e12)
near <- transform(big, stat_value = stat_value * (1 + 1e-13))
expect_false(compare_ard(near, big)$ok)
expect_true(compare_ard(near, big, tolerance = 1e-12, relative = TRUE)$ok)
expect_false(compare_ard(near, big, tolerance = 1e-14, relative = TRUE)$ok)
zero <- transform(reference[1L, ], stat_value = 0)
expect_false(compare_ard(transform(zero, stat_value = 1e-300), zero,
  relative = TRUE)$ok)
expect_error(compare_ard(edge, qc, relative = NA), "TRUE or FALSE")
expect_identical(names(compare_ard(edge, qc)$changed),
  c(names(edge)[1:7], "actual", "expected", "difference"))

# CSV readers return all-missing text columns as logical NA.
csv_like <- reference
csv_like$group_var <- NA
csv_like$strata_var <- NA
csv_like$strata_level <- NA
expect_true(compare_ard(csv_like, reference)$ok)
csv_like$stat_value <- NA
expect_identical(nrow(compare_ard(csv_like, reference)$changed),
  nrow(reference))
expect_error(compare_ard(transform(reference, variable = 1), reference),
  "key columns must be character vectors; not character: variable")
expect_error(compare_ard(transform(reference, stat_value = "1"), reference),
  "numeric stat_value vector, not character")

# A table object gets a hint; its $ard has no layout rows.
qc_tab <- tbl_summary(ard_summary(adsl, by = "TRT01A", variables = "AGE"))
expect_error(compare_ard(qc_tab, reference), "pass `x\\$ard`")
full <- ard_summary(adsl, by = "TRT01A", variables = "AGE")
layout <- compare_ard(qc_tab$ard, full)
expect_true(nrow(layout$missing) > 0L)
is_layout <- function(x) {
  x$variable == "design" | (is.na(x$group_var) & is.na(x$group_level) &
    x$stat_name %in% c("order", "continuous"))
}
expect_true(all(is_layout(layout$missing)))
expect_true(compare_ard(qc_tab$ard, full[!is_layout(full), ])$ok)
expect_error(compare_ard(rbind(edge, edge[1L, ]), qc),
  "1 duplicated, including \\(group_var = NA, group_level = \"Overall\"")
