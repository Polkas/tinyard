production <- ard_continuous(data.frame(x = c(1, 2, 6)), variables = "x")
reference <- production[c(
  "group_var", "group_level", "strata_var", "strata_level", "variable",
  "context", "stat_name", "stat_value"
)]
clean <- compare_ard(production, reference[rev(seq_len(nrow(reference))), ])
expect_true(all(vapply(clean, nrow, integer(1)) == 0L))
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
