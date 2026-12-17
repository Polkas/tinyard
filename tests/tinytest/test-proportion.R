successes <- c(0, 1, 5, 10)
trials <- c(10, 10, 10, 10)
level <- 0.9

# Wilson matches the base-R score interval without continuity correction.
wilson <- binom_interval(successes, trials, level, method = "wilson")
expect_identical(
  names(wilson),
  c("successes", "trials", "estimate", "conf.low", "conf.high",
    "conf.level", "method")
)
expect_identical(wilson$estimate, successes / trials)
expect_identical(wilson$conf.level, rep(level, length(successes)))
expect_identical(wilson$method, rep("wilson", length(successes)))
endpoints <- binom_interval(c(0, 10), c(10, 10), method = "wilson")
expect_identical(endpoints$conf.low[[1L]], 0)
expect_identical(endpoints$conf.high[[2L]], 1)
expect_true(all(endpoints$conf.low >= 0 & endpoints$conf.high <= 1))
for (i in seq_along(successes)) {
  reference <- stats::prop.test(successes[[i]], trials[[i]],
    conf.level = level, correct = FALSE
  )$conf.int
  expect_true(max(abs(unlist(wilson[i, c("conf.low", "conf.high")]) -
    reference)) <= 1e-10)
}

# Exact limits match Clopper-Pearson intervals from binom.test().
exact <- binom_interval(successes, trials, level, method = "exact")
for (i in seq_along(successes)) {
  reference <- stats::binom.test(successes[[i]], trials[[i]],
    conf.level = level
  )$conf.int
  expect_true(max(abs(unlist(exact[i, c("conf.low", "conf.high")]) -
    reference)) <= 1e-10)
}
expect_identical(exact$method, rep("exact", length(successes)))

# Missing counts remain unavailable; a zero denominator is not a zero rate.
edge <- binom_interval(c(0, NA, 1), c(0, 4, NA))
expect_identical(edge$estimate, c(NA_real_, NA_real_, NA_real_))
expect_true(all(is.na(edge$conf.low)) && all(is.na(edge$conf.high)))
expect_identical(as.numeric(edge$trials), c(0, 4, NA_real_))
expect_error(binom_interval(1, 0), "must not exceed")
expect_error(binom_interval(1.5, 2), "whole numbers")
expect_error(binom_interval(-1, 2), "whole numbers")
expect_error(binom_interval(3, 2), "must not exceed")
expect_error(binom_interval(1, c(2, 3)), "equal lengths")
expect_error(binom_interval(1, 2, conf.level = 1), "between 0 and 1")
expect_error(binom_interval(1, 2, method = "wald"), "either")
