library(tinyard)

d <- expand.grid(model = -2:2, arm = c("A", "B"), block = 1:6)
d$score <- 1.24 + 0.63 * d$model - 0.83 * (d$arm == "B") +
  0.12 * d$model * (d$arm == "B") + sin(seq_len(nrow(d)))
d$event <- as.integer(d$block <= 2L + (d$arm == "B") +
  (d$model > 0) - (d$model == -2))
d[["dose : mg"]] <- d$model^2 + d$block / 4
d$copy <- d$model
d$model[3L] <- NA

linear <- stats::lm(score ~ model * arm + `dose : mg` + copy, d,
  subset = block < 6, na.action = stats::na.exclude, weights = block
)
logistic <- stats::glm(event ~ model + arm + copy, family = stats::binomial(),
  data = d, subset = block < 6, na.action = stats::na.exclude
)

# Reject out-of-scope fits.
expect_error(ard_model(list(linear)), "fitted")
expect_error(ard_model(stats::aov(score ~ arm, d)), "fitted")
expect_error(ard_model(stats::lm(cbind(score, event) ~ arm, d)), "fitted")
expect_error(ard_model(stats::glm(event ~ arm, data = d)), "binomial family and logit link")
probit <- stats::glm(event ~ arm, family = stats::binomial("probit"), data = d)
expect_error(ard_model(probit), "binomial family and logit link")
weighted <- stats::glm(event ~ arm, family = stats::binomial(),
  data = d, weights = block
)
expect_error(ard_model(weighted), "unit prior weights")
grouped <- stats::glm(cbind(event, 2L - event) ~ arm,
  family = stats::binomial(), data = d
)
expect_error(ard_model(grouped), "unit prior weights")
unconverged <- logistic
unconverged$converged <- FALSE
expect_error(ard_model(unconverged), "converged")
expect_error(ard_model(stats::lm(score ~ model, d[1:2, ])), "residual degrees")
expect_error(ard_model(linear, conf.level = 1), "conf.level")

check_ard <- function(ard, fit, context, ci, level, n,
                      labels = names(stats::coef(fit))) {
  expect_identical(names(ard), names(ard_continuous(d, variables = "score")))
  expect_identical(class(ard), "data.frame")
  expect_identical(typeof(ard$stat_value), "double")
  expect_true(all(vapply(ard[setdiff(names(ard), "stat_value")],
    is.character, logical(1)
  )))
  expect_false(any(grepl("^(group|strata)", names(ard))))
  key <- c("variable", "context", "stat_name")
  expect_identical(anyDuplicated(ard[key]), 0L)

  co <- ard[ard$context == context, ]
  cf <- stats::coef(fit)
  se <- sqrt(diag(stats::vcov(fit)))
  p <- stats::coef(summary(fit))[, 4L]
  terms <- names(cf)
  expect_identical(unique(co$variable), terms)
  expect_identical(co$variable_label, labels[match(co$variable, terms)])
  expected <- cbind(
    estimate = cf, std.error = se[terms], p.value = p[terms],
    conf.low = ci[terms, 1L], conf.high = ci[terms, 2L], conf.level = level
  )
  expect_identical(nrow(co), length(expected))
  expect_identical(unique(co$stat_name), colnames(expected))
  for (stat in colnames(expected)) {
    rows <- co[co$stat_name == stat, ]
    i <- match(terms, rows$variable)
    expect_equal(rows$stat_value[i], unname(expected[, stat]), tolerance = 1e-10)
  }
  # P-values carry the bounded p-value format; other coefficient results do not.
  expect_identical(co$fmt_fn,
    ifelse(co$stat_name == "p.value", "pvalue", "decimal"))
  # Aliased terms keep explicit missing rows; the confidence level is still
  # recorded.
  aliased <- co[co$variable %in% names(cf)[is.na(cf)], ]
  expect_true(all(is.na(aliased$stat_value[aliased$stat_name != "conf.level"])))
  expect_true(all(aliased$stat_value[aliased$stat_name == "conf.level"] == level))

  gof <- subset(ard, context == "model:gof")
  expect_true(all(gof$variable == "model"))
  expect_identical(gof$stat_name, c("nobs", "AIC", "BIC", "logLik"))
  expect_true(all(is.finite(gof$stat_value)))
  expect_equal(gof$stat_value, c(
    stats::nobs(fit), stats::AIC(fit), stats::BIC(fit),
    as.numeric(stats::logLik(fit))
  ), tolerance = 1e-10)
  expect_identical(gof$stat_value[gof$stat_name == "nobs"], n)
  # Design rows give the term display order and labels (fit order).
  design <- subset(ard, context == "design:variable")
  expect_identical(design$variable, names(stats::coef(fit)))
  expect_identical(design$stat_label, labels)
  expect_identical(design$stat_name, rep("order", nrow(design)))
  expect_identical(design$stat_value, as.double(seq_len(nrow(design))))
  expect_equal(nrow(ard), nrow(co) + nrow(gof) + nrow(design))
}

level <- 0.9
expect_identical(names(stats::coef(linear))[is.na(stats::coef(linear))], "copy")
expect_identical(names(stats::coef(logistic))[is.na(stats::coef(logistic))], "copy")
# Count the fitted subset after NA exclusion, not the input data.
check_ard(ard_model(linear, conf.level = level), linear,
  "model:coefficient:response:student-t",
  stats::confint(linear, level = level), level, n = 49,
  labels = c("(Intercept)", "model", "arm: B", "`dose : mg`", "copy", "model:armB")
)

# Compare to unexponentiated estimates and a normal interval using the
# fitted covariance, not to the GLM profiling used by stats::confint().
wald95 <- function(fit) {
  stats::coef(fit) + sqrt(diag(stats::vcov(fit))) %o% stats::qnorm(c(0.025, 0.975))
}
check_ard(ard_model(logistic), logistic,
  "model:coefficient:log-odds:wald-normal", wald95(logistic), 0.95, n = 49,
  labels = c("(Intercept)", "model", "arm: B", "copy")
)

# A logical response defined inline keeps the fit's own finite statistics.
itt <- subset(adsl, ITTFL == "Y")
inline <- stats::glm(I(AGE > 75) ~ TRT01A + SEX,
  family = stats::binomial(), data = itt
)
check_ard(ard_model(inline), inline,
  "model:coefficient:log-odds:wald-normal", wald95(inline), 0.95,
  n = as.double(nrow(itt)),
  labels = c("(Intercept)", "TRT01A: Xanomeline Low Dose",
    "TRT01A: Xanomeline High Dose", "SEX: M")
)
expect_identical(tbl_model(ard_model(inline))$table_body$label,
  c("(Intercept)", "TRT01A: Xanomeline Low Dose",
    "TRT01A: Xanomeline High Dose", "SEX: M"))

# A saved model matrix is sufficient even when the model frame was omitted.
with_matrix <- stats::glm(event ~ arm * model, family = stats::binomial(),
  data = d, model = FALSE, x = TRUE)
matrix_labels <- unique(subset(ard_model(with_matrix),
  context == "model:coefficient:log-odds:wald-normal",
  select = c("variable", "variable_label")))
expect_identical(matrix_labels$variable_label,
  c("(Intercept)", "arm: B", "model", "armB:model"))

# Logical predictors and factor models without an intercept have level labels.
logical_data <- transform(d, flag = block %% 2L == 0L)
logical_fit <- stats::glm(event ~ flag, family = stats::binomial(),
  data = logical_data)
expect_identical(unique(subset(ard_model(logical_fit),
  variable == "flagTRUE" & context == "model:coefficient:log-odds:wald-normal"
)$variable_label), "flag: TRUE")
no_intercept <- stats::glm(event ~ 0 + arm, family = stats::binomial(),
  data = d)
expect_identical(unique(subset(ard_model(no_intercept),
  context == "model:coefficient:log-odds:wald-normal")$variable_label),
  c("arm: A", "arm: B"))

# Do not depend on original data when neither a frame nor matrix was saved.
without_data <- local({
  input <- d
  stats::glm(event ~ arm, family = stats::binomial(),
    data = input, model = FALSE, x = FALSE)
})
expect_identical(unique(subset(ard_model(without_data),
  variable == "armB")$variable_label), "armB")

# A sum-contrast coefficient is not a treatment-level indicator, even when
# its suffix happens to be the name of a level.
sum_data <- transform(d, group = factor(arm, levels = c("A", "B"),
  labels = c("1", "2")))
sum_fit <- stats::glm(event ~ group, data = sum_data,
  family = stats::binomial(), contrasts = list(group = "contr.sum"))
expect_identical(unique(subset(ard_model(sum_fit),
  variable == "group1")$variable_label), "group1")

# A transformed term remains named as a coefficient, not as a main effect.
transformed <- stats::glm(event ~ factor(arm), data = d,
  family = stats::binomial())
expect_identical(unique(subset(ard_model(transformed),
  variable == "factor(arm)B")$variable_label), "factor(arm)B")

# Distinct design columns can have the same raw coefficient name. Fail
# rather than guess which column a result belongs to.
ambiguous <- stats::lm(score ~ arm + armB, transform(d, armB = model))
expect_error(ard_model(ambiguous), "unique, nonempty coefficient names")
