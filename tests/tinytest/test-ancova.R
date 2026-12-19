library(tinyard)

dat <- expand.grid(
  arm = factor(c("B", "A", "C"), levels = c("B", "A", "C")),
  id = seq_len(8L)
)
dat$x <- dat$id + c(B = 0, A = 1, C = -1)[dat$arm]
# Unbalanced site with an unused level: proportions differ from 1/2.
dat$site <- factor(ifelse(dat$id %% 3L == 0L | (dat$arm == "C" & dat$id < 4L),
  "South", "North"), levels = c("North", "South", "Unused"))
dat$y <- 5 + c(B = 2, A = 0, C = -1)[dat$arm] + 0.6 * dat$x +
  c(North = 1.5, South = -0.8)[dat$site] + sin(seq_len(nrow(dat)) * 1.3)
dat$z <- cos(seq_len(nrow(dat)))
dat$y[2L] <- NA_real_
dat$x[5L] <- NA_real_
dat$site[12L] <- NA
dat$arm[20L] <- NA
dat$z[c(1L, 4L)] <- NA_real_
attr(dat$z, "label") <- "Z score"

level <- 0.9
cc <- dat[complete.cases(dat[c("y", "arm", "x", "site")]), ]
cc$site <- droplevels(cc$site)
fit <- stats::lm(y ~ arm + x + site, data = cc)
V <- stats::vcov(fit)
df <- stats::df.residual(fit)
critical <- stats::qt((1 + level) / 2, df)

# One value per group (several groups, one stat) or per stat (one group).
value <- function(ard, group, context, stat, variable = "y") {
  keys <- data.frame(group = group, stat = stat)
  i <- match(paste(keys$group, keys$stat, sep = "\r"),
    paste(ard$group1_level, ard$stat_name, sep = "\r")[
      ard$variable == variable & ard$context == context])
  expect_false(anyNA(i))
  ard$stat_value[ard$variable == variable & ard$context == context][i]
}

# LS means: average predict() over the reference grid (x at its analysis-set
# mean), weighting site levels equally or by observed proportions.
site_w <- list(
  equal = c(North = 0.5, South = 0.5),
  proportional = c(table(cc$site) / nrow(cc))
)
lsmeans <- list()
for (w in names(site_w)) {
  res <- ard_ancova(dat, by = "arm", response = "y",
    covariates = c("x", "site"), reference = "A",
    weights = w, conf.level = level)
  context <- paste0("ancova:lsmean:", w)
  lsmeans[[w]] <- value(res, levels(cc$arm), context, "estimate")
  for (arm in levels(cc$arm)) {
    grid <- data.frame(arm = factor(arm, levels(cc$arm)), x = mean(cc$x),
      site = factor(names(site_w[[w]]), levels(cc$site)))
    L <- colSums(site_w[[w]] * stats::model.matrix(
      stats::delete.response(stats::terms(fit)), grid,
      contrasts.arg = fit$contrasts))
    est <- sum(site_w[[w]] * stats::predict(fit, grid))
    se <- sqrt(drop(L %*% V %*% L))
    expect_equal(
      value(res, arm, context, c("n", "estimate", "std.error", "conf.low",
        "conf.high", "conf.level", "parameter")),
      c(sum(cc$arm == arm), est, se, est - critical * se, est + critical * se,
        level, df), tolerance = 1e-10)
  }
  if (w == "equal") equal_res <- res else prop_res <- res
}
expect_true(max(abs(lsmeans$equal - lsmeans$proportional)) > 1e-3)

# Differences are invariant to the weighting.
diff_rows <- function(ard) ard[ard$context == "ancova:difference", ]
expect_identical(diff_rows(equal_res), diff_rows(prop_res))

# Differences equal treatment coefficients with the reference first.
cc_a <- transform(cc, arm = stats::relevel(arm, "A"))
fit_a <- stats::lm(y ~ arm + x + site, data = cc_a)
coefs <- stats::coef(summary(fit_a))
ci <- stats::confint(fit_a, level = level)
expect_identical(
  unique(equal_res$group1_level[equal_res$context == "ancova:difference"]),
  c("B", "C"))
for (arm in c("B", "C")) {
  term <- paste0("arm", arm)
  expect_equal(
    value(equal_res, arm, "ancova:difference",
      c("estimate", "std.error", "conf.low", "conf.high", "conf.level",
        "parameter", "statistic", "p.value")),
    unname(c(coefs[term, 1:2], ci[term, ], level, df, coefs[term, 3:4])),
    tolerance = 1e-10)
}

# Overall F test against anova(reduced, full).
aov <- stats::anova(stats::lm(y ~ x + site, data = cc), fit)
test <- equal_res[equal_res$context == "ancova:test", ]
expect_true(all(test$group1 == "arm" & is.na(test$group1_level)))
expect_identical(test$stat_name,
  c("p.value", "statistic", "parameter_1", "parameter_2"))
expect_identical(test$stat_label, c("p-value", "F", "num df", "denom df"))
expect_equal(test$stat_value,
  c(aov[["Pr(>F)"]][2L], aov$F[2L], aov$Df[2L], aov$Res.Df[2L]),
  tolerance = 1e-10)

# Describe: per-arm n/mean/sd over the analysis set, ignoring NA in the
# described column without shrinking the analysis set.
described <- ard_ancova(dat, by = "arm", response = "y",
  covariates = c("x", "site"),
  describe = c("z", Outcome = "y"))
desc <- described[described$context == "ancova:descriptive", ]
expect_identical(unique(desc$variable_label), c("Z score", "Outcome"))
for (arm in levels(cc$arm)) {
  z <- cc$z[cc$arm == arm & !is.na(cc$z)]
  expect_equal(value(described, arm, "ancova:descriptive",
    c("n", "mean", "sd"), "z"), c(length(z), mean(z), stats::sd(z)),
    tolerance = 1e-10)
}
expect_identical(value(described, levels(cc$arm), "ancova:lsmean:equal", "n"),
  as.numeric(table(cc$arm)))
expect_true(sum(value(described, levels(cc$arm), "ancova:descriptive", "n",
  "z")) < nrow(cc))
expect_false(any(grepl("^strata", names(equal_res))))
expect_identical(anyDuplicated(described[c("group1", "group1_level",
  "variable", "context", "stat_name")]), 0L)

# Visits: one independent fit per level, keyed by strata.
two <- rbind(transform(dat, visit = "Week 2"),
  transform(dat, visit = "Week 1", y = y + dat$x^2 / 10))
two$visit <- factor(two$visit, levels = c("Week 1", "Week 2", "Week 9"))
by_visit <- ard_ancova(two, by = "arm", response = "y", strata = "visit",
  covariates = c("x", "site"),
  describe = c(Z = "z"))
expect_identical(unique(by_visit$strata1_level), c("Week 1", "Week 2"))
expect_true(all(by_visit$strata1 == "visit"))
for (v in c("Week 1", "Week 2")) {
  single <- ard_ancova(two[two$visit == v, ], by = "arm", response = "y",
    covariates = c("x", "site"),
    describe = c(Z = "z"))
  part <- by_visit[by_visit$strata1_level == v &
    by_visit$context != "design:strata", ]
  single$strata1 <- "visit"
  single$strata1_level <- v
  rownames(part) <- NULL
  expect_identical(part, single[names(part)])
}
two_bad <- two
two_bad$arm[two_bad$visit == "Week 2"] <- "B"
expect_error(ard_ancova(two_bad, by = "arm", response = "y",
  covariates = "x", strata = "visit"),
  "In stratum visit = \"Week 2\": .*two observed treatment arms")
two_bad <- two
two_bad$arm[two_bad$visit == "Week 2" & two_bad$arm %in% "A"] <- "B"
expect_error(ard_ancova(two_bad, by = "arm", response = "y",
  covariates = "x", reference = "A", strata = "visit"),
  "In stratum visit = \"Week 2\": `reference` arm \"A\"")
two_missing <- rbind(transform(two, visit = as.character(visit)),
  transform(dat, visit = NA_character_))
missing_stratum <- ard_ancova(two_missing, by = "arm", response = "y",
  covariates = "x", strata = "visit")
expect_true(anyNA(missing_stratum$strata1_level))

# Default reference is the first observed arm; unadjusted LS means are raw means.
raw_cc <- dat[!is.na(dat$y) & !is.na(dat$arm), ]
raw <- ard_ancova(dat, by = "arm", response = "y")
expect_identical(
  unique(raw$group1_level[raw$context == "ancova:difference"]),
  c("A", "C"))
expect_equal(value(raw, levels(raw_cc$arm), "ancova:lsmean:equal", "estimate"),
  as.vector(tapply(raw_cc$y, raw_cc$arm, mean)), tolerance = 1e-10)

# Errors.
bad <- dat
bad$alias <- as.character(bad$arm)
expect_error(ard_ancova(bad, by = "arm", response = "y",
  covariates = "alias"), "full-rank")
expect_error(ard_ancova(dat[dat$arm %in% "A", ], by = "arm", response = "y"),
  "two observed treatment arms")
expect_error(ard_ancova(dat, by = "arm", response = "y",
  reference = "missing"), "reference")
expect_error(ard_ancova(dat[4:6, ], by = "arm", response = "y"),
  "positive residual degrees of freedom")
bad <- dat
bad$x[1L] <- Inf
expect_error(ard_ancova(bad, by = "arm", response = "y", covariates = "x"),
  "`x` must be finite")
bad <- dat
bad$y <- 2 * bad$x
expect_error(ard_ancova(bad, by = "arm", response = "y", covariates = "x"),
  "residual variance")
expect_error(ard_ancova(dat, by = "arm", response = "y",
  weights = "observed"), "weights")
expect_error(ard_ancova(dat, by = "arm", response = "y",
  weights = c("equal", "equal")),
  "weights")
expect_error(ard_ancova(dat, by = "arm", response = "y",
  describe = c(a = "z", b = "z")),
  "describe")
bad <- dat
levels(bad$arm)[1L] <- "B vs A"
literal_arm <- ard_ancova(bad, by = "arm", response = "y", reference = "A")
expect_true("B vs A" %in% subset(literal_arm,
  context == "ancova:difference")$group1_level)
expect_error(ard_ancova(dat, by = "arm", response = "y", conf.level = 1),
  "conf.level")

# A scalar non-character reference is matched as text (numeric `by`).
num <- transform(raw_cc, dose = c(B = 1, A = 2, C = 3)[as.character(arm)])
num_res <- ard_ancova(num, by = "dose", response = "y", reference = 2)
expect_identical(
  unique(num_res$group1_level[num_res$context == "ancova:difference"]),
  c("1", "3"))
expect_error(ard_ancova(num, by = "dose", response = "y", reference = NA),
  "reference")
expect_error(ard_ancova(num, by = "dose", response = "y",
  reference = c(1, 2)), "reference")

# Two unbalanced categorical covariates (character, logical), a numeric
# covariate, and unbalanced arms.
n2 <- 41L
mix <- data.frame(
  trt = factor(rep(c("P", "L", "H"), c(11L, 13L, 17L)),
    levels = c("P", "L", "H")),
  f = c("a", "b", "c")[(seq_len(n2) * 7L) %% 5L %% 3L + 1L],
  g = (seq_len(n2) %% 4L) == 0L,
  w = cos(seq_len(n2) * 0.7) * 3
)
mix$y <- c(P = 0, L = 1, H = 2.5)[as.character(mix$trt)] + 0.4 * mix$w +
  c(a = 0, b = 1.2, c = -0.7)[mix$f] + 0.9 * mix$g + sin(seq_len(n2) * 2.1)
mfit <- stats::lm(y ~ trt + f + g + w, data = mix)
mterms <- stats::delete.response(stats::terms(mfit))
mrow <- function(newdata) {
  colMeans(stats::model.matrix(mterms, newdata, xlev = mfit$xlevels,
    contrasts.arg = mfit$contrasts))
}
for (w in c("equal", "proportional")) {
  res <- ard_ancova(mix, by = "trt", response = "y",
    covariates = c("f", "g", "w"), weights = w)
  for (arm in levels(mix$trt)) {
    newdata <- if (w == "equal") {
      expand.grid(trt = factor(arm, levels(mix$trt)), f = c("a", "b", "c"),
        g = c(FALSE, TRUE), w = mean(mix$w), stringsAsFactors = FALSE)
    } else {
      transform(mix, trt = factor(arm, levels(mix$trt)))
    }
    L <- mrow(newdata)
    expect_equal(
      value(res, arm, paste0("ancova:lsmean:", w), c("estimate", "std.error"),
        variable = "y"),
      c(mean(stats::predict(mfit, newdata)),
        sqrt(drop(L %*% stats::vcov(mfit) %*% L))),
      tolerance = 1e-10)
  }
}

# Layout rows store arm order, analysis-set N and the explicit reference,
# per visit stratum, so displays never parse "<arm> vs <reference>" labels.
design_rows <- function(x, stat) {
  rows <- x[x$context == "design:group" & x$stat_name == stat, ]
  strata <- if ("strata1_level" %in% names(rows)) rows$strata1_level else
    rep(NA_character_, nrow(rows))
  stats::setNames(rows$stat_value, paste(strata, rows$group1_level))
}
expect_true(all(num_res$variable[num_res$context == "design:group"] ==
  "design"))
expect_identical(design_rows(num_res, "reference"),
  c("NA 1" = 0, "NA 2" = 1, "NA 3" = 0))
expect_identical(design_rows(num_res, "order"),
  c("NA 1" = 1, "NA 2" = 2, "NA 3" = 3))
expect_identical(unname(design_rows(num_res, "N")),
  num_res$stat_value[num_res$context == "ancova:lsmean:equal" &
    num_res$stat_name == "n"])
expect_identical(design_rows(raw, "reference"),
  c("NA B" = 1, "NA A" = 0, "NA C" = 0))
visit_ref <- ard_ancova(two, by = "arm", response = "y", covariates = "x",
  reference = "A", strata = "visit")
expect_identical(design_rows(visit_ref, "reference"),
  c("Week 1 B" = 0, "Week 1 A" = 1, "Week 1 C" = 0,
    "Week 2 B" = 0, "Week 2 A" = 1, "Week 2 C" = 0))
info <- subset(visit_ref, context == "design:group" & stat_name == "reference")
expect_identical(info$group1_level[info$stat_value == 1], c("A", "A"))
expect_identical(info$strata1_level, rep(c("Week 1", "Week 2"), each = 3L))

# Stratum and describe orders are stored as layout rows.
ordered <- ard_ancova(two, by = "arm", response = "y", covariates = "x",
  strata = "visit",
  describe = c(Z = "z", X = "x"))
strata_rows <- ordered[ordered$context == "design:strata", ]
expect_identical(strata_rows$strata1_level, c("Week 1", "Week 2"))
expect_identical(strata_rows$stat_name, rep("strata_order", 2L))
expect_true(all(is.na(strata_rows$group1) & is.na(strata_rows$group1_level)))
var_rows <- ordered[ordered$context == "design:variable", ]
expect_identical(var_rows$variable, rep(c("z", "x"), 2L))
expect_identical(var_rows$stat_label, rep(c("Z", "X"), 2L))
expect_identical(var_rows$stat_value, rep(c(1, 2), 2L))
info <- subset(ordered, context == "design:group" & stat_name == "order")
expect_identical(unique(info$strata1_level), c("Week 1", "Week 2"))
expect_identical(info$group1_level, rep(c("B", "A", "C"), 2L))
expect_identical(tbl_ancova(ordered[nrow(ordered):1, ])$table_body,
  tbl_ancova(ordered)$table_body)
expect_false(any(ard_ancova(dat, by = "arm", response = "y")$context ==
  "design:strata"))
