diff_value <- function(x, comparison, variable, context, stat) {
  ard <- x$ard
  value <- ard$stat_value[ard$group_level %in% comparison &
    ard$variable == variable &
    ard$context == context & ard$stat_name == stat]
  expect_identical(length(value), 1L)
  value
}
wald <- function(n1, N1, n0, N0, level = 0.95) {
  p1 <- n1 / N1
  p0 <- n0 / N0
  z <- qnorm(1 - (1 - level) / 2)
  half <- z * sqrt(p1 * (1 - p1) / N1 + p0 * (1 - p0) / N0)
  100 * c(p1 - p0, p1 - p0 - half, p1 - p0 + half)
}
newcombe <- function(n1, N1, n0, N0, level = 0.95) {
  z <- qnorm(1 - (1 - level) / 2)
  wilson <- function(n, N) {
    p <- n / N
    center <- (p + z^2 / (2 * N)) / (1 + z^2 / N)
    half <- z * sqrt(p * (1 - p) / N + z^2 / (4 * N^2)) /
      (1 + z^2 / N)
    c(p = p, low = max(0, center - half), high = min(1, center + half))
  }
  arm1 <- wilson(n1, N1)
  arm0 <- wilson(n0, N0)
  delta <- arm1[["p"]] - arm0[["p"]]
  100 * c(
    delta,
    delta - sqrt((arm1[["p"]] - arm1[["low"]])^2 +
      (arm0[["high"]] - arm0[["p"]])^2),
    delta + sqrt((arm1[["high"]] - arm1[["p"]])^2 +
      (arm0[["p"]] - arm0[["low"]])^2)
  )
}
near <- function(actual, reference) {
  expect_true(all(abs(actual - reference) <= 1e-10))
}

# Newcombe intervals use Wilson score limits and retain p1-p0 as the
# percentage-point estimate, including sparse and boundary cells.
boundary <- data.frame(
  arm = factor(c("A", "A", "A", "B", "B"), levels = c("A", "B", "Empty")),
  response = factor(c("No", "No", NA, "Yes", "Yes"), levels = c("Yes", "No"))
)
newcombe_tab <- tbl_summary(
  ard_summary(boundary, by = "arm", difference = TRUE, method = "newcombe")
)
for (category in c("Yes", "No")) {
  counts <- c(
    A = sum(boundary$arm == "A" & boundary$response == category, na.rm = TRUE),
    B = sum(boundary$arm == "B" & boundary$response == category, na.rm = TRUE)
  )
  denominators <- c(
    A = sum(boundary$arm == "A" & !is.na(boundary$response), na.rm = TRUE),
    B = sum(boundary$arm == "B" & !is.na(boundary$response), na.rm = TRUE)
  )
  actual <- vapply(c("estimate", "conf.low", "conf.high"), function(s) {
    diff_value(newcombe_tab, "B vs A", "response",
      paste0("difference:", category), s)
  }, numeric(1))
  near(actual, newcombe(counts[["B"]], denominators[["B"]],
    counts[["A"]], denominators[["A"]]))
}
expect_identical(
  diff_value(newcombe_tab, "B vs A", "response", "difference:Yes", "estimate"),
  100
)
expect_true(diff_value(newcombe_tab, "B vs A", "response",
  "difference:Yes", "conf.low") < 100)
expect_identical(
  newcombe_tab$ard$stat_label[newcombe_tab$ard$context == "difference:Yes" &
    newcombe_tab$ard$stat_name == "estimate"][[1L]],
  "Newcombe hybrid score risk difference (percentage points)"
)
expect_true(any(grepl("Newcombe hybrid score", newcombe_tab$meta$footnotes,
  fixed = TRUE)))
empty_newcombe <- newcombe_tab$ard[
  newcombe_tab$ard$group_level == "Empty vs A" &
    newcombe_tab$ard$context == "difference:Yes" &
    newcombe_tab$ard$stat_name %in% c("estimate", "conf.low", "conf.high"), ]
expect_true(all(is.na(empty_newcombe$stat_value)))
expect_identical(
  newcombe_tab$table_body$diff_3[newcombe_tab$table_body$row_type == "level"],
  c("NE", "NE")
)

# Nonalphabetical arms, an empty arm, and missing responses.
dat <- data.frame(
  arm = factor(
    c(
      "Pbo", "Low", "High", "Pbo", "Low", "High", "Pbo", "Low",
      "High", "Pbo", "Low", NA
    ),
    levels = c("Pbo", "Low", "High", "Empty")
  ),
  score = c(3, 5, 9, 4, NA, 12, 8, 7, 10, 6, 2, -Inf),
  resp = factor(c(
    "Yes", "No", "Yes", NA, "Yes", "Yes", "No", "Yes", "No",
    "No", "Yes", "Yes"
  ))
)
tab <- tbl_summary(ard_summary(dat, by = "arm", difference = TRUE,
  conf.level = 0.9, method = "wald"))
arms <- split(dat$score, dat$arm)
stats_of <- function(x, ref) {
  t <- t.test(x, ref, conf.level = 0.9)
  c(unname(t$estimate[[1L]] - t$estimate[[2L]]), t$conf.int)
}
for (arm in c("Low", "High")) {
  comparison <- paste(arm, "vs Pbo")
  near(vapply(c("estimate", "conf.low", "conf.high"), function(s) {
    diff_value(tab, comparison, "score", "difference", s)
  }, numeric(1)), stats_of(arms[[arm]], arms$Pbo))
  # Denominators are the non-missing responses tbl_summary() used.
  keep <- dat$arm == arm & !is.na(dat$resp)
  ref <- dat$arm == "Pbo" & !is.na(dat$resp)
  for (level in c("No", "Yes")) {
    near(
      vapply(c("estimate", "conf.low", "conf.high"), function(s) {
        diff_value(tab, comparison, "resp", paste0("difference:", level), s)
      }, numeric(1)),
      wald(
        sum(dat$resp[keep] == level, na.rm = TRUE), sum(keep, na.rm = TRUE),
        sum(dat$resp[ref] == level, na.rm = TRUE), sum(ref, na.rm = TRUE),
        0.9
      )
    )
  }
}
expect_identical(diff_value(
  tab, "Low vs Pbo", "score", "difference",
  "conf.level"
), 0.9)
expect_identical(
  tab$ard$stat_label[tab$ard$context == "difference" &
    tab$ard$stat_name == "estimate"][[1L]],
  "Welch mean difference"
)

# Display: one column per non-reference arm, appended in arm order.
expect_identical(
  names(tab$meta$headers),
  c("label", paste0("stat_", 1:4), paste0("diff_", 2:4))
)
expect_identical(
  tab$meta$headers[["diff_2"]],
  "Difference (90% CI)\nLow vs Pbo"
)
expect_identical(
  unname(tab$meta$alignments[paste0("diff_", 2:4)]),
  rep("c", 3L)
)
body <- tab$table_body
est <- stats_of(arms$Low, arms$Pbo)
expect_identical(
  body$diff_2[body$variable == "score" &
    body$row_type == "label"],
  sprintf("%.1f (%.1f, %.1f)", est[1], est[2], est[3])
)
expect_identical(body$diff_2[body$row_type == "missing"], c("", ""))
expect_identical(body$diff_2[body$variable == "resp" &
  body$row_type == "label"], "")
expect_true(all(nzchar(body$diff_3[body$row_type == "level"])))
expect_identical(tab$meta$footnotes, c(
  "Difference: Welch mean difference with 90% CI.",
  "Difference: Wald risk difference (percentage points) with 90% CI."
))
expect_false(any(grepl("^\\[[0-9]+\\] ", tab$meta$footnotes)))

# An empty arm is not estimable: NA in the ARD, "NE" in the display.
empty <- tab$ard[tab$ard$group_level == "Empty vs Pbo" &
  tab$ard$stat_name != "conf.level", ]
expect_true(nrow(empty) > 0L && all(is.na(empty$stat_value)))
expect_identical(unique(body$diff_4[body$row_type != "missing" &
  (body$row_type == "level" |
    body$variable == "score")]), "NE")

# Result keys stay unique and the ARD keeps every summary row.
key <- c(
  "group_var", "group_level", "strata_var", "strata_level",
  "variable", "context", "stat_name"
)
expect_false(anyDuplicated(tab$ard[key]) > 0L)
# conf.level also sets the mean CI level of the summaries.
plain_ard <- tbl_summary(ard_summary(dat, by = "arm", conf.level = 0.9))$ard
expect_identical(
  `rownames<-`(tab$ard[seq_len(nrow(plain_ard)), ], NULL),
  `rownames<-`(plain_ard, NULL)
)

# Zero counts use the Wald formula; a singleton arm has no Welch interval.
zero <- data.frame(
  arm = c("A", "A", "B", "B"), x = c(1, 2, 5, NaN),
  y = factor(c("No", "No", "Yes", "No"))
)
z <- tbl_summary(ard_summary(zero, by = "arm", difference = TRUE,
  reference = "B", method = "wald"), missing = "no", difference_digits = 2
)
near(vapply(c("estimate", "conf.low", "conf.high"), function(s) {
  diff_value(z, "A vs B", "y", "difference:Yes", s)
}, numeric(1)), wald(0, 2, 1, 2))
expect_identical(diff_value(z, "A vs B", "x", "difference", "estimate"), -3.5)
for (s in c("conf.low", "conf.high")) {
  expect_identical(diff_value(z, "A vs B", "x", "difference", s), NA_real_)
}
expect_identical(z$table_body$diff_1[[1L]], "-3.50 (NE, NE)")
expect_identical(
  z$meta$headers[["diff_1"]],
  "Difference (95% CI)\nA vs B"
)
# Constant and essentially constant data retain the estimate but not its CI.
flat <- data.frame(
  arm = rep(c("A", "B"), each = 2), x = c(1, 1, 2, 2),
  all_zero = rep(0, 4), near_flat = 1e12 + c(0, 2^-10, 1, 1 + 2^-10)
)
f <- tbl_summary(ard_summary(flat, by = "arm", difference = TRUE))
flat_estimates <- c(x = 1, all_zero = 0, near_flat = 1)
for (v in names(flat_estimates)) {
  expect_identical(
    diff_value(f, "B vs A", v, "difference", "estimate"),
    flat_estimates[[v]]
  )
  for (s in c("conf.low", "conf.high")) {
    expect_identical(diff_value(f, "B vs A", v, "difference", s), NA_real_)
  }
}

# Finite observations can still yield a non-finite Welch standard error.
nonfinite <- data.frame(
  arm = rep(c("Placebo", "Active"), each = 2),
  score = c(1, 2, -1e200, 1e200)
)
expect_error(
  ard_summary(nonfinite, by = "arm", difference = TRUE, reference = "Placebo"),
  "`score`.*Active vs Placebo.*Welch standard error is not finite"
)

# Composes with the other computed columns.
both <- tbl_summary(ard_summary(dat, by = "arm", difference = TRUE,
  overall = TRUE, p = TRUE, test = list(score = "kruskal.test")
))
expect_identical(tail(names(both$meta$headers), 4L),
  c("p.value", paste0("diff_", 2:4)))
expect_true(all(paste0("diff_", 2:4) %in% names(both$meta$headers)))

# Adverse events: risk difference against the safety population.
pop <- data.frame(id = 1:8, arm = rep(c("Pbo", "Act"), 4))
ae <- data.frame(
  id = c(1, 2, 2, 4, 6), soc = c("S1", "S1", "S2", "S1", "S2"),
  pt = c("a", "a", "b", "c", "b")
)
a <- tbl_ae(ard_ae(ae, pop, "arm", "id", "soc", "pt",
  difference = TRUE, reference = "Pbo", method = "wald"
))
expect_identical(names(a$meta$headers), c(
  "label", "stat_1", "stat_2",
  "diff_1"
))
near(vapply(c("estimate", "conf.low", "conf.high"), function(s) {
  diff_value(a, "Act vs Pbo", "id", "difference:ae:any", s)
}, numeric(1)), wald(3, 4, 1, 4))
expect_true(all(nzchar(a$table_body$diff_1)))
expect_false(anyDuplicated(a$ard[key]) > 0L)

# Rendering.
expect_true(methods::is(as_tinytable(tab), "tinytable"))
expect_true(methods::is(as_tinytable(a), "tinytable"))
rtf <- tempfile(fileext = ".rtf")
as_rtf(tab, rtf)
expect_true(any(grepl("Low vs Pbo", readLines(rtf, warn = FALSE),
  fixed = TRUE
)))
unlink(rtf)

# Validation.
expect_error(ard_summary(subset(dat, !is.na(arm)), difference = TRUE),
  "grouping column")
expect_error(ard_summary(dat, by = "arm", difference = TRUE,
  reference = "Nope"), "one of")
expect_error(ard_summary(dat, by = "arm", difference = TRUE,
  reference = 1), "one of")
expect_error(ard_summary(dat, by = "arm", difference = TRUE,
  conf.level = 1), "between 0 and 1")
expect_error(ard_summary(dat, by = "arm", difference = TRUE,
  conf.level = NA), "between 0 and 1")
diff_ard <- ard_summary(dat, by = "arm", difference = TRUE)
expect_error(tbl_summary(diff_ard, difference_digits = c(p = 1)), "unknown")
expect_error(tbl_summary(diff_ard, difference_digits = -1), "nonnegative")
expect_error(
  ard_ae(ae, pop, NULL, "id", "soc", "pt", difference = TRUE),
  "two treatment groups"
)
