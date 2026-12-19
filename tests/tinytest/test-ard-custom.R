# Test against the installed namespace; the export is generated separately.
ard_custom <- getFromNamespace("ard_custom", "tinyard")

dat <- data.frame(
  arm = factor(c("A", "B", "B", "A"), levels = c("B", "A", "unused")),
  sex = factor(c("F", "F", "M", "M"), levels = c("M", "F", "unused")),
  visit = c("Week 6", "Week 6", "Week 2", "Week 2"),
  region = c("EU", "US", "US", "EU"),
  endpoint = factor(c("x1", "x2", "x3", "x4")),
  context = "from data",
  mean = c(1 / 3, 2 / 3, NA_real_, 4 / 3),
  n = 1:4,
  p = c(0, 1, NA_real_, 0.00004)
)
out <- ard_custom(dat, by = c("arm", "sex"), strata = c("visit", "region"),
  variable = ~endpoint, variable_label = "endpoint", context = "context",
  stats = c(avg = "mean", n = "n", p.value = "p"),
  stat_label = c(p.value = "P-value", avg = "Mean", n = "Count"),
  fmt_fn = c(n = "integer", p.value = "pvalue", avg = "decimal"))

expect_identical(class(out), "data.frame")
expect_identical(names(out), c("group1", "group1_level", "group2", "group2_level",
  "strata1", "strata1_level", "strata2", "strata2_level",
  "variable", "variable_label", "context", "stat_name", "stat_label",
  "stat_value", "fmt_fn"))
expect_identical(which(out$context == "design:group"), 1:4)
design <- out[1:4, ]
expect_identical(design$group1, rep("arm", 4L))
expect_identical(design$group2, rep("sex", 4L))
expect_identical(design$group1_level, c("B", "B", "A", "A"))
expect_identical(design$group2_level, c("M", "F", "M", "F"))
expect_true(all(vapply(design[startsWith(names(design), "strata")],
  function(x) is.character(x) && all(is.na(x)), logical(1))))
expect_identical(design$variable, rep("design", 4L))
expect_identical(design$stat_name, rep("order", 4L))
expect_identical(design$stat_value, as.double(1:4))
expect_identical(design$fmt_fn, rep("integer", 4L))
out <- out[-(1:4), ]
strata_order <- out[out$context == "design:strata", ]
expect_identical(strata_order$strata1_level,
  c("Week 2", "Week 6", "Week 2", "Week 6"))
expect_identical(strata_order$strata2_level, c("US", "US", "EU", "EU"))
expect_identical(strata_order$stat_value, as.double(1:4))
out <- out[out$context != "design:strata", ]
expect_identical(out$group1, rep("arm", 12L))
expect_identical(out$group2, rep("sex", 12L))
expect_identical(out$strata1, rep("visit", 12L))
expect_identical(out$strata2, rep("region", 12L))
ordered <- c(3L, 2L, 4L, 1L)
expect_identical(out$group1_level, rep(c("B", "B", "A", "A"), each = 3L))
expect_identical(out$group2_level, rep(c("M", "F", "M", "F"), each = 3L))
expect_identical(out$strata1_level, rep(dat$visit[ordered], each = 3L))
expect_identical(out$strata2_level, rep(dat$region[ordered], each = 3L))
expect_identical(out$variable, rep(paste0("x", ordered), each = 3L))
expect_identical(out$variable_label, rep("endpoint", 12L))
expect_identical(out$context, rep("context", 12L))
expect_identical(out$stat_name, rep(c("avg", "n", "p.value"), 4L))
expect_identical(out$stat_label, rep(c("Mean", "Count", "P-value"), 4L))
expect_identical(out$fmt_fn, rep(c("decimal", "integer", "pvalue"), 4L))
expect_identical(out$stat_value, as.vector(rbind(
  dat$mean[ordered], dat$n[ordered], dat$p[ordered])))

# A factor in a later component suffices; repeated tuples across strata
# create only one rank, and unused factor levels create none.
extra <- dat[c(1L, 2L, 2L), ]
extra$arm <- as.character(extra$arm)
extra$visit[3L] <- "Week 12"
global <- ard_custom(extra, by = c("arm", "sex"), strata = "visit",
  variable = "x", stats = "n")
expect_identical(global$strata1_level[global$context == "design:strata"],
  c("Week 6", "Week 12"))
global <- global[global$context != "design:strata", ]
expect_identical(global$context, c(rep("design:group", 2L), rep("custom", 3L)))
expect_identical(global$group1_level, c("A", "B", "A", "B", "B"))
expect_identical(global$strata1_level,
  c(NA_character_, NA_character_, "Week 6", "Week 6", "Week 12"))

long <- data.frame(
  group = c(2, 10, 2, NA_real_),
  `display context` = c("first", "second", "third", "fourth"),
  metric = factor(c("p.value", "n", "p.value", "n")),
  result = c(0.00004, 12, NA_real_, 2),
  label = c("P-value", NA_character_, "P-value", "Count"),
  format = factor(c("pvalue", "integer", "pvalue", "integer")),
  check.names = FALSE
)
mapped <- ard_custom(long, by = "group", variable = "metric",
  context = ~`display context`, stat_name = "metric", stat_value = "result",
  stat_label = ~label, fmt_fn = ~format)
idx <- c(1L, 3L, 2L, 4L)
expect_identical(mapped$group1_level, c("2", "2", "10", NA_character_))
expect_identical(mapped$context, long[["display context"]][idx])
expect_identical(mapped$variable, rep("metric", 4L))
expect_identical(mapped$variable_label, mapped$variable)
expect_identical(mapped$stat_name, as.character(long$metric[idx]))
expect_identical(mapped$stat_label, long$label[idx])
expect_identical(mapped$stat_value, long$result[idx])
expect_identical(mapped$fmt_fn, as.character(long$format[idx]))

plain <- ard_custom(data.frame(stat_name = c("n", "p.value"), stat_value = 0:1),
  variable = "x")
expect_identical(names(plain), c("variable", "variable_label", "context",
  "stat_name", "stat_label", "stat_value", "fmt_fn"))
expect_identical(plain$stat_label, c("n", "p.value"))
expect_identical(plain$stat_value, c(0, 1))
expect_identical(plain$fmt_fn, c("decimal", "pvalue"))
per_row <- ard_custom(dat, variable = ~endpoint, variable_label = ~context,
  stats = "n", stat_label = ~context)
expect_identical(per_row$variable_label, dat$context)
expect_identical(per_row$stat_label, dat$context)
expect_identical(ard_custom(dat[0L, ], by = c("arm", "sex"),
  strata = c("visit", "region"), variable = ~endpoint, stats = "n"), design[0L, ])
expect_identical(ard_custom(long[0L, ], by = "group", variable = "x",
  stat_name = "metric", stat_value = "result"), mapped[0L, ])
expect_identical(ard_custom(long[0L, ], variable = "x",
  stat_name = "metric", stat_value = "result"), plain[0L, ])

expect_error(ard_custom(dat, stats = "n"), "`variable` is required")
expect_error(ard_custom(dat, variable = "x", stats = c("n-total" = "n")),
  "valid template identifiers")
expect_error(ard_custom(dat, by = "arm", strata = "arm", variable = "x",
  stats = "n"), "must identify different columns")
expect_error(ard_custom(dat, by = c("arm", "arm"), variable = "x", stats = "n"),
  "`by` must contain distinct")
expect_error(ard_custom(dat, strata = "unknown", variable = "x", stats = "n"),
  "`strata` must contain distinct")
expect_error(ard_custom(dat, variable = ~paste(arm), stats = "n"),
  "formula must name one")
expect_error(ard_custom(dat, variable = ~n, stats = "n"),
  "column must contain text")
expect_error(ard_custom(dat, variable = "x", stats = "n", stat_name = "endpoint"),
  "either `stats`")
expect_error(ard_custom(dat, variable = "x", stats = c(n = "n", n = "mean")),
  "distinct, non-empty statistic IDs")
expect_error(ard_custom(dat, variable = "x", stats = c("n", "mean"),
  fmt_fn = c(n = "integer")), "one entry for every statistic ID")
expect_error(ard_custom(dat, variable = "x", stats = "endpoint"), "must be numeric")
expect_error(ard_custom(long, variable = "x", stat_name = "unknown",
  stat_value = "result"), "`stat_name` must name an input column")
expect_error(ard_custom(dat, variable = "x", stats = "n", fmt_fn = "unknown"),
  "Unsupported `fmt_fn`")
expect_error(ard_custom(data.frame(value = Inf), variable = "x", stats = "value"),
  "finite values or NA")
expect_error(ard_custom(data.frame(value = NaN), variable = "x", stats = "value"),
  "finite values or NA")
expect_error(ard_custom(data.frame(p.value = -0.1), variable = "x",
  stats = "p.value", fmt_fn = "decimal"), "P-values must be between 0 and 1")
expect_error(ard_custom(data.frame(p = 1.1), variable = "x", stats = "p",
  fmt_fn = "pvalue"), "P-values must be between 0 and 1")
expect_error(ard_custom(data.frame(n = c(1, 2)), variable = "x", stats = "n"),
  "result keys must be unique")
