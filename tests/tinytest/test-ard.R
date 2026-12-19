key <- c("variable", "context", "stat_name")
get_value <- function(x, arm, stat, context, variable = unique(x$variable)) {
  level <- if ("group1_level" %in% names(x)) x$group1_level else
    rep(NA_character_, nrow(x))
  x$stat_value[level %in% arm & x$stat_name == stat &
    x$context %in% context & x$variable %in% variable]
}
expect_schema <- function(x) {
  selectors <- grep("^(group|strata)[1-9]", names(x), value = TRUE)
  expect_identical(names(x), c(
    selectors, "variable",
    "variable_label", "context", "stat_name",
    "stat_label", "stat_value", "fmt_fn"
  ))
  expect_identical(
    unname(vapply(x, typeof, "")),
    c(rep("character", length(selectors) + 5L), "double", "character")
  )
  expect_identical(
    sort(names(attributes(x))),
    c("class", "names", "row.names")
  )
  expect_identical(anyDuplicated(x[c(selectors, key)]), 0L)
  expect_false(anyNA(x[c("variable", "context", "stat_name")]))
}
expect_same_contexts <- function(reference, candidate, identity) {
  joined <- merge(reference[c(identity, "context")],
    candidate[c(identity, "context")],
    by = identity
  )
  expect_identical(nrow(joined), nrow(candidate))
  expect_identical(joined$context.x, joined$context.y)
}
# Independent decoder for the documented context grammar.
decode <- function(context, prefix) {
  bytes <- charToRaw(enc2utf8(sub(prefix, "", context, fixed = TRUE)))
  parts <- character()
  while (length(bytes)) {
    if (rawToChar(bytes[1L]) == "-") {
      parts <- c(parts, NA)
      bytes <- bytes[-1L]
    } else {
      colon <- which(bytes == charToRaw(":"))[[1L]]
      size <- as.integer(rawToChar(bytes[seq_len(colon - 1L)]))
      text <- rawToChar(bytes[colon + seq_len(size)])
      Encoding(text) <- "UTF-8"
      parts <- c(parts, text)
      bytes <- bytes[-seq_len(colon + size)]
    }
  }
  parts
}

# Continuous summaries ----------------------------------------------------
demog <- data.frame(
  arm = factor(c("A", "A", "A", "A", "A", "B", NA, "C"),
    levels = c("B", "A", "C", "Unused")
  ),
  age = c(1, 2, 8, 10, NA, NA, 99, 7),
  response = factor(
    c(
      "(Missing)", "(Missing) [NA]", NA, "x", "x", "x", "x",
      "x"
    ),
    levels = c("x", "(Missing)", "(Missing) [NA]", "absent")
  )
)
cont <- ard_continuous(demog, "arm", variables = "age")
expect_schema(cont)
expect_false(any(grepl("^strata", names(cont))))
expect_identical(unique(cont$group1_level), levels(demog$arm))
expect_identical(unique(cont$context), "variable")
expect_identical(
  unique(cont$fmt_fn[cont$stat_name %in% c("N", "n")]),
  "integer"
)
obs <- c(1, 2, 8, 10)
q <- unname(quantile(obs, c(0.25, 0.5, 0.75), type = 2))
expect_equal(cont$stat_value[cont$group1_level == "A"],
  c(
    5, 4, 1, 20, mean(obs), sd(obs), t.test(obs)$conf.int,
    q[2], q[1], q[3],
    IQR(obs, type = 2), min(obs), max(obs),
    100 * sd(obs) / mean(obs), exp(mean(log(obs)))
  ),
  tolerance = 1e-12
)
stat_names <- c(
  "N", "n", "n_miss", "p_miss", "mean", "sd", "mean_ci_low",
  "mean_ci_high", "median", "q25", "q75", "iqr", "min", "max",
  "cv", "geo_mean"
)
# Every arm reports the same statistics, labels, and formats in one order.
k <- length(stat_names)
n_arm <- nlevels(demog$arm)
expect_identical(cont$stat_name, rep(stat_names, n_arm))
cv_geo <- match(c("cv", "geo_mean"), cont$stat_name)
expect_identical(cont$stat_label[cv_geo], c("CV (%)", "Geometric mean"))
expect_identical(cont$fmt_fn[cv_geo], c("decimal", "decimal"))
expect_identical(cont$stat_label, rep(cont$stat_label[seq_len(k)], n_arm))
expect_identical(cont$fmt_fn, rep(cont$fmt_fn[seq_len(k)], n_arm))
# Base-R parity for every statistic and every quantile type, with
# record order irrelevant.
set.seed(20261217)
pk <- data.frame(
  arm = sample(c("A", "B", "C"), 60, TRUE),
  conc = c(stats::rlnorm(55, 2, 0.6), NA, NA, NaN, NA, NA)
)
for (type in 1:9) {
  pk_ard <- ard_continuous(pk, "arm", variables = "conc", quantile_type = type)
  expect_identical(
    ard_continuous(pk[60:1, ], "arm", variables = "conc", quantile_type = type)$stat_name,
    pk_ard$stat_name
  )
  for (arm in c("A", "B", "C")) {
    all_x <- pk$conc[pk$arm == arm]
    x <- all_x[!is.na(all_x)]
    qs <- unname(quantile(x, c(0.5, 0.25, 0.75), type = type))
    reference <- c(
      length(all_x), length(x), sum(is.na(all_x)),
      100 * mean(is.na(all_x)), mean(x), sd(x),
      t.test(x)$conf.int, qs,
      IQR(x, type = type), min(x), max(x),
      100 * sd(x) / mean(x), exp(mean(log(x)))
    )
    expect_equal(pk_ard$stat_value[pk_ard$group1_level == arm], reference,
      tolerance = 1e-10
    )
    expect_equal(
      ard_continuous(
        pk[60:1, ], "arm", variables = "conc",
        quantile_type = type
      )$stat_value[pk_ard$group1_level == arm],
      reference,
      tolerance = 1e-10
    )
  }
}
# CV and geometric mean edge cases: undefined is NA, never 0 or NaN.
edge <- data.frame(
  g = c(
    "zero_mean", "zero_mean", "nonpos", "nonpos", "one", "neg", "neg",
    "none"
  ),
  x = c(-1, 1, 0, 4, 5, -2, -4, NA)
)
edge_ard <- ard_continuous(edge, "g", variables = "x")
edge_value <- function(group, stat) {
  get_value(
    edge_ard, group, stat,
    "variable"
  )
}
expect_identical(edge_value("zero_mean", "cv"), NA_real_)
expect_identical(edge_value("zero_mean", "geo_mean"), NA_real_)
expect_identical(edge_value("nonpos", "geo_mean"), NA_real_)
expect_equal(edge_value("nonpos", "cv"), 100 * sd(c(0, 4)) / 2)
expect_identical(edge_value("one", "cv"), NA_real_)
expect_equal(edge_value("one", "geo_mean"), 5)
expect_equal(edge_value("neg", "cv"), 100 * sd(c(-2, -4)) / -3)
expect_identical(edge_value("neg", "geo_mean"), NA_real_)
expect_identical(edge_value("none", "cv"), NA_real_)
expect_identical(edge_value("none", "geo_mean"), NA_real_)
expect_identical(edge_value("none", "n"), 0)
# All-missing, single observation, and empty groups: NA is undefined, 0 is a
# count.
expect_identical(get_value(cont, "B", "mean", "variable"), NA_real_)
expect_identical(get_value(cont, "B", "p_miss", "variable"), 100)
expect_identical(get_value(cont, "C", "mean", "variable"), 7)
expect_identical(get_value(cont, "C", "sd", "variable"), NA_real_)
expect_identical(get_value(cont, "C", "mean_ci_low", "variable"), NA_real_)
expect_identical(get_value(cont, "C", "mean_ci_high", "variable"), NA_real_)
expect_identical(get_value(cont, "C", "iqr", "variable"), 0)
expect_identical(get_value(cont, "Unused", "N", "variable"), 0)
expect_identical(get_value(cont, "Unused", "p_miss", "variable"), NA_real_)
expect_identical(get_value(cont, "Unused", "min", "variable"), NA_real_)
# Zero standard error and essentially constant data have no t interval.
ci <- c("mean_ci_low", "mean_ci_high")
for (y in list(c(0, 0), c(1, 1), 1e12 + c(0, 2^-10))) {
  flat <- ard_continuous(data.frame(y = y), variables = "y")
  expect_identical(flat$stat_value[flat$stat_name %in% ci], rep(NA_real_, 2))
  if (all(y == 0)) {
    expect_identical(get_value(flat, NA_character_, "mean", "variable"), 0)
    expect_identical(get_value(flat, NA_character_, "sd", "variable"), 0)
  }
}
centered <- c(-1, 0, 1)
centered_ard <- ard_continuous(data.frame(y = centered), variables = "y")
expect_true(all(abs(centered_ard$stat_value[centered_ard$stat_name %in% ci] -
  stats::t.test(centered)$conf.int) <= 1e-10))

# Missing responses count toward N; records without an arm do not.
counts <- c("N", "n", "n_miss", "p_miss")
for (invalid in c(Inf, -Inf)) {
  measurements <- data.frame(
    arm = c("A", "A", "A", "A", NA),
    height = c(1, 3, NA, NaN, invalid)
  )
  eligible_ard <- ard_continuous(measurements, "arm", variables = "height")
  expect_identical(eligible_ard$stat_value[eligible_ard$stat_name %in% counts],
    c(4, 2, 2, 50)
  )
  expect_identical(
    get_value(eligible_ard, "A", "mean", "variable"), 2
  )
  expect_error(ard_continuous(measurements, variables = "height"),
    "`height` must be finite.*use NA"
  )
  measurements$arm[5L] <- "B"
  expect_error(ard_continuous(measurements, "arm", variables = "height"),
    "`height` must be finite.*use NA"
  )
}
# Values that print identically would merge as text keys; reject them.
expect_error(
  ard_continuous(data.frame(g = c(0.1 + 0.2, 0.3), y = 1:2), "g", variables = "y"),
  "print identically"
)
overall <- ard_continuous(demog, variables = "age")
expect_false(any(grepl("^group", names(overall))))
expect_identical(get_value(overall, NA_character_, "N", "variable"), 8)
expect_schema(ard_continuous(demog[FALSE, ], "arm", variables = character()))
expect_identical(
  nrow(ard_continuous(demog[FALSE, ], "arm", variables = "age")),
  n_arm * k
)
expect_error(ard_continuous(demog, "arm", variables = "age", quantile_type = 2.5), "quantile_type")
expect_error(ard_continuous(demog, "arm", variables = "response"), "must be numeric")
expect_error(ard_continuous(demog, "nope", variables = "age"), "`by`")
expect_error(ard_continuous(demog, "arm", variables = "nope"), "`variables`")
# Character groups sort in the C locale, so record order does not matter.
chr <- data.frame(g = c("b", "a", "B", "a"), x = c(4, 1, 2, 3))
chr_ard <- ard_continuous(chr, "g", variables = "x")
expect_identical(unique(chr_ard$group1_level), c("B", "a", "b"))
expect_identical(ard_continuous(chr[4:1, ], "g", variables = "x"), chr_ard)

# Categorical summaries ---------------------------------------------------
for (denom in c("column", "row", "all")) {
  cat_ard <- ard_categorical(demog, "arm", variables = "response", denom = denom,
    include_na = TRUE
  )
  expect_schema(cat_ard)
  missing_key <- "(Missing) [NA] [NA]"
  response <- as.character(demog$response)
  response[is.na(response)] <- missing_key
  reference <- table(
    factor(response,
      levels = c(levels(demog$response), missing_key)
    ),
    demog$arm
  )
  expect_identical(unique(cat_ard$context), rownames(reference))
  for (category in rownames(reference)) {
    for (arm in colnames(reference)) {
      n <- unname(reference[category, arm])
      N <- switch(denom,
        column = sum(reference[, arm]),
        row = sum(reference[category, ]),
        all = sum(reference)
      )
      expect_equal(get_value(cat_ard, arm, "n", category), n)
      expect_equal(get_value(cat_ard, arm, "N", category), N)
      expect_equal(
        get_value(cat_ard, arm, "p", category),
        if (N) 100 * n / N else NA_real_
      )
    }
  }
}
plain <- ard_categorical(demog, "arm", variables = "response")
expect_identical(unique(plain$context), levels(demog$response))
expect_identical(get_value(plain, "A", "N", "x"), 4)
expect_identical(get_value(plain, "A", "p", "absent"), 0)
expect_identical(get_value(plain, "Unused", "p", "absent"), NA_real_)
expect_identical(plain$stat_name[1:3], c("n", "p", "N"))
expect_identical(plain$group1_level[seq(1, 12, by = 3)], levels(demog$arm))
excluded_missing <- data.frame(
  arm = factor(c("A", NA), levels = c("A", "U")),
  response = c("yes", NA)
)
for (denom in c("column", "row", "all")) {
  result <- ard_categorical(excluded_missing, "arm", variables = "response", denom = denom,
    include_na = TRUE
  )
  expect_identical(unique(result$context), "yes")
  expect_identical(get_value(result, "A", "p", "yes"), 100)
}
typed <- data.frame(
  num = c(10, 2, 2, NA), lgl = c(TRUE, TRUE, NA, TRUE),
  chr = c("b", "B", "a", "b")
)
expect_identical(
  unique(ard_categorical(typed, variables = "num")$context),
  c("2", "10")
)
lgl <- ard_categorical(typed, variables = "lgl")
expect_identical(unique(lgl$context), c("FALSE", "TRUE"))
expect_identical(get_value(lgl, NA_character_, "n", "FALSE"), 0)
chr_levels <- ard_categorical(typed[4:1, ], variables = "chr")$context
expect_identical(
  unique(chr_levels),
  c("B", "a", "b")
)
expect_schema(ard_categorical(data.frame(x = character()), variables = "x"))
expect_error(
  ard_categorical(demog, "arm", variables = "response", include_na = NA),
  "include_na"
)
expect_error(
  ard_categorical(setNames(demog[c(1, 1)], c("a", "a")), "a", variables = "a"),
  "unique column"
)

# Stratified categorical summaries and supplied record denominators ----------
stratified_data <- data.frame(
  arm = factor(
    c("A", "A", "B", "B", "A", NA),
    levels = c("B", "A", "C")
  ),
  site = factor(
    c("North", "South", "North", "North", NA, "North"),
    levels = c("North", "South", "Unused")
  ),
  response = factor(
    c("yes", "no", "no", NA, "yes", "yes"),
    levels = c("yes", "no", "absent")
  )
)
stratified <- ard_categorical(
  stratified_data, by = "arm", variables = "response",
  include_na = TRUE, strata = "site"
)
expect_schema(stratified)
expect_identical(unique(stratified$strata1), "site")
expect_identical(unique(stratified$strata1_level), c("North", "South", NA))
expect_false(any(stratified$strata1_level == "Unused", na.rm = TRUE))
strat_value <- function(x, arm, stratum, stat, context) {
  stratum_match <- if (is.na(stratum)) {
    is.na(x$strata1_level)
  } else {
    !is.na(x$strata1_level) & x$strata1_level == stratum
  }
  use <- x$group1_level %in% arm & stratum_match &
    x$stat_name == stat & x$context == context
  x$stat_value[use]
}
expect_identical(strat_value(stratified, "A", "North", "n", "yes"), 1)
expect_identical(strat_value(stratified, "B", "North", "n", "no"), 1)
expect_identical(
  strat_value(stratified, "B", "North", "n", "(Missing)"),
  1
)
expect_identical(strat_value(stratified, "B", "South", "n", "yes"), 0)
expect_identical(strat_value(stratified, "B", "South", "N", "yes"), 0)
expect_identical(strat_value(stratified, "B", "South", "p", "yes"), NA_real_)
expect_identical(strat_value(stratified, "C", "North", "n", "yes"), 0)
expect_identical(strat_value(stratified, "A", NA, "n", "yes"), 1)
expect_identical(strat_value(stratified, "A", NA, "N", "yes"), 1)
expect_identical(
  strat_value(stratified, "A", "North", "N", "yes"),
  1
)
expect_identical(
  ard_categorical(
    stratified_data[nrow(stratified_data):1L, ],
    by = "arm", variables = "response", include_na = TRUE, strata = "site"
  ),
  stratified
)
expect_schema(ard_categorical(
  stratified_data[FALSE, ], by = "arm", variables = "response",
  strata = "site"
))
row_stratified <- ard_categorical(
  stratified_data, "arm", variables = "response", denom = "row",
  include_na = TRUE, strata = "site"
)
expect_identical(strat_value(row_stratified, "A", "North", "N", "yes"), 1)
expect_identical(strat_value(row_stratified, "B", "North", "N", "yes"), 1)
all_stratified <- ard_categorical(
  stratified_data, "arm", variables = "response", denom = "all",
  include_na = TRUE, strata = "site"
)
expect_identical(strat_value(all_stratified, "B", "North", "N", "yes"), 3)

# External denominators are matched exactly on the complete cell key, and
# represent record counts rather than deduplicated subjects.
denominator_cells <- unique(stratified[stratified$variable != "design", c(
  "group1", "group1_level", "strata1", "strata1_level", "variable"
)])
denominator_cells$N <- 10
supplied <- ard_categorical(
  stratified_data, by = "arm", variables = "response",
  include_na = TRUE, strata = "site", denominators = denominator_cells
)
expect_true(all(supplied$stat_value[supplied$stat_name == "N"] == 10))
expect_identical(
  strat_value(supplied, "B", "South", "p", "yes"),
  0
)
zero_cell <- denominator_cells[which(
  denominator_cells$group1_level == "B" &
    denominator_cells$strata1_level == "South"
), , drop = FALSE]
zero_cell$N <- 0
zero_denoms <- rbind(
  denominator_cells[-which(
    denominator_cells$group1_level == "B" &
      denominator_cells$strata1_level == "South"
  ), ],
  zero_cell
)
zero_result <- ard_categorical(
  stratified_data, "arm", variables = "response", include_na = TRUE,
  strata = "site", denominators = zero_denoms
)
expect_identical(strat_value(zero_result, "B", "South", "N", "yes"), 0)
expect_identical(strat_value(zero_result, "B", "South", "p", "yes"), NA_real_)
expect_error(
  ard_categorical(
    stratified_data, "arm", variables = "response", strata = "site",
    denominators = denominator_cells[-1L, ]
  ),
  "keys must exactly match"
)
expect_error(
  ard_categorical(
    stratified_data, "arm", variables = "response", strata = "site",
    denominators = rbind(denominator_cells, denominator_cells[1L, ])
  ),
  "one row per matching cell key"
)
extra_denominator <- denominator_cells[1L, ]
extra_denominator$group1_level <- "Not observed"
expect_error(
  ard_categorical(
    stratified_data, "arm", variables = "response", strata = "site",
    denominators = rbind(denominator_cells, extra_denominator)
  ),
  "keys must exactly match"
)
expect_error(
  ard_categorical(
    stratified_data, "arm", variables = "response", strata = "site",
    denominators = transform(denominator_cells, N = 0)
  ),
  "cannot be smaller"
)
expect_error(
  ard_categorical(
    stratified_data, "arm", variables = "response", strata = "site", denom = "row",
    denominators = denominator_cells
  ),
  "must be \"column\""
)
expect_error(
  ard_categorical(stratified_data, "arm", variables = "response",
    strata = "arm"
  ),
  "different columns"
)
logical_strata <- ard_categorical(
  data.frame(site = c(FALSE, FALSE), response = c("yes", "no")),
  variables = "response", strata = "site"
)
expect_identical(unique(logical_strata$strata1_level), "FALSE")

# Adverse events ----------------------------------------------------------
population <- data.frame(
  id = c("b1", "a1", "a2", "a3", "a1", "b2", "b3"),
  arm = factor(c("B", "A", "A", "A", "A", "B", "B"),
    levels = c("B", "A", "Unused")
  )
)
events <- data.frame(
  id = c("a1", "a1", "a1", "a2", "b1", "b1", "b2", "a3", "b3"),
  soc = factor(c("a / b", "a / b", "a / b", "a", "a", "a", "a / b", NA, "a"),
    levels = c("a", "a / b", "Unused SOC")
  ),
  pt = factor(c("c", "c", "e", "b / c", "c", "c", NA, "c", "c"),
    levels = c("e", "c", "b / c", "Unassigned PT")
  )
)
# Results without design rows, and table rows rebuilt from the design rows
# alone: roles come from the documented context prefixes.
results <- function(x) {
  out <- subset(x, context != "design:group" & stat_name != "order")
  rownames(out) <- NULL
  out
}
display_order <- function(x) {
  pooled <- if ("group1" %in% names(x)) is.na(x$group1) &
    is.na(x$group1_level) else rep(TRUE, nrow(x))
  o <- x[x$stat_name == "order" & pooled & x$context != "design:group", ]
  o[order(o$stat_value), ]
}
ae_rows <- function(x) {
  o <- display_order(x)
  n <- nrow(o)
  out <- data.frame(variable = o$variable, context = o$context,
    label = o$stat_label, row_type = NA_character_, soc = NA_character_,
    pt = NA_character_, parent_context = NA_character_,
    grade = NA_character_, stringsAsFactors = FALSE)
  term <- NULL
  for (i in seq_len(n)) {
    ctx <- out$context[[i]]
    if (!is.null(term) && startsWith(ctx, paste0(term$context, ":grade:"))) {
      out[i, c("row_type", "soc", "pt", "parent_context", "grade")] <- list(
        "grade", term$soc, term$pt, term$context,
        decode(ctx, paste0(term$context, ":grade:")))
      next
    }
    if (ctx == "ae:any") {
      out$row_type[[i]] <- "any"
    } else if (startsWith(ctx, "ae:soc:")) {
      out$row_type[[i]] <- "soc"
      out$soc[[i]] <- decode(ctx, "ae:soc:")
    } else {
      parts <- decode(ctx, "ae:pt:")
      out[i, c("row_type", "soc", "pt")] <- list("pt", parts[[1L]], parts[[2L]])
      out$parent_context[[i]] <- out$context[out$row_type %in% "soc" &
        out$soc %in% parts[[1L]]][[1L]]
    }
    term <- out[i, ]
  }
  out
}
ae_full <- ard_ae(events, population, by = "arm", subject = "id", soc = "soc", pt = "pt")
ae <- results(ae_full)
expect_schema(ae_full)
expect_schema(ae)
rows <- ae_rows(ae_full)
# b2's record in "a / b" has no term: it gets a "(Missing)" term row, last
# in its class, so its class subjects reconcile with the term rows.
expect_identical(
  rows$row_type,
  c("any", "soc", "pt", "pt", "soc", "pt", "pt", "pt", "soc")
)
expect_identical(rows$label, c(
  "Any adverse event", "a", "c", "b / c",
  "a / b", "e", "c", "(Missing)", "Unused SOC"
))
expect_identical(unique(ae$context), rows$context)
expect_identical(
  rows$parent_context[rows$row_type == "pt"],
  rows$context[c(2L, 2L, 5L, 5L, 5L)]
)
expect_identical(unique(ae$stat_label), c("Subjects", "%", "Population N"))
design <- subset(ae_full, context == "design:group")
expect_identical(unique(design$group1_level), levels(population$arm))
expect_equal(design$stat_value[design$stat_name == "N"], c(3, 3, 0))
expect_false(any(design$stat_name == "reference"))
for (i in which(rows$row_type != "any")) {
  parts <- decode(rows$context[[i]], paste0("ae:", rows$row_type[[i]], ":"))
  expect_identical(parts, c(rows$soc[[i]],
    if (rows$row_type[[i]] == "pt") rows$pt[[i]]))
}
# Independent recount: deduplicate subject/term pairs, join arms by subject.
arms <- unique(population)
for (i in seq_len(nrow(rows))) {
  row <- rows[i, ]
  hit <- switch(row$row_type,
    any = rep(TRUE, nrow(events)),
    soc = events$soc %in% row$soc,
    pt = events$soc %in% row$soc & events$pt %in% row$pt
  )
  ids <- unique(events$id[hit])
  for (arm in levels(population$arm)) {
    eligible <- arms$id[arms$arm == arm]
    n <- length(intersect(eligible, ids))
    N <- length(eligible)
    expect_equal(get_value(ae, arm, "n", row$context, row$variable), n)
    expect_equal(get_value(ae, arm, "N", row$context, row$variable), N)
    expect_equal(
      get_value(ae, arm, "p", row$context, row$variable),
      if (N) 100 * n / N else NA_real_
    )
  }
}
# A record with a missing SOC counts toward any event only.
soc_rows <- rows$context[rows$row_type == "soc"]
expect_identical(get_value(ae, "A", "n", "ae:any"), 3)
expect_identical(sum(get_value(ae, "A", "n", soc_rows)), 2)
events_chr <- transform(events, soc = as.character(soc), pt = as.character(pt))
identity <- c("variable", "row_type", "soc", "pt")
for (i in list(rev(seq_len(nrow(events_chr))), c(3L, 5L, 7L), integer())) {
  rekeyed <- ard_ae(
    events_chr[i, ], population[nrow(population):1L, ], by = "arm", subject = "id", soc = "soc",
    pt = "pt", sort = "levels"
  )
  expect_schema(rekeyed)
  expect_same_contexts(rows, ae_rows(rekeyed), identity)
  expect_identical(rekeyed, ard_ae(
    events_chr[rev(i), ], population, by = "arm",
    subject = "id", soc = "soc", pt = "pt"
  ))
}
# Maximum grade: each subject counts once per term, under its highest grade;
# a missing grade ranks below every observed grade.
events_g <- transform(events, grade = factor(
  c("3", NA, "1", "2", "1", "2", NA, "1", NA),
  levels = c("1", "2", "3", "4")
))
graded_full <- ard_ae(
  events_g, population, by = "arm", subject = "id", soc = "soc", pt = "pt", sort = "levels",
  grade = "grade"
)
graded <- list(ard = results(graded_full), rows = ae_rows(graded_full))
expect_schema(graded_full)
g_rows <- graded$rows
grade_levels <- c("1", "2", "3", "4", NA)
terms <- g_rows[g_rows$row_type != "grade", ]
row.names(terms) <- NULL
expect_identical(terms, rows)
expect_identical(
  g_rows$row_type,
  as.vector(rbind(rows$row_type, matrix("grade", 5L, 9L)))
)
expect_identical(
  g_rows$grade[g_rows$row_type == "grade"],
  rep(grade_levels, 9L)
)
expect_identical(
  g_rows$label[g_rows$row_type == "grade"],
  rep(c(grade_levels[1:4], "(Missing)"), 9L)
)
for (i in which(g_rows$row_type == "grade")) {
  row <- g_rows[i, ]
  parent <- g_rows[g_rows$context == row$parent_context, ]
  expect_identical(parent$row_type, rows$row_type[match(
    parent$context,
    rows$context
  )])
  expect_identical(decode(row$context, paste0(
    row$parent_context,
    ":grade:"
  )), row$grade)
  hit <- switch(parent$row_type,
    any = rep(TRUE, nrow(events_g)),
    soc = events_g$soc %in% parent$soc,
    pt = events_g$soc %in% parent$soc &
      events_g$pt %in% parent$pt
  )
  rank <- replace(as.integer(events_g$grade), is.na(events_g$grade), 0L)
  top <- tapply(rank[hit], events_g$id[hit], max)
  want <- if (is.na(row$grade)) 0L else match(row$grade, grade_levels)
  ids <- names(top)[top == want]
  for (arm in levels(population$arm)) {
    eligible <- arms$id[arms$arm == arm]
    n <- length(intersect(eligible, ids))
    expect_equal(get_value(graded$ard, arm, "n", row$context, "grade"), n)
    expect_equal(
      get_value(graded$ard, arm, "N", row$context, "grade"),
      length(eligible)
    )
  }
}
# Grade rows reconcile to their term; ungraded results are unchanged.
for (arm in levels(population$arm)) {
  per_term <- tapply(
    get_value(graded$ard, arm, "n", g_rows$context, "grade"),
    rep(rows$context, each = 5L), sum
  )
  expect_equal(
    as.vector(per_term[rows$context]),
    get_value(ae, arm, "n", rows$context)
  )
}
ungraded <- graded$ard[graded$ard$variable != "grade", ]
row.names(ungraded) <- NULL
expect_identical(ungraded, ae)
expect_identical(ard_ae(
  events_g[9:1, ], population, by = "arm", subject = "id", soc = "soc",
  pt = "pt", sort = "levels", grade = "grade"
), graded_full)
expect_identical(ard_ae(events_g, population, by = "arm", subject = "id", soc = "soc", pt = "pt",
  grade = "grade"
), graded_full)
# Numeric grades sort ascending; no missing grade means no missing row.
numeric_g <- ard_ae(
  transform(events_g, grade = c(
    10, 9, 1, 2, 1, 2, 1, 1,
    1
  )),
  population, by = "arm", subject = "id", soc = "soc", pt = "pt", sort = "levels", grade = "grade"
)
expect_identical(unique(na.omit(ae_rows(numeric_g)$grade)), c(
  "1", "2", "9",
  "10"
))
expect_identical(get_value(numeric_g, "A", "n", "ae:any:grade:2:10"), 1)
expect_error(ard_ae(events_g, population, by = "arm", subject = "id", soc = "soc", pt = "pt",
  grade = "nope"
), "`grade`")
# Frequency order: descending total subjects, ties in level order.
reversed <- transform(events, soc = factor(soc, rev(levels(soc))))
by_levels_full <- ard_ae(reversed, population, by = "arm", subject = "id", soc = "soc", pt = "pt",
  sort = "levels")
by_frequency_full <- ard_ae(
  reversed, population, by = "arm", subject = "id", soc = "soc", pt = "pt",
  sort = "frequency"
)
by_levels <- list(ard = results(by_levels_full),
  rows = ae_rows(by_levels_full))
by_frequency <- list(ard = results(by_frequency_full),
  rows = ae_rows(by_frequency_full))
expect_identical(
  by_levels$rows$label[c(2L, 3L, 7L)],
  c("Unused SOC", "a / b", "a")
)
expect_identical(
  by_frequency$rows$label,
  c(
    "Any adverse event", "a", "c", "b / c", "a / b", "e", "c",
    "(Missing)", "Unused SOC"
  )
)
merged <- merge(by_levels$ard, by_frequency$ard,
  by = c("group1", "group1_level", key))
expect_identical(nrow(merged), nrow(ae))
expect_identical(merged$stat_value.x, merged$stat_value.y)
expect_error(
  ard_ae(events, population, by = "arm", subject = "id", soc = "soc", pt = "pt", sort = "size"),
  "should be one of"
)
no_events <- ard_ae(events[FALSE, ], population, by = "arm", subject = "id", soc = "soc", pt = "pt")
expect_identical(
  unique(no_events$context[no_events$stat_name == "n"]),
  c("ae:any", sprintf(
    "ae:soc:%d:%s", c(1L, 5L, 10L),
    levels(events$soc)
  ))
)
expect_identical(get_value(no_events, "A", "p", "ae:any"), 0)
events$arm <- "B"
expect_error(ard_ae(events, population, by = "arm", subject = "id", soc = "soc", pt = "pt"), "agree")
conflicting <- rbind(population, data.frame(id = "a1", arm = "B"))
expect_error(
  ard_ae(events, conflicting, by = "arm", subject = "id", soc = "soc", pt = "pt"),
  "unambiguous"
)
events$id[1L] <- "unassigned"
expect_error(
  ard_ae(events, population, by = "arm", subject = "id", soc = "soc", pt = "pt"),
  "present in `population`"
)
pooled <- ard_ae(events_chr,
  subject = "id", soc = "soc", pt = "pt",
  population = population
)
expect_false(any(grepl("^group", names(results(pooled)))))
expect_identical(get_value(pooled, NA_character_, "N", "ae:any"), 6)

# Laboratory shifts -------------------------------------------------------
labs <- data.frame(
  id = c("a1", "a1", "a1", "a2", "a3", "b1", "b1", "b2"),
  lab = factor(c(rep("Creatinine", 7L), "ALT"),
    levels = c("ALT", "Creatinine", "Unobserved")
  ),
  base = c(-1, -1, NA, NA, 0, 1, 1, 2),
  post = c(0, 0, 2, 1, NA, 2, 2, -1)
)
categories <- c("Low", "(Missing)", "High")
shift <- function(data = labs, post_rule = NULL, pop = population,
                  breaks = c(-1, 0, 1, 2), labels = categories) {
  full <- ard_lab_shift(
    data, pop, by = "arm", subject = "id", parameter = "lab",
    baseline = "base", post_baseline = "post", breaks = breaks,
    categories = labels, post_rule = post_rule
  )
  o <- display_order(full)
  rows <- if (all(startsWith(o$context, "shift:"))) {
    parts <- lapply(o$context, decode, "shift:")
    part <- function(k) vapply(parts, function(x) x[k], character(1))
    data.frame(variable = o$variable, context = o$context,
      label = o$stat_label, baseline = part(2L), post_baseline = part(3L),
      stringsAsFactors = FALSE)
  }
  list(full = full, ard = results(full), rows = rows, order = o)
}
expect_error(shift(), "multiple observed post-baseline")
expect_error(shift(post_rule = function(x) mean(x)), "select one observed")
expect_error(shift(post_rule = "m"), "post_rule")
expect_error(shift(post_rule = "max", breaks = c(0, 1, 2, 3)), "within")
expect_error(shift(post_rule = "max", breaks = c(-1, 0, 0, 2)), "increasing")
expect_error(shift(post_rule = "max", labels = c("a", "", "b")), "non-empty")
conflicting_baseline <- labs
conflicting_baseline$base[2L] <- 1
expect_error(
  shift(conflicting_baseline, "max"),
  "Conflicting observed baseline"
)

lab <- shift(post_rule = "max")
lab_ard <- lab$ard
lab_rows <- lab$rows
expect_schema(lab_ard)
expect_identical(lab$full, ard_lab_shift(
  labs, population, by = "arm", subject = "id", parameter = "lab",
  baseline = "base", post_baseline = "post", breaks = c(-1, 0, 1, 2),
  categories = categories, post_rule = "max"
))
expect_identical(unique(lab_rows$variable), levels(labs$lab))
expect_identical(unique(lab_ard$context), lab_rows$context)
expect_identical(lab_rows$variable, vapply(
  lab_rows$context, function(x) decode(x, "shift:")[[1L]], "",
  USE.NAMES = FALSE))
expect_identical(nrow(lab_rows), 48L)
expect_identical(
  lab_rows$baseline[1:16],
  rep(c(categories, NA_character_), each = 4L)
)
expect_identical(
  lab_rows$post_baseline[1:16],
  rep(c(categories, NA_character_), 4L)
)
expect_identical(lab_rows$label[16L], "(Missing) [NA] -> (Missing) [NA]")
for (i in seq_len(nrow(lab_rows))) {
  expect_identical(
    decode(lab_rows$context[[i]], "shift:"),
    unlist(lab_rows[i, c(
      "variable", "baseline",
      "post_baseline"
    )], use.names = FALSE)
  )
}
identity <- c("variable", "baseline", "post_baseline")
labs_chr <- transform(labs, lab = as.character(lab))
for (i in list(rev(seq_len(nrow(labs_chr))), 1:7)) {
  rekeyed <- shift(labs_chr[i, ], "max")
  expect_schema(rekeyed$full)
  expect_same_contexts(lab_rows, rekeyed$rows, identity)
}
extra <- "(Missing) [NA]"
expanded <- shift(labs_chr, "max",
  breaks = c(-1, 0, 1, 2, 3),
  labels = c(categories, extra)
)$rows
expect_identical(anyDuplicated(expanded$context), 0L)
expect_same_contexts(
  lab_rows, expanded[!expanded$baseline %in% extra &
    !expanded$post_baseline %in% extra, ],
  identity
)
ambiguous <- shift(labs_chr[8L, ], "max",
  breaks = c(-1, 0, 1, 2, 3),
  labels = c("a -> b", "a", "b -> c", "c")
)$rows
expect_identical(sum(ambiguous$label == "a -> b -> c"), 2L)
expect_identical(anyDuplicated(ambiguous$context), 0L)

# Independent subject-level values, graded by comparisons rather than cut(),
# then cross-tabulated for every arm and parameter.
manual <- data.frame(
  id = c("a1", "a2", "a3", "b1", "b2"),
  lab = c(rep("Creatinine", 4L), "ALT"),
  baseline = c(-1, NA, 0, 1, 2),
  post = c(2, 1, NA, 2, -1)
)
grade <- function(x) {
  ifelse(is.na(x), "missing", ifelse(x <= 0, "Low",
    ifelse(x <= 1, "(Missing)", "High")
  ))
}
grades <- c(categories, "missing")
for (parameter in levels(labs$lab)) {
  for (arm in levels(population$arm)) {
    ids <- arms$id[arms$arm == arm]
    subset <- manual[manual$lab == parameter, ]
    i <- match(ids, subset$id)
    ref <- table(
      factor(grade(subset$baseline[i]), levels = grades),
      factor(grade(subset$post[i]), levels = grades)
    )
    contexts <- lab_rows$context[lab_rows$variable == parameter]
    n <- as.numeric(t(ref))
    expect_equal(sum(n), length(ids))
    expect_equal(get_value(lab_ard, arm, "n", contexts, parameter), n)
    expect_equal(
      get_value(lab_ard, arm, "N", contexts, parameter),
      rep(length(ids), 16L)
    )
    expect_equal(
      get_value(lab_ard, arm, "p", contexts, parameter),
      if (length(ids)) 100 * n / length(ids) else rep(NA_real_, 16L)
    )
  }
}
first_context <- lab_rows$context[lab_rows$variable == "Creatinine" &
  lab_rows$baseline %in% "Low" &
  lab_rows$post_baseline %in% "Low"]
expect_identical(get_value(
  shift(post_rule = "first")$ard, "A", "n",
  first_context
), 1)
expect_identical(get_value(lab_ard, "A", "n", first_context), 0)

no_labs <- labs[FALSE, ]
no_labs$lab <- character()
lab_empty <- shift(no_labs)
expect_schema(lab_empty$full)
expect_identical(nrow(lab_empty$ard), 0L)
expect_identical(lab_empty$order$context, "lab:empty")
expect_identical(lab_empty$order$variable, "lab")

# Display builders read the ARD by context and its safety denominators.
tab <- tbl_ae(by_frequency_full)
expect_identical(tab$ard, by_frequency$ard)
expect_identical(tab$table_body$label, by_frequency$rows$label)
expect_identical(unname(tab$meta$Ns), c(3L, 3L, 0L))
expect_identical(tab$table_body$row_type[1:3], c("label", "label", "level"))
expect_identical(tab$table_body$stat_2[[1L]], "3 (100.0%)")
lab_tab <- tbl_lab_shift(lab$full)
expect_identical(lab_tab$ard, lab_ard)
expect_identical(sum(lab_tab$table_body$row_type == "label"), 3L)
expect_identical(lab_tab$table_body$stat_1[lab_tab$table_body$row_type ==
  "label"], rep("", 3L))

# Shipped ADaM example data keep ADaM names, labels, and one row per subject.
expect_true(all(c("USUBJID", "TRT01A", "SAFFL", "AGE") %in% names(adsl)))
expect_false(anyDuplicated(adsl$USUBJID) > 0)
expect_identical(attr(adsl$AGE, "label"), "Age")
expect_true(all(adae$USUBJID %in% adsl$USUBJID[adsl$SAFFL == "Y"]))
expect_true(all(c("PARAMCD", "AVAL", "BNRIND", "ANRIND") %in% names(adlb)))

# Multiple `by` columns define joint groups; `strata` remains an independent
# analysis key and is never folded into the group.
joint_data <- data.frame(
  arm = factor(c("A", "A", "B"), levels = c("A", "B")),
  sex = factor(c("F", "M", "F"), levels = c("F", "M")),
  site = c("North", "North", "South"),
  value = c(1, 3, 5),
  response = c("yes", "no", "yes")
)
joint_cont <- ard_continuous(joint_data, by = c("arm", "sex"),
  variables = "value")
expect_identical(unique(joint_cont$group1), "arm")
expect_identical(unique(joint_cont$group2), "sex")
tuple_levels <- function(x) {
  out <- unique(x[c("group1_level", "group2_level")])
  rownames(out) <- NULL
  out
}
expect_identical(tuple_levels(joint_cont), data.frame(
  group1_level = c("A", "A", "B", "B"),
  group2_level = c("F", "M", "F", "M")))
joint_n <- joint_cont$stat_value[joint_cont$stat_name == "N"]
expect_identical(joint_n, c(1, 1, 1, 0))
expect_false(any(joint_cont$context == "design:by"))
expect_identical(
  joint_cont$stat_value[joint_cont$group1_level == "A" &
    joint_cont$group2_level == "F" &
    joint_cont$stat_name == "mean"],
  mean(joint_data$value[joint_data$arm == "A" & joint_data$sex == "F"])
)
reversed_joint <- ard_continuous(joint_data, by = c("sex", "arm"),
  variables = "value")
expect_identical(unique(reversed_joint$group1), "sex")
expect_identical(unique(reversed_joint$group2), "arm")
expect_identical(tuple_levels(reversed_joint), data.frame(
  group1_level = c("F", "F", "M", "M"),
  group2_level = c("A", "B", "A", "B")))
joint_char <- ard_continuous(
  transform(joint_data, arm = as.character(arm), sex = as.character(sex)),
  by = c("arm", "sex"), variables = "value"
)
expect_identical(tuple_levels(joint_char), data.frame(
  group1_level = c("A", "A", "B"), group2_level = c("F", "M", "F")))
mixed_joint <- ard_continuous(data.frame(
  arm = factor(c("A", "B"), levels = c("A", "B")),
  visit = c("Week 1", "Week 2"), value = 1:2
), by = c("arm", "visit"), variables = "value")
expect_identical(tuple_levels(mixed_joint), data.frame(
  group1_level = c("A", "A", "B", "B"),
  group2_level = c("Week 1", "Week 2", "Week 1", "Week 2")))
expect_identical(mixed_joint$stat_value[mixed_joint$stat_name == "N"],
  c(1, 0, 0, 1))
joint_stratified <- ard_categorical(joint_data,
  by = c("arm", "sex"), variables = "response", strata = "site")
joint_stratified_results <- subset(joint_stratified, variable != "design")
expect_identical(unique(joint_stratified_results$group1), "arm")
expect_identical(unique(joint_stratified_results$group2), "sex")
expect_identical(unique(joint_stratified_results$strata1), "site")
expect_identical(unique(joint_stratified_results$strata1_level),
  c("North", "South"))
expect_identical(
  tuple_levels(subset(joint_stratified_results, stat_name == "N")),
  tuple_levels(joint_cont)
)
expect_error(ard_continuous(joint_data, by = c("arm", "arm"),
  variables = "value"), "distinct")
expect_error(ard_categorical(joint_data, by = c("arm", "sex"),
  variables = "response", strata = "arm"), "different columns")
bad_name <- joint_data
names(bad_name)[names(bad_name) == "arm"] <- "arm / treatment"
named_joint <- ard_continuous(bad_name, by = c("arm / treatment", "sex"),
  variables = "value")
expect_identical(unique(named_joint$group1), "arm / treatment")
expect_identical(tuple_levels(named_joint), tuple_levels(joint_cont))
collision <- data.frame(
  x = factor(c("A / B", "A"), levels = c("A / B", "A")),
  y = factor(c("C", "B / C"), levels = c("C", "B / C")),
  value = 1:2
)
collision_ard <- ard_continuous(collision, by = c("x", "y"),
  variables = "value")
expect_identical(get_value(subset(collision_ard, group2_level == "C"),
  "A / B", "mean", "variable"), 1)
expect_identical(get_value(subset(collision_ard, group2_level == "B / C"),
  "A", "mean", "variable"), 2)
