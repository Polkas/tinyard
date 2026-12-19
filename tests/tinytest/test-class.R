library(tinyard)

new_tlg <- function(table_body, ard, meta, state = list()) {
  methods::new("tinyard",
    table_body = table_body, ard = ard, meta = meta,
    state = state
  )
}
body <- data.frame(
  variable = c("AGE", "AGE"),
  row_type = factor(c("label", "missing")),
  label = c("Age", "Missing"),
  stat_1 = c("12.5", "0"),
  stat_2 = c("14.0", "0")
)
ard <- ard_continuous(
  data.frame(AGE = c(12, 13, 14), ARM = c("A", "A", "B")),
  by = "ARM", variables = "AGE"
)
meta <- list(
  headers = c(
    label = "Characteristic", stat_1 = "A\n(N = 2)", stat_2 = "B\n(N = 1)"
  ),
  alignments = c(stat_2 = "c", label = "l", stat_1 = "c"),
  spanners = list(Treatment = c("stat_1", "stat_2")),
  footnotes = "Values are unrounded in the ARD.",
  titles = "Table 1",
  Ns = c(stat_1 = 2, stat_2 = 1)
)
x <- new_tlg(body, ard, meta, state = list(marker = TRUE))

expect_true(methods::is(x, "tinyard"))
expect_true(methods::validObject(x))
expect_true(methods::validObject(methods::new("tinyard")))
expect_identical(x$table_body, body)
expect_identical(x$ard, ard)
expect_identical(x$meta, meta)
expect_error(x$state, "Unknown tinyard field")
expect_error(x$tab, "Unknown tinyard field")
expect_error(x$ard <- ard, "read-only")
expect_error(x$meta$footnotes <- "Changed", "read-only")
expect_identical(x$meta, meta)

bad_ard <- ard
bad_ard$stat_value <- as.character(bad_ard$stat_value)
expect_error(new_tlg(body, bad_ard, meta), "numeric stat_value")
expect_error(
  new_tlg(body, ard[, rev(names(ard))], meta),
  "ordered columns group1"
)
bad_ard <- ard
bad_ard$stat_value <- matrix(ard$stat_value, ncol = 1L)
expect_error(new_tlg(body, bad_ard, meta), "numeric stat_value")
for (column in setdiff(names(ard), "stat_value")) {
  bad_ard <- ard
  bad_ard[[column]] <- factor(bad_ard[[column]])
  expect_error(new_tlg(body, bad_ard, meta), "must be character vectors")
}
bad_ard <- ard
bad_ard$context <- matrix(ard$context, ncol = 1L)
expect_error(new_tlg(body, bad_ard, meta), "must be character vectors")
bad_ard <- ard
bad_ard$group1[1L] <- NA_character_
expect_error(new_tlg(body, bad_ard, meta), "invalid name/level selectors in group1")
for (column in c("variable", "context", "stat_name")) {
  bad_ard <- ard
  bad_ard[[column]][1L] <- NA_character_
  expect_error(
    new_tlg(body, bad_ard, meta),
    "result identifiers.*must not be missing"
  )
}
conflict <- ard[1L, , drop = FALSE]
conflict$variable_label <- "Different variable label"
conflict$stat_label <- "Different statistic label"
conflict$stat_value <- 99
conflict$fmt_fn <- "decimal"
expect_error(
  new_tlg(body, rbind(ard, conflict), meta),
  "result keys.*must be unique"
)

# A real arm can be called Overall, and response labels are not reserved.
# Pooled results omit both selectors; tests name the factor but not a level.
# The display rejects a second column headed "Overall", so omit the pooled one.
grouped_ard <- ard_summary(data.frame(
  ARM = rep(c("Overall", "B"), each = 4L),
  RESPONSE = c("", "variable", "test", NA, "", "variable", "test", "test")
), by = "ARM", overall = TRUE, n = TRUE, p = TRUE)
expect_error(tbl_summary(grouped_ard), "duplicate the pooled column header")
grouped <- tbl_summary(grouped_ard, overall = FALSE)
expect_true(methods::validObject(grouped))
g <- as.data.frame(grouped_ard)
expect_true(any(is.na(g$group1) & is.na(g$group1_level) & g$stat_name == "n"))
expect_true(any(g$group1 %in% "ARM" & g$group1_level %in% "Overall"))
expect_true(any(g$group1 %in% "ARM" & is.na(g$group1_level) &
  g$stat_name == "p.value"))
expect_true(any(g$context == ""))

bad_body <- body
bad_body$row_type <- c("label", "unknown")
expect_error(new_tlg(bad_body, ard, meta), "row_type")
bad_body <- body
bad_body$stat_1 <- c(12.5, 0)
expect_error(new_tlg(bad_body, ard, meta), "display columns must be character")
bad_body$stat_1 <- c("12.5", NA)
expect_error(new_tlg(bad_body, ard, meta), "display columns must be character")
expect_error(new_tlg(body, ard, meta, state = list(TRUE)), "state must be")
expect_error(new_tlg(body, ard, meta, state = list(kind = 1)), "kind")
expect_error(new_tlg(body, ard, meta, state = list(kind = "survival")),
  "state kind must be one of")
for (kind in c("ae", "lab_shift", "stack", "custom")) {
  expect_true(methods::validObject(new_tlg(body, ard, meta, state = list(kind = kind))))
}
expect_error(new_tlg(body, ard, meta, state = list(kind = "analysis_summary")),
  "state kind must be one of")
expect_error(new_tlg(body, ard, meta, state = list(kind = "summary")),
  "Invalid summary state")

for (row_type in c("label", "level", "missing", "term")) {
  orphan <- transform(body[1L, ], variable = "UNANALYZED", row_type = row_type)
  expect_error(new_tlg(orphan, ard, meta), "not represented in ARD.*UNANALYZED")
}
mutated <- x
mutated@table_body$variable[[1L]] <- "UNANALYZED"
expect_error(as_tinytable(mutated), "not represented in ARD.*UNANALYZED")
heading <- transform(orphan, row_type = "label", stat_1 = "", stat_2 = "")
heading_only <- new_tlg(heading, ard[0L, ], meta)
expect_true(methods::validObject(heading_only))
expect_true(methods::validObject(tbl_stack(heading_only, x)))
expect_error(new_tlg(transform(heading, row_type = "level"), ard[0L, ], meta),
  "not represented in ARD")
expect_true(methods::validObject(new_tlg(body[0L, ], ard, meta)))

with_meta <- function(...) {
  changed <- meta
  updates <- list(...)
  for (key in names(updates)) changed[[key]] <- updates[[key]]
  new_tlg(body, ard, changed)
}
expect_error(with_meta(headers = rev(meta$headers)), "display column order")
expect_error(with_meta(alignments = c(label = "l", stat_1 = "c")), "alignments")
expect_error(
  with_meta(spanners = list(Arms = c("label", "stat_2"))),
  "consecutive"
)
expect_error(
  with_meta(spanners = list(Arms = matrix(c("stat_1", "stat_2")))),
  "consecutive"
)
expect_error(
  with_meta(spanners = list(A = c("label", "stat_1"), B = "stat_1")),
  "must not overlap"
)
expect_error(with_meta(footnotes = NA_character_), "footnotes")
expect_error(with_meta(footnotes = matrix("note")), "footnotes")
expect_error(with_meta(titles = NA_character_), "titles")
expect_error(with_meta(Ns = rev(meta$Ns)), "each arm in display order")
expect_error(with_meta(extra = "unknown"), "exactly the entries")
expect_true(methods::validObject(
  with_meta(spanners = list(), footnotes = character())
))

# Verbs copy the object: state survives and the input is unchanged.
updated <- x |>
  modify_header(label = "Variable") |>
  add_footnote("An extra note")
expect_true(methods::validObject(updated))
expect_identical(updated$ard, ard)
expect_identical(updated$table_body, body)
expect_identical(updated@state, x@state)
expect_error(modify_header(x, unknown = "A"), "label, stat_1, stat_2")
expect_error(modify_header(x, "A"), "display column IDs")
expect_identical(add_title(x, "Table 2")$meta$titles, c("Table 1", "Table 2"))
expect_identical(
  add_footnote(x, c("A", "B"))$meta$footnotes,
  c(meta$footnotes, "A", "B")
)
expect_error(add_title(x, ""), "non-empty strings")
expect_error(add_footnote(x, character()), "non-empty strings")

spanned <- modify_spanning_header(x,
  Treatment = NULL,
  Arms = c("label", "stat_1")
)
expect_identical(spanned$meta$spanners, list(Arms = c("label", "stat_1")))
expect_identical(spanned$ard, ard)
expect_identical(
  modify_spanning_header(spanned, Arms = NULL)$meta$spanners,
  setNames(list(), character())
)
expect_error(modify_spanning_header(x, Arms = "stat_1"), "must not overlap")
expect_error(
  modify_spanning_header(x, Treatment = c("stat_2", "stat_1")),
  "consecutive"
)
expect_error(
  modify_spanning_header(x, c("stat_1", "stat_2")),
  "uniquely named by spanner labels"
)

# Computed columns sit next to the arms, not between label and n.
dat <- data.frame(ARM = rep(c("A", "B"), 3), AGE = c(1:5, NA))
dat_ard <- ard_summary(dat, by = "ARM", overall = TRUE, n = TRUE, p = TRUE,
  difference = TRUE)
grouped <- tbl_summary(dat_ard, overall = FALSE, n = FALSE, p = FALSE,
  difference = FALSE)
expect_identical(grouped@state$kind, "summary")
expect_null(grouped@state$data)
bad_state <- function(...) {
  state <- grouped@state
  changes <- list(...)
  state[names(changes)] <- changes
  new_tlg(grouped$table_body, grouped$ard, grouped$meta, state)
}
expect_true(methods::validObject(bad_state()))
expect_error(bad_state(include = "missing"), "Invalid summary state")
expect_error(bad_state(continuous = c(AGE = NA)), "Invalid summary state")
expect_error(bad_state(labels = c(WRONG = "Age")), "Invalid summary state")
for (flag in c("overall", "n", "p", "difference")) {
  args <- stats::setNames(list(dat_ard, TRUE), c("ard", flag))
  expect_true(methods::validObject(do.call(tbl_summary, args)))
}
expect_identical(
  names(tbl_summary(dat_ard, p = FALSE, difference = FALSE)$meta$headers),
  c("label", "n", "stat_0", "stat_1", "stat_2")
)
expect_identical(
  names(tbl_summary(dat_ard, n = FALSE, difference = FALSE,
    overall_last = TRUE)$meta$headers),
  c("label", "stat_1", "stat_2", "stat_0", "p.value")
)
expect_error(tbl_summary(dat_ard, overall_last = NA),
  "`overall_last` must be TRUE or FALSE")
expect_error(
  ard_summary(dat, variables = "AGE", overall = TRUE),
  "require a grouping column"
)
expect_identical(
  tbl_summary(ard_summary(dat, variables = "AGE", n = TRUE))$table_body$n,
  c("5", "")
)

tested <- tbl_summary(ard_summary(dat, by = "ARM", p = TRUE,
  test = list(AGE = list(method = "t.test", alternative = "less"))))
test_ard <- subset(tested$ard, context == "test")
expect_identical(test_ard$stat_name, c("p.value", "statistic", "parameter"))
expect_false(anyNA(test_ard$stat_label))
expect_true(grepl("(alternative: less)", tail(tested$meta$footnotes, 1L),
  fixed = TRUE
))
fisher <- tbl_summary(ard_summary(
  data.frame(
    ARM = rep(c("A", "B"), each = 3),
    SEX = c("F", "F", "M", "F", "M", "M")
  ),
  by = "ARM", p = TRUE
))
fisher_ard <- subset(fisher$ard, context == "test")
# Fisher's exact test has no statistic or parameter, so only p.value is kept.
expect_identical(fisher_ard$stat_name, "p.value")
# Default p-value cells: bounded below 0.001 and above 0.999, else 3 dp.
p_cell <- function(tab) sub(" \\[[0-9]+\\]$", "", tab$table_body$p.value[[1L]])
expect_identical(p_cell(fisher), ">0.999")
p_test <- function(age) {
  tbl_summary(ard_summary(data.frame(ARM = rep(c("A", "B"), each = 5), AGE = age),
    by = "ARM", p = TRUE
  ))
}
expect_identical(p_cell(p_test(c(1:5, 101:105))), "<0.001")
expect_identical(
  p_cell(p_test(c(1:5, 2:6))),
  sprintf("%.3f", stats::t.test(1:5, 2:6)$p.value)
)
expect_identical(x$meta, meta)

expect_true(methods::is(as_tinytable(x), "tinytable"))
expect_false(methods::is(x, "tinytable"))
printed <- local({
  old_options <- options(tinytable_print_output = "markdown")
  on.exit(options(old_options))
  output <- utils::capture.output(result <- withVisible(methods::show(x)))
  expect_identical(result, list(value = NULL, visible = FALSE))
  output
})
expect_true(any(grepl("Characteristic", printed, fixed = TRUE)))
expect_identical(x$ard, ard)
