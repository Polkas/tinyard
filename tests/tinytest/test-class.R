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
  "ordered columns group_var"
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
bad_ard$strata_level[1L] <- "North"
expect_error(new_tlg(body, bad_ard, meta), "strata_var and strata_level")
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
# Pooled and test results legitimately omit different grouping fields.
grouped <- tbl_summary(data.frame(
  ARM = rep(c("Overall", "B"), each = 4L),
  RESPONSE = c("", "variable", "test", NA, "", "variable", "test", "test")
), by = "ARM") |>
  add_overall() |>
  add_n() |>
  add_p()
expect_true(methods::validObject(grouped))
g <- grouped$ard
expect_true(any(is.na(g$group_var) & g$group_level == "Overall", na.rm = TRUE))
expect_true(any(is.na(g$group_level) & g$stat_name == "p.value"))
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
for (kind in c("analysis_summary", "ae", "lab_shift", "stack")) {
  expect_true(methods::validObject(new_tlg(body, ard, meta, state = list(kind = kind))))
}
expect_error(new_tlg(body, ard, meta, state = list(kind = "summary")),
  "Invalid direct summary state: missing fields")

for (row_type in c("label", "level", "missing")) {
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
expect_error(add_n(x), "`add_n\\(\\)` requires a `tbl_summary\\(\\)` result")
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

# Added columns sit next to the arms, not between label and n.
dat <- data.frame(ARM = rep(c("A", "B"), 3), AGE = c(1:5, NA))
grouped <- tbl_summary(dat, by = "ARM")
bad_state <- function(...) {
  state <- grouped@state
  changes <- list(...)
  state[names(changes)] <- changes
  new_tlg(grouped$table_body, grouped$ard, grouped$meta, state)
}
expect_error(bad_state(data = NULL), "Invalid direct summary state.*data.frame")
expect_error(bad_state(by = "absent"), "Invalid direct summary state.*input column")
expect_error(bad_state(include = "missing"), "Invalid direct summary state.*include")
expect_error(bad_state(continuous = c(AGE = NA)), "Invalid direct summary state.*continuous")
expect_error(bad_state(labels = c(WRONG = "Age")), "Invalid direct summary state.*labels")
expect_error(bad_state(statistic = list(AGE = "{invalid}")),
  "Invalid direct summary state.*unknown statistic")
expect_error(bad_state(digits = list(AGE = -1)), "Invalid direct summary state.*digits")
expect_error(bad_state(show_missing = NULL), "Invalid direct summary state.*show_missing")
expect_error(bad_state(data = dat[-1L, ]), "Invalid direct summary state.*arm counts")
forged <- grouped
forged@state$data <- NULL
expect_error(methods::validObject(forged), "Invalid direct summary state.*data")
for (verb in list(add_overall, add_n, add_p, add_difference)) {
  expect_true(methods::validObject(verb(grouped)))
  expect_error(verb(forged), "Invalid direct summary state.*data")
}
expect_identical(
  names((grouped |> add_n() |> add_overall())$meta$headers),
  c("label", "n", "stat_0", "stat_1", "stat_2")
)
expect_identical(
  names((grouped |> add_p() |> add_overall(last = TRUE))$meta$headers),
  c("label", "stat_1", "stat_2", "stat_0", "p.value")
)
expect_error(add_overall(grouped, last = NA), "`last` must be TRUE or FALSE")
expect_error(
  add_overall(tbl_summary(dat, include = "AGE")),
  "requires a grouped summary"
)
expect_identical(
  (tbl_summary(dat, include = "AGE") |> add_n())$table_body$n,
  c("5", "")
)

tested <- add_p(grouped, test = list(AGE = list(
  method = "t.test",
  alternative = "less"
)))
test_ard <- subset(tested$ard, context == "test")
expect_identical(test_ard$stat_name, c("p.value", "statistic", "parameter"))
expect_false(anyNA(test_ard$stat_label))
expect_true(grepl("(alternative: less)", tail(tested$meta$footnotes, 1L),
  fixed = TRUE
))
fisher <- add_p(tbl_summary(
  data.frame(
    ARM = rep(c("A", "B"), each = 3),
    SEX = c("F", "F", "M", "F", "M", "M")
  ),
  by = "ARM"
))
fisher_ard <- subset(fisher$ard, context == "test")
expect_identical(fisher_ard$stat_label[-1L], c("statistic", "parameter"))
expect_true(all(is.na(fisher_ard$stat_value[-1L])))
# Default p-value cells: bounded below 0.001 and above 0.999, else 3 dp.
p_cell <- function(tab) sub(" \\[[0-9]+\\]$", "", tab$table_body$p.value[[1L]])
expect_identical(p_cell(fisher), ">0.999")
p_test <- function(age) {
  add_p(tbl_summary(data.frame(ARM = rep(c("A", "B"), each = 5), AGE = age),
    by = "ARM"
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
