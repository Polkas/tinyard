#' Render a table from precomputed analysis results
#'
#' Map a numeric ARD to a clinical table without recomputing statistics.
#' Use this for custom analyses or layouts not provided by a table builder.
#'
#' @param ard A data frame in the tinyard ARD schema. It may come from a
#'   tinyard `ard_*()` function, from [ard_custom()] when results were
#'   computed elsewhere, or be constructed directly. Analysis rows contain
#'   precomputed statistics; this function does not calculate them. Optional
#'   design rows may store display order. Each row represents one statistic
#'   for a variable, context, group tuple, and stratum tuple. Supply
#'   consecutive `groupN`/`groupN_level` pairs, then consecutive
#'   `strataN`/`strataN_level` pairs, followed by `variable`,
#'   `variable_label`, `context`, `stat_name`, `stat_label`, `stat_value`,
#'   and `fmt_fn` in that order. Either set of selector pairs may be absent.
#'   `stat_value` is numeric and may contain `NA_real_`; other columns are
#'   character.
#'   Use `stat_name` in the placeholders in `rows$template`; `fmt_fn`
#'   specifies how to format the value. `variable`, `context`, and
#'   `stat_name` must not contain `NA`. The combination of all group and
#'   stratum fields, `variable`, `context`, and `stat_name` must be unique.
#'   All-missing logical text columns are restored to character.
#' @param rows A data frame in display order. Supply character columns
#'   `variable` (ARD identifier), `label` (stub text), and `template`
#'   (for example `"{estimate} ({conf.low}, {conf.high})"`).
#'   Optional columns are `context` (default `"variable"`), exact
#'   `strataN`/`strataN_level` pairs (omitted trailing pairs default to
#'   `NA_character_`), `digits`
#'   (0 to 15 decimals for non-integer statistics, `NA` for format defaults),
#'   and `row_type` (`"level"` by default, `"label"`, `"missing"`, or
#'   `"term"` for an unindented, unbolded row).
#'   An empty template on a `"label"` row creates a heading with no results;
#'   other templates must contain at least one statistic placeholder.
#' @param by Optional character vector naming the grouping columns to display,
#'   in ARD pair order (for example `c("TRT01A", "SEX")`). This selects stored
#'   groups; it does not regroup observations or calculate statistics.
#'   Group tuples with nonmissing levels are taken from the strata requested
#'   by `rows`, then ordered by stored `design:group` rows when available or
#'   by first appearance otherwise. With `NULL`, only ungrouped results are
#'   selected and one result column is shown. To show selected groups across
#'   different strata or include incomplete joint tuples, use `cells` with
#'   exact group and stratum selectors.
#' @param column_labels Optional character vector named by the exact
#'   single-group levels to show, in display order. Use an `NA_character_`
#'   name to select a missing level. For joint groups supply one unnamed
#'   header per tuple, in display order. For a single ungrouped column
#'   supply one header. With `cells`, name labels by every display column
#'   ID instead.
#' @param stub_label Heading for the label column.
#' @param cells Optional explicit cell map. It must contain one record for
#'   every `rows` row and display column, with `row` (1-based row index),
#'   `column` (display column ID), and `blank`. Supply exact
#'   `groupN`/`groupN_level` pairs; omitted trailing group pairs select
#'   missing key components. Set `blank = TRUE` only for a structural
#'   blank. Optional `context` and `strataN`/`strataN_level` columns
#'   override the corresponding row selectors; optional `template` and `digits`
#'   override the row values, with `NA` inheriting the row value. When
#'   `cells` is supplied, `by` must be `NULL` and `column_labels`, if
#'   supplied, must be named by every distinct `cells$column`. Display column
#'   order is the first-appearance order in `cells$column`.
#'
#' @details Without `cells`, each placeholder matches a `stat_name` for the
#'   specified group, stratum, variable and context in every result column.
#'   With `cells`, each populated display cell uses its exact group key and
#'   the row selectors or explicit cell overrides. Every requested key must
#'   exist; a typo or missing result is an error. Structural blanks are
#'   explicit, and stored missing values display as `"NE"` (not estimable;
#'   set with `options(tinyard.missing)`). `NA` in a key
#'   selector is an exact missing key component; only `NA` in `template` or
#'   `digits` means inherit from the row. Use `{{` and `}}` for literal braces.
#'   Supported `fmt_fn` values are `"integer"`, `"decimal"`, `"percent"`,
#'   and `"pvalue"`. Percent values are already on a 0 to 100 scale; add
#'   `%` in the template if desired. P-values (`fmt_fn = "pvalue"`) use
#'   three decimals by default; explicit `digits` (\eqn{d}) changes the
#'   precision but keeps the display bounds, so values below \eqn{10^{-d}}
#'   show as `"<0.001"` (for \eqn{d = 3}) and values above
#'   \eqn{1 - 10^{-d}} as `">0.999"`; a p-value never displays as 0 or 1.
#'   Rounding to three decimals can show 0.0495 as `"0.050"`; set
#'   `digits = 4` on that row or cell for `"0.0495"`. The ARD keeps the
#'   unrounded p-value.
#'
#'   The table supports display verbs and all existing renderers, but not
#'   verbs that compute results or interpolate population counts (`{N}`)
#'   in headers. Mapped cells can select different exact grouping or
#'   stratum keys. Joint group columns are shown under spanners for their
#'   leading component tuples; default headers show the final component.
#' @returns A `tinyard` table. Its `ard` holds the matched result rows in
#'   input order, without rounding or changing their keys.
#' @examples
#' # Start with mock results computed elsewhere, one row per statistic and arm.
#' estimates <- data.frame(
#'   TRT01P = rep(c("Placebo", "Active"), each = 3L),
#'   stat_name = c("estimate", "ci_low", "ci_high"),
#'   stat_label = c("Adjusted mean", "Lower 95% limit", "Upper 95% limit"),
#'   stat_value = c(-1.237, -2.482, 0.008, -3.568, -4.792, -2.344)
#' )
#' efficacy_ard <- ard_custom(estimates, by = "TRT01P",
#'   variable = "CHG", variable_label = "Change from baseline",
#'   context = "adjusted_mean", stat_label = ~stat_label
#' )
#' layout <- data.frame(
#'   variable = "CHG",
#'   context = "adjusted_mean",
#'   label = "Adjusted mean change (95% CI)",
#'   template = "{estimate} ({ci_low}, {ci_high})",
#'   digits = 1L
#' )
#' efficacy_table <- tbl_from_ard(efficacy_ard, layout, by = "TRT01P")
#' efficacy_table$table_body
#' efficacy_table$ard  # Results retain their original precision.
#'
#' # Map arm results and an existing comparison result to separate columns.
#' difference_ard <- subset(efficacy_ard, group1_level == "Active")
#' difference_ard$group1_level <- "Active"
#' difference_ard$context <- "difference"
#' difference_ard$stat_value <- c(-2.331, -4.792, -0.500)
#' mixed_ard <- rbind(efficacy_ard, difference_ard)
#' mixed_rows <- data.frame(
#'   variable = "CHG",
#'   label = c("Adjusted mean (95% CI)", "Difference (95% CI)"),
#'   template = "{estimate} ({ci_low}, {ci_high})",
#'   context = c("adjusted_mean", "difference"),
#'   digits = 1L
#' )
#' cell_map <- data.frame(
#'   row = rep(1:2, each = 3L),
#'   column = rep(c("placebo", "active", "difference"), 2L),
#'   group1 = c("TRT01P", "TRT01P", NA, NA, NA, "TRT01P"),
#'   group1_level = c("Placebo", "Active", NA, NA, NA, "Active"),
#'   context = c("adjusted_mean", "adjusted_mean", NA, NA, NA, "difference"),
#'   blank = c(FALSE, FALSE, TRUE, TRUE, TRUE, FALSE)
#' )
#' mixed_table <- tbl_from_ard(mixed_ard, mixed_rows,
#'   column_labels = c(placebo = "Placebo", active = "Active",
#'     difference = "Active vs Placebo"),
#'   cells = cell_map
#' )
#' mixed_table$table_body
#'
#' # ARD produced by tinyard can also be used directly, without reshaping.
#' fit <- stats::lm(mpg ~ wt + am, data = datasets::mtcars)
#' results <- ard_model(fit)
#' layout <- data.frame(
#'   variable = c("wt", "am"),
#'   context = "model:coefficient:response:student-t",
#'   label = c("Weight", "Manual transmission"),
#'   template = "{estimate} ({conf.low}, {conf.high})",
#'   digits = 2L
#' )
#' tab <- tbl_from_ard(results, layout, column_labels = "Estimate (95% CI)")
#' tab$table_body
#' @seealso `vignette("custom-analyses", package = "tinyard")` for a worked
#'   custom analysis (compute, store as ARD, lay out, and QC);
#'   [ard_custom()], [ard_summary()], [compare_ard()], [as_tinytable()], [as_rtf()]
#' @md
#' @export
tbl_from_ard <- function(ard, rows, by = NULL, column_labels = NULL,
                         stub_label = "Characteristic",
                         cells = NULL) {
  if (is.data.frame(ard)) ard <- .ard_wire_restore(ard)
  problem <- .ard_wire_problem(ard)
  if (!is.null(problem)) {
    .ard_stop("Invalid `ard`: %s Use `ard_custom()` to prepare precomputed results.",
      problem)
  }
  if (!.tlg_text_vector(stub_label) || length(stub_label) != 1L) {
    .ard_stop("`stub_label` must be one non-missing string.")
  }
  group <- .ard_wire_pairs(names(ard), "group")
  strata <- .ard_wire_pairs(names(ard), "strata")
  rows <- .tlg_custom_rows(rows, strata)
  order_rows <- ard$variable == "design" &
    ard$context == .ard_design_group_context & ard$stat_name == "order"
  if (is.null(cells)) {
    columns <- .tlg_custom_columns(ard, by, column_labels, group, strata, rows)
    templates <- lapply(seq_len(nrow(rows)), function(i) {
      template <- rows$template[[i]]
      parsed <- .tlg_parse_template(template, sprintf("`rows$template` in row %d", i))
      if (all(is.na(parsed$keys)) &&
        !(template == "" && rows$row_type[[i]] == "label")) {
        .ard_stop("`rows$template` in row %d must include a statistic placeholder.", i)
      }
      parsed
    })
    ard <- ard[!order_rows, , drop = FALSE]
    matched <- .tlg_custom_match(ard, rows, columns, templates, strata)
  } else {
    if (!is.null(by)) .ard_stop("`by` must be NULL when `cells` is supplied.")
    plan <- .tlg_custom_cell_plan(cells, rows, column_labels, group, strata)
    columns <- plan$columns
    ard <- ard[!order_rows, , drop = FALSE]
    matched <- .tlg_custom_cell_match(ard, rows, plan, group, strata)
  }
  ids <- paste0("result_", seq_along(columns$labels))
  body <- rows[c("variable", "row_type", "label")]
  body[ids] <- matched$cells
  headers <- c(label = unname(stub_label), stats::setNames(columns$labels, ids))
  meta <- list(headers = headers, Ns = numeric(),
    alignments = stats::setNames(c("l", rep("c", length(ids))), names(headers)),
    spanners = list(), footnotes = character())
  tuples <- if (is.null(cells)) columns$tuples else matched$map
  meta <- .tlg_custom_spanners(meta, tuples, group, mapped = !is.null(cells))
  state <- list(kind = "custom")
  if (!is.null(cells)) state$cell_map <- plan$cells
  state$ard_cells <- matched$map
  results <- ard[matched$used, , drop = FALSE]
  rownames(results) <- NULL
  .new_tinyard(body, results, meta, state)
}

#' Normalize the display row specification and its defaults.
#' @noRd
.tlg_custom_rows <- function(rows, strata) {
  .ard_check_data(rows, "rows")
  rows <- as.data.frame(rows)
  defaults <- list(context = "variable", digits = NA_real_, row_type = "level")
  required <- c("variable", "label", "template")
  if (!nrow(rows) || !all(required %in% names(rows))) {
    .ard_stop("`rows` must contain at least one row and columns variable, label, and template.")
  }
  extra <- setdiff(names(rows), c(required, names(defaults), strata))
  if (length(extra)) .ard_stop("Unknown `rows` columns: %s.", paste(extra, collapse = ", "))
  .tlg_custom_check_selectors(rows, strata, "rows")
  rows <- .ard_wire_pad(.ard_wire_restore(rows), 0L, length(strata) %/% 2L)
  .tlg_custom_check_pairs(rows, "strata", "rows")
  for (key in names(defaults)) {
    if (is.null(rows[[key]])) rows[[key]] <- rep(defaults[[key]], nrow(rows))
  }
  for (key in setdiff(names(rows), c("digits", strata))) {
    if (!.tlg_text_vector(rows[[key]])) {
      .ard_stop("`rows$%s` must be a character vector without missing values.", key)
    }
  }
  if (any(!rows$row_type %in% c("label", "level", "missing", "term"))) {
    .ard_stop(paste(
      '`rows$row_type` must contain only "label", "level", "missing", or "term".'
    ))
  }
  digits <- rows$digits
  if (is.logical(digits) && is.null(dim(digits)) && all(is.na(digits))) {
    digits <- as.numeric(digits)
  }
  if (!.tlg_numeric_vector(digits) ||
    any(digits < 0 | digits > 15 | digits != trunc(digits), na.rm = TRUE)) {
    .ard_stop("`rows$digits` must contain whole numbers from 0 to 15 or NA.")
  }
  rows$digits <- digits
  rows
}

#' Validate the shape and types of a supplied selector prefix.
#' @noRd
.tlg_custom_check_selectors <- function(data, columns, arg) {
  supplied <- columns[columns %in% names(data)]
  if (length(supplied) %% 2L ||
    !identical(supplied, columns[seq_along(supplied)])) {
    .ard_stop("`%s` selectors must be consecutive complete pairs.", arg)
  }
  for (key in supplied) {
    x <- data[[key]]
    if (!.tlg_text_vector(x, allow_na = TRUE) &&
      !(is.logical(x) && is.null(dim(x)) && all(is.na(x)))) {
      .ard_stop("`%s$%s` must be a character vector with NA allowed.", arg, key)
    }
  }
}

#' Validate selectors after applying defaults and overrides.
#' @noRd
.tlg_custom_check_pairs <- function(data, stem, arg) {
  problem <- .ard_wire_pair_problem(data, stem)
  if (!is.null(problem)) .ard_stop("Invalid `%s` %s selectors: %s", arg, stem, problem)
}

#' Identify group tuples and order them without using display labels as keys.
#' @noRd
.tlg_custom_columns <- function(ard, by, labels, group, strata, rows) {
  group_names <- group[!endsWith(group, "_level")]
  if (!is.null(by) &&
    (!.tlg_text_vector(by) || !length(by) || any(!nzchar(by)) ||
      length(by) > length(group_names))) {
    .ard_stop("`by` must be NULL or nonempty ARD grouping names in pair order.")
  }
  grouping <- !is.null(by)
  expected <- c(by, rep(NA_character_, length(group_names) - length(by)))
  select <- rep(TRUE, nrow(ard))
  for (j in seq_along(group_names)) {
    select <- select & ard[[group_names[j]]] %in% expected[j]
  }
  design <- select & ard$variable == "design" &
    ard$context == .ard_design_group_context & ard$stat_name == "order"
  row_strata <- unique(.ard_wire_keys(rows[rows$template != "", , drop = FALSE], strata))
  in_strata <- .ard_wire_keys(ard, strata) %in% row_strata
  candidates <- select & !design & (in_strata | !length(row_strata))
  tuples <- ard[candidates, group, drop = FALSE]
  tuple_key <- .ard_wire_keys(tuples, group)
  first <- !duplicated(tuple_key)
  tuples <- tuples[first, , drop = FALSE]
  tuple_key <- tuple_key[first]
  if (!grouping) {
    # A heading may be displayed without any stored results.
    tuples <- ard[NA_integer_, group, drop = FALSE]
    if (!is.null(labels) &&
      (!.tlg_text_vector(labels) || length(labels) != 1L ||
        (!is.null(names(labels)) && !is.na(names(labels))))) {
      .ard_stop("`column_labels` must give one header for an ungrouped table.")
    }
    if (is.null(labels)) labels <- "Result"
    return(list(tuples = tuples, labels = unname(labels)))
  }
  level_cols <- paste0(group_names[seq_along(by)], "_level")
  if (!is.null(labels) && (!.tlg_text_vector(labels) || !length(labels))) {
    .ard_stop("`column_labels` must be a nonempty character vector.")
  }
  if (length(by) == 1L && !is.null(labels)) {
    keys <- names(labels)
    if (is.null(keys) || anyDuplicated(keys)) {
      .ard_stop("`column_labels` must name distinct group levels.")
    }
    at <- match(keys, tuples[[level_cols]])
    if (anyNA(at)) .ard_stop("`column_labels` selects an unknown ARD group level.")
    return(list(tuples = tuples[at, , drop = FALSE], labels = unname(labels)))
  }
  # Group order rows may be global or stratum-specific. Prefer the order
  # for the first requested stratum with metadata, then any global order.
  ranked <- ard[design, , drop = FALSE]
  design_strata <- .ard_wire_keys(ranked, strata)
  global <- Reduce(`&`, lapply(ranked[strata], is.na), init = rep(TRUE, nrow(ranked)))
  priority <- match(design_strata, row_strata)
  priority[is.na(priority) & global] <- length(row_strata) + 1L
  eligible <- which(!is.na(priority) & is.finite(ranked$stat_value))
  ranked <- ranked[eligible[order(priority[eligible], ranked$stat_value[eligible])],
    , drop = FALSE]
  rank <- match(tuple_key, .ard_wire_keys(ranked, group))
  available <- stats::complete.cases(tuples[level_cols])
  at <- order(rank, na.last = TRUE)
  tuples <- tuples[at[available[at]], , drop = FALSE]
  if (!nrow(tuples)) {
    .ard_stop("No ARD group levels found for `by = %s`.", paste(by, collapse = ", "))
  }
  if (!is.null(labels)) {
    if (!is.null(names(labels)) || length(labels) != nrow(tuples)) {
      .ard_stop("`column_labels` must give one unnamed header per joint group tuple.")
    }
  } else {
    labels <- do.call(paste, c(unname(as.list(tuples[level_cols])), sep = " / "))
  }
  list(tuples = tuples, labels = unname(labels))
}

#' Validate and order an explicit display-cell map.
#' @noRd
.tlg_custom_cell_plan <- function(cells, rows, labels, group, strata) {
  .ard_check_data(cells, "cells")
  cells <- as.data.frame(cells)
  required <- c("row", "column", "blank")
  optional <- c("context", "template", "digits", group, strata)
  if (!nrow(cells) || !all(required %in% names(cells)) ||
    length(setdiff(names(cells), c(required, optional)))) {
    .ard_stop("`cells` must contain row, column, and blank, with only supported selector and format columns.")
  }
  if (!.tlg_numeric_vector(cells$row) || anyNA(cells$row) ||
    any(cells$row < 1 | cells$row > nrow(rows) | cells$row != trunc(cells$row))) {
    .ard_stop("`cells$row` must contain valid 1-based row indexes.")
  }
  if (!.tlg_text_vector(cells$column) || any(!nzchar(cells$column))) {
    .ard_stop("`cells$column` must contain nonempty display column IDs.")
  }
  .tlg_custom_check_selectors(cells, group, "cells")
  .tlg_custom_check_selectors(cells, strata, "cells")
  cells <- .ard_wire_restore(cells)
  for (key in c("context", "template")) {
    if (key %in% names(cells) &&
      !.tlg_text_vector(cells[[key]], allow_na = TRUE)) {
      .ard_stop("`cells$%s` must be a character vector with NA allowed.", key)
    }
  }
  if (!is.logical(cells$blank) || !is.null(dim(cells$blank)) || anyNA(cells$blank)) {
    .ard_stop("`cells$blank` must contain only TRUE or FALSE.")
  }
  if (any(!is.na(cells[cells$blank, intersect(group, names(cells)), drop = FALSE]))) {
    .ard_stop("Structural blank cells must not select an ARD group key.")
  }
  if (is.logical(cells$digits) && is.null(dim(cells$digits)) && all(is.na(cells$digits))) {
    cells$digits <- as.numeric(cells$digits)
  }
  if ("digits" %in% names(cells) &&
    (!.tlg_numeric_vector(cells$digits) ||
      any(cells$digits < 0 | cells$digits > 15 |
        cells$digits != trunc(cells$digits), na.rm = TRUE))) {
    .ard_stop("`cells$digits` must contain whole numbers from 0 to 15 or NA.")
  }
  columns <- unique(cells$column)
  if (nrow(cells) != nrow(rows) * length(columns) ||
    anyDuplicated(cells[c("row", "column")])) {
    .ard_stop("`cells` must specify every row and column coordinate exactly once.")
  }
  cells$row <- as.integer(cells$row)
  cells <- cells[order(match(cells$column, columns), cells$row), , drop = FALSE]
  for (key in c("context", strata)) {
    if (!key %in% names(cells)) cells[[key]] <- rows[[key]][cells$row]
  }
  cells <- .ard_wire_pad(cells, length(group) %/% 2L, length(strata) %/% 2L)
  if (!"template" %in% names(cells)) cells$template <- NA_character_
  cells$template[is.na(cells$template)] <- rows$template[cells$row[is.na(cells$template)]]
  if (!"digits" %in% names(cells)) cells$digits <- NA_real_
  cells$digits[is.na(cells$digits)] <- rows$digits[cells$row[is.na(cells$digits)]]
  active <- !cells$blank
  .tlg_custom_check_pairs(cells[active, , drop = FALSE], "group", "cells")
  .tlg_custom_check_pairs(cells[active, , drop = FALSE], "strata", "cells")
  if (anyNA(cells$context[active]) || any(!nzchar(cells$context[active]))) {
    .ard_stop("Populated `cells` need a context and valid stratum selectors.")
  }
  if (any(vapply(seq_len(nrow(rows)), function(r) {
    all(cells$blank[cells$row == r])
  }, logical(1)) & rows$row_type != "label")) {
    .ard_stop("Only `label` rows may be entirely blank in `cells`.")
  }
  if (!is.null(labels)) {
    ids <- names(labels)
    if (!.tlg_text_vector(labels) || !length(labels) || is.null(ids) ||
      anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids) ||
      !setequal(ids, columns)) {
      .ard_stop("`column_labels` must name every distinct `cells$column` exactly once.")
    }
    labels <- unname(labels[match(columns, ids)])
  } else {
    labels <- columns
  }
  list(
    cells = cells,
    columns = list(levels = columns, labels = unname(labels))
  )
}

#' Resolve exact keys and format cells from an explicit map.
#' @noRd
.tlg_custom_cell_match <- function(ard, rows, plan, group, strata) {
  cells <- plan$cells
  active <- which(!cells$blank)
  templates <- lapply(active, function(i) {
    template <- cells$template[i]
    parsed <- .tlg_parse_template(template, sprintf(
      "`cells$template` at row %d, column `%s`",
      cells$row[i], cells$column[i]
    ))
    if (all(is.na(parsed$keys))) {
      .ard_stop("A populated cell at row %d, column `%s` needs a statistic placeholder.",
        cells$row[i], cells$column[i])
    }
    parsed
  })
  keys <- lapply(templates, function(parsed) parsed$keys[!is.na(parsed$keys)])
  cell_id <- rep(active, lengths(keys))
  row <- cells$row[cell_id]
  required <- cells[cell_id, c(group, strata, "context"), drop = FALSE]
  required$variable <- rows$variable[row]
  required$stat_name <- as.character(unlist(keys, use.names = FALSE))
  matched <- match(.ard_wire_keys(required), .ard_wire_keys(ard))
  if (anyNA(matched)) {
    bad <- which(is.na(matched))[[1L]]
    cell <- cell_id[bad]
    .ard_stop("Missing statistic `%s` for row %d, column `%s`.",
      required$stat_name[bad], cells$row[cell], cells$column[cell])
  }
  formatted <- .tlg_custom_values(
    ard[matched, , drop = FALSE], cells$digits[cell_id]
  )
  tokens <- split(seq_along(cell_id), factor(cell_id, levels = active))
  values <- rep("", nrow(cells))
  for (i in active) {
    tokens_i <- tokens[[match(i, active)]]
    values[i] <- .tlg_fill_template(
      templates[[match(i, active)]], formatted[tokens_i]
    )
  }
  display <- lapply(seq_along(plan$columns$levels), function(j) {
    column <- plan$columns$levels[j]
    out <- rep("", nrow(rows))
    use <- which(cells$column == column)
    out[cells$row[use]] <- values[use]
    out
  })
  map <- .tlg_wire_cell_map(row,
    paste0("result_", match(cells$column[cell_id], plan$columns$levels)),
    required)
  list(cells = display, used = sort(unique(matched)), map = map)
}

#' Resolve full result keys once, then assemble the display cells.
#' @noRd
.tlg_custom_match <- function(ard, rows, columns, templates, strata) {
  keys <- lapply(templates, function(parsed) parsed$keys[!is.na(parsed$keys)])
  row <- rep(seq_len(nrow(rows)), lengths(keys))
  required <- rows[row, c(strata, "variable", "context"), drop = FALSE]
  required$stat_name <- as.character(unlist(keys, use.names = FALSE))
  # Expand the full keys in column order for a single match.
  j <- rep(seq_along(columns$labels), each = length(row))
  i <- rep(seq_along(row), length(columns$labels))
  required <- cbind(columns$tuples[j, , drop = FALSE], required[i, , drop = FALSE])
  matched <- match(.ard_wire_keys(required), .ard_wire_keys(ard))
  if (anyNA(matched)) {
    bad <- which(is.na(matched))[[1L]]
    r <- row[i[bad]]
    .ard_stop("Missing statistic `%s` for row %d (%s), column %d (%s).",
      required$stat_name[bad], r, rows$label[r], j[bad], columns$labels[j[bad]])
  }
  formatted <- .tlg_custom_values(
    ard[matched, , drop = FALSE], rows$digits[row[i]]
  )
  text <- matrix(formatted, nrow = length(row), ncol = length(columns$labels))
  tokens <- split(seq_along(row), factor(row, levels = seq_len(nrow(rows))))
  cells <- lapply(seq_along(columns$labels), function(col) {
    vapply(seq_along(templates), function(r) {
      value <- text[tokens[[r]], col]
      if (length(value) && all(is.na(value))) return("")
      .tlg_fill_template(templates[[r]], value)
    }, character(1))
  })
  map <- .tlg_wire_cell_map(row[i], paste0("result_", j), required)
  list(cells = cells, used = sort(unique(matched)), map = map)
}

#' Format one header tier from contiguous runs of exact leading group tuples.
#' @noRd
.tlg_custom_spanners <- function(meta, tuples, group, mapped) {
  if (length(group) < 4L) return(meta)
  ids <- setdiff(names(meta$headers), "label")
  levels <- group[endsWith(group, "_level")]
  group_names <- group[!endsWith(group, "_level")]
  prefix <- label <- rep(NA_character_, length(ids))
  header <- unname(meta$headers[ids])
  for (j in seq_along(ids)) {
    tuple <- if (mapped) {
      unique(tuples[tuples$column == ids[j], group, drop = FALSE])
    } else {
      tuples[j, , drop = FALSE]
    }
    if (nrow(tuple) != 1L) next
    active <- which(!is.na(tuple[group_names]))
    if (length(active) < 2L || anyNA(tuple[levels[active]])) next
    lead <- active[-length(active)]
    values <- unlist(tuple[levels[active]], use.names = FALSE)
    label[j] <- .ard_tuple_label(values[lead])
    # A header can include the full tuple followed by a count or other note.
    # Strip the printed prefix once nested, never use it to match results.
    full <- paste(values, collapse = " / ")
    if (header[j] == full || startsWith(header[j], paste0(full, "\n"))) {
      header[j] <- paste0(values[length(active)], substring(header[j], nchar(full) + 1L))
    }
    prefix[j] <- .ard_wire_keys(tuple, group[seq_len(2L * length(lead))])
  }
  grouped <- which(!is.na(prefix))
  if (!length(grouped)) return(meta)
  runs <- cumsum(c(TRUE, diff(grouped) != 1L |
    prefix[grouped][-1L] != prefix[grouped][-length(grouped)]))
  spanners <- label[grouped][!duplicated(runs)]
  spanners[!nzchar(spanners)] <- '""'
  spanners <- make.unique(spanners)
  meta$spanners <- stats::setNames(unname(split(ids[grouped], runs)), spanners)
  meta$headers[ids[grouped]] <- header[grouped]
  meta
}

#' Format selected statistics without changing their numeric ARD values.
#' @noRd
.tlg_custom_values <- function(ard, digits) {
  .tlg_check_fmt_fn(ard)
  formats <- ard$fmt_fn
  value <- ard$stat_value
  p <- formats == "pvalue"
  if (any(p & (value < 0 | value > 1), na.rm = TRUE)) {
    .ard_stop("`pvalue` results must be between 0 and 1 or missing.")
  }
  bounded <- p & !is.na(value)
  p_digits <- ifelse(is.na(digits), 3, digits)
  formats[p] <- "decimal"
  defaults <- is.na(digits) | formats == "integer"
  digits[defaults] <- .tlg_digits[formats[defaults]]
  text <- .tlg_format_fixed(value, digits)
  # Explicit digits change the precision of p-values, never their bounds.
  text[bounded] <- mapply(.tlg_pvalue, value[bounded], p_digits[bounded],
    USE.NAMES = FALSE)
  text[is.na(value)] <- .tlg_missing()
  text
}
