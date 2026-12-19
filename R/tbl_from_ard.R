#' Render a table from precomputed analysis results
#'
#' Map a numeric ARD to a clinical table without recomputing statistics.
#' Use this for custom analyses or layouts not provided by a table builder.
#'
#' @param ard A data frame of precomputed analysis results, either produced by
#'   a tinyard `ard_*()` function or constructed from results computed
#'   elsewhere. Each row represents one statistic for a particular variable,
#'   context, group, and stratum. Supply exactly these columns in order:
#'   `group_var`, `group_level`, `strata_var`, `strata_level`, `variable`,
#'   `variable_label`, `context`, `stat_name`, `stat_label`, `stat_value`, and
#'   `fmt_fn`. `stat_value` is numeric and may contain `NA_real_`; all other
#'   columns are character and use `NA_character_` where missing values are
#'   allowed. All columns must be present, even when their values are `NA`.
#'   Use `stat_name` in the placeholders in `rows$template`; `fmt_fn`
#'   specifies how to format the value. `variable`, `context`, and
#'   `stat_name` must not contain `NA`. The combination of `group_var`,
#'   `group_level`, `strata_var`, `strata_level`, `variable`, `context`, and
#'   `stat_name` must be unique. For unstratified results, set both stratum
#'   fields to `NA_character_`; otherwise `strata_var` must be nonempty and
#'   `strata_level` may be `NA_character_`. Group fields may be
#'   `NA_character_`. All-missing
#'   logical text columns are restored to character.
#' @param rows A data frame in display order. Supply character columns
#'   `variable` (ARD identifier), `label` (stub text), and `template`
#'   (for example `"{estimate} ({conf.low}, {conf.high})"`).
#'   Optional columns are `context` (default `"variable"`), `strata_var`
#'   and `strata_level` (both default to `NA_character_`), `digits`
#'   (0 to 15 decimals for non-integer statistics, `NA` for format defaults),
#'   and `row_type` (`"level"` by default, `"label"`, `"missing"`, or
#'   `"term"` for an unindented, unbolded row).
#'   An empty template on a `"label"` row creates a heading with no results;
#'   other templates must contain at least one statistic placeholder.
#' @param by One ARD `group_var` to display. Nonmissing `group_level`s appear
#'   in first-appearance order unless selected by `column_labels`.
#'   With `NULL`, select rows with missing `group_var` and show a single
#'   `group_level` (which can itself be missing).
#' @param column_labels Optional character vector named by the exact
#'   `group_level`s to show, in display order. Its values are the column
#'   headers; use an `NA_character_` name to select a missing level.
#'   For a single ungrouped column this can also be one unnamed header. With
#'   `cells`, name labels by every display column ID instead.
#' @param stub_label Heading for the label column.
#' @param cells Optional explicit cell map. It must contain one record for
#'   every `rows` row and display column, with `row` (1-based row index),
#'   `column` (display column ID), `group_var`, `group_level`, and `blank`.
#'   Group fields are exact ARD key values; `NA` is an exact missing key
#'   component. Set `blank = TRUE` only for a structural blank. Optional
#'   `context`, `strata_var`, and `strata_level` columns override the
#'   corresponding row selectors; optional `template` and `digits`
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
#'   explicit, and stored missing values display as `"NE"` (not estimable). `NA` in a key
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
#'   in headers. Without `cells`, display at most one grouping variable;
#'   mapped cells can select different exact grouping or stratum keys.
#' @returns A `tinyard` table. Its `ard` holds the matched result rows in
#'   input order, without rounding or changing their keys.
#' @examples
#' # Start with mock results computed elsewhere, one row per statistic and arm.
#' efficacy_ard <- data.frame(
#'   group_var = "TRT01P",
#'   group_level = rep(c("Placebo", "Active"), each = 3L),
#'   strata_var = NA_character_,
#'   strata_level = NA_character_,
#'   variable = "CHG",
#'   variable_label = "Change from baseline",
#'   context = "adjusted_mean",
#'   stat_name = c("estimate", "ci_low", "ci_high"),
#'   stat_label = c("Adjusted mean", "Lower 95% limit", "Upper 95% limit"),
#'   stat_value = c(-1.237, -2.482, 0.008, -3.568, -4.792, -2.344),
#'   fmt_fn = "decimal"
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
#' difference_ard <- efficacy_ard[4:6, ]
#' difference_ard$group_level <- "Active vs Placebo"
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
#'   group_var = c("TRT01P", "TRT01P", NA, NA, NA, "TRT01P"),
#'   group_level = c("Placebo", "Active", NA, NA, NA, "Active vs Placebo"),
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
#'   [ard_summary()], [compare_ard()], [as_tinytable()], [as_rtf()]
#' @md
#' @export
tbl_from_ard <- function(ard, rows, by = NULL, column_labels = NULL,
                         stub_label = "Characteristic",
                         cells = NULL) {
  .ard_check_data(ard, "ard")
  ard <- .ard_restore_types(ard)
  problem <- .tlg_ard_problem(ard)
  if (!is.null(problem)) .ard_stop("Invalid `ard`: %s", problem)
  if (!.tlg_text_vector(stub_label) || length(stub_label) != 1L) {
    .ard_stop("`stub_label` must be one non-missing string.")
  }
  rows <- .tlg_custom_rows(rows)
  if (is.null(cells)) {
    columns <- .tlg_custom_columns(ard, by, column_labels)
    templates <- lapply(seq_len(nrow(rows)), function(i) {
      template <- rows$template[[i]]
      parsed <- .tlg_parse_template(template, sprintf("`rows$template` in row %d", i))
      if (all(is.na(parsed$keys)) &&
        !(template == "" && rows$row_type[[i]] == "label")) {
        .ard_stop("`rows$template` in row %d must include a statistic placeholder.", i)
      }
      parsed
    })
    matched <- .tlg_custom_match(ard, rows, columns, templates)
  } else {
    if (!is.null(by)) .ard_stop("`by` must be NULL when `cells` is supplied.")
    plan <- .tlg_custom_cell_plan(cells, rows, column_labels)
    columns <- plan$columns
    matched <- .tlg_custom_cell_match(ard, rows, plan)
  }
  ids <- paste0("result_", seq_along(columns$levels))
  body <- rows[c("variable", "row_type", "label")]
  body[ids] <- matched$cells
  headers <- c(label = unname(stub_label), stats::setNames(columns$labels, ids))
  meta <- list(headers = headers, Ns = numeric(),
    alignments = stats::setNames(c("l", rep("c", length(ids))), names(headers)),
    spanners = list(), footnotes = character())
  state <- list(kind = "custom")
  if (!is.null(cells)) state$cell_map <- plan$cells
  state$ard_cells <- matched$map
  results <- ard[matched$used, , drop = FALSE]
  rownames(results) <- NULL
  .new_tinyard(body, results, meta, state)
}

#' Normalize the display row specification and its defaults.
#' @noRd
.tlg_custom_rows <- function(rows) {
  .ard_check_data(rows, "rows")
  rows <- as.data.frame(rows)
  defaults <- list(context = "variable", strata_var = NA_character_,
    strata_level = NA_character_, digits = NA_real_, row_type = "level")
  required <- c("variable", "label", "template")
  if (!nrow(rows) || !all(required %in% names(rows))) {
    .ard_stop("`rows` must contain at least one row and columns variable, label, and template.")
  }
  extra <- setdiff(names(rows), c(required, names(defaults)))
  if (length(extra)) .ard_stop("Unknown `rows` columns: %s.", paste(extra, collapse = ", "))
  for (key in names(defaults)) {
    if (is.null(rows[[key]])) rows[[key]] <- rep(defaults[[key]], nrow(rows))
  }
  for (key in setdiff(names(rows), "digits")) {
    stratum <- key %in% c("strata_var", "strata_level")
    if (!.tlg_text_vector(rows[[key]], allow_na = stratum)) {
      .ard_stop("`rows$%s` must be a character vector%s.", key,
        if (stratum) "" else " without missing values")
    }
  }
  if (any(!rows$row_type %in% c("label", "level", "missing", "term"))) {
    .ard_stop(paste(
      '`rows$row_type` must contain only "label", "level", "missing", or "term".'
    ))
  }
  if (any(!is.na(rows$strata_var) & !nzchar(rows$strata_var)) ||
    any(is.na(rows$strata_var) & !is.na(rows$strata_level))) {
    .ard_stop("`rows$strata_var` must be nonempty when supplied and is required for a stratum level.")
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

#' Identify the result groups and their display labels.
#' @noRd
.tlg_custom_columns <- function(ard, by, labels) {
  if (!is.null(by) &&
    (!.tlg_text_vector(by) || length(by) != 1L || !nzchar(by))) {
    .ard_stop("`by` must be NULL or one nonempty ARD group variable name.")
  }
  group <- if (is.null(by)) NA_character_ else by
  levels <- unique(ard$group_level[ard$group_var %in% group])
  if (is.null(by) && !length(levels)) levels <- NA_character_
  if (!is.null(by)) levels <- levels[!is.na(levels)]
  if (!is.null(labels)) {
    keys <- names(labels)
    if (!.tlg_text_vector(labels) || !length(labels) || anyDuplicated(keys) ||
      (!is.null(by) && is.null(keys)) ||
      (is.null(by) && length(labels) != 1L)) {
      .ard_stop("`column_labels` must name distinct group levels or give one header for an ungrouped table.")
    }
    if (!is.null(keys)) levels <- keys
  }
  if (!length(levels)) .ard_stop("No ARD group levels found for `by = \"%s\"`.", by)
  if (is.null(by) && length(levels) != 1L) {
    .ard_stop("Select one ungrouped ARD level with a named `column_labels` value.")
  }
  if (is.null(labels)) labels <- ifelse(is.na(levels), "Result", levels)
  list(group = group, levels = levels, labels = unname(labels))
}

#' Validate and order an explicit display-cell map.
#' @noRd
.tlg_custom_cell_plan <- function(cells, rows, labels) {
  .ard_check_data(cells, "cells")
  cells <- as.data.frame(cells)
  required <- c("row", "column", "group_var", "group_level", "blank")
  optional <- c("context", "strata_var", "strata_level", "template", "digits")
  if (!nrow(cells) || !all(required %in% names(cells)) ||
    length(setdiff(names(cells), c(required, optional)))) {
    .ard_stop("`cells` must contain row, column, group_var, group_level, and blank.")
  }
  if (!.tlg_numeric_vector(cells$row) || anyNA(cells$row) ||
    any(cells$row < 1 | cells$row > nrow(rows) | cells$row != trunc(cells$row))) {
    .ard_stop("`cells$row` must contain valid 1-based row indexes.")
  }
  if (!.tlg_text_vector(cells$column) || any(!nzchar(cells$column))) {
    .ard_stop("`cells$column` must contain nonempty display column IDs.")
  }
  for (key in c("group_var", "group_level",
    intersect(optional, c("context", "strata_var", "strata_level", "template")))) {
    if (key %in% names(cells) &&
      !.tlg_text_vector(cells[[key]], allow_na = TRUE)) {
      .ard_stop("`cells$%s` must be a character vector with NA allowed.", key)
    }
  }
  if (!is.logical(cells$blank) || anyNA(cells$blank)) {
    .ard_stop("`cells$blank` must contain only TRUE or FALSE.")
  }
  if (any(cells$blank &
    (!is.na(cells$group_var) | !is.na(cells$group_level)))) {
    .ard_stop("Structural blank cells must not select an ARD group key.")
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
  for (key in c("context", "strata_var", "strata_level")) {
    if (!key %in% names(cells)) cells[[key]] <- rows[[key]][cells$row]
  }
  if (!"template" %in% names(cells)) cells$template <- NA_character_
  cells$template[is.na(cells$template)] <- rows$template[cells$row[is.na(cells$template)]]
  if (!"digits" %in% names(cells)) cells$digits <- NA_real_
  cells$digits[is.na(cells$digits)] <- rows$digits[cells$row[is.na(cells$digits)]]
  active <- !cells$blank
  if (anyNA(cells$context[active]) || any(!nzchar(cells$context[active])) ||
    any(!is.na(cells$strata_var[active]) & !nzchar(cells$strata_var[active])) ||
    any(is.na(cells$strata_var[active]) & !is.na(cells$strata_level[active]))) {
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
.tlg_custom_cell_match <- function(ard, rows, plan) {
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
  required <- rows[row, c("strata_var", "strata_level", "variable", "context"),
    drop = FALSE]
  for (key in c("strata_var", "strata_level", "context")) {
    required[[key]] <- cells[[key]][cell_id]
  }
  required$stat_name <- as.character(unlist(keys, use.names = FALSE))
  required$group_var <- cells$group_var[cell_id]
  required$group_level <- cells$group_level[cell_id]
  matched <- match(.ard_keys(required), .ard_keys(ard))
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
  map <- .tlg_cell_map(row,
    paste0("result_", match(cells$column[cell_id], plan$columns$levels)),
    required)
  list(cells = display, used = sort(unique(matched)), map = map)
}

#' Resolve full result keys once, then assemble the display cells.
#' @noRd
.tlg_custom_match <- function(ard, rows, columns, templates) {
  keys <- lapply(templates, function(parsed) parsed$keys[!is.na(parsed$keys)])
  row <- rep(seq_len(nrow(rows)), lengths(keys))
  required <- rows[row, c("strata_var", "strata_level", "variable", "context")]
  required$stat_name <- as.character(unlist(keys, use.names = FALSE))
  # Expand the full keys in column order for a single match.
  j <- rep(seq_along(columns$levels), each = length(row))
  i <- rep(seq_along(row), length(columns$levels))
  required <- required[i, , drop = FALSE]
  required$group_level <- columns$levels[j]
  required$group_var <- rep(columns$group, length(i))
  matched <- match(.ard_keys(required), .ard_keys(ard))
  if (anyNA(matched)) {
    bad <- which(is.na(matched))[[1L]]
    r <- row[i[bad]]
    .ard_stop("Missing statistic `%s` for row %d (%s), column %d (%s).",
      required$stat_name[bad], r, rows$label[r], j[bad], columns$labels[j[bad]])
  }
  formatted <- .tlg_custom_values(
    ard[matched, , drop = FALSE], rows$digits[row[i]]
  )
  text <- matrix(formatted, nrow = length(row), ncol = length(columns$levels))
  tokens <- split(seq_along(row), factor(row, levels = seq_len(nrow(rows))))
  cells <- lapply(seq_along(columns$levels), function(col) {
    vapply(seq_along(templates), function(r) {
      value <- text[tokens[[r]], col]
      if (length(value) && all(is.na(value))) return("")
      .tlg_fill_template(templates[[r]], value)
    }, character(1))
  })
  map <- .tlg_cell_map(row[i], paste0("result_", j), required)
  list(cells = cells, used = sort(unique(matched)), map = map)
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
  text[is.na(value)] <- .tlg_missing
  text
}
