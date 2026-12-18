#' Render a table from precomputed analysis results
#'
#' Map a numeric ARD to a clinical table without recomputing statistics.
#' Use this for custom analyses or layouts not provided by a table builder.
#'
#' @param ard A data frame with the ordered columns and types returned by
#'   [ard_continuous()], and no duplicate result keys.
#' @param rows A data frame in display order. Supply character columns
#'   `variable` (ARD identifier), `label` (stub text), and `template`
#'   (for example `"{estimate} ({conf.low}, {conf.high})"`).
#'   Optional columns are `context` (default `"variable"`), `strata_var`
#'   and `strata_level` (both default to `NA_character_`), `digits`
#'   (0 to 15 decimals for non-integer statistics, `NA` for format defaults),
#'   and `row_type` (`"level"` by default, `"label"` or `"missing"`).
#'   An empty template on a `"label"` row creates a heading with no results;
#'   other templates must contain at least one statistic placeholder.
#' @param by One ARD `group_var` to display. Nonmissing `group_level`s appear
#'   in first-appearance order unless selected by `column_labels`.
#'   With `NULL`, select rows with missing `group_var` and show a single
#'   `group_level` (which can itself be missing).
#' @param column_labels Optional character vector named by the exact
#'   `group_level`s to show, in display order. Its values are the column
#'   headers; use an `NA_character_` name to select a missing level.
#'   For a single ungrouped column this can also be one unnamed header.
#' @param stub_label Heading for the label column.
#'
#' @details Each placeholder matches a `stat_name` for the specified group,
#'   stratum, variable and context. Missing keys are errors; stored missing
#'   values display as `"-"`. Use `{{` and `}}` for literal braces.
#'   Supported `fmt_fn` values are `"integer"`, `"decimal"`, `"percent"`,
#'   and `"pvalue"`. Percent values are already on a 0 to 100 scale; add
#'   `%` in the template if desired. By default p-values use the display
#'   bounds of [add_p()]; explicit `digits` instead gives fixed decimals.
#'
#'   The table supports display verbs and all existing renderers, but not
#'   verbs that compute results or interpolate population counts (`{N}`)
#'   in headers. Display at most one grouping variable per table.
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
#' @seealso [tbl_from_analysis()], [compare_ard()], [as_tinytable()], [as_rtf()]
#' @md
#' @export
tbl_from_ard <- function(ard, rows, by = NULL, column_labels = NULL,
                         stub_label = "Characteristic") {
  .ard_check_data(ard, "ard")
  ard <- as.data.frame(ard)
  problem <- .tlg_ard_problem(ard)
  if (!is.null(problem)) .ard_stop("Invalid `ard`: %s", problem)
  if (!.tlg_text_vector(stub_label) || length(stub_label) != 1L) {
    .ard_stop("`stub_label` must be one non-missing string.")
  }
  rows <- .tlg_custom_rows(rows)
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
  ids <- paste0("result_", seq_along(columns$levels))
  body <- rows[c("variable", "row_type", "label")]
  body[ids] <- matched$cells
  headers <- c(label = unname(stub_label), stats::setNames(columns$labels, ids))
  meta <- list(headers = headers, Ns = numeric(),
    alignments = stats::setNames(c("l", rep("c", length(ids))), names(headers)),
    spanners = list(), footnotes = character())
  .new_tinyard(body, ard[matched$used, , drop = FALSE], meta, list(kind = "custom"))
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
  if (any(!rows$row_type %in% c("label", "level", "missing"))) {
    .ard_stop('`rows$row_type` must contain only "label", "level", or "missing".')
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
  formatted <- .tlg_custom_values(ard[matched, , drop = FALSE], rows$digits[row[i]])
  text <- matrix(formatted, nrow = length(row), ncol = length(columns$levels))
  tokens <- split(seq_along(row), factor(row, levels = seq_len(nrow(rows))))
  cells <- lapply(seq_along(columns$levels), function(col) {
    vapply(seq_along(templates), function(r) {
      .tlg_fill_template(templates[[r]], text[tokens[[r]], col])
    }, character(1))
  })
  list(cells = cells, used = sort(unique(matched)))
}

#' Format selected statistics without changing their numeric ARD values.
#' @noRd
.tlg_custom_values <- function(ard, digits) {
  formats <- ard$fmt_fn
  value <- ard$stat_value
  unknown <- !formats %in% c(names(.tlg_digits), "pvalue")
  if (any(unknown)) {
    k <- which(unknown)[[1L]]
    .ard_stop("Unsupported `fmt_fn` `%s` for statistic `%s`.", formats[k], ard$stat_name[k])
  }
  p <- formats == "pvalue"
  if (any(p & (value < 0 | value > 1), na.rm = TRUE)) {
    .ard_stop("`pvalue` results must be between 0 and 1 or missing.")
  }
  bounded <- p & is.na(digits) & !is.na(value)
  formats[p] <- "decimal"
  defaults <- is.na(digits) | formats == "integer"
  digits[defaults] <- .tlg_digits[formats[defaults]]
  text <- .tlg_format_fixed(value, digits)
  text[bounded] <- vapply(value[bounded], .tlg_pvalue, character(1))
  text[is.na(value)] <- "-"
  text
}
