#' Convert precomputed statistics to a flat ARD
#'
#' @param data Data frame of precomputed results. No statistics are calculated.
#' @param by,strata `NULL` or character vectors of distinct input column names
#'   for the group and stratum components, respectively. A column cannot
#'   appear in both.
#' @param variable,variable_label,context A literal character scalar or a
#'   one-sided formula naming one input column, e.g. `~endpoint`. A string is
#'   always literal, even if it matches a column name. Formulas must contain
#'   only the column name, not an expression. `variable_label = NULL` uses
#'   the resolved `variable`.
#' @param stats In wide mode, a nonempty character vector naming numeric input
#'   columns. Column names become statistic IDs, or supply a fully named
#'   vector such as `c(estimate = "est", p.value = "p")` to use different IDs.
#'   In long mode, leave `stats = NULL`.
#' @param stat_name,stat_value In long mode, column names for the statistic ID
#'   and numeric value. Omit both arguments in wide mode.
#' @param stat_label,fmt_fn Literal character scalars or one-sided column
#'   formulas as above. In wide mode these also accept character vectors
#'   named by all statistic IDs. `stat_label = NULL` uses the statistic ID.
#'   `fmt_fn = NULL` uses `"pvalue"` for `"p.value"` and `"decimal"` otherwise.
#'
#' @details Long input gives one result per record. Wide input gives one
#'   result per selected statistic per record, in `stats` order. Results are
#'   sorted lexicographically by `by` components (factor level order, otherwise
#'   ascending radix order, missing last), preserving input order within a
#'   group. Stratum components are stored separately; no unobserved
#'   combinations are generated.
#'
#'   If any `by` column is a factor, results are preceded by one order row
#'   per observed group tuple, with `variable = "design"`,
#'   `context = "design:group"`, `stat_name = "order"`, and consecutive ranks
#'   in `stat_value`. These rows preserve display order even if the ARD is
#'   rearranged. They are shared across all strata (the stratum fields are
#'   missing) and do not supply group counts.
#'
#'   Values must be integer or double, finite or `NA`. Formats are `"integer"`,
#'   `"decimal"`, `"percent"` (already on the 0 to 100 scale), and `"pvalue"`.
#'   Values with format `"pvalue"` or ID `"p.value"` must be missing or in
#'   `[0, 1]`. The builder does not round or rescale values.
#'   Statistic IDs must start with an ASCII letter or underscore and may
#'   then contain ASCII letters, digits, underscores, or periods.
#'
#' @return A plain data frame with `group1`, `group1_level`, etc., then
#'   `strata1`, `strata1_level`, etc., then `variable`, `variable_label`,
#'   `context`, `stat_name`, `stat_label`, `stat_value`, and `fmt_fn`.
#'   Empty input returns a zero-row ARD with the component columns declared
#'   by `by` and `strata`.
#' @md
#' @examples
#' ard_custom(data.frame(arm = "A", mean = 2.5, n = 12),
#'   by = "arm", variable = "score", stats = c("mean", "n"),
#'   fmt_fn = c(mean = "decimal", n = "integer"))
#' ard_custom(data.frame(endpoint = "score", stat_name = "mean", stat_value = 2.5),
#'   variable = ~endpoint)
#' @export
ard_custom <- function(data, by = NULL, strata = NULL, variable,
                       variable_label = NULL, context = "custom", stats = NULL,
                       stat_name = "stat_name", stat_value = "stat_value",
                       stat_label = NULL, fmt_fn = NULL) {
  .ard_check_data(data)
  if (missing(variable)) .ard_stop("`variable` is required.")
  n <- nrow(data)
  groups <- .ard_custom_components(data, by, "by")
  strata <- .ard_custom_components(data, strata, "strata")
  if (length(intersect(names(groups), names(strata)))) {
    .ard_stop("`by` and `strata` must identify different columns.")
  }
  group_order <- seq_len(n)
  if (length(groups)) {
    group_order <- do.call(order, c(lapply(groups, `[[`, "index"),
      list(method = "radix")))
  }

  variable <- .ard_custom_text(data, variable, "variable")
  if (is.null(variable_label)) {
    variable_label <- variable
  } else {
    variable_label <- .ard_custom_text(data, variable_label, "variable_label")
  }
  context <- .ard_custom_text(data, context, "context")

  if (is.null(stats)) {
    ids <- .ard_custom_text_column(data, stat_name, "stat_name")
    values <- .ard_custom_values(data, stat_value, "stat_value")[group_order]
    row <- group_order
    statistic <- group_order
  } else {
    if (!missing(stat_name) || !missing(stat_value)) {
      .ard_stop("Supply either `stats` (wide mode) or `stat_name` and `stat_value` (long mode).")
    }
    if (!.ard_custom_names(stats)) {
      .ard_stop("`stats` must contain distinct, non-empty input column names.")
    }
    ids <- if (is.null(names(stats))) unname(stats) else names(stats)
    if (!.ard_custom_names(ids)) {
      .ard_stop("Names of `stats` must be distinct, non-empty statistic IDs.")
    }
    columns <- lapply(stats, function(col) .ard_custom_values(data, col, "stats"))
    row <- rep(group_order, each = length(stats))
    statistic <- rep.int(seq_along(stats), n)
    values <- unlist(columns, use.names = FALSE)[row + (statistic - 1) * n]
  }

  if (any(!grepl(paste0("^", .tlg_stat_id_pattern, "$"), ids))) {
    .ard_stop("Statistic IDs must be valid template identifiers (e.g. `n_total` or `p.value`).")
  }
  used <- ids[statistic]
  wide <- !is.null(stats)
  label <- if (is.null(stat_label)) used else {
    .ard_custom_stat_text(data, stat_label, "stat_label", ids, row, used, wide)
  }
  format <- if (is.null(fmt_fn)) {
    replace(rep_len("decimal", length(used)), used %in% "p.value", "pvalue")
  } else {
    .ard_custom_stat_text(data, fmt_fn, "fmt_fn", ids, row, used, wide)
  }
  .tlg_check_fmt_fn(list(fmt_fn = format, stat_name = used))
  p <- format == "pvalue" | used %in% "p.value"
  if (any(p & (values < 0 | values > 1), na.rm = TRUE)) {
    .ard_stop("P-values must be between 0 and 1 or missing.")
  }

  ard <- .ard_wire_schema(k = length(groups), m = length(strata))
  if (n) {
    cols <- as.list(ard)
    for (prefix in c("group", "strata")) {
      components <- if (prefix == "group") groups else strata
      for (j in seq_along(components)) {
        key <- paste0(prefix, j)
        cols[[key]] <- rep_len(names(components)[[j]], length(row))
        cols[[paste0(key, "_level")]] <- components[[j]]$level[row]
      }
    }
    cols$variable <- variable[row]
    cols$variable_label <- variable_label[row]
    cols$context <- context[row]
    cols$stat_name <- used
    cols$stat_label <- label
    cols$stat_value <- values
    cols$fmt_fn <- format
    ard <- list2DF(cols)
    if (any(vapply(groups, `[[`, logical(1), "factor"))) {
      ard <- rbind(.ard_custom_group_order(ard, length(groups), length(strata)), ard)
    }
  }
  ard <- .ard_wire_strata_order(ard)
  problem <- .ard_wire_problem(ard)
  if (!is.null(problem)) .ard_stop("%s", problem)
  ard
}

#' Check a list of distinct column names or statistic IDs.
#' @noRd
.ard_custom_names <- function(x) {
  is.character(x) && is.null(dim(x)) && length(x) > 0L &&
    !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x)
}

#' Capture component text and its ordering without expanding combinations.
#' @noRd
.ard_custom_components <- function(data, columns, arg) {
  if (is.null(columns)) return(list())
  if (!.ard_custom_names(columns) || !all(columns %in% names(data))) {
    .ard_stop("`%s` must contain distinct column names in `data`.", arg)
  }
  out <- lapply(columns, function(col) {
    x <- .ard_column(data, col, arg)
    if (!typeof(x) %in% c("character", "double", "integer", "logical")) {
      .ard_stop("`%s` column `%s` must contain text, factors, numbers or logical values.",
        arg, col)
    }
    level <- as.character(x)
    level[is.na(x)] <- NA_character_
    list(level = level, index = match(level, .ard_levels(x)), factor = is.factor(x))
  })
  names(out) <- columns
  out
}

#' Store one global rank per observed tuple from the sorted results.
#' @noRd
.ard_custom_group_order <- function(ard, k, m) {
  group_cols <- seq_len(2L * k)
  design <- ard[!duplicated(ard[group_cols]), , drop = FALSE]
  for (col in 2L * k + seq_len(2L * m)) design[[col]][] <- NA_character_
  design$variable <- "design"
  design$variable_label <- NA_character_
  design$context <- "design:group"
  design$stat_name <- "order"
  design$stat_label <- "Display order"
  design$stat_value <- as.double(seq_len(nrow(design)))
  design$fmt_fn <- "integer"
  rownames(design) <- NULL
  design
}

#' Resolve explicit column references or recycle literal metadata.
#' @noRd
.ard_custom_text <- function(data, spec, arg) {
  if (inherits(spec, "formula")) {
    if (length(spec) != 2L || !is.symbol(spec[[2L]])) {
      .ard_stop("`%s` formula must name one input column, e.g. `~column`.", arg)
    }
    return(.ard_custom_text_column(data, as.character(spec[[2L]]), arg))
  }
  if (!is.character(spec) || length(spec) != 1L || !is.null(dim(spec))) {
    .ard_stop("`%s` must be a literal character scalar or `~column`.", arg)
  }
  rep_len(spec, nrow(data))
}

#' Read a named input column as character without coercing numeric values.
#' @noRd
.ard_custom_text_column <- function(data, col, arg) {
  if (!.ard_custom_names(col) || length(col) != 1L) {
    .ard_stop("`%s` must name one input column.", arg)
  }
  x <- .ard_column(data, col, arg)
  if (is.character(x) || is.factor(x)) return(as.character(x))
  .ard_stop("`%s` column must contain text or factors.", arg)
}

#' Resolve statistic metadata by input row or by statistic ID in wide mode.
#' @noRd
.ard_custom_stat_text <- function(data, spec, arg, ids, row, used, wide) {
  if (wide && is.character(spec) && is.null(dim(spec)) && !is.null(names(spec))) {
    if (!.ard_custom_names(names(spec)) || !setequal(names(spec), ids)) {
      .ard_stop("Named `%s` must provide one entry for every statistic ID.", arg)
    }
    return(unname(spec[used]))
  }
  .ard_custom_text(data, spec, arg)[row]
}

#' Read precomputed numeric values without parsing, rounding or rescaling.
#' @noRd
.ard_custom_values <- function(data, col, arg) {
  if (!.ard_custom_names(col) || length(col) != 1L) {
    .ard_stop("`%s` must name one input column.", arg)
  }
  x <- .ard_column(data, col, arg)
  if (is.object(x) || !typeof(x) %in% c("integer", "double")) {
    .ard_stop("`%s` column `%s` must be numeric (integer or double).", arg, col)
  }
  if (any(is.infinite(x) | is.nan(x))) {
    .ard_stop("`%s` column `%s` must contain finite values or NA.", arg, col)
  }
  as.double(x)
}
