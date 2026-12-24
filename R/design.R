# Layout metadata travels inside the ARD as ordinary numeric rows, so an ARD
# can be saved, combined or exported as CSV and still rebuild its table.
#
# * Group rows: variable "design", context "design:group", one row per
#   group (and per stratum) with stat_name "order" (1..k), "N" and, when the
#   analysis has a comparator, "reference" (1 for the reference, else 0).
# * Order rows: stat_name "order" with missing group_var and group_level.
#   Context "design:variable" orders variables; any other context orders the
#   display rows (variable, context) of the table. Each set is numbered 1..k
#   within a stratum. stat_label holds the display label.
# * Stratum rows: variable "design", context "design:strata", one row per
#   stratum (strata_var, strata_level set; group_var and group_level
#   missing) with stat_name "strata_order" (1..k). They fix the display order
#   of strata; without them strata appear in ARD order. (The stat_name is not
#   "order" so these rows are never read as display-row order rows.)
# * Variable type rows: context "design:variable", stat_name "continuous"
#   (1 for a continuous summary, 0 for a categorical one) with missing
#   group_var and group_level, one per variable; stat_label holds the type.
# * Identification: design rows are rows with variable "design" and a
#   "design:" context, or ungrouped rows with stat_name "order" or
#   "continuous" (see .ard_is_design()). Result contexts are never parsed;
#   "design:variable" is reserved for variable-order rows in summary ARDs.

.ard_design_group_context <- "design:group"
.ard_design_variable_context <- "design:variable"

#' Build design rows describing the display groups.
#' @noRd
.ard_design_groups <- function(by, levels, n, reference = NULL,
                               strata_var = NA_character_,
                               strata_level = NA_character_) {
  k <- length(levels)
  if (!k) return(.ard_schema())
  stats <- c("order", "N")
  labels <- c("Display order", "Group N")
  values <- list(seq_len(k), n)
  if (!is.null(reference)) {
    stats <- c(stats, "reference")
    labels <- c(labels, "Reference group")
    values <- c(values, list(as.numeric(levels == reference)))
  }
  m <- length(stats)
  .ard_row(
    if (is.null(by)) NA_character_ else by, rep(levels, each = m),
    "design", NA_character_, .ard_design_group_context,
    rep(stats, k), rep(labels, k),
    as.vector(do.call(rbind, values)), "integer",
    strata_var = strata_var, strata_level = strata_level
  )
}

#' Build design rows giving the display order and labels of rows or variables.
#' @noRd
.ard_design_order <- function(variable, variable_label, context, label,
                              strata_var = NA_character_,
                              strata_level = NA_character_) {
  if (!length(variable)) return(.ard_schema())
  .ard_row(NA_character_, NA_character_, variable, variable_label, context,
    "order", label, seq_along(variable), "integer",
    strata_var = strata_var, strata_level = strata_level)
}

#' Build design rows flagging each variable as continuous (1) or categorical (0).
#' @noRd
.ard_design_type <- function(variable, variable_label, continuous) {
  if (!length(variable)) return(.ard_schema())
  .ard_row(NA_character_, NA_character_, variable, variable_label,
    .ard_design_variable_context, "continuous",
    ifelse(continuous, "Continuous", "Categorical"), as.numeric(continuous),
    "integer")
}

#' Read variable type rows as a logical vector named by variable.
#'
#' Returns `NULL` when none are stored; errors on values other than 0 or 1
#' and on duplicated variables.
#' @noRd
.ard_design_type_info <- function(ard) {
  use <- ard$context %in% .ard_design_variable_context &
    ard$stat_name %in% "continuous" & is.na(ard$group_var) &
    is.na(ard$group_level)
  if (!any(use)) return(NULL)
  value <- ard$stat_value[use]
  if (anyNA(value) || any(!value %in% c(0, 1)) ||
    anyDuplicated(ard$variable[use])) {
    .ard_stop("`ard` variable type rows must hold one 0 or 1 per variable.")
  }
  stats::setNames(value == 1, ard$variable[use])
}

#' Read and validate group design rows.
#'
#' Returns one row per group and stratum in display order with columns
#' group_var, group_level, strata_var, strata_level, order, N, reference
#' (logical; all FALSE when no reference is stored).
#' @noRd
.ard_design_group_info <- function(ard, producer) {
  rows <- ard[ard$context %in% .ard_design_group_context &
    ard$variable %in% "design", , drop = FALSE]
  if (!nrow(rows)) {
    .ard_stop(
      "`ard` has no group design rows; pass the full ARD returned by `%s()`.",
      producer)
  }
  if (length(unique(rows$group_var)) != 1L ||
    !all(rows$stat_name %in% c("order", "N", "reference"))) {
    .ard_stop("`ard` group design rows must describe one grouping column.")
  }
  id <- paste(.ard_key_part(rows$strata_var), .ard_key_part(rows$strata_level),
    .ard_key_part(rows$group_level))
  first <- !duplicated(id)
  info <- rows[first, c("group_var", "group_level", "strata_var",
    "strata_level"), drop = FALSE]
  value <- function(stat) {
    use <- rows$stat_name == stat
    rows$stat_value[use][match(id[first], id[use])]
  }
  info$order <- value("order")
  info$N <- value("N")
  has_reference <- any(rows$stat_name == "reference")
  info$reference <- if (has_reference) value("reference") %in% 1 else
    rep(FALSE, nrow(info))
  strata <- paste(.ard_key_part(info$strata_var),
    .ard_key_part(info$strata_level))
  ok <- !anyNA(info$order) && !anyNA(info$N) &&
    all(is.finite(info$N) & info$N >= 0 & info$N == floor(info$N)) &&
    (!has_reference || !anyNA(value("reference"))) &&
    all(vapply(split(seq_len(nrow(info)), strata), function(i) {
      setequal(info$order[i], seq_along(i)) &&
        length(unique(info$order[i])) == length(i) &&
        (!has_reference || sum(info$reference[i]) == 1L)
    }, logical(1)))
  if (!ok) {
    .ard_stop(paste(
      "`ard` group design rows need orders 1..k, non-negative integer N",
      "and, if present, exactly one reference group per stratum."
    ))
  }
  info <- info[order(.ard_design_strata_rank(ard, strata),
    info$order), , drop = FALSE]
  rownames(info) <- NULL
  info
}

#' Read and validate display order rows.
#'
#' With `variables = TRUE` return the variable order ("design:variable"),
#' otherwise the display-row order. Columns: variable, variable_label,
#' context, label, strata_var, strata_level, order. Returns zero rows when
#' none are stored. `select`, if given, is a function of the contexts that
#' keeps only the order rows of one analysis, so an ARD combined with
#' `bind_ard()` can hold several independently numbered layouts.
#' @noRd
.ard_design_order_info <- function(ard, variables = FALSE, select = NULL) {
  use <- ard$stat_name %in% "order" & is.na(ard$group_var) &
    is.na(ard$group_level) & !ard$variable %in% "design"
  is_variable <- ard$context %in% .ard_design_variable_context
  use <- use & if (variables) is_variable else !is_variable
  if (!is.null(select)) use <- use & select(ard$context)
  rows <- ard[use, , drop = FALSE]
  info <- data.frame(variable = rows$variable,
    variable_label = rows$variable_label, context = rows$context,
    label = rows$stat_label, strata_var = rows$strata_var,
    strata_level = rows$strata_level, order = rows$stat_value,
    stringsAsFactors = FALSE)
  strata <- paste(.ard_key_part(info$strata_var),
    .ard_key_part(info$strata_level))
  ok <- all(vapply(split(info$order, strata), function(o) {
    !anyNA(o) && !anyDuplicated(o) && setequal(o, seq_along(o))
  }, logical(1)))
  if (!ok) .ard_stop("`ard` display order rows must be numbered 1..k.")
  info <- info[order(match(strata, unique(strata)), info$order), ,
    drop = FALSE]
  rownames(info) <- NULL
  info
}

#' Restore character type to text columns that a CSV reader returned as
#' all-missing logical vectors, so a saved ARD can rebuild its table.
#' @noRd
.ard_restore_types <- function(ard) {
  ard <- as.data.frame(ard)
  text <- intersect(setdiff(names(.ard_schema()), "stat_value"), names(ard))
  for (col in text) {
    x <- ard[[col]]
    if (is.logical(x) && all(is.na(x))) ard[[col]] <- as.character(x)
  }
  ard
}

#' Drop design rows, e.g. before numeric QC of results only.
#' @noRd
.ard_drop_design <- function(ard) ard[!.ard_is_design(ard), , drop = FALSE]

#' Identify design rows without interpreting result contexts, which may be
#' arbitrary category text.
#' @noRd
.ard_is_design <- function(ard) {
  (ard$variable %in% "design" & startsWith(ard$context, "design:")) |
    (ard$stat_name %in% c("order", "continuous") & is.na(ard$group_var) &
      is.na(ard$group_level))
}

# Helpers shared by the fixed-layout display wrappers (tbl_ancova(),
# tbl_model(), tbl_person_time(), ...). They only read stored results and
# layout rows; they never compute statistics.

#' Validate the ARD passed to a fixed-layout wrapper.
#'
#' Rejects raw data and ARDs from other engines with a message naming the
#' engine (`producer`) that creates suitable results. `contexts` lists the
#' result contexts of which at least one must be present.
#' @noRd
.tbl_engine_ard <- function(ard, fun, producer, contexts) {
  hint <- sprintf("create results with `%s()` and pass them to `%s()`",
    producer, fun)
  if (!is.data.frame(ard)) {
    .ard_stop("`ard` must be an ARD data frame; %s.", hint)
  }
  ard <- .ard_for_engine(ard, producer)
  if (!identical(names(ard), names(.ard_schema()))) {
    .ard_stop("`ard` is not an ARD (raw data?); %s. Problem: %s", hint,
      .ard_columns_problem(names(ard), names(.ard_schema())))
  }
  problem <- .tlg_ard_problem(ard)
  if (!is.null(problem)) .ard_stop("Invalid `ard`: %s", problem)
  if (!any(ard$context %in% contexts)) {
    .ard_stop("`ard` has no `%s()` results; %s.", producer, hint)
  }
  ard
}

#' Resolve the `digits` argument of a fixed-layout wrapper.
#' @noRd
.tbl_digits <- function(digits, default) {
  if (is.null(digits)) return(default)
  if (!.tlg_numeric_vector(digits) || length(digits) != 1L ||
    is.na(digits) || digits < 0 || digits > 15 || digits != trunc(digits)) {
    .ard_stop("`digits` must be NULL or one whole number from 0 to 15.")
  }
  as.numeric(digits)
}

#' Merge user headers into the default headers named by display column ID.
#' @noRd
.tbl_column_labels <- function(defaults, column_labels) {
  if (is.null(column_labels)) return(defaults)
  ids <- names(column_labels)
  if (!.tlg_text_vector(column_labels) || !length(column_labels) ||
    is.null(ids) || anyNA(ids) || anyDuplicated(ids) ||
    !all(ids %in% names(defaults))) {
    .ard_stop("`column_labels` must be a character vector named by column keys (%s) or display column IDs (%s).",
      paste(names(defaults), collapse = ", "),
      paste0("result_", seq_along(defaults), collapse = ", "))
  }
  defaults[ids] <- column_labels
  defaults
}

#' Name the display columns of a single-`by` fixed layout and their headers.
#'
#' `cells` comes from `.tbl_arm_cells(rows, ...)` with group levels as
#' column IDs.
#' Columns are renamed to `ids` (default `result_j`), headers default to the
#' stored group labels, and `overall = TRUE` appends a pooled column with
#' missing group selectors headed "Overall". `column_labels` may be named by
#' `ids`, by `result_j`, or by default header; ambiguous headers are an error.
#' Returns `list(cells, labels)` for `tbl_from_ard()`.
#' @noRd
.tbl_group_columns <- function(ard, groups, rows, cells, column_labels,
                               ids = NULL, overall = FALSE) {
  levels <- unique(groups$group_level)
  display <- paste0("result_", seq_along(levels))
  if (is.null(ids)) ids <- display
  cells$column <- ids[match(cells$column, levels)]
  shown <- vapply(levels, function(level) {
    .ard_group_label(ard, groups$group_var[[1L]], level, quote = FALSE)
  }, character(1), USE.NAMES = FALSE)
  if (overall) {
    id <- paste0("result_", length(ids) + 1L)
    cells <- rbind(cells, data.frame(row = seq_len(nrow(rows)), column = id,
      group_var = NA_character_, group_level = NA_character_, blank = FALSE))
    ids <- c(ids, id)
    display <- c(display, id)
    shown <- c(shown, "Overall")
  }
  if (!is.null(column_labels)) {
    keys <- names(column_labels)
    matched <- match(keys, display)
    if (any(is.na(matched) & keys %in% shown[duplicated(shown)])) {
      .ard_stop("Group labels are ambiguous; name `column_labels` by display column IDs.")
    }
    unmatched <- is.na(matched)
    matched[unmatched] <- match(keys[unmatched], shown)
    if (!.tlg_text_vector(column_labels) || is.null(keys) || anyNA(matched) ||
      anyDuplicated(matched)) {
      .ard_stop("`column_labels` must be a character vector named by column keys (%s) or display column IDs (%s).",
        paste(shown, collapse = ", "), paste(display, collapse = ", "))
    }
    names(column_labels) <- ids[matched]
  }
  list(cells = cells,
    labels = .tbl_column_labels(stats::setNames(shown, ids), column_labels))
}

#' Map display rows to group columns, with comparisons versus a reference.
#'
#' `rows` are `tbl_from_ard()` rows (with `strata_var` and `strata_level`)
#' and `kind` gives each row's cell type: `"arm"` shows the row's statistics
#' for each group, `"comparison"` shows the comparison of each group with
#' the stored reference of the row's stratum (blank in the reference
#' column), and `"none"` leaves every cell blank (headings). `groups` is
#' `.ard_design_group_info()` output; a group absent from a stratum is
#' blank. Comparisons use the non-reference arm as their key. Display
#' column IDs are the group levels in design order.
#' Returns a `cells` data frame for `tbl_from_ard()`.
#' @noRd
.tbl_arm_cells <- function(rows, kind, groups) {
  stopifnot(length(kind) == nrow(rows),
    all(kind %in% c("arm", "comparison", "none")))
  stratum <- function(x) {
    paste(.ard_key_part(x$strata_var), .ard_key_part(x$strata_level))
  }
  columns <- unique(groups$group_level)
  group_stratum <- stratum(groups)
  row_stratum <- stratum(rows)
  n <- nrow(rows)
  row <- rep(seq_len(n), times = length(columns))
  column <- rep(columns, each = n)
  level <- rep(NA_character_, length(row))
  for (i in seq_along(row)) {
    in_stratum <- group_stratum == row_stratum[row[i]]
    g <- which(in_stratum & groups$group_level %in% column[i])
    if (!length(g) || kind[row[i]] == "none") next
    if (kind[row[i]] == "arm") {
      level[i] <- column[i]
    } else if (!groups$reference[g]) {
      reference <- groups$group_level[in_stratum & groups$reference]
      if (length(reference) != 1L) {
        .ard_stop("`ard` needs one stored reference group per stratum.")
      }
      level[i] <- column[i]
    }
  }
  blank <- is.na(level)
  data.frame(row = row, column = column,
    group_var = ifelse(blank, NA_character_, groups$group_var[[1L]]),
    group_level = level, blank = blank, stringsAsFactors = FALSE)
}

.ard_design_strata_context <- "design:strata"

#' Nest joint group headers under spanners named by the leading components.
#'
#' A display column whose mapped cells all come from one joint group with
#' component metadata is shown under a spanner
#' with the leading component values; a header that starts with the joint
#' working key keeps the rest of its text after the last component value.
#' Tables that already have spanners are left unchanged.
#' @noRd
.tlg_by_spanners <- function(meta, map, ard) {
  info <- .ard_design_by_info(ard)
  if (!nrow(info) || length(meta$spanners) || is.null(map)) return(meta)
  ids <- setdiff(names(meta$headers), "label")
  prefix <- parent <- last <- level <- rep(NA_character_, length(ids))
  info_key <- .ard_key_fields(info, c("group_var", "group_level"))
  for (j in seq_along(ids)) {
    use <- map[map$column == ids[[j]], , drop = FALSE]
    keys <- unique(.ard_key_fields(use, c("group_var", "group_level")))
    if (length(keys) != 1L) next
    parts <- info[info_key == keys, , drop = FALSE]
    if (nrow(parts) < 2L) next
    parts <- parts[order(parts$position), , drop = FALSE]
    m <- nrow(parts)
    prefix[[j]] <- .ard_tuple_label(parts$value[-m])
    parent[[j]] <- paste0(.ard_key_part(parts$value[-m]), collapse = "")
    last[[j]] <- parts$value[[m]]
    level[[j]] <- use$group_level[[1L]]
  }
  grouped <- which(!is.na(prefix))
  if (!length(grouped)) return(meta)
  runs <- cumsum(c(TRUE, diff(grouped) != 1L |
    parent[grouped][-1L] != parent[grouped][-length(grouped)]))
  labels <- prefix[grouped][!duplicated(runs)]
  labels[!nzchar(labels)] <- '""'
  labels <- make.unique(labels)
  meta$spanners <- stats::setNames(
    unname(split(ids[grouped], runs)), labels)
  for (j in grouped) {
    header <- meta$headers[[ids[[j]]]]
    if (startsWith(header, level[[j]])) {
      leaf <- if (nzchar(last[[j]])) last[[j]] else '""'
      meta$headers[[ids[[j]]]] <- paste0(leaf,
        substring(header, nchar(level[[j]]) + 1L))
    }

  }
  meta
}

.ard_group_label <- function(ard, by, level, quote = TRUE) {
  info <- .ard_design_by_info(ard)
  parts <- info$value[info$group_var %in% by & info$group_level %in% level]
  if (!length(parts)) return(level)
  if (quote) .ard_tuple_label(parts) else paste(parts, collapse = .ard_by_sep)
}

.ard_tuple_label <- function(parts) {
  if (length(parts) > 1L &&
    any(grepl(.ard_by_sep, parts, fixed = TRUE) | !nzchar(parts))) {
    return(paste(encodeString(parts, quote = '"'), collapse = .ard_by_sep))
  }
  paste(parts, collapse = .ard_by_sep)
}

#' Build design rows giving the display order of strata.
#' @noRd
.ard_design_strata <- function(strata_var, levels) {
  if (!length(levels)) return(.ard_schema())
  .ard_row(NA_character_, NA_character_, "design", NA_character_,
    .ard_design_strata_context, "strata_order", "Stratum display order",
    seq_along(levels), "integer", strata_var = strata_var,
    strata_level = levels)
}

#' Rank stratum keys (as built by `.ard_design_group_info()`) by stored
#' stratum order rows, falling back to first appearance when none exist.
#' @noRd
.ard_design_strata_rank <- function(ard, strata) {
  rows <- ard[ard$context %in% .ard_design_strata_context &
    ard$variable %in% "design" & ard$stat_name %in% "strata_order",
    , drop = FALSE]
  if (!nrow(rows) || all(is.na(rows$strata_var) &
    is.na(rows$strata_level))) {
    return(match(strata, unique(strata)))
  }
  keys <- paste(.ard_key_part(rows$strata_var),
    .ard_key_part(rows$strata_level))
  rank <- rows$stat_value[match(strata, keys)]
  if (!all(rows$stat_name == "strata_order") || anyDuplicated(keys) ||
    !setequal(rows$stat_value, seq_len(nrow(rows))) || anyNA(rank)) {
    .ard_stop("`ard` stratum design rows need orders 1..k covering every stratum.")
  }
  rank
}
