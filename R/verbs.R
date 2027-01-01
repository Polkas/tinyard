#' Insert display cells and append their numeric results to the ARD.
#' @noRd
.tlg_add_column <- function(x, id, cells, heading, align, after, ard,
                            meta = x@meta, map = NULL) {
  if (id %in% names(meta$headers)) {
    stop(sprintf("Column `%s` has already been added.", id), call. = FALSE)
  }
  meta$headers <- append(meta$headers, stats::setNames(heading, id), after)
  meta$alignments <- c(meta$alignments, stats::setNames(align, id))[
    names(meta$headers)
  ]
  body <- x@table_body
  body[[id]] <- cells
  state <- x@state
  if (!is.null(state$ard_cells)) {
    # `map` gives the row and ARD keys of each value shown in the new column.
    state$ard_cells <- rbind(state$ard_cells,
      .tlg_cell_map(map$row, id, map))
  }
  methods::initialize(
    x,
    table_body = body[c("variable", "row_type", names(meta$headers))],
    ard = rbind(x@ard, ard), meta = meta, state = state
  )
}

#' Expand the population-count placeholder in a column header.
#' @noRd
.tlg_heading <- function(text, n) {
  if (!.tlg_scalar_text(text)) {
    stop("Headers must be single strings.", call. = FALSE)
  }
  if (!grepl("{N}", text, fixed = TRUE)) {
    return(text)
  }
  if (is.na(n)) {
    stop("`{N}` is only available for a column with a population count.",
      call. = FALSE
    )
  }
  gsub("{N}", n, text, fixed = TRUE)
}

#' Place per-variable display values on label rows only.
#' @noRd
.tlg_label_cells <- function(x, values) {
  rows <- x@table_body
  is_label <- rows$row_type == "label"
  cells <- character(nrow(rows))
  cells[is_label] <- as.character(values[rows$variable[is_label]])
  cells
}

#' Format p-values with display bounds for values near zero and one.
#'
#' With `digits` decimals, values below `10^-digits` show as `"<0.001"`
#' (for 3) and values above `1 - 10^-digits` as `">0.999"`, so a p-value is
#' never displayed as 0 or 1. Other values use clinical rounding.
#' @noRd
.tlg_pvalue <- function(p, digits = 3) {
  bound <- 10^-digits
  if (p < bound) {
    paste0("<", .tlg_format_fixed(bound, digits))
  } else if (p > 1 - bound) {
    paste0(">", .tlg_format_fixed(1 - bound, digits))
  } else {
    .tlg_format_fixed(p, digits)
  }
}

# tbl_summary() writes "[k] test" footnotes and "p [k]" cells; tbl_stack()
# renumbers them, so both use these definitions.
.tlg_note_pattern <- "^\\[([0-9]+)\\] "
.tlg_cell_pattern <- " \\[([0-9]+)\\]$"
#' Format a numbered test footnote shared by tbl_summary() and tbl_stack().
#' @noRd
.tlg_note <- function(mark, text) sprintf("[%d] %s", mark, text)
#' Append a test footnote marker to a display cell.
#' @noRd
.tlg_mark <- function(text, mark) sprintf("%s [%d]", text, mark)

#' Append titles or footnotes while protecting test marker syntax.
#' @noRd
.tlg_append_text <- function(x, key, text) {
  .tlg_assert(x)
  if (!.tlg_text_vector(text) || !length(text) || !all(nzchar(text))) {
    stop("`text` must be one or more non-empty strings.", call. = FALSE)
  }
  lines <- unlist(strsplit(text, "\r\n?|\n", useBytes = TRUE))
  reserved <- grepl(.tlg_note_pattern, lines, useBytes = TRUE)
  if (key == "footnotes" && any(reserved)) {
    stop("Footnote lines starting with \"[k] \" are reserved for p-value ",
      "test markers; reword the footnote.",
      call. = FALSE
    )
  }
  meta <- x@meta
  meta[[key]] <- c(meta[[key]], text)
  methods::initialize(x, meta = meta)
}

#' Insert an overall column from computed results.
#' @noRd
.tlg_summary_add_overall <- function(x, cells, ard, n, last, col_label,
                                     map = NULL) {
  meta <- x@meta
  arms <- match(names(meta$Ns), names(meta$headers))
  meta$Ns[["stat_0"]] <- n
  .tlg_add_column(
    x, "stat_0", cells, .tlg_heading(col_label, n), "c",
    after = if (last) max(arms) else min(arms) - 1L, ard, meta, map
  )
}

#' Compute pooled non-missing counts for the eligible records.
#' @noRd
.tlg_summary_n <- function(state) {
  n <- vapply(
    state$data[state$include], function(v) {
      sum(!is.na(if (is.factor(v)) as.character(v) else v))
    },
    integer(1)
  )
  .ard_row(
    NA_character_, "Overall", state$include, state$labels,
    "variable", "n_nonmiss", "Non-missing n", unname(n),
    "integer"
  )
}

#' Insert the stored non-missing counts on variable label rows.
#' @noRd
.tlg_summary_add_n <- function(x, ard) {
  n <- stats::setNames(ard$stat_value, ard$variable)
  .tlg_add_column(x, "n", .tlg_label_cells(x, n), "N", "r", after = 1L, ard,
    map = .tlg_label_map(x, ard))
}

#' Map label-row cells to the one result per variable shown on them.
#' @noRd
.tlg_label_map <- function(x, ard) {
  body <- x@table_body
  row <- which(body$row_type == "label")
  keys <- ard[match(body$variable[row], ard$variable), , drop = FALSE]
  cbind(row = row, keys[.ard_key_columns])
}

#' Resolve and validate the p-value formatter.
#' @noRd
.tlg_check_pvalue_fun <- function(pvalue_fun) {
  if (is.null(pvalue_fun)) {
    pvalue_fun <- .tlg_pvalue
  }
  if (!is.function(pvalue_fun)) {
    stop("`pvalue_fun` must be a function.", call. = FALSE)
  }
  pvalue_fun
}

#' Compute tests and retain the annotations needed to describe them.
#' @noRd
.tlg_summary_test <- function(state, test) {
  tests <- .tlg_options(test, state$include, "test", global = TRUE)
  results <- lapply(stats::setNames(nm = state$include), function(v) {
    .tlg_test(state$data, state$by, v, tests[[v]],
      continuous = state$continuous[[v]]
    )
  })
  annotations <- vapply(results, function(result) {
    alternative <- result$alternative
    if (is.na(alternative) || alternative == "two.sided") {
      return(result$method)
    }
    sprintf("%s (alternative: %s)", result$method, alternative)
  }, character(1))
  label <- function(name, fallback) ifelse(is.na(name), fallback, name)
  ard <- do.call(rbind, lapply(state$include, function(v) {
    result <- results[[v]]
    k <- length(result$parameter)
    parameter <- if (k == 1L) "parameter" else paste0("parameter_", seq_len(k))
    value <- c(result$p.value, result$statistic, result$parameter)
    # Tests without a statistic or parameter (Fisher's exact test, a
    # simulated chi-square df) store no row for it rather than an NA.
    keep <- c(TRUE, !is.na(value[-1L]))
    .ard_row(
      state$by, NA_character_, v, state$labels[[v]], "test",
      c("p.value", "statistic", parameter)[keep],
      c(
        "p-value", label(result$statistic_name, "statistic"),
        label(result$parameter_name, parameter)
      )[keep],
      value[keep],
      c("pvalue", "decimal", rep("decimal", k))[keep]
    )
  }))
  list(ard = ard, annotations = annotations)
}

#' Render a test column and method notes from computed results.
#' @noRd
.tlg_summary_add_p <- function(x, ard, annotations, pvalue_fun) {
  test_names <- unique(annotations)
  meta <- x@meta
  offset <- length(meta$footnotes)
  meta$footnotes <- c(
    meta$footnotes, .tlg_note(offset + seq_along(test_names), test_names)
  )
  marks <- offset + match(annotations, test_names)
  p <- ard[ard$stat_name == "p.value", , drop = FALSE]
  values <- p$stat_value[match(names(annotations), p$variable)]
  cells <- vapply(seq_along(values), function(i) {
    text <- pvalue_fun(values[[i]])
    if (!.tlg_scalar_text(text)) {
      stop("`pvalue_fun` must return one non-missing string.", call. = FALSE)
    }
    .tlg_mark(text, marks[[i]])
  }, character(1))
  names(cells) <- names(annotations)
  .tlg_add_column(x, "p.value", .tlg_label_cells(x, cells), "p-value", "r",
    after = length(meta$headers), ard, meta, .tlg_label_map(x, p)
  )
}

#' Check that named display updates use unique, permitted keys.
#' @noRd
.tlg_named_dots <- function(updates, what, allowed = NULL) {
  ids <- names(updates)
  if (length(updates) &&
    (is.null(ids) || !all(nzchar(ids)) || anyDuplicated(ids) ||
      (!is.null(allowed) && !all(ids %in% allowed)))) {
    stop(sprintf("`...` must be uniquely named by %s.", what), call. = FALSE)
  }
  ids
}

#' Customize clinical tables
#'
#' Customize headers, spanning headers, titles, and footnotes of clinical
#' tables. These verbs change only display metadata; compute results such as
#' pooled summaries, tests, and differences with \code{\link{ard_summary}()}
#' and choose which to show with \code{\link{tbl_summary}()}.
#'
#' @param x A \code{\linkS4class{tinyard}} object.
#' @param ... For \code{modify_header()}, named header strings keyed by
#'   display column IDs, listed in \code{names(x$meta$headers)}; for
#'   population columns, the optional \code{\{N\}} token inserts that
#'   column's population size. For \code{modify_spanning_header()}, spanner
#'   labels naming character vectors of adjacent display column IDs, for
#'   example \code{Treatment = c("stat_1", "stat_2")}; a label set to
#'   \code{NULL} removes that spanner. Spanners must not overlap.
#' @param text A character vector of non-empty footnote or title lines,
#'   appended in order. Footnote lines, including lines after an
#'   embedded line break, starting with \code{"[k] "} are reserved for
#'   p-value test markers.
#' @details The verbs work on any \code{tinyard} object and leave their
#'   input unchanged. In a \code{\link{tbl_listing}()}, display column IDs
#'   are the input column names and population counts are not available.
#' @returns An updated \code{\linkS4class{tinyard}} object.
#' @examples
#' tab <- ard_summary(adsl, by = "TRT01A", variables = c("AGE", "SEX"),
#'   overall = TRUE, p = TRUE) |>
#'   tbl_summary() |>
#'   modify_header(label = "Baseline characteristic", stat_0 = "All\n(N = {N})") |>
#'   modify_spanning_header(Treatment = c("stat_1", "stat_2", "stat_3")) |>
#'   add_title("Demographics") |>
#'   add_footnote("Age in years.")
#' tab$meta$headers
#' @seealso \code{\link{tbl_summary}}
#' @rdname table_verbs
#' @export
modify_header <- function(x, ...) {
  # A listing can have a column named x, which matches the formal before
  # R assigns the positional listing object.
  header_x <- NULL
  if (!methods::is(x, "tinyard") && ...length()) {
    dot_names <- names(match.call(expand.dots = FALSE)[["..."]])
    if ((is.null(dot_names) || !nzchar(dot_names[[1L]])) &&
      methods::is(...elt(1L), "tinyard") && .tlg_is_listing(...elt(1L))) {
      header_x <- list(x = x)
      x <- ...elt(1L)
    }
  }
  .tlg_assert(x)
  meta <- x@meta
  updates <- list(...)
  if (!is.null(header_x)) updates <- c(header_x, updates[-1L])
  ids <- .tlg_named_dots(updates, sprintf(
    "display column IDs: %s", paste(names(meta$headers), collapse = ", ")
  ), names(meta$headers))
  for (id in ids) {
    meta$headers[[id]] <- .tlg_heading(updates[[id]], meta$Ns[id])
  }
  methods::initialize(x, meta = meta)
}

#' @rdname table_verbs
#' @export
modify_spanning_header <- function(x, ...) {
  .tlg_assert(x)
  meta <- x@meta
  updates <- list(...)
  for (id in .tlg_named_dots(updates, "spanner labels")) {
    meta$spanners[[id]] <- updates[[id]]
  }
  methods::initialize(x, meta = meta)
}

#' @rdname table_verbs
#' @export
add_footnote <- function(x, text) .tlg_append_text(x, "footnotes", text)

#' @rdname table_verbs
#' @export
add_title <- function(x, text) .tlg_append_text(x, "titles", text)
