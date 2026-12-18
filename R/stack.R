#' Check compatible column IDs, headers, and group sizes.
#' @noRd
.tlg_stack_columns <- function(tbls) {
  first <- tbls[[1L]]@meta
  ids <- names(first$headers)
  ns <- first$Ns
  for (k in seq_along(tbls)[-1L]) {
    meta <- tbls[[k]]@meta
    if (!setequal(names(meta$headers), ids)) {
      stop(sprintf(
        paste(
          "Table %d has display columns %s, but table 1 has %s;",
          "stacked tables must share display column IDs."
        ), k, paste(names(meta$headers), collapse = ", "),
        paste(ids, collapse = ", ")
      ), call. = FALSE)
    }
    if (!setequal(names(meta$Ns), names(ns)) ||
      any(meta$Ns[names(ns)] != ns)) {
      stop(sprintf(paste(
        "Table %d has column Ns that differ from table 1;",
        "stacked tables must share their populations."
      ), k), call. = FALSE)
    }
    if (!identical(meta$headers[ids], first$headers) ||
      !identical(meta$spanners, first$spanners)) {
      stop(sprintf(paste(
        "Table %d has column headers or spanning headers that differ from",
        "table 1; stacked tables must share their column headers."
      ), k), call. = FALSE)
    }
  }
  ids
}

#' Combine ARD rows and reject duplicate result keys.
#' @noRd
.tlg_stack_ard <- function(tbls) {
  ards <- lapply(tbls, methods::slot, "ard")
  ard <- do.call(rbind, ards)
  rownames(ard) <- NULL
  keys <- .ard_keys(ard)
  dup <- anyDuplicated(keys)
  if (dup) {
    source <- rep(seq_along(ards), vapply(ards, nrow, integer(1)))
    stop(
      sprintf(
        paste(
          "Tables %d and %d both contain the ARD result %s;",
          "stacked tables must summarize distinct results."
        ), source[[match(keys[[dup]], keys)]], source[[dup]],
        .ard_format_key(ard[dup, , drop = FALSE])
      ),
      call. = FALSE
    )
  }
  ard
}

# Footnotes merge by text in order of first appearance. A marked note's
# marker becomes its merged position, as tbl_summary() numbers notes, and each
# table's p.value cells are remapped to match.
#' Merge footnotes and map table-local test markers to shared ones.
#' @noRd
.tlg_stack_notes <- function(tbls) {
  parsed <- lapply(tbls, function(x) {
    notes <- x@meta$footnotes
    marked <- grepl(.tlg_note_pattern, notes)
    text <- sub(.tlg_note_pattern, "", notes)
    list(
      key = paste0(ifelse(marked, "m", "p"), text),
      old = ifelse(marked, sub(
        paste0(.tlg_note_pattern, ".*"), "\\1",
        notes
      ), NA_character_)
    )
  })
  keys <- unique(as.character(unlist(lapply(parsed, `[[`, "key"))))
  marked <- startsWith(keys, "m")
  notes <- substring(keys, 2L)
  notes[marked] <- .tlg_note(which(marked), notes[marked])
  maps <- lapply(parsed, function(p) {
    use <- !is.na(p$old)
    stats::setNames(match(p$key[use], keys), p$old[use])
  })
  list(footnotes = as.character(notes), maps = maps)
}

#' Rewrite a table's displayed p-value markers with the shared IDs.
#' @noRd
.tlg_stack_marks <- function(cells, map) {
  old <- sub(paste0(".*", .tlg_cell_pattern), "\\1", cells)
  hit <- grepl(.tlg_cell_pattern, cells) & old %in% names(map)
  cells[hit] <- .tlg_mark(
    sub(.tlg_cell_pattern, "", cells[hit]),
    map[old[hit]]
  )
  cells
}

#' Stack clinical tables
#'
#' Combine \code{\linkS4class{tinyard}} tables that share display columns
#' into one table, for example a demographics block above a disposition block
#' in a single RTF file.
#'
#' @param ... One or more \code{\linkS4class{tinyard}} objects, stacked in
#'   the order given. Pipe the first table in, as in
#'   \code{demo |> tbl_stack(dispo)}, or stack a list with
#'   \code{do.call(tbl_stack, tables)}.
#' @details All tables must have the same display column IDs, column \code{Ns},
#' column headers, and spanning headers; otherwise \code{tbl_stack()} stops
#' and names the first incompatible table. Display rows and \code{$ard} rows
#' are concatenated in input order. Alignments come from the first table,
#' with columns in its order. Titles and footnotes are the union of all
#' tables, in order of first appearance.
#'
#' Every ARD result key (\code{group_var}, \code{group_level},
#' \code{strata_var}, \code{strata_level}, \code{variable}, \code{context},
#' \code{stat_name}) must remain unique, so stacking two tables that report
#' the same result, such as the same variable summarized twice by the same
#' groups and strata, is an error. Keys are not renamed: they identify the
#' analysed source variables for QC.
#'
#' Footnotes with identical text appear once. Test footnotes from
#' \code{\link{tbl_summary}()} p-value columns are merged by test name, so
#' tables using the same test share one marker; each marked footnote is
#' renumbered to its position in the merged list, as \code{tbl_summary()}
#' numbers its footnotes, and the markers in each
#' table's \code{p.value} cells are rewritten to match. The ARD is not
#' affected. Footnote text starting with a marker such as \code{"[1] "} is
#' reserved for these test footnotes, so \code{\link{add_footnote}()} rejects
#' it; write \code{"Source [1]: ..."} or similar instead.
#'
#' Choose overall, test, count, and difference columns in each
#' \code{\link{tbl_summary}()} call before stacking. Display verbs such as
#' \code{\link{add_title}()} and
#' \code{\link{modify_header}()} work on the stacked table.
#' @returns A validated \code{\linkS4class{tinyard}} object.
#' @examples
#' demo <- ard_summary(adsl, by = "TRT01A", variables = c("AGE", "SEX")) |>
#'   tbl_summary()
#' base <- ard_summary(adsl, by = "TRT01A", variables = c("WEIGHTBL", "BMIBL")) |>
#'   tbl_summary()
#' stacked <- demo |>
#'   tbl_stack(base) |>
#'   add_title("Table 14.1.1 Demographics and baseline characteristics")
#' nrow(stacked$ard) == nrow(demo$ard) + nrow(base$ard)
#' @export
tbl_stack <- function(...) {
  tbls <- list(...)
  if (!length(tbls) ||
    !all(vapply(tbls, methods::is, logical(1), "tinyard"))) {
    stop("`...` must be one or more tinyard objects.", call. = FALSE)
  }
  ids <- .tlg_stack_columns(tbls)
  columns <- c("variable", "row_type", ids)
  notes <- .tlg_stack_notes(tbls)
  body <- do.call(rbind, Map(function(x, map) {
    rows <- x@table_body[columns]
    rows$row_type <- as.character(rows$row_type)
    if ("p.value" %in% ids) {
      rows$p.value <- .tlg_stack_marks(rows$p.value, map)
    }
    rows
  }, tbls, notes$maps))
  rownames(body) <- NULL
  meta <- tbls[[1L]]@meta
  meta$titles <- as.character(
    unique(unlist(lapply(tbls, function(x) x@meta$titles)))
  )
  meta$footnotes <- notes$footnotes
  state <- list(kind = "stack")
  maps <- lapply(tbls, function(x) x@state[["ard_cells"]])
  if (!any(vapply(maps, is.null, logical(1)))) {
    offsets <- cumsum(c(0L, vapply(tbls, function(x) nrow(x@table_body),
      integer(1))))
    state$ard_cells <- do.call(rbind, Map(function(map, offset) {
      map$row <- map$row + offset
      map
    }, maps, offsets[seq_along(tbls)]))
    rownames(state$ard_cells) <- NULL
  }
  .new_tinyard(body, .tlg_stack_ard(tbls), meta, state)
}
