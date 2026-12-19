#' Test whether an ARD stores stratum selectors.
#' @noRd
.ard_has_strata <- function(ard) {
  is.data.frame(ard) && "strata1" %in% names(ard) &&
    any(!is.na(ard[["strata1"]]))
}

#' Display a stratified ARD as stacked blocks under nested stratum headings.
#'
#' `build` displays one stratum's rows, with the stratum columns removed,
#' using a fixed-layout table builder. Blocks follow the stored stratum
#' order. Each block keeps its stratum selectors in `$ard` and in the cell
#' map, so `trace_ard()` resolves to the stratified results. Column headers
#' show `N` only when it is the same in every stratum.
#' @noRd
.tlg_by_strata <- function(ard, build, producer) {
  ard <- .ard_wire_restore(ard)
  problem <- .ard_wire_problem(ard)
  if (!is.null(problem)) {
    .ard_stop("`ard` must be an ARD from `%s()`: %s", producer, problem)
  }
  strata <- .ard_wire_pairs(names(ard), "strata")
  if (anyNA(ard$strata1)) {
    .ard_stop(paste("Every `ard` row must belong to a stratum when any row",
      "does; display the ARD of one `%s()` call."), producer)
  }
  key <- .ard_wire_keys(ard, strata)
  blocks <- unique(key)
  selectors <- ard[match(blocks, key), strata, drop = FALSE]
  rownames(selectors) <- NULL
  parts <- lapply(blocks, function(b) {
    part <- ard[key == b, setdiff(names(ard), strata), drop = FALSE]
    rownames(part) <- NULL
    build(part)
  })
  ns <- lapply(parts, function(x) x@meta$Ns)
  if (!all(vapply(ns, identical, logical(1), ns[[1L]]))) {
    parts <- lapply(parts, .tlg_drop_header_n)
  }
  m <- length(strata) %/% 2L
  parts <- lapply(seq_along(parts), function(i) {
    .tlg_add_strata(parts[[i]], selectors[i, , drop = FALSE], m)
  })
  stacked <- do.call(tbl_stack, parts)
  .tlg_strata_headings(stacked, parts, selectors)
}

#' Remove the default `(N = x)` suffix from headers and forget column Ns.
#' @noRd
.tlg_drop_header_n <- function(x) {
  meta <- x@meta
  ids <- setdiff(names(meta$headers), "label")
  meta$headers[ids] <- sub("\n\\(N = [0-9]+\\)$", "", meta$headers[ids])
  meta$Ns <- stats::setNames(numeric(), character())
  methods::initialize(x, meta = meta)
}

#' Add one stratum's selectors to a table's ARD and cell map.
#' @noRd
.tlg_add_strata <- function(x, selector, m) {
  fill <- function(data) {
    k <- length(.ard_wire_pairs(names(data), "group")) %/% 2L
    data <- .ard_wire_pad(data, k, m)
    for (col in names(selector)) {
      data[[col]] <- rep(selector[[col]], nrow(data))
    }
    data
  }
  state <- x@state
  if (!is.null(state$ard_cells)) state$ard_cells <- fill(state$ard_cells)
  methods::initialize(x, ard = fill(x@ard), state = state)
}

#' Insert nested stratum heading rows above each stacked block.
#'
#' A heading is repeated only where a block's stratum levels differ from the
#' previous block, so outer levels head all their inner blocks. Headings and
#' block rows are indented with no-break spaces, four per stratum level.
#' @noRd
.tlg_strata_headings <- function(stacked, parts, selectors) {
  body <- stacked@table_body
  sizes <- vapply(parts, function(x) nrow(x@table_body), integer(1))
  block <- rep(seq_along(parts), sizes)
  vars <- selectors[c(TRUE, FALSE)]
  levels <- selectors[c(FALSE, TRUE)]
  pad <- function(depth) strrep("\u00a0", 4L * depth)
  out <- list()
  position <- integer(nrow(body))
  previous <- NULL
  n <- 0L
  for (b in seq_along(parts)) {
    active <- which(!is.na(unlist(vars[b, ], use.names = FALSE)))
    current <- vapply(active, function(j) {
      paste0(.ard_key_part(c(vars[[j]][[b]], levels[[j]][[b]])), collapse = "")
    }, character(1))
    same <- 0L
    while (same < min(length(current), length(previous)) &&
      current[[same + 1L]] == previous[[same + 1L]]) {
      same <- same + 1L
    }
    for (d in active[active > same]) {
      level <- levels[[d]][[b]]
      heading <- body[1L, , drop = FALSE]
      heading[1L, ] <- ""
      heading$variable <- vars[[d]][[b]]
      heading$row_type <- "label"
      heading$label <- paste0(pad(d - 1L),
        if (is.na(level)) "Missing" else level)
      n <- n + 1L
      out[[n]] <- heading
    }
    rows <- body[block == b, , drop = FALSE]
    rows$label <- paste0(pad(length(active)), rows$label)
    position[block == b] <- sum(vapply(out, nrow, integer(1))) +
      seq_len(nrow(rows))
    n <- n + 1L
    out[[n]] <- rows
    previous <- current
  }
  body <- do.call(rbind, out)
  rownames(body) <- NULL
  state <- stacked@state
  if (!is.null(state$ard_cells)) {
    state$ard_cells$row <- position[state$ard_cells$row]
  }
  .new_tinyard(body, stacked@ard, stacked@meta, state)
}
