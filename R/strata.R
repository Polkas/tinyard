#' Test whether an ARD stores stratum selectors.
#' @noRd
.ard_has_strata <- function(ard) {
  is.data.frame(ard) && "strata1" %in% names(ard) &&
    any(!is.na(ard[["strata1"]]))
}

#' Store display order for each observed stratum tuple in a wire ARD.
#' @noRd
.ard_wire_strata_order <- function(ard, ranks = NULL) {
  strata <- .ard_wire_pairs(names(ard), "strata")
  m <- length(strata) %/% 2L
  if (!m || !nrow(ard)) return(ard)
  k <- length(.ard_wire_pairs(names(ard), "group")) %/% 2L
  # Global design rows carry no stratum and define no tuple.
  selectors <- unique(ard[!is.na(ard$strata1), strata, drop = FALSE])
  if (!nrow(selectors)) return(ard)
  design <- ard[match(.ard_wire_keys(selectors, strata),
    .ard_wire_keys(ard, strata)), , drop = FALSE]
  for (column in .ard_wire_pairs(names(ard), "group")) {
    design[[column]] <- NA_character_
  }
  design$variable <- "design"
  design$variable_label <- NA_character_
  design$context <- "design:strata"
  design$stat_name <- "strata_order"
  design$stat_label <- "Stratum display order"
  design$stat_value <- if (is.null(ranks)) seq_len(nrow(design)) else ranks
  design$fmt_fn <- "integer"
  out <- rbind(ard, design)[names(.ard_wire_schema(k, m))]
  rownames(out) <- NULL
  out
}

#' Add one tuple of public stratum selectors to a wire ARD.
#' @noRd
.ard_wire_attach_strata <- function(ard, selector) {
  k <- length(.ard_wire_pairs(names(ard), "group")) %/% 2L
  m <- length(.ard_wire_pairs(names(selector), "strata")) %/% 2L
  out <- .ard_wire_pad(ard, k, m)
  for (column in names(selector)) {
    out[[column]] <- rep(selector[[column]][[1L]], nrow(out))
  }
  out[names(.ard_wire_schema(k, m))]
}

#' Split paired safety records and population by subject-level strata.
#' @noRd
.ard_safety_strata_parts <- function(data, population, by, by_components,
                                    strata, subject) {
  if (is.null(strata)) return(NULL)
  if (!.tlg_text_vector(strata) || !length(strata) ||
    any(!nzchar(strata)) || anyDuplicated(strata) ||
    !all(strata %in% names(population))) {
    .ard_stop("`strata` must name distinct columns in `population`.")
  }
  if (any(strata %in% by_components)) {
    .ard_stop("`strata` and `by` must identify different columns.")
  }
  ids <- .ard_column(population, subject, "subject")
  record_ids <- .ard_column(data, subject, "subject")
  if (is.factor(ids)) ids <- as.character(ids)
  if (is.factor(record_ids)) record_ids <- as.character(record_ids)
  if (anyNA(ids) || anyNA(record_ids)) {
    .ard_stop("Subject and population treatment identifiers cannot be missing.")
  }
  id_index <- match(record_ids, ids)
  if (anyNA(id_index)) {
    .ard_stop("Every analysis subject must be present in `population`.")
  }
  present <- strata %in% names(data)
  if (any(present) && !all(present)) {
    .ard_stop("All `strata` columns must be present in `data`, or none may be present.")
  }
  for (column in strata) {
    value <- as.character(population[[column]])
    value[is.na(population[[column]])] <- NA_character_
    key <- .ard_key_part(value)
    first <- match(ids, ids)
    if (any(key != key[first])) {
      .ard_stop("Each population subject must have one unambiguous stratum assignment.")
    }
    if (all(present)) {
      observed <- as.character(data[[column]])
      observed[is.na(data[[column]])] <- NA_character_
      expected <- value[id_index]
      if (any(.ard_key_part(observed) != .ard_key_part(expected))) {
        .ard_stop("Analysis stratum assignments in `data` must agree with `population`.")
      }
    }
  }
  joint <- .ard_joint_by(list(population = population, data = data), by)
  groups <- .ard_group_info(joint$frames$population, joint$by)
  if (!is.null(by) && anyNA(groups$index)) {
    .ard_stop("Population treatment/grouping values cannot be missing.")
  }
  if (!is.null(joint$by)) {
    group <- as.character(joint$frames$population[[joint$by]])
    group[is.na(joint$frames$population[[joint$by]])] <- NA_character_
    group_key <- .ard_key_part(group)
    first <- match(ids, ids)
    if (any(group_key != group_key[first])) {
      .ard_stop("Each population subject must have one unambiguous treatment assignment.")
    }
  }
  info <- .ard_strata_tuples(joint$frames$population, strata,
    by_components, groups)
  parts <- lapply(seq_along(info$levels), function(i) {
    keep <- info$index %in% i
    subject_ids <- unique(ids[keep])
    list(
      data = data[record_ids %in% subject_ids, , drop = FALSE],
      population = population[keep, , drop = FALSE],
      selector = info$pairs[i, , drop = FALSE]
    )
  })
  list(parts = parts, info = info)
}

#' Add the stratum selectors and their display design to a safety ARD.
#' @noRd
.ard_safety_stratified <- function(data, population, by, by_components,
                                   strata, subject, producer, build) {
  parts <- .ard_safety_strata_parts(data, population, by, by_components,
    strata, subject)
  if (is.null(parts)) return(build(data, population))
  if (!length(parts$parts)) {
    return(.ard_wire_schema(length(by_components), length(strata)))
  }
  out <- lapply(seq_along(parts$parts), function(i) {
    part <- parts$parts[[i]]
    selector <- unlist(part$selector, use.names = TRUE)
    where <- paste0(selector[seq(1L, length(selector), 2L)], " = ",
      ifelse(is.na(selector[seq(2L, length(selector), 2L)]), "NA",
        encodeString(selector[seq(2L, length(selector), 2L)], quote = '"')),
      collapse = ", ")
    result <- tryCatch(build(part$data, part$population), error = function(e) {
      .ard_stop("In stratum %s: %s", where, conditionMessage(e))
    })
    .ard_wire_attach_strata(result, part$selector)
  })
  ard <- do.call(rbind, out)
  rownames(ard) <- NULL
  ard <- .ard_wire_strata_order(ard)
  problem <- .ard_wire_problem(ard)
  if (!is.null(problem)) .ard_stop("Invalid stratified `%s()` ARD: %s",
    producer, problem)
  ard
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
  global <- is.na(ard$strata1)
  design <- ard$variable == "design" & startsWith(ard$context, "design:")
  if (any(global & !design)) {
    .ard_stop("Every result row in `%s()` must belong to a stratum.", producer)
  }
  key <- .ard_wire_keys(ard, strata)
  blocks <- unique(key)
  selectors <- ard[match(blocks, key), strata, drop = FALSE]
  rownames(selectors) <- NULL
  rank <- .ard_wire_strata_rank(ard, selectors)
  order <- order(rank, seq_along(blocks), method = "radix")
  blocks <- blocks[order]
  selectors <- selectors[order, , drop = FALSE]
  parts <- lapply(blocks, function(b) {
    part <- ard[key == b | global, setdiff(names(ard), strata), drop = FALSE]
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

#' Order observed strata by their stored design metadata.
#' @noRd
.ard_wire_strata_rank <- function(ard, selectors) {
  design <- ard[ard$variable == "design" &
    ard$context == "design:strata" &
    ard$stat_name == "strata_order", , drop = FALSE]
  if (!nrow(design)) return(seq_len(nrow(selectors)))
  strata <- .ard_wire_pairs(names(ard), "strata")
  key <- .ard_wire_keys(selectors, strata)
  design_key <- .ard_wire_keys(design, strata)
  rank <- design$stat_value[match(key, design_key)]
  # Ranks may have gaps when the ARD was subset to some strata.
  if (anyNA(rank) || anyDuplicated(design_key) || anyDuplicated(rank)) {
    .ard_stop("`ard` strata design rows must order every stratum exactly once.")
  }
  rank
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
      value <- if (is.na(level)) "Missing" else if (nzchar(level)) level else '""'
      heading$label <- paste0(pad(d - 1L), vars[[d]][[b]], ": ", value)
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
