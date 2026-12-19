.ard_wire_pair_names <- function(stem, n) {
  if (!n) return(character())
  names <- paste0(stem, seq_len(n))
  as.vector(rbind(names, paste0(names, "_level")))
}

.ard_wire_pairs <- function(nms, stem) {
  names <- grep(paste0("^", stem, "[1-9][0-9]*(_level)?$"), nms, value = TRUE)
  names[order(nchar(sub("_level$", "", names)), sub("_level$", "", names),
    endsWith(names, "_level"), method = "radix")]
}

.ard_wire_schema <- function(k = 0L, m = 0L) {
  base <- .ard_schema()
  pairs <- c(.ard_wire_pair_names("group", k),
    .ard_wire_pair_names("strata", m))
  out <- base[setdiff(names(base),
    c("group_var", "group_level", "strata_var", "strata_level"))]
  for (col in pairs) out[[col]] <- character()
  out[c(pairs, setdiff(names(out), pairs))]
}

.ard_wire_pad <- function(data, k, m) {
  pairs <- c(.ard_wire_pair_names("group", k),
    .ard_wire_pair_names("strata", m))
  for (col in setdiff(pairs, names(data))) {
    data[[col]] <- rep(NA_character_, nrow(data))
  }
  prefix <- intersect(c("row", "column"), names(data))
  data[c(prefix, pairs, setdiff(names(data), c(prefix, pairs)))]
}

.ard_wire_key_columns <- function(data) {
  c(.ard_wire_pairs(names(data), "group"),
    .ard_wire_pairs(names(data), "strata"), .ard_required_ids)
}

.ard_wire_keys <- function(data, columns = .ard_wire_key_columns(data)) {
  if (!nrow(data)) return(character())
  if (!length(columns)) return(rep("", nrow(data)))
  .ard_key_fields(data, columns)
}

.ard_wire_format_key <- function(data) {
  cols <- .ard_wire_key_columns(data)
  parts <- lapply(cols, function(col) {
    paste0(col, " = ", ifelse(is.na(data[[col]]), "NA",
      encodeString(data[[col]], quote = '"')))
  })
  paste0("(", do.call(paste, c(parts, sep = ", ")), ")")
}

.ard_wire_restore <- function(data) {
  data <- as.data.frame(data)
  cols <- intersect(setdiff(c(names(.ard_wire_schema()),
    .ard_wire_key_columns(data)), "stat_value"), names(data))
  for (col in cols) {
    x <- data[[col]]
    if (is.logical(x) && is.null(dim(x)) && all(is.na(x))) {
      data[[col]] <- as.character(x)
    }
  }
  data
}

.ard_wire_pair_problem <- function(data, stem) {
  cols <- .ard_wire_pairs(names(data), stem)
  if (!identical(cols, .ard_wire_pair_names(stem, length(cols) %/% 2L))) {
    return(sprintf("ard %s columns must be consecutive complete pairs.", stem))
  }
  previous <- rep(TRUE, nrow(data))
  for (j in seq_len(length(cols) %/% 2L)) {
    name <- data[[cols[[2L * j - 1L]]]]
    level <- data[[cols[[2L * j]]]]
    present <- !is.na(name)
    if (any(present & (!previous | !nzchar(name))) ||
      any(!present & !is.na(level))) {
      return(sprintf("ard has invalid name/level selectors in %s%d.", stem, j))
    }
    previous <- present
  }
  NULL
}

.ard_wire_problem <- function(ard) {
  if (!is.data.frame(ard)) return("ard must be a data frame.")
  g <- .ard_wire_pairs(names(ard), "group")
  s <- .ard_wire_pairs(names(ard), "strata")
  schema <- names(.ard_wire_schema(length(g) %/% 2L, length(s) %/% 2L))
  if (!identical(names(ard), schema)) {
    return(.ard_columns_problem(names(ard), schema))
  }
  text <- setdiff(schema, "stat_value")
  bad <- !vapply(ard[text], .tlg_text_vector, logical(1), allow_na = TRUE)
  if (any(bad)) {
    return(sprintf("ard columns must be character vectors: %s.",
      paste(text[bad], collapse = ", ")))
  }
  if (!.tlg_numeric_vector(ard$stat_value)) {
    return("ard must have a numeric stat_value vector.")
  }
  .ard_wire_key_problem(ard)
}

.ard_wire_key_problem <- function(ard) {
  for (stem in c("group", "strata")) {
    problem <- .ard_wire_pair_problem(ard, stem)
    if (!is.null(problem)) return(problem)
  }
  if (anyNA(ard[.ard_required_ids])) {
    return("ard result identifiers (variable, context, stat_name) must not be missing.")
  }
  duplicate <- which(duplicated(.ard_wire_keys(ard)))
  if (length(duplicate)) {
    return(sprintf("ard result keys must be unique; duplicate %s.",
      .ard_wire_format_key(ard[duplicate[[1L]], , drop = FALSE])))
  }
  NULL
}

.ard_from_wire <- function(x) {
  group <- .ard_wire_pairs(names(x), "group")
  strata <- .ard_wire_pairs(names(x), "strata")
  if (length(strata) > 2L && any(!is.na(x$strata2))) {
    .ard_stop("This table builder does not support multiple strata; use `tbl_from_ard()`.")
  }
  out <- x[setdiff(names(x), c(group, strata))]
  value <- function(col) {
    if (col %in% names(x)) x[[col]] else rep(NA_character_, nrow(x))
  }
  out$group_var <- value("group1")
  out$group_level <- value("group1_level")
  out$strata_var <- value("strata1")
  out$strata_level <- value("strata1_level")
  components <- group[!endsWith(group, "_level")]
  joint <- if (length(group) >= 4L) which(!is.na(x$group2)) else integer()
  tuples <- unique(x[joint, group, drop = FALSE])
  at <- match(.ard_wire_keys(x[joint, , drop = FALSE], group),
    .ard_wire_keys(tuples, group))
  by <- level <- rep(NA_character_, nrow(tuples))
  parts <- vector("list", nrow(tuples))
  for (i in seq_len(nrow(tuples))) {
    vars <- unlist(tuples[i, components], use.names = FALSE)
    vars <- vars[!is.na(vars)]
    lev <- unlist(tuples[i, paste0(components[seq_along(vars)], "_level")],
      use.names = FALSE)
    by[[i]] <- .ard_joint_name(vars)
    if (all(is.na(lev))) next
    if (anyNA(lev)) {
      .ard_stop("This table builder cannot render partial joint groups; use `tbl_from_ard()`.")
    }
    level[[i]] <- paste0(.ard_key_part(lev), collapse = "")
    parts[[i]] <- .ard_row(by[[i]], level[[i]], "design", NA_character_,
      .ard_design_by_context, vars, lev, seq_along(vars), "integer")
  }
  out$group_var[joint] <- by[at]
  out$group_level[joint] <- level[at]
  if (any(x$variable %in% "design" & x$context %in% .ard_design_group_context)) {
    overall <- is.na(out$group_var) &
      (out$context %in% .ard_design_group_context | !.ard_is_design(out))
    out$group_level[overall] <- "Overall"
  }
  out <- do.call(rbind, c(list(out[names(.ard_schema())]), parts))
  rownames(out) <- NULL
  out
}

.ard_for_engine <- function(ard, producer) {
  if (!is.data.frame(ard)) return(ard)
  ard <- .ard_wire_restore(ard)
  problem <- .ard_wire_problem(ard)
  if (!is.null(problem)) {
    .ard_stop("`ard` must be an ARD from `%s()`: %s", producer, problem)
  }
  .ard_from_wire(ard)
}

.tlg_wire_cell_map <- function(row, column, keys) {
  out <- unique(cbind(data.frame(row = as.integer(row),
    column = rep_len(as.character(column), length(row))),
    keys[.ard_wire_key_columns(keys)]))
  rownames(out) <- NULL
  out
}

.tlg_wire_table <- function(x, design) {
  ard <- .ard_to_wire(x@ard, design = design)
  map <- x@state[["ard_cells"]]
  if (!is.null(map)) {
    at <- match(.ard_keys(map), .ard_keys(x@ard))
    x@state$ard_cells <- .tlg_wire_cell_map(map$row, map$column,
      ard[at, , drop = FALSE])
  }
  methods::initialize(x, ard = ard)
}

# Fixed-layout engines use scalar working keys. Only component columns
# cross the public ARD boundary.
.ard_to_wire <- function(x, joint = NULL, design = x) {
  comp <- joint$components
  info <- if (is.null(joint) && all(c("variable", "context") %in% names(design))) {
    .ard_design_by_info(design)
  }
  k <- if (is.null(comp)) {
    if (NROW(info)) max(info$position) else as.integer(any(!is.na(x$group_var)))
  } else length(comp$by)
  if (is.null(comp) && !is.null(joint$by)) k <- 1L
  m <- as.integer(any(!is.na(x$strata_var)))
  out <- .ard_wire_pad(x[setdiff(names(x),
    c("group_var", "group_level", "strata_var", "strata_level"))], k, m)
  if (k) {
    out$group1 <- x$group_var
    out$group1_level <- as.character(ifelse(is.na(x$group_var),
      NA_character_, x$group_level))
    if (!is.null(comp)) {
      for (j in seq_len(k)) {
        out[[paste0("group", j)]] <- as.character(ifelse(
          is.na(x$group_var), NA_character_, comp$by[[j]]))
        out[[paste0("group", j, "_level")]] <-
          comp$values[match(x$group_level, comp$levels), j]
      }
    } else if (NROW(info)) {
      for (j in seq_len(k)) {
        part <- info[info$position == j, , drop = FALSE]
        at <- match(x$group_var, part$group_var)
        level <- match(.ard_key_fields(x, c("group_var", "group_level")),
          .ard_key_fields(part, c("group_var", "group_level")))
        col <- paste0("group", j)
        if (j == 1L) {
          out[[col]][!is.na(at)] <- part$component[at[!is.na(at)]]
          out[[paste0(col, "_level")]][!is.na(at)] <- part$value[level[!is.na(at)]]
        } else {
          out[[col]] <- part$component[at]
          out[[paste0(col, "_level")]] <- part$value[level]
        }
      }
    }
  }
  if (m) {
    out$strata1 <- x$strata_var
    out$strata1_level <- x$strata_level
  }
  if (all(c("stat_value", "fmt_fn") %in% names(out))) {
    internal <- (NROW(info) > 0L) & out$context %in% .ard_design_by_context &
      out$variable %in% "design"
    out <- out[!internal, names(.ard_wire_schema(k, m)), drop = FALSE]
  }
  rownames(out) <- NULL
  out
}
