#' Build ARD rows with numeric results and character identifiers.
#' @noRd
.ard_row <- function(group_var, group_level, variable, variable_label,
                     context, stat_name, stat_label, stat_value, fmt_fn,
                     strata_var = NA_character_,
                     strata_level = NA_character_) {
  data.frame(
    group_var = group_var,
    group_level = group_level,
    strata_var = strata_var,
    strata_level = strata_level,
    variable = variable,
    variable_label = variable_label,
    context = context,
    stat_name = stat_name,
    stat_label = stat_label,
    stat_value = as.numeric(stat_value),
    fmt_fn = fmt_fn,
    stringsAsFactors = FALSE
  )
}

#' Return a zero-row ARD data frame with the canonical column types.
#' @noRd
.ard_schema <- function() {
  none <- character()
  .ard_row(
    none, none, none, none, none, none, none, numeric(), none,
    strata_var = none, strata_level = none
  )
}

#' Signal a formatted ARD input error without a call trace.
#' @noRd
.ard_stop <- function(...) stop(sprintf(...), call. = FALSE)

#' Compute percentages; nonpositive denominators yield missing values.
#' @noRd
.ard_pct <- function(n, denominator) {
  100 * n / replace(denominator, denominator <= 0, NA_real_)
}

#' Require a data frame with unique column names.
#' @noRd
.ard_check_data <- function(data, arg = "data") {
  if (!is.data.frame(data) || anyDuplicated(names(data))) {
    .ard_stop("`%s` must be a data.frame with unique column names.", arg)
  }
}

#' Resolve a column name to an atomic vector or signal an input error.
#' @noRd
.ard_column <- function(data, name, arg) {
  if (!is.character(name) || length(name) != 1L || is.na(name) ||
    !name %in% names(data)) {
    .ard_stop("`%s` must name an input column.", arg)
  }
  x <- data[[name]]
  if (!is.atomic(x) || !is.null(dim(x))) {
    .ard_stop("`%s` must identify an atomic vector column.", arg)
  }
  x
}

#' Validate and return distinct analysis column names.
#' @noRd
.ard_variables <- function(data, variables) {
  .ard_check_data(data)
  if (!is.character(variables) || anyNA(variables) ||
    anyDuplicated(variables) || !all(variables %in% names(data))) {
    .ard_stop("`variables` must contain distinct column names in `data`.")
  }
  unname(variables)
}

# Factor levels keep their order; other values sort in the C locale, so row
# order does not depend on record order.
#' Keep declared factor order or derive deterministic observed levels.
#' @noRd
.ard_levels <- function(x) {
  if (is.factor(x)) {
    return(levels(x)[!is.na(levels(x))])
  }
  if (is.logical(x)) {
    return(c("FALSE", "TRUE"))
  }
  observed <- sort(unique(x), method = "radix")
  out <- as.character(observed)
  # Records are matched to levels by their text, so distinct values that
  # print identically (15 significant digits) would silently merge.
  if (anyDuplicated(out)) {
    .ard_stop(
      "Distinct values print identically as \"%s\"; round them or convert them to a factor.",
      out[anyDuplicated(out)]
    )
  }
  out
}

#' Map observations to ordered groups and count their records.
#' @noRd
.ard_group_info <- function(data, by) {
  if (is.null(by)) {
    return(list(
      group_var = NA_character_, group_level = "Overall",
      index = rep.int(1L, nrow(data)), n = nrow(data)
    ))
  }
  x <- .ard_column(data, by, "by")
  levels <- .ard_levels(x)
  index <- match(as.character(x), levels)
  list(
    group_var = by, group_level = levels, index = index,
    n = tabulate(index, length(levels))
  )
}

# Several `by` columns define joint groups (one group per combination). The
# combination is stored as one ordinary column so every analysis runs on a
# single grouping column. Working keys use length-prefixed components.
# Factor and logical columns contribute all
# declared levels, so empty combinations of them are kept; other columns
# contribute only combinations observed together. The first column varies
# slowest. A record missing any component has no group.
.ard_by_sep <- " / "

#' Return the stored grouping name for one or more grouping columns.
#' @noRd
.ard_joint_name <- function(by) {
  if (!.tlg_text_vector(by) || !length(by) || anyNA(by) ||
    any(!nzchar(by)) || anyDuplicated(by)) {
    .ard_stop("`by` must contain distinct, non-empty column names.")
  }
  if (length(by) == 1L) unname(by) else paste0(.ard_key_part(by), collapse = "")
}

#' Combine several `by` columns of each data frame into one joint column.
#'
#' `frames` is a named list of data frames; the first defines the groups.
#' Later frames get the joint column only when they hold every component.
#' Returns the updated frames, the joint column name as `by`, and the
#' `components` (NULL for a single column) for ARD conversion.
#' @noRd
.ard_joint_by <- function(frames, by, shared = NULL) {
  if (is.null(by) || length(by) == 1L) {
    return(list(frames = frames, by = by, components = NULL))
  }
  for (i in seq_along(frames)) .ard_check_data(frames[[i]], names(frames)[[i]])
  data <- frames[[1L]]
  if (!is.character(by) || anyNA(by) || any(!nzchar(by)) ||
    anyDuplicated(by) || !all(by %in% names(data))) {
    .ard_stop("`by` must name one or more distinct columns in `%s`.",
      names(frames)[[1L]])
  }
  by <- unname(by)
  name <- .ard_joint_name(by)
  while (name %in% unlist(lapply(frames, names))) name <- paste0(name, "_")
  columns <- lapply(by, function(b) .ard_column(data, b, "by"))
  levels <- lapply(columns, .ard_levels)
  declared <- vapply(columns, function(x) is.factor(x) || is.logical(x),
    logical(1))
  index <- vapply(seq_along(by), function(k) {
    match(as.character(columns[[k]]), levels[[k]])
  }, integer(nrow(data)))
  index <- matrix(index, nrow(data))
  complete <- !apply(is.na(index), 1L, any)
  level_grid <- function(columns) {
    if (!length(columns)) return(matrix(integer(), nrow = 1L, ncol = 0L))
    as.matrix(rev(expand.grid(rev(lapply(levels[columns], seq_along)),
      KEEP.OUT.ATTRS = FALSE)))
  }
  factor_grid <- level_grid(which(declared))
  observed <- if (any(complete)) {
    unique(as.data.frame(index[complete, !declared, drop = FALSE]))
  } else {
    as.data.frame(matrix(integer(), nrow = 0L, ncol = sum(!declared)))
  }
  if (ncol(observed)) {
    observed <- observed[do.call(order, c(as.list(observed),
      list(method = "radix"))), , drop = FALSE]
  }
  observed <- as.matrix(observed)
  if (all(declared)) {
    grid <- factor_grid
  } else if (!any(declared)) {
    grid <- observed
  } else if (!nrow(observed)) {
    grid <- matrix(integer(), nrow = 0L, ncol = length(by))
  } else {
    pairs <- expand.grid(factor = seq_len(nrow(factor_grid)),
      observed = seq_len(nrow(observed)), KEEP.OUT.ATTRS = FALSE)
    grid <- matrix(NA_integer_, nrow(pairs), length(by))
    grid[, declared] <- factor_grid[pairs$factor, , drop = FALSE]
    grid[, !declared] <- observed[pairs$observed, , drop = FALSE]
    grid <- grid[do.call(order, c(as.list(as.data.frame(grid)),
      list(method = "radix"))), , drop = FALSE]
  }
  if (!is.null(shared) && identical(shared$by, by)) {
    values <- shared$values
    labels <- shared$levels
  } else {
    values <- vapply(seq_along(by), function(k) levels[[k]][grid[, k]],
      character(nrow(grid)))
    values <- matrix(values, nrow(grid))
    labels <- .ard_joint_levels(as.data.frame(values))
  }
  joint <- function(frame) {
    x <- lapply(by, function(b) as.character(.ard_column(frame, b, "by")))
    text <- .ard_joint_levels(as.data.frame(x, optional = TRUE))
    text[Reduce(`|`, lapply(x, is.na))] <- NA_character_
    factor(text, levels = labels)
  }
  for (i in seq_along(frames)) {
    present <- by %in% names(frames[[i]])
    if (i > 1L && any(present) && !all(present)) {
      .ard_stop(
        "All `by` columns must be present in `%s`, or none may be present.",
        names(frames)[[i]]
      )
    }
    if (i == 1L || all(present)) {
      frames[[i]][[name]] <- joint(frames[[i]])
    }
  }
  list(frames = frames, by = name,
    components = list(by = by, levels = labels, values = values))
}

.ard_joint_levels <- function(values) {
  .ard_wire_keys(values, names(values))
}

.ard_joint_reference <- function(reference, joint) {
  comp <- joint$components
  if (is.null(comp)) return(reference)
  by <- comp$by
  if (!.tlg_text_vector(reference) || length(reference) != length(by) ||
    (!is.null(names(reference)) && !identical(names(reference), by))) {
    .ard_stop("`reference` must give one level per `by` column, in `by` order (with matching names if supplied).")
  }
  key <- paste0(.ard_key_part(reference), collapse = "")
  if (!key %in% comp$levels) {
    .ard_stop("`reference` must identify an existing joint group.")
  }
  key
}

.ard_design_by_context <- "design:by"

#' Read the component values of joint groups from design rows.
#'
#' Returns a data frame with `group_var`, `group_level`, `component`
#' (column name), `value` and `position`, in stored order. Each group must
#' list the same two or more components at positions 1..m, and its values
#' encoded as a tuple must give its working key.
#' @noRd
.ard_design_by_info <- function(ard) {
  rows <- ard[ard$variable %in% "design" &
    ard$context %in% .ard_design_by_context, , drop = FALSE]
  info <- data.frame(group_var = rows$group_var,
    group_level = rows$group_level, component = rows$stat_name,
    value = rows$stat_label, position = rows$stat_value,
    stringsAsFactors = FALSE)
  if (!nrow(info)) return(info)
  info <- info[order(match(info$group_var, unique(info$group_var)),
    info$position), , drop = FALSE]
  group <- .ard_key_fields(info, c("group_var", "group_level"))
  ok <- !anyNA(info$group_var) && !anyNA(info$group_level) &&
    !anyNA(info$value) && all(vapply(split(seq_len(nrow(info)),
      factor(group, unique(group))), function(i) {
      length(i) >= 2L && identical(info$position[i], as.numeric(seq_along(i))) &&
        identical(paste0(.ard_key_part(info$value[i]), collapse = ""),
          info$group_level[[i[[1L]]]])
    }, logical(1))) &&
    all(vapply(split(seq_len(nrow(info)), info$group_var), function(i) {
      parts <- split(info$component[i], group[i])
      all(vapply(parts, identical, logical(1), parts[[1L]]))
    }, logical(1)))
  if (!ok) {
    .ard_stop(paste(
      "`ard` joint group design rows (context \"%s\") must give every",
      "group the same components at positions 1..m matching the working",
      "group key."
    ), .ard_design_by_context)
  }
  rownames(info) <- NULL
  info
}

#' Tabulate integer group and outcome indices, retaining empty cells.
#' @noRd
.ard_crosstab <- function(group, n_groups, x, n_x) {
  cell <- group + n_groups * (x - 1L)
  matrix(tabulate(cell, n_groups * n_x), n_groups, n_x)
}

#' Choose a missing-value label distinct from observed levels.
#' @noRd
.ard_missing_context <- function(levels) {
  candidate <- "(Missing)"
  while (candidate %in% levels) candidate <- paste0(candidate, " [NA]")
  candidate
}

# Rows are context-major with groups as the fast index; each cell gives n, p
# and the denominator N actually used for p.
#' Record count, percentage, and denominator per group and context.
#' @noRd
.ard_count_rows <- function(group, variable, variable_label, context, n,
                            denominator, safety = FALSE,
                            strata_var = NA_character_,
                            strata_level = NA_character_) {
  n <- as.vector(n)
  if (!length(n)) {
    return(.ard_schema())
  }
  three <- function(x) rep(x, each = 3L)
  .ard_row(
    group$group_var, three(rep_len(group$group_level, length(n))),
    three(variable), three(variable_label), three(context),
    c("n", "p", "N"),
    c(
      if (safety) "Subjects" else "n", "%",
      if (safety) "Population N" else "Denominator"
    ),
    rbind(n, .ard_pct(n, denominator), denominator),
    c("integer", "percent", "integer"),
    strata_var = three(rep_len(strata_var, length(n))),
    strata_level = three(rep_len(strata_level, length(n)))
  )
}

#' Return observed stratum levels in stable order, including a missing level.
#' @noRd
.ard_strata_info <- function(data, strata, groups) {
  if (is.null(strata)) {
    return(list(
      variable = NA_character_, levels = NA_character_,
      index = rep.int(1L, nrow(data))
    ))
  }
  x <- .ard_column(data, strata, "strata")
  eligible <- !is.na(groups$index)
  observed <- x[eligible]
  text <- as.character(x)
  text[is.na(x)] <- NA_character_
  levels <- .ard_levels(observed)
  levels <- levels[levels %in% text[eligible]]
  if (anyNA(text[eligible])) levels <- c(levels, NA_character_)
  list(
    variable = strata, levels = levels,
    index = match(text, levels)
  )
}

#' Resolve observed joint strata to ordered engine IDs and public selectors.
#' @noRd
.ard_strata_tuples <- function(data, strata, by, groups) {
  if (is.null(strata)) {
    info <- .ard_strata_info(data, NULL, groups)
    info$pairs <- data.frame()
    return(info)
  }
  if (!.tlg_text_vector(strata) || !length(strata) || any(!nzchar(strata)) ||
    anyDuplicated(strata) || !all(strata %in% names(data))) {
    .ard_stop("`strata` must be NULL or name distinct columns in `data`.")
  }
  if (any(strata %in% by)) {
    .ard_stop("`strata` and `by` must identify different columns.")
  }
  use <- which(!is.na(groups$index))
  parts <- lapply(unname(strata), function(s) .ard_strata_info(data, s, groups))
  ranks <- lapply(parts, function(p) p$index[use])
  # Only integer ranks form the key, so punctuation in labels cannot collide.
  key <- do.call(paste, c(ranks, sep = ":"))
  ordered <- do.call(order, c(ranks, list(method = "radix")))
  first <- ordered[!duplicated(key[ordered])]
  index <- rep(NA_integer_, nrow(data))
  index[use] <- match(key, key[first])
  ids <- as.character(seq_along(first))
  pairs <- lapply(seq_along(strata), function(j) {
    list(rep(strata[[j]], length(ids)), parts[[j]]$levels[ranks[[j]][first]])
  })
  pairs <- as.data.frame(stats::setNames(unlist(pairs, recursive = FALSE),
    .ard_wire_pair_names("strata", length(strata))), stringsAsFactors = FALSE)
  list(variable = strata[[1L]], levels = ids, index = index, pairs = pairs)
}

#' Convert legacy rows using the public selectors of each engine stratum ID.
#' @noRd
.ard_strata_to_wire <- function(x, joint, k, info) {
  m <- ncol(info$pairs) %/% 2L
  # Empty inputs need only the selector columns, not a group lookup.
  if (!nrow(x)) joint <- NULL
  out <- .ard_wire_pad(.ard_to_wire(x, joint = joint), k, m)
  if (m && nrow(out)) {
    out[names(info$pairs)] <- info$pairs[as.integer(out$strata1_level), ,
      drop = FALSE]
  }
  out
}

#' Encode a selected set of ARD fields as collision-safe keys.
#' @noRd
.ard_key_fields <- function(data, columns) {
  do.call(paste0, unname(lapply(data[columns], .ard_key_part)))
}

#' Build denominator matching rows in output cell order.
#' @noRd
.ard_category_cells <- function(groups, strata, variables) {
  n_groups <- length(groups$group_level)
  n_strata <- length(strata$levels)
  if (!n_groups || !n_strata || !length(variables)) {
    return(data.frame(
      group_var = character(), group_level = character(),
      strata_var = character(), strata_level = character(),
      variable = character(), stringsAsFactors = FALSE
    ))
  }
  grid <- expand.grid(
    group_index = seq_len(n_groups),
    strata_index = seq_len(n_strata),
    KEEP.OUT.ATTRS = FALSE
  )
  one_variable <- function(variable) {
    data.frame(
      group_var = rep_len(groups$group_var, nrow(grid)),
      group_level = groups$group_level[grid$group_index],
      strata_var = rep_len(strata$variable, nrow(grid)),
      strata_level = strata$levels[grid$strata_index],
      variable = rep(variable, nrow(grid)),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, lapply(variables, one_variable))
}

#' Match supplied categorical denominators to exact public cell selectors.
#' @noRd
.ard_match_denominators <- function(denominators, cells) {
  .ard_check_data(denominators, "denominators")
  if (any(names(denominators) %in% .ard_legacy_selectors)) {
    .ard_stop("`denominators` uses legacy selectors; use numbered group and stratum pairs.")
  }
  key_cols <- names(cells)
  missing <- setdiff(c(key_cols, "N"), names(denominators))
  if (length(missing)) {
    .ard_stop(
      "`denominators` is missing required columns: %s.",
      paste(missing, collapse = ", ")
    )
  }
  # Allow padding from a wider wire frame, but not extra populated keys.
  supplied_pairs <- c(.ard_wire_pairs(names(denominators), "group"),
    .ard_wire_pairs(names(denominators), "strata"))
  indexed <- grep("^(group|strata)[0-9]+(_level)?$", names(denominators), value = TRUE)
  if (!all(indexed %in% supplied_pairs)) {
    .ard_stop("`denominators` group and stratum pairs must be numbered from 1.")
  }
  extra_cols <- setdiff(supplied_pairs, key_cols)
  key_cols <- c(key_cols, extra_cols)
  if (!all(vapply(denominators[key_cols], .tlg_text_vector, logical(1),
    allow_na = TRUE))) {
    .ard_stop("`denominators` key columns must be character vectors.")
  }
  for (stem in c("group", "strata")) {
    invalid <- .ard_wire_pair_problem(denominators, stem)
    if (!is.null(invalid)) .ard_stop("Invalid `denominators`: %s", invalid)
  }
  N <- denominators$N
  if (!.tlg_numeric_vector(N) || anyNA(N) || any(!is.finite(N)) ||
    any(N < 0 | N != floor(N))) {
    .ard_stop(
      "`denominators$N` must contain finite nonnegative whole-number counts."
    )
  }
  for (col in extra_cols) cells[[col]] <- rep(NA_character_, nrow(cells))
  expected <- .ard_wire_keys(cells, key_cols)
  supplied <- .ard_wire_keys(denominators, key_cols)
  if (anyDuplicated(supplied)) {
    .ard_stop("`denominators` must have one row per matching cell key.")
  }
  at <- match(expected, supplied)
  unmatched <- sum(!supplied %in% expected)
  if (anyNA(at) || unmatched) {
    .ard_stop(
      paste(
        "`denominators` keys must exactly match the analysis cells",
        "(%d missing and %d unmatched)."
      ),
      sum(is.na(at)), unmatched
    )
  }
  N[at]
}

.ard_supplied_N <- function(denominators, groups, info, variables, joint, by) {
  if (is.null(denominators)) return(NULL)
  cells <- .ard_category_cells(groups, info, variables)
  cells <- .ard_strata_to_wire(cells, joint, length(by), info)
  .ard_match_denominators(denominators, cells)
}

.ard_check_denominator_min <- function(N, observed, variable) {
  if (any(N < observed)) {
    .ard_stop(
      paste(
        "`denominators$N` cannot be smaller than the observed",
        "eligible record count for variable `%s` in one cell."
      ),
      variable
    )
  }
}

#' Compute one unnamed quantile, or NA when no values are observed.
#' @noRd
.ard_quantile <- function(x, prob, type) {
  if (!length(x)) {
    return(NA_real_)
  }
  stats::quantile(x, prob, type = type, names = FALSE)
}

#' Compute the requested endpoint of a two-sided t interval for the mean.
#' @noRd
.ard_mean_ci <- function(x, side, conf.level = 0.95) {
  n <- length(x)
  if (n < 2L) {
    return(NA_real_)
  }
  se <- stats::sd(x) / sqrt(n)
  # Also reject zero SE when the mean is zero, where the relative test is false.
  center <- mean(x)
  if (isTRUE(se == 0 || se < 10 * .Machine$double.eps * abs(center))) {
    return(NA_real_)
  }
  center + side * stats::qt(1 - (1 - conf.level) / 2, n - 1L) * se
}

#' Bundle an ARD statistic's identifier, label, formatter, and function.
#' @noRd
.ard_stat <- function(name, label, fmt_fn, fun) {
  list(name = name, label = label, fmt_fn = fmt_fn, fun = fun)
}

# Continuous statistics registry, in ARD row order. Each
# `fun(x, N, type, conf.level)` receives the sorted non-missing values `x`,
# the group record count `N`, the `stats::quantile()` type, and the mean
# confidence level, and returns one number (NA when
# undefined). To add a statistic, append one `.ard_stat()` entry (its name
# becomes a `tbl_summary()` placeholder; `fmt_fn` is "integer", "percent", or
# "decimal"), add a base-R parity test with edge cases to test-ard.R, and
# list it in the roxygen help for ard_continuous() and tbl_summary().
.ard_continuous_stats <- list(
  .ard_stat("N", "N", "integer", function(x, N, type, conf.level) N),
  .ard_stat("n", "n", "integer", function(x, N, type, conf.level) length(x)),
  .ard_stat(
    "n_miss", "Missing n", "integer",
    function(x, N, type, conf.level) N - length(x)
  ),
  .ard_stat(
    "p_miss", "Missing (%)", "percent",
    function(x, N, type, conf.level) .ard_pct(N - length(x), N)
  ),
  .ard_stat(
    "mean", "Mean", "decimal",
    function(x, N, type, conf.level) if (length(x)) mean(x) else NA_real_
  ),
  .ard_stat(
    "sd", "SD", "decimal",
    function(x, N, type, conf.level) {
      if (length(x) > 1L) {
        stats::sd(x)
      } else {
        NA_real_
      }
    }
  ),
  .ard_stat(
    "mean_ci_low", "Mean 95% CI lower", "decimal",
    function(x, N, type, conf.level) .ard_mean_ci(x, -1, conf.level)
  ),
  .ard_stat(
    "mean_ci_high", "Mean 95% CI upper", "decimal",
    function(x, N, type, conf.level) .ard_mean_ci(x, 1, conf.level)
  ),
  .ard_stat(
    "median", "Median", "decimal",
    function(x, N, type, conf.level) .ard_quantile(x, 0.5, type)
  ),
  .ard_stat(
    "q25", "Q1", "decimal",
    function(x, N, type, conf.level) .ard_quantile(x, 0.25, type)
  ),
  .ard_stat(
    "q75", "Q3", "decimal",
    function(x, N, type, conf.level) .ard_quantile(x, 0.75, type)
  ),
  .ard_stat("iqr", "IQR", "decimal", function(x, N, type, conf.level) {
    .ard_quantile(x, 0.75, type) - .ard_quantile(x, 0.25, type)
  }),
  .ard_stat(
    "min", "Minimum", "decimal",
    function(x, N, type, conf.level) if (length(x)) min(x) else NA_real_
  ),
  .ard_stat(
    "max", "Maximum", "decimal",
    function(x, N, type, conf.level) if (length(x)) max(x) else NA_real_
  ),
  .ard_stat("cv", "CV (%)", "decimal", function(x, N, type, conf.level) {
    if (length(x) < 2L || mean(x) == 0) {
      return(NA_real_)
    }
    100 * stats::sd(x) / mean(x)
  }),
  .ard_stat("geo_mean", "Geometric mean", "decimal", function(x, N, type,
                                                              conf.level) {
    if (!length(x) || any(x <= 0)) {
      return(NA_real_)
    }
    exp(mean(log(x)))
  })
)

#' Extract a text field from the continuous-statistic registry.
#' @noRd
.ard_continuous_field <- function(field) {
  vapply(.ard_continuous_stats, `[[`, character(1), field)
}

# Registry entry for one statistic, so ARD rows built outside
# `ard_continuous()` (e.g. categorical missing counts) share its metadata.
#' Find the continuous-statistic registry entry by result identifier.
#' @noRd
.ard_stat_meta <- function(name) {
  .ard_continuous_stats[[match(name, .ard_continuous_field("name"))]]
}

#' Evaluate registered statistics on sorted, non-missing observations.
#' @noRd
.ard_summary <- function(x, type, conf.level = 0.95) {
  N <- length(x)
  x <- sort(x[!is.na(x)], method = "radix")
  vapply(.ard_continuous_stats, function(stat) {
    as.numeric(stat$fun(x, N, type, conf.level))
  }, numeric(1))
}

#' Label continuous statistics, naming the mean confidence level.
#' @noRd
.ard_continuous_labels <- function(conf.level) {
  labels <- .ard_continuous_field("label")
  level <- sprintf("%s%%", format(100 * conf.level))
  ci <- match(c("mean_ci_low", "mean_ci_high"), .ard_continuous_field("name"))
  labels[ci] <- sprintf("Mean %s CI %s", level, c("lower", "upper"))
  labels
}

#' Validate one confidence level strictly between 0 and 1.
#' @noRd
.ard_check_conf_level <- function(conf.level) {
  if (!is.numeric(conf.level) || length(conf.level) != 1L ||
    !is.null(dim(conf.level)) || !is.finite(conf.level) ||
    conf.level <= 0 || conf.level >= 1) {
    .ard_stop("`conf.level` must be one number between 0 and 1.")
  }
  invisible(conf.level)
}

#' Compute continuous and categorical analysis results
#'
#' Create flat analysis results data for continuous and categorical
#' variables. Use \code{\link{ard_ae}()} and
#' \code{\link{ard_lab_shift}()} for subject-level safety summaries.
#'
#' @param data A data frame of observations, one row per record.
#' @param by Optional character vector naming one or more treatment or
#'   grouping columns. With multiple columns, each observed combination
#'   defines one joint group (for example, treatment by sex). Factor and
#'   logical columns retain their declared levels, including empty joint
#'   groups; character and numeric columns contribute only observed
#'   combinations. Missing group values are omitted from descriptive
#'   summaries; safety-population analyses reject missing assignments.
#'   \code{NULL} omits grouping.
#'   Joint groups are distinct from \code{strata}: \code{by} defines groups
#'   compared with one another, while \code{strata} partitions the
#'   descriptive analysis into independent subsets.
#' @param strata Optional character vector of distinct stratum columns.
#'   Each observed tuple among eligible records is analysed separately,
#'   including tuples with missing values; unused combinations are not
#'   generated. For paired safety analyses, strata are subject-level columns
#'   in \code{population}; event records inherit the population assignment
#'   and any matching columns in \code{data} are checked. ANCOVA fits one
#'   model per observed tuple. A column cannot appear in both \code{by} and
#'   \code{strata}.
#' @param variables Character vector of column names to summarize.
#' @param quantile_type Quantile algorithm, an integer from 1 to 9, passed to
#'   \code{\link[stats]{quantile}}.
#' @param denom Percentage denominator for each categorical variable:
#'   \code{"column"} counts eligible responses in the group,
#'   \code{"row"} counts eligible responses in the category across groups,
#'   and \code{"all"} counts eligible responses across all groups and
#'   categories. With \code{strata}, these calculations are performed
#'   independently within each observed stratum. When \code{denominators}
#'   is supplied, \code{denom} must be \code{"column"}.
#' @param include_na By default, missing responses are excluded. If
#'   \code{TRUE}, a separate missing category is added only if a missing
#'   response occurs among eligible records. Its \code{context} (the result
#'   key) is \code{"(Missing)"}; if \code{"(Missing)"} is itself an observed
#'   category, \code{" [NA]"} is appended until the key is unique (for
#'   example \code{"(Missing) [NA]"}), so a literal category is never merged
#'   with missing responses. The same rule names missing grade and preferred
#'   term rows in \code{ard_ae()}. That category contributes to
#'   the applicable denominators. Records with missing grouping values
#'   remain excluded when \code{by} is supplied.
#' @param denominators Optional data frame of externally supplied categorical
#'   denominators. Supply the same character group and stratum pairs as
#'   in the resulting ARD, plus character \code{variable} and numeric
#'   whole-number \code{N}. Supply exactly one row for every variable,
#'   treatment-group, and observed-stratum cell, including empty factor
#'   treatment groups; duplicate, missing, or unmatched keys are errors.
#'   \code{N} is the number of eligible input records in the denominator
#'   population for that variable and cell, not a count of unique subjects.
#'   It may exceed the records contributing to observed categories, but
#'   cannot be smaller than their total. Missing response records belong in
#'   this denominator only when \code{include_na = TRUE}. Zero is valid and
#'   produces a missing percentage when the numerator is also zero.
#' @param missing For \code{ard_categorical()}, whether to also report
#'   variable-level \code{n_miss}, \code{p_miss}, \code{n_nonmiss},
#'   \code{p_nonmiss}, and \code{N_obs} as in
#'   \code{\link{ard_missing}()}. These use all eligible input records in
#'   the group and stratum, and are independent of \code{denom} and any
#'   supplied \code{denominators}. This does not change \code{include_na}:
#'   if both options are true, the missing response is also shown as a
#'   category using the requested categorical denominator rule.
#' @param conf.level Confidence level, strictly between 0 and 1 (default
#'   0.95). For \code{ard_continuous()}, the level of the two-sided t
#'   interval for the mean (\code{mean_ci_low}, \code{mean_ci_high}). For
#'   \code{ard_ae()} with \code{difference = TRUE}, the level of the
#'   difference intervals.
#' @details Continuous results include the group size (\code{N}), observed count
#' (\code{n}), missing count (\code{n_miss}), and missing percentage
#' (\code{p_miss}, using all group records), as well as mean, standard
#' deviation, the lower and upper limits of the two-sided t confidence
#' interval for the mean at \code{conf.level} (95\% by default;
#' \code{mean_ci_low}, \code{mean_ci_high}, as in
#' \code{\link[stats]{t.test}}, with the level in their \code{stat_label},
#' for example \code{"Mean 90\% CI lower"}), median, quartiles,
#' interquartile range
#' (\code{q75 - q25}),
#' minimum, maximum, coefficient of variation (\code{cv}, 100 times
#' \code{sd / mean}, labelled \code{"CV (\%)"}), and geometric mean
#' (\code{geo_mean}, \code{exp(mean(log(x)))}), in that row order.
#' \code{NA} and \code{NaN} count as missing. Infinite measurements are
#' rejected for records included in the continuous analysis.
#' With no observed value the summaries are
#' \code{NA}; the standard deviation, confidence limits, and \code{cv} need
#' two. Confidence limits are \code{NA} when the standard error is zero
#' or the observations are essentially constant. \code{cv} is
#' \code{NA} when the mean is zero, and \code{geo_mean} is \code{NA} unless
#' every observed value is positive.
#'
#' Categorical results give \code{n} (count), \code{N} (the denominator
#' used for that cell), and \code{p} (100 times \code{n / N}). Each
#' variable has its own denominators. Factor category levels and zero-count
#' cells are retained; logical variables always report \code{FALSE} and
#' \code{TRUE}. When \code{strata} is supplied, categorical results are
#' formed separately for each observed stratum and treatment group; category
#' levels are retained within every such cell. With the default internal
#' denominator, \code{"column"}, \code{"row"}, and \code{"all"} are
#' calculated within each stratum. Externally supplied \code{N} values are
#' counts of eligible input records, never deduplicated subjects. For both
#' continuous and categorical summaries, records with missing grouping
#' values do not contribute to a grouped analysis. Unused factor levels of
#' the grouping column are retained as empty groups; absent character group
#' values do not create groups.
#'
#' Levels of factors keep their order. Other grouping and category values
#' are sorted (numbers numerically, text in the C locale), so results do
#' not depend on record order or on the session locale.
#' @section Result key and row order:
#' A result is identified by all group and stratum pairs,
#' \code{variable}, \code{context},
#' and \code{stat_name}; join on these, never on row positions or labels.
#' Unstratified results have no stratum selectors. An observed missing
#' stratum value retains the stratum name, so it is distinct from an unstratified
#' result. \code{context} is the category for
#' categorical results and \code{"variable"} for continuous results. Context
#' alone is not a key: a category may itself be named \code{"variable"}, and
#' its \code{n}, \code{p}, and \code{N} rows remain distinct by
#' \code{stat_name} from missing-count rows that \code{\link{tbl_summary}}
#' adds for the same variable.
#'
#' When \code{by} names several columns, they define joint groups in the
#' supplied order. Each component name and level occupies its own pair
#' of columns. Strata use separate pairs: each observed stratum tuple
#' is an independent analysis partition, not a comparison group.
#'
#' A row with group names and all group levels missing can be an
#' across-group result, such as the test
#' statistic and p-value that \code{\link{ard_summary}(p = TRUE)} stores
#' with \code{context} \code{"test"}: it compares all levels of
#' the named grouping variables rather than describing one level tuple.
#' Rows without group selectors are ungrouped or pooled. In difference
#' contexts, levels identify the comparison group; the reference is in
#' the group design rows.
#'
#' Rows are ordered by variable, observed stratum, context in display order,
#' group in level order, then statistic. \code{stat_label} and \code{fmt_fn}
#' are display hints and never part of a result. \code{fmt_fn} names the
#' display format (\code{"integer"}, \code{"percent"}, \code{"decimal"},
#' or \code{"pvalue"}); \code{"percent"} marks a proportion on a 0 to 100
#' scale. The coefficient of variation (\code{cv}), a ratio in percent that
#' can exceed 100, uses \code{"decimal"}.
#'
#' Zero and missing are distinct: a count of zero is \code{0}, while an
#' undefined statistic (a percentage with a zero denominator, a standard
#' deviation from one value) is \code{NA}. Combine ARDs from several
#' producers with \code{\link{bind_ard}()} and save them losslessly with
#' \code{\link{write_ard_csv}()}.
#' @section Scope and interoperability:
#' \pkg{tinyard} implements a focused set of clinical summaries. Every
#' producer except \code{ard_model()} accepts one or more optional grouping
#' columns in \code{by} and one or more optional stratification columns in
#' \code{strata}; \code{ard_model()} summarises a fitted model and takes
#' neither. Its ARD is a plain data frame with fixed column types and numeric
#' \code{stat_value}, without list columns. It uses a package-specific schema
#' rather than the CDISC Analysis Results Standard (ARS) model. \pkg{tinyard}
#' can analyse ADaM-style data, but does not validate the input against ADaM.
#' Export to ARS would require a separately specified and validated mapping.
#'
#' \code{ard_categorical()} stores percentages on a 0 to 100 scale and
#' derives denominators from eligible observations by default, or accepts
#' explicitly keyed record-count denominators.
#' Supplied categorical denominators are not deduplicated subject counts;
#' use the dedicated safety builders when the denominator must come from a
#' subject population.
#' @returns A data frame with zero or more \code{group1}/\code{group1_level},
#' \code{group2}/\code{group2_level}, etc. pairs, then zero or more
#' \code{strata1}/\code{strata1_level}, etc. pairs, followed by \code{variable},
#' \code{variable_label}, \code{context}, \code{stat_name},
#' \code{stat_label}, \code{stat_value}, and \code{fmt_fn}.
#' \code{stat_value} is numeric; every other column is character.
#' Percentages are on a 0 to 100 scale and undefined percentages with zero
#' denominators are \code{NA}. An analysis with no results has zero rows and
#' the same columns.
#' @seealso \code{\link{tbl_summary}}, \code{\link{ard_ae}},
#'   \code{\link{ard_lab_shift}}, \code{\link{ard_total_n}}
#' @examples
#' saf <- subset(adsl, SAFFL == "Y") # ADSL safety population
#' key <- c("group1_level", "context", "stat_name", "stat_value")
#'
#' head(ard_continuous(saf, by = "TRT01A", variables = "AGE")[key])
#' head(ard_categorical(saf, by = "TRT01A", variables = "AGEGR1")[key])
#'
#' # Denominator edge cases: for A/Yes, n is 1; N is 2 by column,
#' # 3 by row, and 4 overall
#' dat <- data.frame(
#'   arm = c("A", "A", "A", "B", "B", NA),
#'   response = factor(c("Yes", "No", NA, "Yes", "Yes", "Yes"))
#' )
#' cell <- function(denom, include_na = FALSE) {
#'   res <- ard_categorical(dat,
#'     by = "arm", variables = "response",
#'     denom = denom, include_na = include_na
#'   )
#'   subset(res, group1_level == "A" & context == "Yes",
#'     select = c(stat_name, stat_value)
#'   )
#' }
#' cell("column")
#' cell("row")
#' cell("all")
#' cell("column", include_na = TRUE) # A's missing response increases N to 3
#' @rdname ard
#' @export
ard_continuous <- function(data, by = NULL, strata = NULL, variables,
                           quantile_type = 2, conf.level = 0.95) {
  .ard_check_data(data)
  joint <- .ard_joint_by(list(data = data), by)
  groups <- .ard_group_info(joint$frames$data, joint$by)
  strata_info <- .ard_strata_tuples(data, strata, by, groups)
  out <- .ard_continuous(data, by, variables, quantile_type, conf.level,
    joint = joint, groups = groups, strata_info = strata_info)
  out <- .ard_strata_to_wire(out, joint, length(by), strata_info)
  if (!nrow(out)) return(.ard_wire_schema(length(by), length(strata)))
  .ard_wire_strata_order(out)
}

.ard_continuous <- function(data, by = NULL, variables, quantile_type = 2,
                            conf.level = 0.95,
                            joint = .ard_joint_by(list(data = data), by),
                            groups = .ard_group_info(joint$frames$data, joint$by),
                            strata_info = .ard_strata_info(data, NULL, groups)) {
  variables <- .ard_variables(data, variables)
  if (!is.numeric(quantile_type) || length(quantile_type) != 1L ||
    !quantile_type %in% 1:9) {
    .ard_stop("`quantile_type` must be one integer from 1 to 9.")
  }
  .ard_check_conf_level(conf.level)
  stat_name <- .ard_continuous_field("name")
  n_groups <- length(groups$group_level)
  n_strata <- length(strata_info$levels)
  eligible <- !is.na(groups$index)
  use <- which(eligible)
  cell <- groups$index[use] + n_groups * (strata_info$index[use] - 1L)
  rows <- split(use, factor(cell, seq_len(n_groups * n_strata)))
  pieces <- lapply(variables, function(variable) {
    x <- .ard_column(data, variable, "variables")
    if (!is.numeric(x)) {
      .ard_stop("`%s` must be numeric for a continuous summary.", variable)
    }
    if (!n_groups || !n_strata) {
      return(NULL)
    }
    if (any(is.infinite(x) & eligible)) {
      .ard_stop(
        "Observed values in `%s` must be finite; correct Inf or -Inf, or use NA for missing measurements.",
        variable
      )
    }
    stats <- vapply(
      rows, function(i) .ard_summary(x[i], quantile_type, conf.level),
      numeric(length(stat_name))
    )
    .ard_row(
      groups$group_var, rep(groups$group_level, each = nrow(stats),
        times = n_strata),
      variable, variable, "variable", stat_name,
      .ard_continuous_labels(conf.level), stats,
      .ard_continuous_field("fmt_fn"),
      strata_var = strata_info$variable,
      strata_level = rep(strata_info$levels, each = nrow(stats) * n_groups)
    )
  })
  do.call(rbind, c(list(.ard_schema()), pieces))
}

#' @rdname ard
#' @export
ard_categorical <- function(data, by = NULL, strata = NULL, variables,
                            denom = c("column", "row", "all"),
                            include_na = FALSE, denominators = NULL,
                            missing = FALSE) {
  variables <- .ard_variables(data, variables)
  .tlg_flag(missing, "missing")
  denom <- match.arg(denom)
  if (!is.null(denominators) && denom != "column") {
    .ard_stop("`denom` must be \"column\" when `denominators` are supplied.")
  }
  joint <- .ard_joint_by(list(data = data), by)
  groups <- .ard_group_info(joint$frames$data, joint$by)
  strata_info <- .ard_strata_tuples(data, strata, by, groups)
  supplied_N <- .ard_supplied_N(denominators, groups, strata_info, variables, joint, by)
  out <- .ard_categorical(data, by, variables, denom, include_na,
    joint = joint, groups = groups, strata_info = strata_info,
    supplied_N = supplied_N)
  if (missing) {
    layout <- .ard_count_layout(data, by, strata,
      joint = joint, groups = groups, info = strata_info)
    out <- rbind(out, .ard_variable_missing(data, variables, layout))
  }
  out <- .ard_strata_to_wire(out, joint, length(by), strata_info)
  if (!nrow(out)) return(.ard_wire_schema(length(by), length(strata)))
  .ard_wire_strata_order(out)
}

.ard_categorical <- function(data, by = NULL, variables,
                             denom = c("column", "row", "all"),
                             include_na = FALSE, strata = NULL,
                             joint = .ard_joint_by(list(data = data), by),
                             groups = .ard_group_info(joint$frames$data, joint$by),
                             strata_info = .ard_strata_info(data, strata, groups),
                             supplied_N = NULL) {
  variables <- .ard_variables(data, variables)
  denom <- match.arg(denom)
  if (!is.logical(include_na) || length(include_na) != 1L ||
    is.na(include_na)) {
    .ard_stop("`include_na` must be TRUE or FALSE.")
  }
  if (!is.null(strata) &&
    (!is.character(strata) || length(strata) != 1L || is.na(strata) ||
      !nzchar(strata) || !strata %in% names(data))) {
    .ard_stop("`strata` must be NULL or name one column in `data`.")
  }
  if (!is.null(strata) && strata %in% by) {
    .ard_stop("`strata` and `by` must identify different columns.")
  }
  n_groups <- length(groups$group_level)
  n_strata <- length(strata_info$levels)
  n_cells_per_variable <- n_groups * n_strata
  pieces <- lapply(variables, function(variable) {
    x <- .ard_column(data, variable, "variables")
    levels <- .ard_levels(x)
    text <- as.character(x)
    missing <- is.na(text)
    index <- match(text, levels)
    if (include_na && any(missing & !is.na(groups$index))) {
      levels <- c(levels, .ard_missing_context(levels))
      index[missing] <- length(levels)
    }
    n_levels <- length(levels)
    if (!n_groups || !n_strata || !n_levels) return(.ard_schema())
    stratum_rows <- lapply(seq_len(n_strata), function(s) {
      use <- strata_info$index == s & !is.na(groups$index)
      counts <- .ard_crosstab(
        groups$index[use], n_groups, index[use], n_levels
      )
      if (is.null(supplied_N)) {
        denominator <- switch(denom,
          column = rep.int(rowSums(counts), n_levels),
          row = rep(colSums(counts), each = n_groups),
          all = rep.int(sum(counts), length(counts))
        )
      } else {
        first <- (match(variable, variables) - 1L) * n_cells_per_variable +
          (s - 1L) * n_groups + 1L
        cell_N <- supplied_N[first + seq_len(n_groups) - 1L]
        .ard_check_denominator_min(cell_N, rowSums(counts), variable)
        denominator <- rep(cell_N, times = n_levels)
      }
      .ard_count_rows(
        groups, variable, variable,
        rep(levels, each = n_groups), counts, denominator,
        strata_var = strata_info$variable,
        strata_level = strata_info$levels[[s]]
      )
    })
    do.call(rbind, c(list(.ard_schema()), stratum_rows))
  })
  do.call(rbind, c(list(.ard_schema()), pieces))
}

# Duplicate population rows must agree on the arm. Records join to subjects
# by identifier; a `by` column in `data`, if present, must agree as well.
# The deduplicated population defines the groups and every denominator.
#' Match records to eligible subjects and compute treatment denominators.
#' @noRd
.ard_safety <- function(data, population, by, subject) {
  .ard_check_data(data)
  .ard_check_data(population, "population")
  ids <- .ard_column(population, subject, "subject")
  record_ids <- .ard_column(data, subject, "subject")
  if (is.factor(ids)) ids <- as.character(ids)
  if (is.factor(record_ids)) record_ids <- as.character(record_ids)
  group <- .ard_group_info(population, by)
  if (anyNA(ids) || anyNA(group$index) || anyNA(record_ids)) {
    .ard_stop("Subject and population treatment identifiers cannot be missing.")
  }
  if (any(group$index != group$index[match(ids, ids)])) {
    .ard_stop(
      "Each population subject must have one unambiguous %s.",
      "treatment assignment"
    )
  }
  keep <- !duplicated(ids)
  group$index <- group$index[keep]
  group$n <- tabulate(group$index, length(group$group_level))
  id_index <- match(record_ids, ids[keep])
  if (anyNA(id_index)) {
    .ard_stop("Every analysis subject must be present in `population`.")
  }
  if (!is.null(by) && by %in% names(data)) {
    arm <- as.character(.ard_column(data, by, "by"))
    if (anyNA(arm) || any(arm != group$group_level[group$index[id_index]])) {
      .ard_stop("Analysis treatment assignments must agree with `population`.")
    }
  }
  list(group = group, id_index = id_index)
}


# A safety context is a prefix followed by components, each written as its
# UTF-8 byte length, ":", and its text; "-" is a missing component. The
# encoding is injective and independent of record order.
#' Encode a context component without delimiter collisions.
#' @noRd
.ard_key_part <- function(x) {
  x <- enc2utf8(x)
  key <- sprintf("%d:%s", nchar(x, type = "bytes"), x)
  key[is.na(x)] <- "-"
  key
}

.ard_required_ids <- c("variable", "context", "stat_name")
.ard_key_columns <- c(
  "group_var", "group_level", "strata_var", "strata_level",
  .ard_required_ids
)

#' Encode complete ARD keys for matching, distinguishing missing values.
#' @noRd
.ard_keys <- function(ard) {
  do.call(paste0, unname(lapply(ard[.ard_key_columns], .ard_key_part)))
}

#' Check for missing required ARD identifiers or duplicate keys.
#' @noRd
.ard_key_problem <- function(ard) {
  if (anyNA(ard[.ard_required_ids])) {
    return(paste(
      "ard result identifiers (variable, context, stat_name)",
      "must not be missing."
    ))
  }
  if (any(!is.na(ard$strata_var) & !nzchar(ard$strata_var)) ||
    any(is.na(ard$strata_var) & !is.na(ard$strata_level))) {
    return(paste(
      "strata_var and strata_level must both be missing for",
      "unstratified results; strata_var must be nonempty when supplied."
    ))
  }
  keys <- .ard_keys(ard)
  dup <- duplicated(keys)
  if (any(dup)) {
    first <- unique(keys[dup])
    shown <- match(utils::head(first, 3L), keys)
    return(sprintf(
      paste(
        "ard result keys (group_var, group_level, strata_var,",
        "strata_level, variable, context, stat_name) must be unique;",
        "%d duplicated, including %s."
      ),
      length(first),
      paste(.ard_format_key(ard[shown, , drop = FALSE]), collapse = "; ")
    ))
  }
  NULL
}

#' Describe ARD result keys for error messages, one string per row.
#' @noRd
.ard_format_key <- function(rows) {
  show <- function(x) ifelse(is.na(x), "NA", sprintf("\"%s\"", x))
  do.call(sprintf, c(
    list(paste(
      "(group_var = %s, group_level = %s, strata_var = %s,",
      "strata_level = %s, variable = %s, context = %s, stat_name = %s)"
    )),
    unname(lapply(rows[.ard_key_columns], show))
  ))
}

#' Describe missing, unexpected, or reordered ARD columns.
#' @noRd
.ard_columns_problem <- function(have, schema) {
  missing <- setdiff(schema, have)
  extra <- setdiff(have, schema)
  dups <- unique(have[duplicated(have)])
  parts <- c(
    if (length(missing)) sprintf("missing %s", paste(missing, collapse = ", ")),
    if (length(extra)) sprintf("unexpected %s", paste(extra, collapse = ", ")),
    if (length(dups)) sprintf("duplicated %s", paste(dups, collapse = ", "))
  )
  if (!length(parts)) {
    parts <- sprintf("columns in the wrong order (%s)",
      paste(have, collapse = ", "))
  }
  sprintf("ard must have the ordered columns %s; found %s.",
    paste(schema, collapse = ", "), paste(parts, collapse = "; "))
}

# Display rows describe each safety context; they are not part of the ARD.
#' Assemble display-row descriptors keyed by safety context.
#' @noRd
.ard_rows <- function(variable, context, label, row_type,
                      soc = NA_character_, pt = NA_character_,
                      baseline = NA_character_, post_baseline = NA_character_,
                      parent_context = NA_character_,
                      grade = NA_character_) {
  fill <- function(x) rep_len(as.character(x), length(context))
  data.frame(
    variable = fill(variable), context = context, label = fill(label),
    row_type = fill(row_type), soc = fill(soc), pt = fill(pt),
    baseline = fill(baseline), post_baseline = fill(post_baseline),
    parent_context = fill(parent_context), grade = fill(grade),
    stringsAsFactors = FALSE
  )
}

#' Pair safety display rows with incidence ARD and population counts.
#' @noRd
.ard_incidence <- function(rows, variable_label, counts, safety) {
  group <- safety$group
  each <- function(x) rep(x, each = nrow(counts))
  ard <- .ard_count_rows(group, each(rows$variable), each(variable_label),
    each(rows$context), counts,
    rep.int(group$n, ncol(counts)),
    safety = TRUE
  )
  row.names(rows) <- NULL
  list(
    ard = ard, rows = rows,
    groups = list(levels = group$group_level, n = group$n)
  )
}

#' Validate an optional AE incidence threshold without coercing its value.
#' @noRd
.ard_ae_check_min_pct <- function(min_pct) {
  if (!is.null(min_pct) &&
    (!.tlg_numeric_vector(min_pct) || length(min_pct) != 1L ||
      !is.finite(min_pct) || min_pct < 0 || min_pct > 100)) {
    .ard_stop("`min_pct` must be NULL or one finite number from 0 to 100.")
  }
}

#' Flag term columns with qualifying incidence in any eligible arm row.
#' @noRd
.ard_ae_qualifies <- function(pct, min_pct) {
  colSums(pct >= min_pct, na.rm = TRUE) > 0L
}

# With `grade`, each subject also counts once per term under the highest
# grade among its records; a missing grade ranks below every observed one.
#' Build subject-level event incidence and hierarchical display rows.
#' @noRd
.ard_ae <- function(data, by, subject, soc, pt, population, sort,
                    grade = NULL, min_pct = NULL) {
  safety <- .ard_safety(data, population, by, subject)
  soc_x <- .ard_column(data, soc, "soc")
  pt_x <- .ard_column(data, pt, "pt")
  soc_levels <- .ard_levels(soc_x)
  pt_levels <- .ard_levels(pt_x)
  n_soc <- length(soc_levels)
  soc_i <- match(as.character(soc_x), soc_levels)
  pt_i <- match(as.character(pt_x), pt_levels)
  # A record with a class but no term gets a missing-term row in its class,
  # so every subject counted in a class appears in at least one term row.
  missing_pt <- !is.na(soc_i) & is.na(pt_i)
  pt_missing_label <- .ard_missing_context(pt_levels)
  if (any(missing_pt)) {
    pt_levels <- c(pt_levels, NA_character_)
    pt_i[missing_pt] <- length(pt_levels)
  }
  n_pt <- length(pt_levels)
  path <- (soc_i - 1L) * n_pt + pt_i
  paths <- sort(unique(path[!is.na(path)]))
  n_path <- length(paths)
  path_soc <- (paths - 1L) %/% n_pt + 1L
  path_pt <- (paths - 1L) %% n_pt + 1L
  n_groups <- length(safety$group$group_level)
  rank <- integer(nrow(data))
  grades <- character()
  if (!is.null(grade)) {
    grade_x <- .ard_column(data, grade, "grade")
    grades <- .ard_levels(grade_x)
    rank <- match(as.character(grade_x), grades, nomatch = 0L)
    grades <- c(grades, if (any(rank == 0L)) NA_character_)
  }
  n_rank <- length(grades)
  # Counts subjects once per term, or once per term and maximum grade.
  count <- function(index, n, graded = FALSE) {
    o <- if (graded) order(-rank) else seq_along(index)
    o <- o[!is.na(index[o])]
    first <- o[!duplicated(cbind(safety$id_index, index)[o, , drop = FALSE])]
    x <- index[first]
    if (graded) {
      x <- (x - 1L) * n_rank + replace(rank, rank == 0L, n_rank)[first]
    }
    .ard_crosstab(
      safety$group$index[safety$id_index[first]], n_groups, x,
      n * if (graded) n_rank else 1L
    )
  }
  soc_counts <- count(soc_i, n_soc)
  pt_counts <- count(match(path, paths), n_path)
  weight <- function(counts) {
    if (sort == "frequency") -colSums(counts) else numeric(ncol(counts))
  }
  soc_rank <- order(order(weight(soc_counts), seq_len(n_soc)))
  ord <- order(
    c(soc_rank, soc_rank[path_soc]), rep(0:1, c(n_soc, n_path)),
    c(logical(n_soc), is.na(pt_levels[path_pt])),
    c(numeric(n_soc), weight(pt_counts)),
    c(integer(n_soc), path_pt)
  )
  if (!is.null(min_pct)) {
    # Use the same precision and denominators as the stored ARD. Empty arms
    # yield NA and cannot qualify a term, even at a threshold of zero.
    n <- safety$group$n
    pct <- pt_counts
    pct[] <- .ard_pct(pt_counts, rep.int(n, n_path))
    keep_pt <- .ard_ae_qualifies(pct, min_pct)
    keep <- c(seq_len(n_soc) %in% path_soc[keep_pt], keep_pt)
    ord <- ord[keep[ord]]
  }
  soc_context <- sprintf("ae:soc:%s", .ard_key_part(soc_levels))
  is_pt <- rep(c(FALSE, TRUE), c(n_soc, n_path))
  none <- rep(NA_character_, n_soc)
  terms <- .ard_rows(
    ifelse(is_pt, pt, soc),
    c(soc_context, sprintf(
      "ae:pt:%s%s", .ard_key_part(soc_levels[path_soc]),
      .ard_key_part(pt_levels[path_pt])
    )),
    c(soc_levels, replace(pt_levels[path_pt], is.na(pt_levels[path_pt]),
      pt_missing_label)), ifelse(is_pt, "pt", "soc"),
    soc = c(soc_levels, soc_levels[path_soc]),
    pt = c(none, pt_levels[path_pt]),
    parent_context = c(none, soc_context[path_soc])
  )[ord, , drop = FALSE]
  any_label <- "Any adverse event"
  any_i <- rep.int(1L, nrow(data))
  rows <- rbind(.ard_rows(subject, "ae:any", any_label, "any"), terms)
  labels <- c(
    any_label,
    ifelse(is_pt, "Preferred Term", "System Organ Class")[ord]
  )
  counts <- cbind(
    count(any_i, 1L),
    cbind(soc_counts, pt_counts)[, ord, drop = FALSE]
  )
  if (!is.null(grade)) {
    by_grade <- cbind(
      count(any_i, 1L, TRUE), count(soc_i, n_soc, TRUE),
      count(match(path, paths), n_path, TRUE)
    )
    term <- rep(c(1L, 1L + ord), each = n_rank)
    by_grade <- by_grade[, (term - 1L) * n_rank + seq_len(n_rank),
      drop = FALSE
    ]
    each <- function(x) rep(x, each = n_rank)
    shown <- replace(
      grades, is.na(grades),
      .ard_missing_context(grades[!is.na(grades)])
    )
    rows <- rbind(rows, .ard_rows(
      grade, sprintf(
        "%s:grade:%s", each(rows$context),
        .ard_key_part(grades)
      ),
      shown, "grade",
      soc = each(rows$soc), pt = each(rows$pt),
      parent_context = each(rows$context), grade = grades
    ))
    o <- order(c(seq_along(labels), each(seq_along(labels))))
    rows <- rows[o, , drop = FALSE]
    labels <- c(labels, rep("Maximum grade", ncol(by_grade)))[o]
    counts <- cbind(counts, by_grade)[, o, drop = FALSE]
  }
  .ard_incidence(rows, labels, counts, safety)
}

#' Compute adverse event and laboratory shift results
#'
#' Create flat analysis results data for subject-level adverse event
#' incidence and laboratory category shifts, with safety population
#' denominators.
#'
#' @param data A data frame of adverse event or laboratory records.
#' @inheritParams ard_continuous
#' @param subject Name of the subject identifier column.
#' @param soc,pt Names of the system organ class and preferred term columns.
#' @param population A safety population data frame containing the subject
#'   identifier and, when \code{by} is supplied, every grouping column.
#'   All record subjects must be in \code{population}. Subject IDs and
#'   population grouping assignments cannot be missing, and each subject
#'   must have an unambiguous assignment. If grouping columns are also in
#'   \code{data}, all must be present, non-missing and agree with
#'   \code{population}.
#' @param parameter Name of the laboratory parameter column.
#' @param baseline,post_baseline Names of the baseline and post-baseline
#'   columns: numeric results when \code{breaks} is supplied, otherwise
#'   categories such as ADaM \code{BNRIND} and \code{ANRIND}.
#' @param breaks Strictly increasing numeric endpoints defining right-closed
#'   laboratory intervals. The lowest endpoint is included. All observed
#'   values must be finite and within the endpoints. With the default
#'   \code{NULL}, the columns already hold \code{categories}; blank
#'   strings are missing.
#' @param categories Ordered character labels, one for each interval defined
#'   by \code{breaks} (required with \code{breaks}), or the categories in
#'   order when \code{breaks} is \code{NULL}. Without \code{breaks} it
#'   defaults to the factor levels of \code{baseline} then
#'   \code{post_baseline} (their union, in level order, including unused
#'   levels), followed by any other observed non-blank values sorted in the
#'   C locale; for character columns this is simply the sorted observed
#'   values. Supply it explicitly to fix the clinical order, such as
#'   \code{c("LOW", "NORMAL", "HIGH")}. \code{"min"} and \code{"max"} rules
#'   pick the first and last category in this order.
#' @param sort Order of adverse event rows. \code{"levels"} uses factor
#'   level order, otherwise sorted values in the C locale.
#'   \code{"frequency"} orders system organ classes, and preferred terms
#'   within each, by descending subject count summed over groups; ties keep
#'   the \code{"levels"} order. Sorting never changes a result or its key.
#' @param min_pct For \code{ard_ae()}, the minimum unrounded incidence
#'   percentage (one number from 0 to 100, inclusive) in at least one
#'   treatment group with a positive population denominator. The default
#'   \code{NULL} does not filter; a numeric threshold requires \code{by}
#'   and is applied separately within each stratum. For an empty population,
#'   declare the treatment groups as factor levels. Combine with
#'   \code{sort = "frequency"} for frequency ordering.
#' @param grade Optional name of an adverse event grade or severity column.
#'   Its levels are ordered by factor level order, otherwise ascending
#'   (numbers numerically). See Details.
#' @param post_rule Rule for selecting among distinct observed post-baseline
#'   results for the same subject and parameter: \code{"first"} or
#'   \code{"last"} in input order, \code{"min"}, \code{"max"}, or a function
#'   that takes the non-missing values in input order and returns one of those
#'   values. The default \code{NULL} rejects distinct observed results.
#' @param difference For \code{ard_ae()}, whether to add treatment
#'   differences in subject incidence for every row, comparing each group
#'   with \code{reference}. Requires \code{by} with at least two groups.
#'   With several \code{by} columns, \code{reference} must be supplied as
#'   one level per \code{by} column, in that order.
#' @param reference For \code{ard_ae()} with \code{difference = TRUE}, the
#'   reference treatment group; defaults to the first group when \code{by}
#'   has one column. For several \code{by} columns, supply a character
#'   vector such as \code{c("Placebo", "F")}; if named, names must match
#'   \code{by} in order.
#' @param method For \code{ard_ae()} with \code{difference = TRUE}, the
#'   interval method: \code{"newcombe"} (the default; Newcombe hybrid-score
#'   interval from two Wilson score intervals) or \code{"wald"} (unpooled
#'   Wald interval). The Wald interval has zero width when both arms have
#'   0\% (or both 100\%) incidence, which is common for sparse adverse
#'   event rows; request it explicitly only when a plan specifies it.
#' @details Supply adverse event records already restricted to treatment-emergent
#' events. The first row counts subjects with any record. Each system organ
#' class then counts subjects at most once, followed by its preferred terms,
#' each counted at most once within that class. Every level of a factor
#' system organ class gives a row; a preferred term row exists only for an
#' observed class and term pair, and is retained across groups. A record
#' with a missing class counts only toward the any-event row. A record with
#' a class but a missing term counts toward its class and toward a
#' missing-term row, placed last within that class (also with
#' \code{sort = "frequency"}). That row counts subjects with any record in
#' the class whose term is missing, whether or not they also have named
#' terms there, so a subject counted in a class row is counted in at least
#' one of its term rows. It is labelled \code{"(Missing)"}, suffixed with
#' \code{" [NA]"} if that is a term, and its context encodes the missing
#' term as \code{-} (for example \code{"ae:pt:4:Skin-"}). Its \code{pt}
#' value is missing; no literal term is merged with it.
#'
#' With \code{grade}, every any-event, class, and term row is followed by one
#' row per grade level, plus a missing-grade row (labelled
#' \code{"(Missing)"}, suffixed with \code{" [NA]"} if that is a grade
#' level) if any grade is missing. Each subject counted in a
#' term row is counted in exactly one of its grade rows: the highest grade
#' among the subject's records for that term, where a missing grade ranks
#' below every observed grade. Grade rows have \code{variable} equal to
#' \code{grade}, \code{variable_label} \code{"Maximum grade"}, and the same
#' population \code{N}, so they sum to their term row. Term results are the
#' same with or without \code{grade}.
#'
#' Laboratory shift analyses count subjects by baseline-to-post-baseline
#' category transition within a parameter and group. Conflicting observed
#' baseline values for the same subject and parameter are rejected. Missing
#' baseline and post-baseline results are classified separately; a subject
#' without records for a represented parameter contributes to the transition
#' from missing to missing.
#'
#' For adverse event and laboratory shift analyses, \code{N} counts unique
#' subjects in the safety population for the group (\code{stat_label}
#' \code{"Population N"}), not just subjects with records. The population
#' defines the groups, so a group with population subjects but no event
#' records has zero incidence, not a missing percentage.
#' Stratified adverse-event results retain every group defined by the full
#' population in each stratum. A group absent from a stratum has zero
#' subjects and a non-estimable incidence percentage there.
#'
#' With \code{min_pct} set, the any-event row and its grade rows always
#' remain. Only qualifying preferred terms (including the missing-term
#' category) and their system organ classes remain, with their grade rows.
#' Retained counts, percentages and differences are unchanged; for example,
#' class incidence still includes subjects whose terms were excluded.
#' Excluded result and display-order rows are absent from the returned ARD.
#' Use \code{tbl_ae(ard, min_pct = )} instead to filter only the display
#' without discarding rows from the input ARD.
#'
#' With \code{difference = TRUE}, \code{ard_ae()} adds the risk difference
#' \eqn{100(p_1 - p_0)} in percentage points for every row, from the same
#' counts and population denominators. The group levels identify the
#' comparison group (not the reference). These rows have \code{context}
#' \code{"difference:<row context>"}, and \code{stat_name}
#' \code{estimate}, \code{conf.low}, \code{conf.high}, and
#' \code{conf.level}; the \code{stat_label} of \code{estimate} names the
#' method. A comparison with an empty group is not estimable (\code{NA}).
#'
#' \code{ard_ae()} and \code{ard_lab_shift()} also return design rows that
#' let \code{\link{tbl_ae}()} and \code{\link{tbl_lab_shift}()} rebuild the
#' table from the ARD alone. Group rows have \code{variable}
#' \code{"design"} and \code{context} \code{"design:group"}, with the
#' display \code{order}, safety population \code{N} and, with
#' differences, a \code{reference} flag for each group. Display-order rows
#' have \code{stat_name} \code{"order"}, missing group selectors, the
#' \code{variable} and \code{context} of each table
#' row, and the row label in \code{stat_label}. A laboratory shift with no
#' parameters keeps one order row for the parameter column with
#' \code{context} \code{"lab:empty"}. For results-only QC, drop layout rows:
#' those with \code{variable} \code{"design"} or \code{stat_name}
#' \code{"order"}.
#'
#' Levels of factors keep their order. Other grouping, category, system
#' organ class, preferred term, and parameter values are sorted (numbers
#' numerically, text in the C locale), so results do not depend on record
#' order or on the session locale.
#'
#' For the result key, row order, and column types, see
#' \code{\link{ard_continuous}()}.
#' @section Safety result contexts:
#' Safety contexts are deterministic and independent of record order. Each
#' component is written as its UTF-8 byte length, a colon, and its text; a
#' missing component is written as \code{-}. Components are concatenated
#' after a prefix:
#' \tabular{ll}{
#'   \code{ae:any} \tab any adverse event \cr
#'   \code{ae:soc:}\emph{soc} \tab system organ class \cr
#'   \code{ae:pt:}\emph{soc pt} \tab preferred term within its class \cr
#'   \emph{term}\code{:grade:}\emph{grade} \tab maximum grade within a
#'     term context \cr
#'   \code{shift:}\emph{parameter baseline post} \tab lab transition
#' }
#' For example, \code{"ae:pt:4:Skin4:Rash"} is Rash within Skin,
#' \code{"ae:pt:4:Skin4:Rash:grade:1:3"} is maximum grade 3 for that term,
#' and
#' \code{"shift:3:ALT6:Normal-"} is ALT from Normal to missing. The encoding
#' is unambiguous, so a context can be decoded without the display table,
#' and a missing category is distinct from any literal label.
#' @returns A data frame with zero or more \code{group1}/\code{group1_level},
#' \code{group2}/\code{group2_level}, etc. pairs, then zero or more
#' \code{strata1}/\code{strata1_level}, etc. pairs, followed by \code{variable},
#' \code{variable_label}, \code{context}, \code{stat_name},
#' \code{stat_label}, \code{stat_value}, and \code{fmt_fn}.
#' \code{stat_value} is numeric; every other column is character.
#' Percentages are on a 0 to 100 scale and undefined percentages with zero
#' denominators are \code{NA}. An analysis with no results has zero rows and
#' the same columns.
#' @seealso \code{\link{tbl_ae}}, \code{\link{tbl_lab_shift}},
#'   \code{\link{ard_continuous}}
#' @examples
#' saf <- subset(adsl, SAFFL == "Y") # ADSL safety population
#' key <- c("group1_level", "context", "stat_name", "stat_value")
#'
#' # Safety N counts ADSL subjects, including those without ADAE records
#' ae <- ard_ae(adae, saf,
#'   by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
#'   pt = "AEDECOD"
#' )
#' any_ae <- subset(ae, context == "ae:any" & !is.na(group1_level))
#' any_ae[key]
#' # QC: any-event n against independently deduplicated subjects
#' ids <- unique(adae$USUBJID)
#' stopifnot(any_ae$stat_value[any_ae$stat_name == "n"] ==
#'   table(saf$TRT01A[saf$USUBJID %in% ids]))
#' tbl_ae(ae)
#'
#' # Lab shift from ADaM reference range indicators (BNRIND -> ANRIND)
#' lb <- subset(adlb, AVISITN > 0)
#' shift <- ard_lab_shift(lb, saf,
#'   by = "TRT01A", subject = "USUBJID",
#'   parameter = "PARAMCD", baseline = "BNRIND",
#'   post_baseline = "ANRIND",
#'   categories = c("LOW", "NORMAL", "HIGH"),
#'   post_rule = "max"
#' )
#' subset(shift, context == "shift:3:ALT6:NORMAL4:HIGH" &
#'   stat_name != "order")[key]
#' tbl_lab_shift(shift)
#'
#' # Numeric mode: categorize BASE and AVAL with right-closed breaks
#' uln <- ard_lab_shift(subset(lb, PARAMCD == "ALT"), saf,
#'   by = "TRT01A",
#'   subject = "USUBJID", parameter = "PARAMCD",
#'   baseline = "BASE", post_baseline = "AVAL",
#'   breaks = c(-Inf, 34, Inf),
#'   categories = c("<= ULN", "> ULN"), post_rule = "max"
#' )
#' unique(uln$context[uln$stat_name == "n"])
#' @name ard_safety
NULL

#' @rdname ard_safety
#' @export
ard_ae <- function(data, population, by = NULL, strata = NULL,
                   subject, soc, pt,
                   sort = c("levels", "frequency"), grade = NULL,
                   difference = FALSE, reference = NULL, conf.level = 0.95,
                   method = c("newcombe", "wald"), min_pct = NULL) {
  .ard_ae_check_min_pct(min_pct)
  if (!is.null(min_pct) && is.null(by)) {
    .ard_stop("`min_pct` requires `by` to define treatment groups.")
  }
  .tlg_flag(difference, "difference")
  if (!difference && (!is.null(reference) || !missing(conf.level) ||
    !missing(method))) {
    .ard_stop(paste(
      "`reference`, `conf.level` and `method` require",
      "`difference = TRUE` in `ard_ae()`."
    ))
  }
  sort <- match.arg(sort)
  method <- match.arg(method)
  if (difference && length(by) > 1L && is.null(reference)) {
    .ard_stop("With several `by` columns, `difference = TRUE` needs an explicit `reference` vector in `by` order.")
  }
  if (!is.null(strata)) {
    .ard_check_data(data)
    .ard_check_data(population, "population")
    joint <- .ard_joint_by(list(population = population), by)
    levels <- if (length(by) == 1L) {
      .ard_levels(.ard_column(population, by, "by"))
    }
    return(.ard_safety_stratified(
      data, population, by, by, strata, subject, "ard_ae",
      function(d, p) {
        if (length(by) == 1L) {
          p[[by]] <- factor(p[[by]], levels = levels)
        }
        .ard_ae_build(d, p, by, subject, soc, pt, sort, grade, difference,
          reference, conf.level, method, min_pct, joint$components)
      }
    ))
  }
  .ard_ae_build(data, population, by, subject, soc, pt, sort, grade,
    difference, reference, conf.level, method, min_pct)
}

#' Build an unstratified AE result using an optional shared group design.
#' @noRd
.ard_ae_build <- function(data, population, by, subject, soc, pt, sort,
                          grade, difference, reference, conf.level, method,
                          min_pct, shared = NULL) {
  joint <- .ard_joint_by(list(population = population, data = data), by, shared)
  if (difference) reference <- .ard_joint_reference(reference, joint)
  population <- joint$frames$population
  data <- joint$frames$data
  by <- joint$by
  built <- .ard_ae(data, by, subject, soc, pt, population, sort, grade,
    min_pct)
  rows <- built$rows
  groups <- built$groups
  if (!is.null(min_pct) && !length(groups$levels)) {
    .ard_stop("`min_pct` requires treatment groups; declare factor levels in an empty population.")
  }
  labels <- built$ard$variable_label[match(rows$context, built$ard$context)]
  contrasts <- NULL
  if (difference) {
    if (is.null(by) || length(groups$levels) < 2L) {
      .ard_stop(
        "`difference = TRUE` requires `by` with at least two treatment groups."
      )
    }
    if (is.null(reference)) {
      reference <- groups$levels[[1L]]
    }
    targets <- data.frame(
      row = seq_len(nrow(rows)), variable = rows$variable,
      variable_label = labels, context = rows$context, continuous = FALSE,
      stringsAsFactors = FALSE
    )
    contrasts <- .tlg_difference_ard(built$ard, targets,
      if (is.null(by)) NA_character_ else by, groups, NULL, reference,
      conf.level, method)$ard
  }
  .ard_to_wire(rbind(
    built$ard, contrasts,
    .ard_design_groups(by, groups$levels, groups$n,
      reference = if (difference) reference),
    .ard_design_order(rows$variable, labels, rows$context, rows$label)
  ), joint)
}

#' Resolve a named or custom post-baseline selection rule.
#' @noRd
.ard_lab_rule <- function(post_rule) {
  if (is.null(post_rule) || is.function(post_rule)) {
    return(post_rule)
  }
  if (is.character(post_rule) && length(post_rule) == 1L &&
    post_rule %in% c("first", "last", "min", "max")) {
    return(switch(post_rule,
      first = function(x) x[[1L]],
      last = function(x) x[[length(x)]],
      min = min,
      max = max
    ))
  }
  .ard_stop(
    "`post_rule` must be NULL, a function, or one of %s.",
    "first, last, min, max"
  )
}

#' Validate lab interval endpoints and their category labels.
#' @noRd
.ard_lab_check <- function(breaks, categories) {
  if (!is.null(breaks) && (!is.numeric(breaks) || !is.null(dim(breaks)) ||
    length(breaks) < 2L || anyNA(breaks) ||
    is.unsorted(breaks, strictly = TRUE))) {
    .ard_stop("`breaks` must be NULL or a strictly increasing numeric vector.")
  }
  n <- if (is.null(breaks)) {
    max(length(categories), 1L)
  } else {
    length(breaks) - 1L
  }
  if (!is.character(categories) || !is.null(dim(categories)) ||
    length(categories) != n || anyNA(categories) ||
    !all(nzchar(categories)) || anyDuplicated(categories)) {
    .ard_stop(
      "`categories` must supply distinct non-empty labels, %s.",
      "one per `breaks` interval"
    )
  }
}

#' Default lab categories: factor levels (baseline then post-baseline),
#' then other observed non-blank values in C-locale order.
#' @noRd
.ard_lab_categories <- function(data, baseline, post_baseline) {
  .ard_check_data(data)
  cols <- list(.ard_column(data, baseline, "baseline"),
    .ard_column(data, post_baseline, "post_baseline"))
  lv <- unique(unlist(lapply(cols, function(x) {
    if (is.factor(x)) levels(x) else character()
  }), use.names = FALSE))
  seen <- unlist(lapply(cols, as.character), use.names = FALSE)
  seen <- seen[!is.na(seen) & nzchar(trimws(seen))]
  out <- c(lv, sort(unique(setdiff(seen, lv)), method = "radix"))
  out <- out[!is.na(out) & nzchar(trimws(out))]
  if (!length(out)) {
    .ard_stop("Supply `categories`: `baseline` and `post_baseline` have no observed categories.")
  }
  out
}

# Without `breaks`, the column already holds categories (as ADaM BNRIND and
# ANRIND do); blank character values are missing. Categories become their
# position, so rules such as "max" pick the last category.
#' Read lab values or encode preclassified categories by position.
#' @noRd
.ard_lab_column <- function(data, name, arg, breaks, categories) {
  x <- .ard_column(data, name, arg)
  if (is.null(breaks)) {
    x <- as.character(x)
    x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
    unknown <- setdiff(x, c(categories, NA))
    if (length(unknown)) {
      .ard_stop(
        "`%s` has values outside `categories`: %s.", arg,
        paste(unknown, collapse = ", ")
      )
    }
    return(as.numeric(match(x, categories)))
  }
  if (!is.numeric(x) && !(is.logical(x) && all(is.na(x)))) {
    .ard_stop("`%s` must identify a numeric lab column.", arg)
  }
  if (any(!is.finite(x[!is.na(x)])) ||
    any(x < breaks[[1L]] | x > breaks[[length(breaks)]], na.rm = TRUE)) {
    .ard_stop("Observed `%s` values must be finite and within `breaks`.", arg)
  }
  as.numeric(x)
}

#' Return the unique observed baseline, rejecting conflicts.
#' @noRd
.ard_lab_baseline <- function(x) {
  x <- unique(x[!is.na(x)])
  if (length(x) > 1L) {
    .ard_stop("Conflicting observed baseline values for a subject/parameter.")
  }
  if (length(x)) x else NA_real_
}

#' Select one observed post-baseline value using the requested rule.
#' @noRd
.ard_lab_post <- function(x, rule) {
  x <- x[!is.na(x)]
  if (length(unique(x)) < 2L) {
    return(if (length(x)) x[[1L]] else NA_real_)
  }
  if (is.null(rule)) {
    .ard_stop("Supply `post_rule` for multiple observed post-baseline values.")
  }
  out <- rule(x)
  if (!is.numeric(out) || length(out) != 1L || !is.null(dim(out)) ||
    is.na(out) || !out %in% x) {
    .ard_stop("`post_rule` must select one observed post-baseline value.")
  }
  as.numeric(out)
}

# One baseline and one post-baseline value per subject/parameter slot; slots
# without observed values stay missing.
#' Resolve baseline and post-baseline values for each subject slot.
#' @noRd
.ard_lab_values <- function(base, post, slot, n_slots, rule) {
  out <- list(base = rep(NA_real_, n_slots), post = rep(NA_real_, n_slots))
  for (r in split(seq_along(slot), slot)) {
    s <- slot[[r[[1L]]]]
    out$base[[s]] <- .ard_lab_baseline(base[r])
    out$post[[s]] <- .ard_lab_post(post[r], rule)
  }
  out
}

# Intervals are right-closed and include the lowest endpoint. Every safety
# subject has one transition per parameter level.
#' Count baseline-to-post-baseline transitions by parameter and arm.
#' @noRd
.ard_lab_shift <- function(data, population, by, subject, parameter,
                           baseline, post_baseline, breaks, categories,
                           post_rule) {
  safety <- .ard_safety(data, population, by, subject)
  params <- .ard_column(data, parameter, "parameter")
  if (anyNA(params)) .ard_stop("Lab parameter identifiers cannot be missing.")
  .ard_lab_check(breaks, categories)
  base <- .ard_lab_column(data, baseline, "baseline", breaks, categories)
  post <- .ard_lab_column(
    data, post_baseline, "post_baseline", breaks,
    categories
  )
  if (is.null(breaks)) breaks <- seq_len(length(categories) + 1L) - 0.5
  rule <- .ard_lab_rule(post_rule)
  levels <- .ard_levels(params)
  n_params <- length(levels)
  n_subjects <- length(safety$group$index)
  slot <- (match(as.character(params), levels) - 1L) * n_subjects +
    safety$id_index
  values <- .ard_lab_values(base, post, slot, n_params * n_subjects, rule)
  n_cat <- length(categories) + 1L
  grade <- function(x) {
    i <- cut(x, breaks, labels = FALSE, include.lowest = TRUE)
    replace(i, is.na(i), n_cat)
  }
  n_shift <- n_cat * n_cat
  row <- (rep(seq_len(n_params), each = n_subjects) - 1L) * n_shift +
    (grade(values$base) - 1L) * n_cat + grade(values$post)
  counts <- .ard_crosstab(
    rep.int(safety$group$index, n_params),
    length(safety$group$group_level), row,
    n_params * n_shift
  )
  category <- c(categories, NA_character_)
  shown <- c(categories, .ard_missing_context(categories))
  keys <- .ard_key_part(category)
  from <- rep(seq_len(n_cat), each = n_cat)
  to <- rep(seq_len(n_cat), n_cat)
  variable <- rep(levels, each = n_shift)
  tile <- function(x) rep_len(x, length(variable))
  rows <- .ard_rows(
    variable,
    sprintf(
      "shift:%s%s%s", .ard_key_part(variable), tile(keys[from]),
      tile(keys[to])
    ),
    tile(paste(shown[from], shown[to], sep = " -> ")), "shift",
    baseline = tile(category[from]), post_baseline = tile(category[to])
  )
  .ard_incidence(rows, variable, counts, safety)
}

#' @rdname ard_safety
#' @export
ard_lab_shift <- function(data, population, by = NULL, strata = NULL,
                          subject, parameter,
                          baseline, post_baseline, breaks = NULL,
                          categories = NULL, post_rule = NULL) {
  if (is.null(categories) && is.null(breaks)) {
    categories <- .ard_lab_categories(data, baseline, post_baseline)
  }
  if (!is.null(strata)) {
    .ard_check_data(data)
    .ard_check_data(population, "population")
    return(.ard_safety_stratified(
      data, population, by, by, strata, subject, "ard_lab_shift",
      function(d, p) ard_lab_shift(d, p, by = by, subject = subject,
        parameter = parameter, baseline = baseline,
        post_baseline = post_baseline, breaks = breaks,
        categories = categories, post_rule = post_rule)
    ))
  }
  joint <- .ard_joint_by(list(population = population, data = data), by)
  population <- joint$frames$population
  data <- joint$frames$data
  by <- joint$by
  built <- .ard_lab_shift(
    data, population, by, subject, parameter, baseline,
    post_baseline, breaks, categories, post_rule
  )
  rows <- built$rows
  # Parameter headings follow from each row's variable. Without parameters,
  # one heading row keeps the parameter column name for the empty table.
  order <- if (nrow(rows)) {
    .ard_design_order(rows$variable, rows$variable, rows$context, rows$label)
  } else {
    .ard_design_order(parameter, parameter, .ard_lab_empty_context,
      "No parameters to summarize")
  }
  .ard_to_wire(rbind(
    built$ard,
    .ard_design_groups(by, built$groups$levels, built$groups$n),
    order
  ), joint)
}

.ard_lab_empty_context <- "lab:empty"
