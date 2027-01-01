#' Combine a list of analysis results
#'
#' @param ards A list of one or more compatible ARD data frames.
#' @details Uses the same key and schema rules as [bind_ard()], which takes
#'   individual ARDs as separate arguments. List names do not affect the
#'   result. Identical rows are kept once; conflicting rows for the same key
#'   are an error. Stacking does not recalculate statistics or pool records.
#' @returns A flat ARD data frame with unique result keys.
#' @examples
#' d <- data.frame(arm = c("A", "A", "B"), age = c(45, NA, 58),
#'   sex = c("F", "M", "F"))
#' ard_stack(list(
#'   ard_continuous(d, by = "arm", variables = "age"),
#'   ard_categorical(d, by = "arm", variables = "sex"),
#'   ard_total_n(d, by = "arm")
#' ))
#' @seealso [bind_ard()], [ard_strata()]
#' @md
#' @export
ard_stack <- function(ards) {
  if (!is.list(ards) || is.data.frame(ards) || !length(ards)) {
    .ard_stop("`ards` must be a list of one or more ARD data frames.")
  }
  do.call(bind_ard, unname(ards), quote = TRUE)
}

#' Run a reusable ARD analysis within observed strata
#'
#' @param data Data frame containing the records to analyse. Select the
#'   analysis population before calling this function.
#' @param by `NULL` or a character vector of distinct grouping columns in
#'   `data`, separate from `strata`. Records missing any `by` value are
#'   excluded from both grouped and pooled analyses.
#' @param strata `NULL` for a single analysis, or a character vector of
#'   distinct columns defining independent subsets.
#' @param analysis A function called as `analysis(subset, by = by, ...)`.
#'   It must return a valid ARD without stratum columns. It may be a
#'   single-data-frame ARD producer or a wrapper that fixes analysis choices.
#'   Group selectors, when present, must use the supplied `by` columns in
#'   order and identify groups available to the analysis subset. Ungrouped
#'   result and design rows, including those with empty group pairs, are allowed.
#' @param ... Additional arguments forwarded to `analysis`.
#' @param overall If `TRUE`, requires `by` and reruns `analysis` with
#'   `by = NULL` on the same eligible records, after the grouped call in
#'   each subset. Those pooled rows have missing group selectors, distinct
#'   from a literal treatment level named `"Overall"`.
#' @details Only observed eligible stratum tuples are analysed. They are
#'   ordered by factor levels or ascending values within each component,
#'   with missing levels last. Input row order and column types (including
#'   factor levels) are preserved within each subset. The callback decides
#'   which groups and categories to report and how to compute each statistic
#'   and denominator. Declare levels as factors if a callback needs common
#'   levels across subsets and supports retaining unused levels.
#'
#'   Generic `overall = TRUE` is for callbacks that support an ungrouped
#'   run and produce compatible result and design keys in both runs. It
#'   does not add arm counts or average arm statistics. Group-dependent
#'   arguments (such as a reference arm or external denominators) are not
#'   rewritten for the pooled call. To use a producer's native pooling and
#'   layout (for example [ard_summary()] for [tbl_summary()]), prefer that
#'   producer's own `strata` and `overall` arguments. For analyses requiring
#'   a separate subject population (such as [ard_ae()] or [ard_lab_shift()]),
#'   use the producer's native `strata` argument to partition records and
#'   population together. This helper splits only `data` and rejects
#'   callbacks with a `population` parameter when stratifying.
#'
#'   Use [tbl_from_ard()] with `cells` to display pooled and treatment
#'   results together; use missing group selectors for the pooled cells.
#' @returns A flat numeric ARD with unique result keys. Rows follow subset
#'   order and then callback order, followed by stratum display order rows
#'   for strata with results. When no eligible stratum tuples are observed,
#'   returns a typed zero-row ARD without calling `analysis`. With
#'   `strata = NULL`, `analysis` is called even on an empty eligible subset.
#' @examples
#' d <- data.frame(arm = c("A", "A", "B", "B"),
#'   site = c("East", "West", "East", "West"), change = c(1, 2, 9, 12))
#' results <- ard_strata(data = d, by = "arm", strata = "site",
#'   analysis = ard_continuous, variables = "change", overall = TRUE)
#' subset(results, stat_name == "mean")
#' @seealso [ard_stack()]
#' @md
#' @export
ard_strata <- function(data, by = NULL, strata = NULL, analysis, ...,
                       overall = FALSE) {
  .ard_check_data(data)
  if (!is.function(analysis)) .ard_stop("`analysis` must be a function.")
  if (!is.null(strata) && "population" %in% names(formals(analysis))) {
    .ard_stop(paste(
      "`analysis` takes a separate `population`; use the producer's",
      "native `strata` argument to partition records and population together."
    ))
  }
  .tlg_flag(overall, "overall")
  if (overall && is.null(by)) .ard_stop("`overall` requires `by`.")
  if (!is.null(by) && (!.tlg_text_vector(by) || !length(by) ||
    any(!nzchar(by)) || anyDuplicated(by) || !all(by %in% names(data)))) {
    .ard_stop("`by` must name distinct columns in `data`.")
  }
  joint <- .ard_joint_by(list(data = data), by)
  groups <- .ard_group_info(joint$frames$data, joint$by)
  info <- .ard_strata_tuples(data, strata, by, groups)
  k <- length(by)
  m <- length(strata)

  run <- function(part, grouping, arg) {
    out <- .ard_validated(analysis(part, by = grouping, ...), arg)
    g <- .ard_wire_pairs(names(out), "group")
    if (length(.ard_wire_pairs(names(out), "strata")) ||
      any(out$variable == "design" & out$context == .ard_design_strata_context &
        out$stat_name == "strata_order")) {
      .ard_stop("%s must not return stratum selectors or stratum order rows.", arg)
    }
    within <- seq_along(g) <= 2L * length(grouping)
    extra <- g[!within]
    if (length(extra) && !all(vapply(out[extra], function(x) all(is.na(x)),
      logical(1)))) {
      .ard_stop("%s returned more group selectors than supplied in `by`.", arg)
    }
    out <- out[setdiff(names(out), extra)]
    g <- g[within]
    for (j in seq_len(length(g) %/% 2L)) {
      name <- out[[g[[2L * j - 1L]]]]
      if (any(!is.na(name) & name != grouping[[j]])) {
        .ard_stop("%s must use the supplied `by` columns in order.", arg)
      }
    }
    if (length(g) && any(!is.na(out$group1))) {
      groups <- .ard_joint_by(list(data = part), grouping)
      if (is.null(groups$components)) {
        levels <- .ard_levels(.ard_column(part, grouping, "by"))
        if (any(!is.na(out$group1) & !out$group1_level %in% levels)) {
          .ard_stop("%s returned a group level not available in the subset.", arg)
        }
      } else {
        allowed <- as.data.frame(groups$components$values, stringsAsFactors = FALSE)
        for (j in seq_len(length(g) %/% 2L)) {
          columns <- g[seq.int(2L, 2L * j, by = 2L)]
          present <- !is.na(out[[g[[2L * j - 1L]]]])
          observed <- out[present, columns, drop = FALSE]
          choices <- allowed[seq_len(j)]
          if (any(!.ard_wire_keys(observed, columns) %in%
            .ard_wire_keys(choices, names(choices)))) {
            .ard_stop("%s returned a group tuple not available in the subset.", arg)
          }
        }
      }
    }
    out
  }

  build <- function(i) {
    part <- data[!is.na(groups$index) & info$index %in% i, , drop = FALSE]
    out <- run(part, by, "`analysis`")
    if (overall) out <- bind_ard(out, run(part, NULL, "Pooled `analysis`"))
    if (m) out <- .ard_wire_attach_strata(out, info$pairs[i, , drop = FALSE])
    out
  }
  parts <- lapply(seq_along(info$levels), function(i) {
    if (!m) return(build(i))
    selector <- info$pairs[i, , drop = FALSE]
    where <- paste0(unlist(selector[c(TRUE, FALSE)], use.names = FALSE),
      " = ", encodeString(unlist(selector[c(FALSE, TRUE)], use.names = FALSE),
        quote = '"', na.encode = TRUE), collapse = ", ")
    tryCatch(build(i), error = function(e) {
      .ard_stop("In stratum %s: %s", where, conditionMessage(e))
    })
  })
  out <- do.call(bind_ard, c(list(.ard_wire_schema(k, m)), parts))
  .ard_wire_strata_order(out, which(vapply(parts, nrow, integer(1)) > 0L))
}
