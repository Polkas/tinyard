#' Build person-time incidence-rate analysis results
#'
#' The subject-level \code{population} defines the analysis population,
#' treatment groups, and person-time denominators. Each row of \code{data}
#' is counted as one event record; repeated rows for a subject count as
#' separate events. A subject with one or more event records contributes once
#' to the subject-incidence count. This function does not select
#' treatment-emergent events or derive follow-up windows.
#'
#' @param data Data frame of events with one row per event record and a
#'   subject identifier. Event subjects must belong to \code{population}. If
#'   \code{by} is supplied, \code{data} may contain none or all of the
#'   grouping columns. If present, they must agree with the population.
#' @param population Subject-level analysis population with exactly one row
#'   per subject, the subject identifier, follow-up time, and (when
#'   \code{by} is supplied) the grouping columns. This population, not
#'   the event records, determines arm sizes and person-time.
#' @param by Optional character vector of grouping column names in
#'   \code{population}. Multiple columns define joint groups. Missing group
#'   values are not allowed.
#' @param strata Optional character vector of subject-level columns in
#'   \code{population}. The rate is calculated separately for each observed
#'   stratum tuple. Event records inherit their subject's stratum; matching
#'   columns in \code{data} are checked when present.
#' @param subject Name of the subject identifier column in both data frames.
#' @param follow_up Name of the numeric follow-up time column in
#'   \code{population}. Every value must be positive and finite: missing,
#'   zero, negative, or infinite follow-up is an error, so subjects without
#'   exposure must be removed from (or given a derived positive exposure in)
#'   \code{population} upstream.
#' @param follow_up_unit Explicit unit label for \code{follow_up}, such as
#'   \code{"years"} or \code{"days"}. The values are assumed already to be in
#'   this unit; no conversion is performed.
#' @param rate_multiplier Positive multiplier applied to events/person-time.
#'   If \code{NULL}, defaults to 100 only when \code{follow_up_unit} is
#'   exactly \code{"years"}, and to 1 otherwise.
#' @param rate_unit Optional display label for the resulting rate. When
#'   \code{NULL}, it is derived from \code{rate_multiplier} and
#'   \code{follow_up_unit}; this label does not perform unit conversion.
#' @param conf.level Confidence level for the two-sided exact Poisson
#'   interval; defaults to 0.95.
#'
#' @returns A flat data frame in the tinyard ARD schema with numeric
#'   \code{stat_value}. For each population group, it reports event-record
#'   count (\code{events}), unique subjects with at least one event
#'   (\code{subjects_with_event}), population size (\code{N}), summed
#'   person-time (\code{person_time}), incidence rate (\code{rate}), and
#'   exact two-sided Poisson rate limits (\code{rate_ci_low},
#'   \code{rate_ci_high}) with their confidence level
#'   (\code{conf.level}). Rates and limits are unrounded. An empty
#'   factor-defined group has zero counts and \code{NA} rate/limits because
#'   its exposure is zero. A group with positive exposure and zero events
#'   has rate and lower limit zero, and a finite exact upper limit.
#'   Layout rows (\code{variable = "design"}, \code{context =
#'   "design:group"}) record each group's display \code{order} and
#'   population \code{N} for \code{\link{tbl_person_time}()}.
#'
#' @details
#' The rate is \code{event records / summed follow-up * rate_multiplier}.
#' The confidence limits are the Garwood exact Poisson limits on the event
#' count, divided by summed person-time and multiplied by
#' \code{rate_multiplier}. For count \eqn{k > 0}, the unscaled limits are
#' \eqn{0.5 \chi^2_{\alpha/2, 2k}} and
#' \eqn{0.5 \chi^2_{1-\alpha/2, 2(k+1)}}; for zero events the lower limit is
#' zero. This interval treats the total event count as Poisson with exposure
#' equal to summed follow-up. It is a descriptive rate interval, not a
#' confirmatory treatment comparison, and does not account for recurrent
#' event dependence within subjects.
#'
#' The input must already reflect the intended analysis population,
#' treatment-emergent event definition, and follow-up window. The function
#' cannot infer these rules, nor can it verify that one event row corresponds
#' to one clinically distinct event. Each input event row is counted once,
#' including duplicate rows.
#'
#' @seealso \code{\link{tbl_person_time}} to display the results;
#'   \code{\link{ard_ae}}, \code{\link{ard_lab_shift}}
#' @examples
#' pop <- data.frame(
#'   id = c("s1", "s2", "s3"), arm = c("A", "A", "B"),
#'   exposure = c(1, 2, 1)
#' )
#' ev <- data.frame(id = c("s1", "s1", "s3"))
#' ard_person_time(ev, pop, by = "arm", subject = "id",
#'   follow_up = "exposure", follow_up_unit = "years")
#'
#' # Treatment-emergent adverse events per 100 person-years of exposure.
#' exposure <- adex[adex$SAFFL == "Y" & adex$PARAMCD == "TRTDUR", ]
#' exposure$YEARS <- exposure$AVAL / 365.25
#' teae <- adae[adae$TRTEMFL == "Y" & adae$SAFFL == "Y", ]
#' ard_person_time(teae, exposure, by = "TRT01A", subject = "USUBJID",
#'   follow_up = "YEARS", follow_up_unit = "years") |>
#'   tbl_person_time()
#' @export
ard_person_time <- function(data, population, by = NULL, strata = NULL, subject,
                            follow_up, follow_up_unit,
                            rate_multiplier = NULL, rate_unit = NULL,
                            conf.level = 0.95) {
  .ard_check_data(data)
  .ard_check_data(population, "population")
  if (!is.null(strata)) {
    return(.ard_safety_stratified(
      data, population, by, by, strata, subject, "ard_person_time",
      function(d, p) ard_person_time(d, p, by = by, subject = subject,
        follow_up = follow_up, follow_up_unit = follow_up_unit,
        rate_multiplier = rate_multiplier, rate_unit = rate_unit,
        conf.level = conf.level)
    ))
  }
  by_components <- by
  joint <- .ard_joint_by(list(population = population, data = data), by)
  population <- joint$frames$population
  data <- joint$frames$data
  by <- joint$by
  ids <- .ard_column(population, subject, "subject")
  event_ids <- .ard_column(data, subject, "subject")
  exposure <- .ard_column(population, follow_up, "follow_up")

  if (is.factor(ids)) ids <- as.character(ids)
  if (is.factor(event_ids)) event_ids <- as.character(event_ids)
  if (anyNA(ids) || anyDuplicated(ids)) {
    .ard_stop("`population` must have one non-missing row per subject.")
  }
  if (anyNA(event_ids)) {
    .ard_stop("Event subject identifiers cannot be missing.")
  }
  if (!is.numeric(exposure) || is.complex(exposure) ||
    !is.null(dim(exposure)) ||
    anyNA(exposure) || any(!is.finite(exposure)) || any(exposure <= 0)) {
    .ard_stop("`follow_up` must contain positive finite numeric times.")
  }
  if (!.tlg_scalar_text(follow_up_unit) || !nzchar(trimws(follow_up_unit))) {
    .ard_stop("`follow_up_unit` must be one non-empty character value.")
  }
  if (!is.null(by) &&
    (!is.character(by) || length(by) != 1L || is.na(by) ||
      !nzchar(by) || !by %in% names(population))) {
    .ard_stop("`by` must be NULL or name a column in `population`.")
  }
  if (!is.numeric(conf.level) || is.complex(conf.level) ||
    length(conf.level) != 1L || is.na(conf.level) ||
    !is.finite(conf.level) || conf.level <= 0 || conf.level >= 1) {
    .ard_stop(
      "`conf.level` must be one finite number strictly between 0 and 1."
    )
  }

  groups <- .ard_group_info(population, by)
  if (anyNA(groups$index)) {
    .ard_stop("Population treatment/grouping values cannot be missing.")
  }
  if (is.null(rate_multiplier)) {
    rate_multiplier <- if (identical(follow_up_unit, "years")) 100 else 1
  }
  if (!is.numeric(rate_multiplier) || is.complex(rate_multiplier) ||
    length(rate_multiplier) != 1L || is.na(rate_multiplier) ||
    !is.finite(rate_multiplier) || rate_multiplier <= 0) {
    .ard_stop("`rate_multiplier` must be one positive finite number.")
  }
  if (is.null(rate_unit)) {
    unit_text <- if (rate_multiplier == 1) {
      sprintf("per person-%s", follow_up_unit)
    } else {
      sprintf("per %s person-%s", format(rate_multiplier), follow_up_unit)
    }
  } else {
    if (!.tlg_scalar_text(rate_unit) || !nzchar(trimws(rate_unit))) {
      .ard_stop("`rate_unit` must be NULL or one non-empty character value.")
    }
    unit_text <- rate_unit
  }

  id_index <- match(event_ids, ids)
  if (anyNA(id_index)) {
    .ard_stop("Every event subject must be present in `population`.")
  }
  check_by <- if (length(by_components) > 1L) by_components else by
  for (component in check_by) {
    if (!component %in% names(data)) next
    event_group <- .ard_column(data, component, "by")
    expected <- as.character(population[[component]][id_index])
    if (anyNA(event_group) ||
      any(as.character(event_group) != expected)) {
      .ard_stop(
        "Event treatment/grouping values must agree with `population`."
      )
    }
  }

  n_groups <- length(groups$group_level)
  if (!n_groups) return(.ard_to_wire(.ard_schema(), joint))
  population_group <- groups$index
  event_group <- population_group[id_index]
  event_count <- tabulate(event_group, n_groups)
  exposure_by_group <- vapply(seq_len(n_groups), function(i) {
    sum(exposure[population_group == i])
  }, numeric(1))
  if (any(!is.finite(exposure_by_group))) {
    .ard_stop("Summed follow-up time must remain finite within each group.")
  }
  # Count distinct subjects rather than distinct event rows.
  has_event <- unique(id_index)
  event_subject_count <- tabulate(population_group[has_event], n_groups)

  rate <- low <- high <- rep(NA_real_, n_groups)
  eligible <- exposure_by_group > 0
  alpha <- 1 - conf.level
  rate[eligible] <- event_count[eligible] / exposure_by_group[eligible] *
    rate_multiplier
  low[eligible] <- ifelse(
    event_count[eligible] == 0, 0,
    0.5 * stats::qchisq(alpha / 2, 2 * event_count[eligible]) /
      exposure_by_group[eligible] * rate_multiplier
  )
  high[eligible] <- 0.5 * stats::qchisq(
    1 - alpha / 2, 2 * (event_count[eligible] + 1)
  ) / exposure_by_group[eligible] * rate_multiplier
  scaled_stats <- rbind(rate = rate, rate_ci_low = low, rate_ci_high = high)
  eligible_stats <- matrix(rep(eligible, each = nrow(scaled_stats)),
    nrow = nrow(scaled_stats)
  )
  nonfinite <- which(!is.finite(scaled_stats) & eligible_stats, arr.ind = TRUE)
  if (nrow(nonfinite)) {
    bad <- nonfinite[1L, ]
    message <- paste0(
      "The `%s` is not finite for group `%s`; adjust follow-up exposure ",
      "or rate multiplier."
    )
    .ard_stop(
      message,
      rownames(scaled_stats)[bad[[1L]]],
      groups$group_level[bad[[2L]]]
    )
  }

  stat_names <- c(
    "events", "subjects_with_event", "N", "person_time", "rate",
    "rate_ci_low", "rate_ci_high", "conf.level"
  )
  stat_labels <- c(
    "Event records", "Subjects with event", "Population N",
    sprintf("Person-time (%s)", follow_up_unit),
    sprintf("Incidence rate (%s)", unit_text),
    sprintf("Exact Poisson %.1f%% CI lower (%s)", 100 * conf.level, unit_text),
    sprintf("Exact Poisson %.1f%% CI upper (%s)", 100 * conf.level, unit_text),
    "Confidence level"
  )
  values <- rbind(
    event_count, event_subject_count, groups$n, exposure_by_group,
    rate, low, high, conf.level
  )
  results <- .ard_row(
    groups$group_var,
    rep(groups$group_level, each = length(stat_names)),
    "event", "Event records", "person_time",
    rep(stat_names, times = n_groups), rep(stat_labels, times = n_groups),
    as.vector(values),
    rep(c("integer", "integer", "integer", "decimal", "decimal",
      "decimal", "decimal", "decimal"), times = n_groups)
  )
  group_var <- groups$group_var
  .ard_to_wire(rbind(results, .ard_design_groups(
    if (is.na(group_var)) NULL else group_var, groups$group_level, groups$n
  )), joint)
}
