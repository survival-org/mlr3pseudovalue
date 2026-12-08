create_grlrn = function(gr, graph_learner = FALSE) {
  if (graph_learner) gr = mlr3::as_learner(gr)
  gr
}

#' @title Influence function of the Kaplan-Meier estimator at a fixed time
#'
#' @description
#' Builds the infinitesimal-jackknife influence function of \eqn{\hat{S}(\tau)}
#' from the summary statistics of a fitted Kaplan-Meier curve. The returned
#' function maps `(time, status)` pairs to pseudo-values, which makes it
#' applicable to observations that were not part of the fit.
#'
#' All quantities of the fit are step functions and are therefore evaluated at
#' the time of the observation, not at the event times of the fit: an unseen
#' event time between two event times of the fit contributes its event term at
#' its own time, where the fit has no hazard increment.
#'
#' Only the vectors the function needs are in its environment, so the closure
#' can be stored in `$state` without keeping the training task alive.
#'
#' @param km (`numeric(1)`)\cr Survival probability of the fit at `tau`.
#' @param tau (`numeric(1)`)\cr Time point of interest.
#' @param event_time (`numeric()`)\cr Event times of the fit up to `tau`.
#' @param d_na (`numeric()`)\cr Nelson-Aalen hazard increments at `event_time`.
#' @param risk_mean (`numeric()`)\cr At-risk proportions at `event_time`.
#' @param all_time (`numeric()`)\cr All observed times of the fit, sorted.
#' @param all_n_risk (`integer()`)\cr Number at risk at `all_time`.
#' @param n (`integer(1)`)\cr Number of observations of the fit.
#'
#' @return A `function(t, s)` returning one pseudo-value per element of `t`.
#' @noRd
pv_influence_km = function(km, tau, event_time, d_na, risk_mean, all_time,
                           all_n_risk, n) {
  force(km); force(tau); force(event_time); force(d_na); force(risk_mean)
  force(all_time); force(all_n_risk); force(n)

  # contribution of the compensator at each event time of the fit
  comp_term = d_na / (risk_mean * (1 - d_na))

  function(t, s) {
    checkmate::assert_numeric(t, any.missing = FALSE)
    checkmate::assert_numeric(s, any.missing = FALSE, len = length(t))

    # observations are only followed up to tau
    t_eff = pmin(t, tau)

    # at-risk proportion of the fit at t_eff: Y(t)/n with Y(t) = #{T_k >= t}.
    # All observed times of the fit are in all_time, so Y is constant between
    # two of them and equals the number at risk of the next one.
    idx = findInterval(t_eff, all_time, left.open = TRUE) + 1L
    y = ifelse(idx <= length(all_n_risk), all_n_risk[pmin(idx, length(all_n_risk))], 0L)
    risk_at_t = y / n

    # hazard increment of the fit at t_eff: zero unless t_eff is an event time
    pos = match(t_eff, event_time)
    d_na_at_t = ifelse(is.na(pos), 0, d_na[pos])

    # counting process: an event of the observation itself, inside the window
    event_term = ifelse(t <= tau & s == 1, 1 / (risk_at_t * (1 - d_na_at_t)), 0)

    # compensator: all event times of the fit while the observation is at risk
    compensator = vapply(
      seq_along(t_eff),
      function(i) sum(comp_term[event_time <= t_eff[i]]),
      numeric(1))

    km * (1 - (event_term - compensator))
  }
}

#' Clip predictions to `[0, upper]` and report how many were outside
#'
#' @param x (`numeric()`)\cr Predictions.
#' @param upper (`numeric(1)`)\cr Upper bound of the valid range.
#' @param what (`character(1)`)\cr Name of the quantity, used in the warning.
#' @return `x`, clipped to `[0, upper]`.
#' @noRd
clip_range = function(x, upper, what) {
  out = !is.na(x) & (x < 0 | x > upper)
  if (any(out)) {
    warning(sprintf("%d of %d predicted %s were outside [0, %s] and were clipped.",
                    sum(out), length(x), what, format(upper)), call. = FALSE)
    x = pmin(pmax(x, 0), upper)
  }
  x
}
