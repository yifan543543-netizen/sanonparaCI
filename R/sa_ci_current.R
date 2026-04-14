#' Get Current Estimate and Confidence Interval
#'
#' @param state Current state object
#'
#' @return List with estimate, lower, upper, and n
#' @export
#'
#' @examples
#' state <- sa_ci_init(p = 0.5)
#' result <- sa_ci_current(state)
sa_ci_current <- function(state) {

  if(state$n < state$warm_up) {
    warning(paste("Only", state$n, "observations processed, still in warm-up phase"))
    return(list(estimate = NA, lower = NA, upper = NA, n = state$n))
  }

  if(state$is_multiple) {
    se <- sqrt(state$var_est)
    margin <- state$z_critical * se

    list(
      estimate = state$theta,
      lower = state$theta - margin,
      upper = state$theta + margin,
      n = state$n,
      confidence_level = state$confidence_level,
      p = state$p
    )
  } else {
    se <- sqrt(state$var_est)
    margin <- state$z_critical * se

    list(
      estimate = state$theta,
      lower = state$theta - margin,
      upper = state$theta + margin,
      n = state$n,
      confidence_level = state$confidence_level,
      p = state$p
    )
  }
}
