#' Update SA Confidence Interval Estimator
#'
#' @param state Current state object from sa_ci_init()
#' @param x New observation (numeric)
#'
#' @return Updated state object
#' @export
#'
#' @examples
#' state <- sa_ci_init(p = 0.5)
#' state <- sa_ci_update(state, rnorm(1))
sa_ci_update <- function(state, x) {

  if(state$n < state$warm_up) {
    state$warm_up_data <- c(state$warm_up_data, x)
    state$n <- state$n + 1

    if(state$n == state$warm_up && state$warm_up > 0) {
      if(state$is_multiple) {
        state$theta <- stats::quantile(state$warm_up_data, probs = state$p, names = FALSE)
      } else {
        state$theta <- stats::quantile(state$warm_up_data, probs = state$p, names = FALSE)
      }
      state$warm_up_data <- NULL
    }
    return(state)
  }

  if(state$n < state$warm_up) return(state)

  state$n <- state$n + 1
  a_n <- state$c / (state$n)^state$alpha

  if(!state$is_multiple) {
    inc <- as.numeric(x <= state$theta) - state$p
    state$theta <- state$theta + a_n * inc

    if(state$n > state$warm_up + 1) {
      state$sum_sq <- state$sum_sq + inc^2
      gamma_n <- state$sum_sq / (state$n - state$warm_up)
      state$var_est <- gamma_n / (state$n^state$alpha * 2)
    } else {
      state$var_est <- 0
    }

  } else {
    for(i in seq_along(state$p)) {
      inc <- as.numeric(x <= state$theta[i]) - state$p[i]
      state$theta[i] <- state$theta[i] + a_n * inc

      if(state$n > state$warm_up + 1) {
        state$sum_sq[i] <- state$sum_sq[i] + inc^2
        gamma_n <- state$sum_sq[i] / (state$n - state$warm_up)
        state$var_est[i] <- gamma_n / (state$n^state$alpha * 2)
      } else {
        state$var_est[i] <- 0
      }
    }
  }

  return(state)
}
