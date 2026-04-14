#' Initialize Stochastic Approximation Confidence Interval Estimator
#'
#' @param p Numeric vector of quantile probabilities in (0,1). Default 0.5.
#' @param c Positive constant for step size. Default 1.
#' @param alpha Step size exponent in (0.5, 1]. Default 0.6.
#' @param initial_theta Initial estimate. Default NULL.
#' @param confidence_level Confidence level for intervals. Default 0.95.
#' @param warm_up Number of initial observations for starting value. Default 0.
#'
#' @return A list containing the state object for online updates.
#' @export
#'
#' @examples
#' state <- sa_ci_init(p = 0.5)
sa_ci_init <- function(p = 0.5,
                       c = 1,
                       alpha = 0.6,
                       initial_theta = NULL,
                       confidence_level = 0.95,
                       warm_up = 0) {

  if(any(p <= 0) || any(p >= 1)) stop("p must be in (0,1)")
  if(c <= 0) stop("c must be positive")
  if(alpha <= 0.5 || alpha > 1) stop("alpha must be in (0.5, 1]")
  if(confidence_level <= 0 || confidence_level >= 1) stop("confidence_level must be in (0,1)")

  state <- list(
    p = p,
    theta = initial_theta,
    n = 0,
    c = c,
    alpha = alpha,
    confidence_level = confidence_level,
    warm_up = warm_up,
    warm_up_data = numeric(0),
    sum_sq = 0,
    var_est = NULL,
    z_critical = qnorm((1 + confidence_level) / 2)
  )

  if(length(p) == 1) {
    state$is_multiple <- FALSE
    if(is.null(initial_theta)) state$theta <- NA
  } else {
    state$is_multiple <- TRUE
    if(is.null(initial_theta)) state$theta <- rep(NA, length(p))
    state$sum_sq <- rep(0, length(p))
    state$var_est <- rep(NA, length(p))
  }

  class(state) <- "sanonparaCI"
  return(state)
}
