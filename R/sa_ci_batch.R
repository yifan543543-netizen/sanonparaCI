#' Batch Processing for Static Dataset
#'
#' @param x Vector of observations
#' @param p Quantile probability (default 0.5)
#' @param c Step size constant (default 1)
#' @param alpha Step size exponent (default 0.6)
#' @param confidence_level Confidence level (default 0.95)
#' @param warm_up Number of warm-up observations
#' @param return_history If TRUE, returns estimates at all steps
#'
#' @return Final estimate and CI, or history if return_history=TRUE
#' @export
#'
#' @examples
#' x <- rnorm(100)
#' result <- sa_ci_batch(x, p = 0.5)
sa_ci_batch <- function(x,
                        p = 0.5,
                        c = 1,
                        alpha = 0.6,
                        confidence_level = 0.95,
                        warm_up = NULL,
                        return_history = FALSE) {

  if(is.null(warm_up)) {
    warm_up <- min(20, floor(length(x) / 10))
  }

  state <- sa_ci_init(
    p = p, c = c, alpha = alpha,
    confidence_level = confidence_level, warm_up = warm_up
  )

  if(return_history) {
    history <- data.frame(
      step = integer(),
      estimate = numeric(),
      lower = numeric(),
      upper = numeric()
    )
  }

  for(i in seq_along(x)) {
    state <- sa_ci_update(state, x[i])

    if(return_history && i >= warm_up) {
      current <- sa_ci_current(state)
      history <- rbind(history, data.frame(
        step = i,
        estimate = current$estimate,
        lower = current$lower,
        upper = current$upper
      ))
    }
  }

  final <- sa_ci_current(state)

  if(return_history) {
    return(list(final = final, history = history))
  } else {
    return(final)
  }
}
