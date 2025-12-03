#' Plot normal density and compute P(X <= a)
#'
#' Plots a normal density with shaded area up to a
#' and returns the corresponding probability.
#'
#' @param mu Mean of the normal distribution
#' @param sigma Standard deviation
#' @param a Cutoff value
#'
#' @return A list containing mu, sigma, a, and the probability P(X ≤ a)
#' @export
#'
#' @examples
#' mycurve(mu = 0, sigma = 1, a = 1)
mycurve <- function(mu, sigma, a) {

  L <- mu - 3 * sigma
  R <- mu + 3 * sigma

  graphics::curve(
    stats::dnorm(x, mean = mu, sd = sigma),
    xlim = c(L, R),
    xlab = "x",
    ylab = "density",
    main = sprintf("N(%g, %g^2): P(X <= %g)", mu, sigma, a)
  )

  right <- min(a, R)
  if (right > L) {
    xs <- seq(L, right, length.out = 400)
    graphics::polygon(
      c(xs[1], xs, xs[length(xs)]),
      c(0, stats::dnorm(xs, mu, sigma), 0),
      col = "gold",
      border = NA
    )
    graphics::curve(
      stats::dnorm(x, mu, sigma),
      add = TRUE
    )
  }

  prob <- stats::pnorm(a, mu, sigma)

  list(mu = mu, sigma = sigma, a = a, prob = prob)
}
