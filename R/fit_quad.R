#' Fit a quadratic regression and diagnostic plots
#'
#' Fits a quadratic linear model and produces diagnostic plots.
#'
#' @param data A data frame
#' @param x Name of predictor variable (character)
#' @param y Name of response variable (character)
#' @return A fitted lm object
#' @export
#'
#' @examples
#' fit_quad(mtcars, "wt", "mpg")
fit_quad <- function(data, x, y) {
  xvar <- data[[x]]
  yvar <- data[[y]]

  quad.lm <- lm(yvar ~ xvar + I(xvar^2))

  plot(xvar, yvar, xlab = x, ylab = y,
       main = "Quadratic Regression")
  ord <- order(xvar)
  lines(xvar[ord], fitted(quad.lm)[ord], col = "blue")

  plot(fitted(quad.lm), residuals(quad.lm),
       xlab = "Fitted values", ylab = "Residuals")
  abline(h = 0, col = "blue")

  qqnorm(residuals(quad.lm))
  qqline(residuals(quad.lm))

  quad.lm
}
