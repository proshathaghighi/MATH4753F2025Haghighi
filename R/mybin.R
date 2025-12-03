#' Simulating a binomial distribution
#'
#' @param iter number of iterations
#' @param n number of trials in each binomial experiment
#' @param p probability of success for each trial
#'
#' @returns A table of proportions for 0:n successes
#' @export
#'
#' @examples
#'mybin(iter = 1000, n = 10, p = 0.7)
mybin <- function(iter = 100, n = 10, p = 0.7){
  succ <- rbinom(iter, size = n, prob = p)
  succ.tab <- table(factor(succ, levels = 0:n)) # includes 0..n even if absent
  prop <- succ.tab / iter

  barplot(prop,
          col = rainbow(n + 1),
          main = paste("Binomial simulation: n =", n, "p =", p, "iter =", iter),
          xlab = "Number of successes (y)", ylab = "Proportion")
  invisible(prop)
}
