#' Calculate PRE between two nested models
#'
#' This function calculates the Proportional Reduction in Error (PRE)
#' using two nested linear models: one compact model (modC) and one
#' augmented model (modA). PRE reflects how much additional variance is
#' explained by the larger model.
#'
#' PRE is computed as:
#' \deqn{PRE = ((RSS_C - RSS_A) / RSS_C) * 100}
#'
#' @param modC A fitted lm() model representing the smaller (reduced) compact model.
#' @param modA A fitted lm() model representing the larger (full) augmented model.
#'
#' @return A numeric value: PRE as a percentage.
#'
#' @examples
#' modC <- lm(mpg ~ wt, data = mtcars)
#' modA <- lm(mpg ~ wt + hp, data = mtcars)
#' calc_PRE(modC, modA)
#'
#' @export
calc_PRE <- function(modC, modA) {

  # Both models need to be lm() models
  if (!inherits(modC, "lm") || !inherits(modA, "lm")) {
    stop("Both modC and modA must be lm() models.")
  }

  # Extract Residual Sum of Squares (RSS)
  rss_C <- sum(residuals(modC)^2)
  rss_A <- sum(residuals(modA)^2)

  # PRE-formula
  pre <- ((rss_C - rss_A) / rss_C) * 100

  return(pre)
}
