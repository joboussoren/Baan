#' Calculate PRE between two nested models
#'
#' This function calculates the Proportional Reduction in Error (PRE)
#' using two nested linear models: one smaller model (modC) and one
#' larger model (modA). PRE reflects how much additional variance is
#' explained by the larger model.
#'
#' PRE is computed as:
#' \deqn{PRE = ((RSS_C - RSS_A) / RSS_C) * 100}
#'
#' @param modC A fitted lm() model representing the smaller (reduced) model.
#' @param modA A fitted lm() model representing the larger (full) model.
#'
#' @return A numeric value: the PRE percentage.
#'
#' @examples
#' data <- mtcars
#' modC <- lm(mpg ~ wt, data = data)
#' modA <- lm(mpg ~ wt + hp, data = data)
#' calc_PRE(modC, modA)
#'
#' @export
calc_PRE <- function(modC, modA) {

  # Controle: beide moeten lm() zijn
  if (!inherits(modC, "lm") || !inherits(modA, "lm")) {
    stop("Both modC and modA must be lm() models.")
  }

  # Residual Sum of Squares (RSS)
  rss_C <- sum(residuals(modC)^2)
  rss_A <- sum(residuals(modA)^2)

  # PRE-formule
  pre <- ((rss_C - rss_A) / rss_C) * 100

  return(pre)
}
