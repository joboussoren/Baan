#' Compute Odds Ratios and Logit Coefficients (with Confidence Intervals)
#'
#' @param model A binomial glm with logit link.
#' @param level Confidence level for CI.
#'
#' @return A clean table with logit + odds ratio coefficients and CI.
#' @export
coef_odds <- function(model, level = 0.95) {

  # Checks
  if (!inherits(model, "glm")) stop("model must be glm")
  fam <- family(model)
  if (fam$family != "binomial" || fam$link != "logit") {
    stop("model must be a binomial glm with a logit link.")
  }

  # Critical value
  alpha <- 1 - level
  z <- qnorm(1 - alpha/2)

  # Extract needed values
  summ  <- summary(model)$coefficients
  coefs <- summ[, "Estimate"]
  ses   <- summ[, "Std. Error"]

  # Logit CI
  logit_lower <- coefs - z * ses
  logit_upper <- coefs + z * ses

  # Odds + CI
  odds        <- exp(coefs)
  odds_lower  <- exp(logit_lower)
  odds_upper  <- exp(logit_upper)

  # Build table with clean multi-level-style column names
  results <- data.frame(
    Parameter        = names(coefs),

    Logit_Estimate   = coefs,
    Logit_Lower      = logit_lower,
    Logit_Upper      = logit_upper,

    Odds_Estimate    = odds,
    Odds_Lower       = odds_lower,
    Odds_Upper       = odds_upper,

    row.names = NULL
  )

  return(results)
}
