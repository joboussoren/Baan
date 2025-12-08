#' Compute logit coefficients, odds ratios, and confidence intervals
#'
#' @description
#' Calculates logit-scale estimates and odds ratios from a logistic regression
#' model fitted using glm(..., family = binomial), with confidence intervals
#' computed using either profile likelihood ("profile") or Wald method ("wald").
#'
#' @param model A glm model with binomial family.
#' @param method Character string specifying CI method.
#'   Defaults to "profile". Options: "profile", "wald".
#' @param level Confidence level (default = 0.95).
#'
#' @return A data frame with estimates on logit and odds scales.
#' @export
#'
#' @examples
#' mod <- glm(am ~ hp, data = mtcars, family = binomial)
#' coef_odds(mod, method = "profile")
coef_odds <- function(model, method = "profile", level = 0.95) {

  # Validate method
  method <- match.arg(method, c("profile", "wald"))

  # Check model type
  if (!inherits(model, "glm") || family(model)$family != "binomial") {
    stop("coef_odds() requires a logistic regression glm() model with family = binomial.")
  }

  # Extract core items
  coefs <- coef(model)
  se <- sqrt(diag(vcov(model)))
  z_value <- qnorm(1 - (1 - level) / 2)

  # Compute confidence intervals
  if (method == "wald") {
    lower <- coefs - z_value * se
    upper <- coefs + z_value * se

  } else if (method == "profile") {
    suppressMessages({
      conf <- confint(model, level = level)
    })
    lower <- conf[, 1]
    upper <- conf[, 2]
  }

  # Output table
  out <- data.frame(
    Term          = names(coefs),
    Logit         = coefs,
    Logit_Lower   = lower,
    Logit_Upper   = upper,
    Odds          = exp(coefs),
    Odds_Lower    = exp(lower),
    Odds_Upper    = exp(upper),
    Method        = method,
    row.names = NULL
  )

  return(out)
}
