#' Calculate Proportion Reduction in Deviance (PRD) for logistic regression
#'
#' This function calculates PRD between a compact model (modC) and an
#' augmented model (modA) for GLM logistic regression,
#' and returns it as a percentage.
#'
#' PRD = (Deviance_model / Residual Deviance_null) * 100
#'
#' @param modC A fitted compact model with family=binomial.
#' @param modA A fitted augmented model with, also family=binomial.
#' modC should be tested in modA
#'
#' @return A numeric value: PRD percentage (0-100%).
#'
#' @examples
#' modC <- glm(am ~ 1, data = mtcars, family = binomial)
#' modA <- glm(am ~ hp, data = mtcars, family = binomial)
#' calc_PRD(modC, modA)
#'
#' @export
calc_PRD <- function(mod0, modA) {

  # Check: both models need to be GLM binomial
  if (!inherits(mod0, "glm") || !inherits(modA, "glm")) {
    stop("Both mod0 and modA must be glm() models.")
  }
  if (family(mod0)$family != "binomial" || family(modA)$family != "binomial") {
    stop("Both models must have family=binomial.")
  }

  # Check: mod0 should be nested in modA
  vars0 <- all.vars(formula(mod0))[-1]  # remove response
  varsA <- all.vars(formula(modA))[-1]
  if (!all(vars0 %in% varsA)) {
    stop("mod0 is not nested in modA: all predictors in mod0 must appear in modA.")
  }

  # ANOVA table with LRT test
  aod <- anova(mod0, modA, test = "LRT")

  # Calculate PRD based on deviance 
  prd <- (aod[2, "Deviance"] / aod[1, "Resid. Dev"]) * 100

  return(prd)
}
