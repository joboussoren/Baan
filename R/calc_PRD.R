#' Calculate Proportion Reduction in Deviance (PRD) for logistic regression
#'
#' This function calculates PRD between a null model (mod0) and a
#' model with predictors (modA) for GLM logistic regression,
#' and returns it as a percentage.
#'
#' PRD = (Deviance_model / Residual Deviance_null) * 100
#'
#' @param mod0 A fitted null glm() model (intercept only) with family=binomial.
#' @param modA A fitted glm() model with predictors, also family=binomial.
#'
#' @return A numeric value: PRD percentage (0-100%).
#'
#' @examples
#' data <- bdat  # your dataset
#' mod0 <- glm(COL ~ 1, data = data, family = binomial)
#' mod.sex <- glm(COL ~ MALE, data = data, family = binomial)
#' calc_PRD(mod0, mod.sex)
#'
#' @export
calc_PRD <- function(mod0, modA) {

  # Controle: beide GLM binomial
  if (!inherits(mod0, "glm") || !inherits(modA, "glm")) {
    stop("Both mod0 and modA must be glm() models.")
  }
  if (family(mod0)$family != "binomial" || family(modA)$family != "binomial") {
    stop("Both models must have family=binomial.")
  }

  # Controle: mod0 moet nested zijn in modA
  vars0 <- all.vars(formula(mod0))[-1]  # response verwijderen
  varsA <- all.vars(formula(modA))[-1]
  if (!all(vars0 %in% varsA)) {
    stop("mod0 is not nested in modA: all predictors in mod0 must appear in modA.")
  }

  # ANOVA tabel met likelihood ratio test
  aod <- anova(mod0, modA, test = "LRT")

  # Berekening PRD als percentage
  prd <- (aod[2, "Deviance"] / aod[1, "Resid. Dev"]) * 100

  return(prd)
}
