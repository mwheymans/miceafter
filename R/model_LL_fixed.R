#' Log Likelihood for model using fixed coefficients
#'
#' \code{model_LL_fixed} Generates the Log likelihood values of models
#'  using fixed regression coefficients.
#'
#' @param fit A model fit object of class 'mistats' ('Multiply Imputed
#'  Statistical Analyses').
#' @param coef_fixed a numerical vector containing the coefficients that
#'  have to be fit. The order of the coefficients must be equal to
#'  the order of variables in the formula object of fit. If coef=NULL,
#'  the pooled coefficients from fit are used.
#'
#' @author Martijn Heymans, 2022
#'
#' @examples
#'
#'  dat_list <- df2milist(lbpmilr, impvar="Impnr")
#'  fit <- with(data=dat_list,
#'    expr = glm(Chronic ~ factor(Carrying) + Radiation + Age,
#'    family=binomial))
#'  LL_fixed <- model_LL_fixed(fit$statistics)
#'
#' @export
model_LL_fixed <- function(fit, coef_fixed=NULL){

  if(is.null(coef_fixed)){
    est <-
      sapply(fit, function(x) coef(x))
    if(is.vector(est)) {
      coef_fixed <-
        mean(est)
      names(coef_fixed) <-
        tidy(fit[[1]], effects = "fixed")$term
    } else {
      coef_fixed <-
        rowMeans(sapply(fit, function(x) coef(x)))
    }
  }

  LL_mi <- sapply(fit, function(x){
    data <- model.frame(x)
    formula <- formula(x)
    lp <-
      model.matrix(formula, data) %*% coef_fixed
    Y <-
      c(paste((all.vars(formula)[1]), paste("~")))
    form_offset <-
      as.formula(paste0(Y, "offset(lp)"))
    f <-
      glm(form_offset, data= data, family=binomial)
    logLik(f)})
  return(LL_mi)
}
