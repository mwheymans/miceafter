#' Calculates the odds ratio (OR) and standard error.
#'
#' \code{odds_ratio} Calculates the odds ratio and standard error
#'  and degrees of freedom to be used in function \code{with.milist}.
#'
#' @param x 0-1 binary independent variable.
#' @param y 0-1 binary response variable.
#' @param formula A formula object to specify the model as normally used by glm.
#' @param data Optional. A data frame on which to evaluate or refit the model.
#'
#' @details Note that the standard error of the OR is in fact the
#'  standard error of the (natural) log odds ratio.
#'
#' @return The odds ratio, related standard error and complete
#'  data degrees of freedom (dfcom) as n-2.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{pool_odds_ratio}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=odds_ratio(Chronic ~ Radiation))
#'
#' @export
odds_ratio <- function(y,
                       x,
                       formula,
                       data){

  is_formula <-
    inherits(y, "formula")

  if(!is_formula){

    X <-
      data.frame(y = y, x = x)

    # check if x and y are binary (0 or 1)
    if(!all(X$x == 1 | X$x == 0))
      stop("x variable should be a 0 - 1 variable")
    if(!all(X$y == 1 | X$y == 0))
      stop("y variable should be a 0 - 1 variable")

    sub1 <-
      subset(X, x == 1)
    sub0 <-
      subset(X, x == 0)

    xa <-
      nrow(subset(sub1, y == 1))
    xb <-
      nrow(subset(sub1, y == 0))
    xc <-
      nrow(subset(sub0, y == 1))
    xd <-
      nrow(subset(sub0, y == 0))

    OR <-
      (xa * xd) / (xb * xc)
    log_se <-
      sqrt(1/xa + 1/xb + 1/xc + 1/xd)
    dfcom <-
      nrow(X) - 2

    output <-
      matrix(c(OR, log_se, dfcom), 1, 3)
    colnames(output) <-
      c("OR", "Log_SE", "dfcom")
    return(output)

  } else {

    fit <-
      glm(y, data = data, family = binomial)

    nr_var <- attr(fit$terms, "term.labels")
    if(length(nr_var) > 1)
      stop("Include single independent variable only or use function glm_mi")

    OR <-
      exp(coef(fit)[2])
    OR_se <-
      sqrt(diag(vcov(fit))[2])
    dfcom <-
      df.residual(fit)

    output <-
      matrix(c(OR, OR_se, dfcom), 1, 3)
    colnames(output) <-
      c("OR", "SE", "dfcom")
    return(output)
  }
}
