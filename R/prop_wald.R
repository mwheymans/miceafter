#' Calculates a single proportion and related standard error
#'  according to Wald
#'
#' \code{prop_wald} Calculates a single proportion and
#'  related standard error according to Wald and
#'  provides degrees of freedom to be used
#'  in function \code{with.miceafter}.
#'
#' @param formula A formula of the form \code{outcome ~ 1}, where \code{outcome}
#'   is a binary (0/1) response variable. The right-hand side must always be
#'   \code{1} as no predictors are allowed. Either \code{formula} or \code{var}
#'   must be provided, but not both.
#' @param var A single character string giving the name of the binary (0/1)
#'   outcome variable in \code{data}, e.g. \code{var = "outcome"}. Either
#'   \code{var} or \code{formula} must be provided, but not both.
#' @param data An object of class \code{milist}, created by
#'   \code{df2milist}, \code{list2milist}, or \code{mids2milist}.
#'
#' @return The proportion, standard error and complete data
#'  degrees of freedom (dfcom) as n-1.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{pool_prop_wald}}
#'
#' @examples
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=prop_wald(Chronic ~ 1))
#'
#' @export
prop_wald <- function(data,
                      formula = NULL,
                      var     = NULL) {

  if (is.null(formula) && is.null(var))
    stop("Provide either 'formula' (e.g. outcome ~ 1) or 'var' (a variable name as a string)")
  if (!is.null(formula) && !is.null(var))
    stop("Provide either 'formula' or 'var', not both")

  if (!is.null(var)) {
    # if variable name provided
    if (!is.character(var) || length(var) != 1L)
      stop("'var' must be a single variable name as a character string, e.g. var = 'outcome'")
    if (!var %in% names(data))
      stop(paste0("Variable '", var, "' not found in 'data'"))
    y <- data[[var]]

  } else {
    # if formula provided
    if (!inherits(formula, "formula"))
      stop("'formula' must be a formula, e.g. outcome ~ 1")

    fit <- glm(formula, data = data, family = binomial)

    if (length(attr(fit$terms, "term.labels")) > 0L)
      stop("Model can only include an outcome variable.
           Use '~ 1' as the right-hand side, e.g. outcome ~ 1")

    y <- fit$model[[1L]]
  }

  # Outcome variable
  if (!all(y == 1L | y == 0L))
    stop("Outcome variable must be binary (0/1 only)")

  n       <- length(y)
  phat    <- sum(y) / n
  se_phat <- sqrt((phat * (1 - phat)) / n)
  dfcom   <- n - 1L

  obj <- list(
    estimate = phat,
    se       = se_phat,
    df       = dfcom
  )
  return(obj)
}
