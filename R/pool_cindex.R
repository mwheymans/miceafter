#' Calculates the pooled C-index and Confidence intervals
#'
#' \code{pool_cindex} Calculates the pooled C-index and Confidence intervals.
#'
#' @param object An object of class \code{mistats} or a matrix/data.frame
#'   containing estimated C-index values, standard errors, and sample sizes
#'   in the columns (ordered as "est", "se", "n").
#' @param conf.level Confidence levels for the calculated confidence intervals.
#'   Default is \code{0.95}.
#' @param dfcom A number of the completed-data degrees of freedom.
#'   Must be provided if \code{object} is a matrix or data frame.
#' @param df_small A logical value indicating if the small-sample correction
#'   for Rubin's Rules should be applied. Default is \code{TRUE}.
#'
#' @return An object of class \code{mipool} consisting of a 1x4 matrix
#'   containing the pooled C-index, the critical value, and the lower and
#'   upper bounds of the confidence interval.
#'
#' @author Martijn Heymans, 2021
#'
#' @section Vignettes:
#'   https://mwheymans.github.io/miceafter/articles/pooling_cindex.html
#'
#' @seealso \code{\link{with.milist}}, \code{\link{cindex}}
#'
#' @examples
#'
#'  # Logistic Regression
#'  imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#'  res_stats <- with(data=imp_dat,
#'   expr = cindex(glm(Chronic ~ Gender + Radiation,
#'   family=binomial)))
#'  res <- pool_cindex(res_stats)
#'  res
#'
#'  # Cox regression
#'  library(survival)
#'  imp_dat <- df2milist(lbpmicox, impvar="Impnr")
#'  res_stats <- with(data=imp_dat,
#'    expr = cindex(coxph(Surv(Time, Status) ~ Pain + Radiation)))
#'  res <- pool_cindex(res_stats)
#'  res
#'
#' @export
pool_cindex <- function(object,
                        conf.level = 0.95,
                        dfcom      = NULL,
                        df_small   = TRUE) {

  if (inherits(object, "mistats")) {
    # Extract imputation results
    est <- vapply(object$statistics, `[[`, numeric(1), "estimate")
    se  <- vapply(object$statistics, `[[`, numeric(1), "se")
    n_vec   <- vapply(object$statistics, `[[`, numeric(1), "n")

    if (is.null(dfcom)) {
      dfcom <- n_vec[[1L]] - 1L
    }

  } else if (is.data.frame(object) || is.matrix(object)) {
    # if data frame or matrix with columns est, se, n
    if (!all(c("est", "se", "n") %in% colnames(object)))
      stop("'object' must have columns named 'est', 'se', and 'n'")
    if (is.null(dfcom))
      stop("'dfcom' must be provided when 'object' is a data frame or matrix")

    est <- object[, "est"]
    se  <- object[, "se"]

  } else {
    stop("'object' must be of class 'mistats', or a data frame or matrix")
  }

  # transform before pooling
  logit_res <- logit_trans(est = est, se = se)
  est_logit <- logit_res[, 1L]
  se_logit  <- logit_res[, 2L]

  # Pooling
  pooled_res <- pool_scalar_RR(
    est      = est_logit,
    se       = se_logit,
    dfcom    = dfcom,
    df_small = df_small
  )

  alpha      <- 1 - (1 - conf.level) / 2
  crit.value <- stats::qt(alpha, df = pooled_res$df)

  # Back-transform
  cindex  <- invlogit(pooled_res$pool_est)
  ci_low  <- invlogit(pooled_res$pool_est - crit.value * pooled_res$pool_se)
  ci_high <- invlogit(pooled_res$pool_est + crit.value * pooled_res$pool_se)

  # CI between [0, 1]
  ci_low  <- max(ci_low,  0)
  ci_high <- min(ci_high, 1)

  # output
  ci_names <- c(
    paste0(conf.level * 100, "% CI low"),
    paste0(conf.level * 100, "% CI high")
  )

  output <- matrix(
    c(cindex, ci_low, ci_high),
    nrow = 1L, ncol = 3L
  )
  colnames(output) <- c("C-index", ci_names)

  class(output) <- "mipool"
  return(output)
}
