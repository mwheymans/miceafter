#' Calculates the difference between proportions and standard error
#'  according to Wald
#'
#' \code{propdiff_wald} Calculates the difference between proportions and
#'  standard error according to Wald and degrees of freedom to
#'  be used in function \code{with.milist}.
#'
#' @param formula A formula object to specify the model as normally used by glm.
#' @param data An objects of class \code{milist}, created by
#'  \code{df2milist}, \code{list2milist} or \code{mids2milist}.
#' @param strata If TRUE the proportion, se and n of each group is provided.
#'  Default is FALSE. Has to be used in combination with function
#'  \code{pool_propdiff_wilson}
#'
#' @return The difference between proportions, standard error and complete data
#'  degrees of freedom (dfcom) as n-1.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{pool_propdiff_nw}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=propdiff_wald(Chronic ~ Radiation))
#'
#' # proportions in each subgroup
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=propdiff_wald(Chronic ~ Radiation, strata=TRUE))
#'
#' @export
propdiff_wald <- function(formula,
                          data,
                          strata = FALSE) {

  if (!inherits(formula, "formula"))
    stop("'formula' must be a formula, e.g. outcome ~ exposure")

  nr_var <- attr(terms(formula), "term.labels")
  if (length(nr_var) != 1L)
    stop("Formula must contain exactly one binary exposure variable")

  mf <- model.frame(formula, data = data)
  colnames(mf) <- c("y", "x")

  if (!all(mf$y == 1L | mf$y == 0L))
    stop("Outcome variable must be binary (0/1 only)")

  gr <- sort(unique(mf$x))
  if (length(gr) != 2L)
    stop("Exposure variable must have exactly two groups")

  sub1 <- mf[mf$x == gr[2L], ]
  sub0 <- mf[mf$x == gr[1L], ]
  n1   <- nrow(sub1)
  n0   <- nrow(sub0)
  x1   <- sum(sub1$y)
  x0   <- sum(sub0$y)
  p1hat <- x1 / n1
  p0hat <- x0 / n0

  if (isFALSE(strata)) {
    phat_diff    <- p1hat - p0hat
    se_phat_diff <- sqrt((p0hat * (1 - p0hat) / n0) +
                           (p1hat * (1 - p1hat) / n1))
    dfcom        <- n0 + n1 - 2L

    output <- list(
      estimate = phat_diff,
      se       = se_phat_diff,
      df       = dfcom,
      groups   = gr,
      strata   = FALSE
    )

  } else {
    one_prop <- function(x, n) {
      phat    <- x / n
      se_phat <- sqrt((phat * (1 - phat)) / n)
      list(estimate = phat, se = se_phat, df = n - 1L)
    }

    output <- list(
      gr1    = one_prop(x1, n1),
      gr0    = one_prop(x0, n0),
      strata = TRUE
    )
  }

  return(output)
}
