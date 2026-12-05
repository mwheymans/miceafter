#' Calculates the difference between proportions and standard error
#'  according to method Agresti-Caffo
#'
#' \code{propdiff_ac} Calculates the difference between proportions
#'  and standard error according to method Agresti-Caffo.
#'
#' @param y 0-1 binary response variable.
#' @param x 0-1 binary independent variable.
#' @param formula A formula object to specify the model as normally used by glm.
#' @param data An objects of class \code{milist}, created by
#'  \code{df2milist}, \code{list2milist} or \code{mids2milist}.
#'
#' @details As output the differences between proportions according to
#'  Agresti-Caffo and Wald are provided. The Agresti-Caffo difference is
#'  used in the function \code{pool_propdiff_ac} to derive the Agresti-Caffo
#'  confidence intervals. For the pooled difference between proportions
#'  the difference between proportions according to Wald are used.
#'
#' @return The difference between proportions according Agresti-Caffo,
#'  to calculate the confidence intervals, the standard error
#'  according to Agresti-Caffo, the complete data degrees of freedom
#'  (dfcom) as n-1 and the difference between proportions according to Wald.
#'
#' @references Agresti, A. and Caffo, B. Simple and Effective Confidence
#'  Intervals for Proportions and Differences of Proportions Result from
#'  Adding Two Successes and Two Failures. The American Statistician.
#'  2000;54:280-288.
#' @references Fagerland MW, Lydersen S, Laake P. Recommended confidence
#'  intervals for two independent binomial proportions. Stat Methods Med Res.
#'  2015 Apr;24(2):224-54.
#'
#' @author Martijn Heymans, 2021
#'
#' @seealso \code{\link{with.milist}}, \code{\link{pool_propdiff_ac}}
#'
#' @examples
#'
#' imp_dat <- df2milist(lbpmilr, impvar="Impnr")
#' ra <- with(imp_dat, expr=propdiff_ac(Chronic ~ Radiation))
#'
#' # same as
#' ra <- with(imp_dat, expr=propdiff_ac(y=Chronic, x=Radiation))
#'
#' @export
propdiff_ac <- function(formula,
                        data) {

  if (!inherits(formula, "formula"))
    stop("'formula' must be a formula, e.g. outcome ~ exposure")

  nr_var <- attr(terms(formula), "term.labels")
  if (length(nr_var) != 1L)
    stop("Formula must contain exactly one binary exposure variable")

  mf <-
    model.frame(formula, data = data)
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

  # Agresti-Caffo
  p1hat_ac <-
    (x1 + 1L) / (n1 + 2L)
  p0hat_ac <-
    (x0 + 1L) / (n0 + 2L)

  phat_diff_ac    <-
    p1hat_ac - p0hat_ac
  se_phat_diff_ac <-
    sqrt((p1hat_ac * (1 - p1hat_ac) / (n1 + 2L)) +
           (p0hat_ac * (1 - p0hat_ac) / (n0 + 2L)))
  dfcom <-
    n0 + n1 - 2L

  output <- list(
    estimate = phat_diff_ac,
    se       = se_phat_diff_ac,
    df       = dfcom,
    groups   = gr
  )
  return(output)
}
