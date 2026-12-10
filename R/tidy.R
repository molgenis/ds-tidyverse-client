#' @importFrom generics tidy
#' @export
generics::tidy

#' @title Tidy the results of DataSHIELD regression models
#' @description Turns the output of \code{ds.glm}, \code{ds.glmSLMA}, \code{ds.lmerSLMA} or
#' \code{ds.glmerSLMA} into a tibble with one row per term, in the style of the \code{broom} package.
#' For the SLMA functions, the rows of each cohort are followed by the rows of the pooled estimates,
#' labelled \code{"pooled"} in the \code{cohort} column. \code{ds.glm} fits one model across all
#' cohorts, so all of its rows are labelled \code{"pooled"}. Mixed models add the \code{effect} and
#' \code{group} columns of \code{broom.mixed}, with the random-effect standard deviations and
#' correlations of each cohort as \code{"ran_pars"} rows.
#' @details Pooled estimates and standard errors are taken from \code{SLMA.pooled.ests.matrix}, and
#' their statistics and p-values from \code{SLMA.heterogeneity}, for the chosen \code{method}.
#' Confidence intervals are Wald intervals computed on the client for every row; for \code{ds.glm}
#' they equal its own \code{low0.95CI.LP} and \code{high0.95CI.LP} columns at the default level.
#' When estimates are exponentiated the intercept is exponentiated like every other term, whereas the
#' \code{P_OR} column of \code{ds.glm} reports the intercept as a probability. Cohorts that returned
#' no estimates are left out with a warning. Requires dsBaseClient 7.0.0 or later, which gives its
#' results the classes these methods dispatch on.
#' @param x The output of \code{ds.glm}, \code{ds.glmSLMA}, \code{ds.lmerSLMA} or
#' \code{ds.glmerSLMA}.
#' @param conf.int Logical: whether to add the columns \code{conf.low} and \code{conf.high}. Defaults to
#' \code{TRUE}.
#' @param conf.level The confidence level of the intervals.
#' @param exponentiate Logical: whether to exponentiate the estimates and confidence limits, for
#' example to report odds ratios.
#' @param type Which rows to return: \code{"both"} (the default) gives the rows of each cohort
#' followed by the pooled rows, \code{"combine"} the pooled rows only and \code{"split"} the cohort
#' rows only.
#' @param method The meta-analysis method whose pooled estimates are reported: \code{"REML"} (the
#' default), \code{"ML"} or \code{"FE"}.
#' @param heterogeneity Logical: whether to add the heterogeneity statistics of each pooled estimate,
#' \code{tau2}, \code{I2}, \code{Q} and \code{Qp}, as the last columns. They are \code{NA} on cohort
#' rows.
#' @param ... Not used.
#' @return A tibble with the columns \code{cohort}, \code{term}, \code{estimate}, \code{std.error},
#' \code{statistic} and \code{p.value}, plus \code{conf.low} and \code{conf.high} unless
#' \code{conf.int} is \code{FALSE}. Mixed models add \code{effect} and \code{group} after
#' \code{cohort}, and \code{heterogeneity = TRUE} adds \code{tau2}, \code{I2}, \code{Q} and \code{Qp}.
#' @importFrom cli cli_abort
#' @examples
#' \dontrun{
#' ## First log in to a DataSHIELD session with the CNSIM datasets loaded as "D".
#'
#' fit <- ds.glmSLMA("D$LAB_TSC ~ D$LAB_TRIG", family = "gaussian")
#' tidy(fit)
#' tidy(fit, type = "combine", method = "FE", heterogeneity = TRUE)
#'
#' fit <- ds.glm("D$DIS_DIAB ~ D$LAB_HDL + D$GENDER", family = "binomial")
#' tidy(fit, exponentiate = TRUE)
#' }
#' @export
tidy.dsGlm <- function(x, conf.int = TRUE, conf.level = 0.95, exponentiate = FALSE,
                       type = c("both", "combine", "split"), ...) {
  if (match.arg(type) == "split") {
    cli_abort(c(
      "{.fn ds.glm} fits one model across all cohorts, so there are no cohort rows.",
      "i" = "Use {.code type = \"both\"} or {.code type = \"combine\"}."
    ))
  }
  rows <- .bind_cohorts(list(pooled = .coefficient_rows(x[["coefficients"]][, 1:4, drop = FALSE])))
  .format_tidy_rows(rows, conf.int, conf.level, exponentiate)
}

#' @rdname tidy.dsGlm
#' @export
tidy.dsGlmSLMA <- function(x, conf.int = TRUE, conf.level = 0.95, exponentiate = FALSE,
                           type = c("both", "combine", "split"), method = c("REML", "ML", "FE"),
                           heterogeneity = FALSE, ...) {
  method <- match.arg(method)
  rows <- .slma_rows(
    x, match.arg(type), method,
    tidy_study = function(study) .coefficient_rows(study[["coefficients"]]), tidy_pooled = identity
  )
  rows <- .format_tidy_rows(rows, conf.int, conf.level, exponentiate)
  if (heterogeneity) .add_heterogeneity(rows, x, method) else rows
}

#' @rdname tidy.dsGlm
#' @export
tidy.dsLmerSLMA <- function(x, conf.int = TRUE, conf.level = 0.95, exponentiate = FALSE,
                            type = c("both", "combine", "split"), method = c("REML", "ML", "FE"),
                            heterogeneity = FALSE, ...) {
  method <- match.arg(method)
  rows <- .slma_rows(
    x, match.arg(type), method,
    tidy_study = .mixed_study_rows, tidy_pooled = .fixed_effect_rows
  )
  rows <- .format_tidy_rows(rows, conf.int, conf.level, exponentiate)
  if (heterogeneity) .add_heterogeneity(rows, x, method) else rows
}

#' @rdname tidy.dsGlm
#' @export
tidy.dsGlmerSLMA <- tidy.dsLmerSLMA
