#' @title Fit a set of models
#' @description DataSHIELD counterpart of \code{modelr::fit_with}: fits every formula in a list with
#' one of the dsBaseClient model functions and returns the fits together, so that \code{tidy()} and
#' \code{glance()} summarise them in one table with a \code{model} column. A model that fails, for
#' example because of a disclosure trap or non-convergence, is left out with a warning naming it,
#' and the others are still returned.
#' @param formulas A named list of formulas or formula strings, for example from
#' \code{modelr::formulas()}. The names become the \code{model} column.
#' @param fit The model function, such as \code{ds.glm}, \code{ds.glmSLMA} or \code{ds.lmerSLMA}.
#' @param ... Passed to every call of \code{fit}, for example \code{family} or \code{dataName}.
#' @return A list of the successful fits with class \code{dsFits}, named by model.
#' @importFrom cli cli_warn
#' @examples
#' \dontrun{
#' ## First log in to a DataSHIELD session with mtcars loaded.
#'
#' models <- modelr::formulas(~ mpg,
#'   crude = ~ wt,
#'   full = modelr::add_predictors(crude, ~ hp)
#' )
#' fits <- ds.fit_with(models, ds.glm, data = "mtcars", family = "gaussian")
#' tidy(fits)
#' glance(fits)
#' }
#' @export
ds.fit_with <- function(formulas, fit, ...) {
  if (is.null(names(formulas))) {
    names(formulas) <- vapply(formulas, function(formula) paste(deparse(formula), collapse = ""), character(1))
  }
  fits <- lapply(formulas, function(formula) tryCatch(fit(formula, ...), error = function(e) e))
  failed <- vapply(fits, inherits, logical(1), "error")
  if (any(failed)) {
    reasons <- vapply(fits[failed], conditionMessage, character(1))
    names(reasons) <- rep("x", length(reasons))
    cli_warn(c("{sum(failed)} model{?s} failed and {?was/were} left out:", reasons))
  }
  fits <- fits[!failed]
  class(fits) <- c("dsFits", "list")
  fits
}

#' @title Summarise a set of fitted models
#' @description \code{tidy()} and \code{glance()} for the list returned by \code{ds.fit_with}: the
#' rows of each model are stacked with a \code{model} column in front.
#' @param x The output of \code{ds.fit_with}.
#' @param ... Passed to the \code{tidy} or \code{glance} method of each model.
#' @return A tibble.
#' @export
tidy.dsFits <- function(x, ...) {
  .bind_models(lapply(x, tidy, ...))
}

#' @rdname tidy.dsFits
#' @export
glance.dsFits <- function(x, ...) {
  .bind_models(lapply(x, glance, ...))
}

#' Stack per-model tibbles, adding a model column
#' @param rows A named list of tibbles, named by model.
#' @return A tibble with the model column first.
#' @noRd
.bind_models <- function(rows) {
  labelled <- Map(function(model, table) {
    table$model <- model
    table[c("model", setdiff(names(table), "model"))]
  }, names(rows), rows)
  do.call(rbind, unname(labelled))
}
