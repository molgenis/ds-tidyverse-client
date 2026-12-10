read_fixture <- function(name) readRDS(test_path("fixtures", paste0(name, ".rds")))
glm_gaussian <- read_fixture("glm_gaussian")
glm_binomial <- read_fixture("glm_binomial")
glmSLMA <- read_fixture("glmSLMA_full")

fit_from_fixtures <- function(formula, ...) {
  switch(as.character(formula)[3],
    "LAB_TRIG" = glm_gaussian,
    "LAB_HDL + GENDER" = glm_binomial,
    stop("Model is oversaturated")
  )
}
models <- list(crude = LAB_TSC ~ LAB_TRIG, adjusted = DIS_DIAB ~ LAB_HDL + GENDER)

test_that("ds.fit_with returns the fits named by model", {
  fits <- ds.fit_with(models, fit_from_fixtures)

  expect_s3_class(fits, "dsFits")
  expect_named(fits, c("crude", "adjusted"))
  expect_identical(fits$crude, glm_gaussian)
})

test_that("ds.fit_with passes extra arguments to the fitting function and names unnamed formulas", {
  seen <- new.env()
  recorder <- function(formula, ...) {
    seen$args <- list(...)
    glm_gaussian
  }
  fits <- ds.fit_with(list(y ~ x), recorder, family = "gaussian", data = "D")

  expect_equal(seen$args, list(family = "gaussian", data = "D"))
  expect_named(fits, "y ~ x")
})

test_that("ds.fit_with leaves out failed models with a warning naming the reason", {
  with_failure <- c(models, list(broken = LAB_TSC ~ nonexistent))

  expect_warning(fits <- ds.fit_with(with_failure, fit_from_fixtures), "1 model failed.*oversaturated")
  expect_named(fits, c("crude", "adjusted"))
})

test_that("tidy and glance stack the models with a model column", {
  fits <- ds.fit_with(models, fit_from_fixtures)
  coefficients <- tidy(fits)
  fit_statistics <- glance(fits)

  expect_s3_class(coefficients, "tbl_df")
  expect_equal(names(coefficients)[1:3], c("model", "cohort", "term"))
  expect_equal(coefficients$model, c(rep("crude", 2), rep("adjusted", 3)))
  expect_equal(coefficients[coefficients$model == "crude", -1], tidy(glm_gaussian))
  expect_equal(fit_statistics$model, c("crude", "adjusted"))
  expect_equal(fit_statistics$nobs, c(glm_gaussian$Nvalid, glm_binomial$Nvalid))
  expect_equal(tidy(fits, conf.int = FALSE)$model, coefficients$model)
})

test_that("tidy on a set of SLMA fits keeps the cohort column after model", {
  fits <- ds.fit_with(list(a = LAB_TSC ~ LAB_TRIG), function(formula, ...) glmSLMA)
  rows <- tidy(fits, type = "combine")

  expect_equal(names(rows)[1:2], c("model", "cohort"))
  expect_equal(unique(rows$cohort), "pooled")
})
