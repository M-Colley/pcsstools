context("new_predictor_* input validation")

test_that("new_predictor_normal validates mean and sd", {
  expect_s3_class(new_predictor_normal(mean = 0, sd = 1), "predictor")
  expect_s3_class(new_predictor_normal(mean = -2.5, sd = 0.5), "predictor")

  expect_error(new_predictor_normal(mean = NA, sd = -1))
  expect_error(new_predictor_normal(mean = NA, sd = 1))
  expect_error(new_predictor_normal(mean = NaN, sd = 1))
  expect_error(new_predictor_normal(mean = Inf, sd = 1))
  expect_error(new_predictor_normal(mean = "0", sd = 1))
  expect_error(new_predictor_normal(mean = c(0, 1), sd = 1))
  expect_error(new_predictor_normal(mean = 0, sd = NA))
  expect_error(new_predictor_normal(mean = 0, sd = 0))
  expect_error(new_predictor_normal(mean = 0, sd = -1))
  expect_error(new_predictor_normal(mean = 0, sd = Inf))
  expect_error(new_predictor_normal(mean = 0, sd = c(1, 2)))
  expect_error(new_predictor_normal(sd = 1))
  expect_error(new_predictor_normal(mean = 0))
})

test_that("new_predictor_snp validates maf", {
  expect_s3_class(new_predictor_snp(maf = 0), "predictor")
  expect_s3_class(new_predictor_snp(maf = 0.3), "predictor")
  expect_s3_class(new_predictor_snp(maf = 0.5), "predictor")
  expect_warning(
    res <- new_predictor_snp(maf = 0.75)
  )
  expect_s3_class(res, "predictor")

  expect_error(new_predictor_snp(maf = NA))
  expect_error(new_predictor_snp(maf = NA_real_))
  expect_error(new_predictor_snp(maf = NaN))
  expect_error(new_predictor_snp(maf = Inf))
  expect_error(new_predictor_snp(maf = -0.1))
  expect_error(new_predictor_snp(maf = 1.1))
  expect_error(new_predictor_snp(maf = "0.3"))
  expect_error(new_predictor_snp(maf = c(0.1, 0.2)))
  expect_error(new_predictor_snp())
})

test_that("new_predictor_binary validates p", {
  expect_s3_class(new_predictor_binary(p = 0), "predictor")
  expect_s3_class(new_predictor_binary(p = 0.75), "predictor")
  expect_s3_class(new_predictor_binary(p = 1), "predictor")

  expect_error(new_predictor_binary(p = 100))
  expect_error(new_predictor_binary(p = -0.1))
  expect_error(new_predictor_binary(p = NA))
  expect_error(new_predictor_binary(p = NA_real_))
  expect_error(new_predictor_binary(p = NaN))
  expect_error(new_predictor_binary(p = Inf))
  expect_error(new_predictor_binary(p = "0.5"))
  expect_error(new_predictor_binary(p = c(0.2, 0.8)))
  expect_error(new_predictor_binary())
})

test_that("new_predictor validates predictor_type, bounds, and support", {
  expect_error(new_predictor())
  expect_error(new_predictor(f = function(x) x, predictor_type = "invalid"))
  expect_error(
    new_predictor(f = function(x) x, predictor_type = "continuous", lb = 1, ub = 0)
  )
  expect_error(
    new_predictor(f = function(x) x, predictor_type = "continuous", lb = NA_real_, ub = 1)
  )
  expect_error(
    new_predictor(f = function(x) x, predictor_type = "discrete", support = numeric(0))
  )
  expect_error(
    new_predictor(f = function(x) x, predictor_type = "discrete", support = c(0, NA))
  )
})
