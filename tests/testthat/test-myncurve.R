test_that("myncurve is a numeric probability", {
  result <- myncurve(mu = 0, sigma = 1, a = 1)
  expect_type(result, "double")        # should be numeric
  expect_true(result >= 0 && result <= 1)  # should be a valid probability
})
test_that("myncurve returns same as pnorm", {
  mu <- 2; sigma <- 3; a <- 1
  result <- myncurve(mu, sigma, a)
  expected <- pnorm(a, mean = mu, sd = sigma)
  expect_equal(result, expected, tolerance = 1e-6)
})
test_that("myncurve plot has no errors",{
  expect_silent({
    myncurve(mu = 0, sigma = 1, a = 1.5)
  })
})
