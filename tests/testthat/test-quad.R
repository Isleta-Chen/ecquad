beta <- c(2, -0.8, 0.2)
x <- seq(-7.5, 7, by = 0.5)

test_that("zero coefficients are rejected", {
  expect_error(check_design(c(2, 0, 0.2), x, 1), "non-zero")
})
test_that("simulation is reproducible", {
  expect_identical(simulate_quad(beta, x, 1, 42), simulate_quad(beta, x, 1, 42))
})
test_that("fit recovers coefficients when noise is tiny", {
  d <- simulate_quad(beta, x, 1e-6, 1)
  fit <- fit_quad(d, "y", beta)
  expect_equal(fit$table$estimate, beta, tolerance = 1e-3)
})
test_that("standard errors match the matrix formula", {
  d <- simulate_quad(beta, x, 1, 7)
  fit <- fit_quad(d, "y1")
  X <- cbind(1, d$x, d$x^2)
  se <- fit$sigma_hat * sqrt(diag(solve(crossprod(X))))
  expect_equal(fit$table$se, unname(se), tolerance = 1e-8)
})


test_that("imported data have 30 distinct x values", {
  typed <- read.csv(system.file("extdata", "typed.csv",
    package = "quadextra"
  ))
  ai <- read.csv(system.file("extdata", "ai.csv",
    package = "quadextra"
  ))

  expect_equal(nrow(typed), 30)
  expect_equal(length(unique(typed$x)), 30)

  expect_equal(nrow(ai), 30)
  expect_equal(length(unique(ai$x)), 30)
})
