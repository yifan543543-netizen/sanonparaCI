
test_that("Initialization works", {
  state <- sa_ci_init(p = 0.5)
  expect_equal(state$p, 0.5)
  expect_equal(state$c, 1)
  expect_equal(state$alpha, 0.6)

  state2 <- sa_ci_init(p = c(0.1, 0.5, 0.9))
  expect_true(state2$is_multiple)
})

test_that("Update converges for normal distribution", {
  set.seed(123)
  state <- sa_ci_init(p = 0.5, warm_up = 50)

  for(i in 1:1000) {
    state <- sa_ci_update(state, rnorm(1))
  }

  result <- sa_ci_current(state)
  # Should be close to true median (0)
  expect_true(abs(result$estimate) < 0.1)
})

test_that("Batch function works", {
  x <- rnorm(100)
  result <- sa_ci_batch(x, p = 0.5)
  expect_true(is.list(result))
  expect_true("estimate" %in% names(result))
})

