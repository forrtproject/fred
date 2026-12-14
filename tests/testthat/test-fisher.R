test_that("pairwise pooling matches a fixed-effect metafor ZCOR analysis", {
  r <- c(.82, -.11)
  n <- c(18, 142)
  x <- metafor::escalc(measure = "ZCOR", ri = r, ni = n)
  fit <- metafor::rma(yi, vi, data = x, method = "FE")
  pair <- compare_effectsizes(r[1], n[1], r[2], n[2])
  expect_equal(pair$est, tanh(as.numeric(fit$beta)))
  expect_equal(pair$ci_lb, tanh(fit$ci.lb))
  expect_equal(pair$ci_ub, tanh(fit$ci.ub))
  expect_equal(pair$QEp, fit$QEp)
})

test_that("invalid Fisher inputs only affect their own pair", {
  x <- compare_effectsizes(c(.2, 1, -.1, NA, .4), c(3, 10, 50, 10, Inf), .3, 80)
  expect_equal(which(complete.cases(x)), 3L)
  expect_true(all(is.na(x[-3, ])))
  expect_equal(nrow(compare_effectsizes(numeric(), numeric(), numeric(), numeric())), 0L)
})
