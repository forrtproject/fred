test_that("changing alpha affects each computed criterion in the expected direction", {
  outcomes <- function(criterion, original, replication, ...) {
    vapply(c(.05, .01), function(a) {
      assess_replication_outcome(original, 100, replication, 100, criterion,
                                 ..., alpha = a)$outcome
    }, character(1))
  }
  harder <- c("success", "failure")
  easier <- rev(harder)
  expect_equal(outcomes("significance_r", .4, .22), harder)
  expect_equal(outcomes("significance_agg", .16, .16), harder)
  expect_equal(outcomes("consistency_ci", .22, 0), easier)
  expect_equal(outcomes("consistency_pi", .32, 0), easier)
  expect_equal(outcomes("homogeneity", .32, 0), easier)
  expect_equal(outcomes("homogeneity_significance", .48, .2), easier)
  expect_equal(outcomes("homogeneity_significance", .29, .04), harder)
  expect_equal(outcomes("small_telescopes", .4, .15), harder)
  expect_equal(outcomes("reported_success", .4, .22, reported_success = "mixed"), rep("mixed", 2))
})

test_that("alpha applies to coded values, their tails and the original-study gate", {
  res <- assess_replication_outcome(.4, 100, .4, 100, "significance_r",
    pval_value_o = .002, pval_value_r = .006, pval_tails_r = 1, alpha = .01)
  expect_equal(res$outcome, "failure")
  expect_equal(assess_replication_outcome(.22, 100, .4, 100, "homogeneity_significance",
                                         alpha = .01)$outcome, "OS not significant")
  for (a in list(0, 1, -1, Inf, NA_real_, "0.05", numeric(), c(.01, .05))) {
    expect_error(assess_replication_outcome(.3, 40, .3, 40, "significance_r", alpha = a), "alpha")
  }
})

test_that("only small telescopes requires alpha below its power target", {
  for (a in c(.33, .5, .75)) {
    expect_error(assess_replication_outcome(.4, 100, .15, 100, "small_telescopes", alpha = a),
                 "below the power target")
    expect_no_error(assess_replication_outcome(.4, 100, .15, 100, "significance_r", alpha = a))
  }
})
