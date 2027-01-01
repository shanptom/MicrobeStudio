test_that("indval matches values worked out by hand", {
  x <- rbind(only_a = c(10, 10, 0, 0), even = c(5, 5, 5, 5), partial = c(6, 0, 2, 0), zero = 0)
  colnames(x) <- paste0("s", 1:4)
  r <- indval(x, c("a", "a", "b", "b"), permutations = 99)
  rownames(r) <- r$ID
  expect_false("zero" %in% r$ID)
  expect_equal(r["only_a", "IndVal"], 1)
  expect_equal(r["only_a", "Group"], "a")
  expect_equal(r["even", "IndVal"], sqrt(0.5))
  expect_equal(r["partial", "Specificity"], 0.75)
  expect_equal(r["partial", "Fidelity"], 0.5)
})

test_that("indval finds a real indicator and keeps false positives near 5% on noise", {
  set.seed(1)
  x <- matrix(rexp(300 * 20), 300, dimnames = list(paste0("t", 1:300), paste0("s", 1:20)))
  g <- rep(c("a", "b"), 10)
  expect_lt(mean(indval(x, g, permutations = 199)$p.value <= 0.05), 0.1)
  x["t1", g == "a"] <- x["t1", g == "a"] + 20
  expect_equal(indval(x, g, permutations = 199)$ID[1], "t1")
})

test_that("indval is reproducible and leaves the RNG state alone", {
  x <- matrix(1:20, 4, dimnames = list(letters[1:4], paste0("s", 1:5)))
  g <- c("a", "a", "b", "b", "b")
  set.seed(5); before <- .Random.seed
  expect_identical(indval(x, g, 49), indval(x, g, 49))
  expect_identical(.Random.seed, before)
})

test_that("balanced accuracy is 0.5 for a constant prediction", {
  expect_equal(balanced_accuracy(c(1, 0, 0, 0), c(0, 0, 0, 0)), 0.5)
  expect_equal(balanced_accuracy(c(1, 0), c(1, 0)), 1)
})

test_that("cross-validation separates signal from noise", {
  skip_if_not_installed("xgboost")
  set.seed(2)
  X <- matrix(rnorm(24 * 30), 24, dimnames = list(NULL, paste0("t", 1:30)))
  y <- rep(0:1, 12)
  expect_lt(cv_classifier(X, y, repeats = 3)$accuracy, 0.75)
  X[, 1] <- X[, 1] + 6 * y
  expect_gt(cv_classifier(X, y, repeats = 3)$accuracy, 0.9)
})

test_that("indval_has_power reflects permutations, group sizes and number of taxa", {
  expect_false(indval_has_power(8, 8, 55, permutations = 999))
  expect_true(indval_has_power(8, 8, 55))
  expect_false(indval_has_power(5, 5, 97))
})
