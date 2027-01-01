set.seed(1)
env <- data.frame(A = rnorm(20)); env$B <- env$A + rnorm(20, sd = 0.1); env$C <- rnorm(20); env$D <- 1

test_that("correlations match cor.test and a constant column gives NA, not an error", {
  r <- env_correlations(env)
  expect_equal(nrow(r), 6)
  ab <- r[r$i == 1 & r$j == 2, ]
  expect_equal(ab$r, cor(env$A, env$B))
  expect_equal(ab$stars, "***")
  expect_true(all(is.na(r$r[r$j == 4])))
  expect_true(all(r$stars[r$j == 4] == ""))
})

test_that("the plot is an upper triangle and link colours keep their meaning", {
  skip_if_not_installed("ggplot2")
  links <- data.frame(spec = rep(c("g1", "g2"), each = 3), env = rep(c("A", "B", "C"), 2),
                      r = c(0.7, 0.1, 0.4, 0, -0.2, 0.3), p.value = c(0.02, 0.5, 0.04, 0.9, 0.05, 0.03))
  b <- ggplot2::ggplot_build(plot_mantel(env[1:3], links))
  expect_equal(nrow(b$data[[1]]), 3)
  expect_true(all(b$data[[1]]$x + b$data[[1]]$y > 4)) # all above the diagonal
  # No "< 0.01" here: 0.01 - 0.05 must still be green and >= 0.05 grey
  expect_equal(sort(table(b$data[[4]]$colour)), sort(table(c(rep("#1B9E77", 3), rep("#A6A6A6", 3)))), ignore_attr = TRUE)
  expect_setequal(b$data[[4]]$linewidth, c(0.7, 1.6, 3))
  expect_error(plot_mantel(env["A"], links), "at least two")
})

test_that("taxa are listed by abundance without prefixes or unassigned names", {
  skip_if_not_installed("phyloseq")
  m <- matrix(c(1, 1, 50, 9, 5, 0), 6, 2, dimnames = list(paste0("t", 1:6), c("s1", "s2")))
  tx <- matrix(c("p__A", "p__A", "B", NA, "p__", "C"), dimnames = list(rownames(m), "Phylum"))
  ps <- phyloseq::phyloseq(phyloseq::otu_table(m, taxa_are_rows = TRUE), phyloseq::tax_table(tx))
  expect_equal(taxa_by_abundance(ps, "Phylum"), c("B", "A"))
})
