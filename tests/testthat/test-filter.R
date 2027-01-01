tax <- data.frame(Kingdom = c("Bacteria", "Bacteria", "Archaea", NA),
                  Order = c("o__Chloroplast", "Bacillales", "Chloroplast", "B_order"))

test_that("matching ignores case, spaces and rank prefixes", {
  r <- match_excluded_taxa(tax, list(Order = " chloroplast "))
  expect_equal(r$remove, c(TRUE, FALSE, TRUE, FALSE))
  expect_length(r$unmatched, 0)
  expect_equal(match_excluded_taxa(tax, list(Kingdom = "bacteria"))$remove, c(TRUE, TRUE, FALSE, FALSE))
})

test_that("terms that match nothing are reported and missing taxonomy is kept", {
  r <- match_excluded_taxa(tax, list(Kingdom = "Bacterium, Archaea", Order = ""))
  expect_equal(r$remove, c(FALSE, FALSE, TRUE, FALSE))
  expect_equal(r$unmatched, "Bacterium (Kingdom)")
  expect_false(any(match_excluded_taxa(tax, list(Kingdom = NULL))$remove))
})

test_that("depth_warning fires only when group depths differ", {
  g <- rep(c("a", "b"), each = 3)
  expect_null(depth_warning(c(100, 110, 90, 105, 95, 100), g))
  expect_match(depth_warning(c(500, 510, 490, 100, 95, 105), g), "5.0-fold")
  expect_null(depth_warning(c(100, 500), c("a", "a")))
  expect_match(depth_warning(c(100, 500)), "5.0-fold between samples")
  expect_null(depth_warning(c(100, 120)))
})

test_that("distances flagged as depth-sensitive respond to depth after TSS, Bray-Curtis does not", {
  skip_if_not_installed("phyloseq"); skip_if_not_installed("vegan")
  set.seed(1)
  p <- rgamma(400, 0.15); p <- p / sum(p)
  m <- sapply(c(rep(20000, 8), rep(4000, 8)), function(n) rmultinom(1, n, p))
  dimnames(m) <- list(paste0("t", 1:400), paste0("s", 1:16))
  g <- rep(c("a", "b"), each = 8)
  ps <- phyloseq::phyloseq(phyloseq::otu_table(tss_counts(m), taxa_are_rows = TRUE),
    phyloseq::sample_data(data.frame(g = g, row.names = colnames(m))))
  r2 <- function(method) suppressWarnings(run_permanova(beta_distance(ps, method), g, permutations = 99)$table$R2[1])
  for (d in setdiff(depth_sensitive_distances, "unifrac")) expect_gt(r2(d), 0.15)
  expect_lt(r2("bray"), 0.15)
})
