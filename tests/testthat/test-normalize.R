cts <- matrix(c(50L, 30L, 20L, 0L,
                10L, 10L, 5L, 0L,
                100L, 60L, 40L, 1L), nrow = 4,
              dimnames = list(paste0("f", 1:4), paste0("s", 1:3)))

test_that("rarefy equalises depth, is seeded and reports drops", {
  r1 <- rarefy_counts(cts, depth = 25, seed = 1)
  r2 <- rarefy_counts(cts, depth = 25, seed = 1)
  expect_true(all(colSums(r1$counts) == 25))
  expect_identical(r1$counts, r2$counts)
  r3 <- rarefy_counts(cts, depth = 150, seed = 1)
  expect_equal(r3$report$dropped_samples, c("s1", "s2"))
  expect_equal(ncol(r3$counts), 1)
})

test_that("rarefy defaults to the minimum depth and rejects non-counts", {
  r <- rarefy_counts(cts)
  expect_equal(unique(colSums(r$counts)), min(colSums(cts)))
  expect_error(rarefy_counts(cts / 10), "raw integer counts")
  expect_error(rarefy_counts(cts, depth = 0), "positive")
})

test_that("rarefy does not disturb the caller's RNG state", {
  set.seed(42); a <- runif(1)
  set.seed(42); rarefy_counts(cts, depth = 10, seed = 5); b <- runif(1)
  expect_equal(a, b)
})

test_that("TSS sums to one and handles empty samples", {
  m <- cts; m[, 1] <- 0L
  t <- tss_counts(m)
  expect_equal(unname(colSums(t))[2:3], c(1, 1))
  expect_equal(unname(colSums(t))[1], 0)
})

test_that("CLR columns are centred", {
  expect_equal(unname(colSums(clr_counts(cts))), rep(0, 3), tolerance = 1e-10)
})

test_that("require_counts blocks normalised data", {
  expect_silent(require_counts(cts))
  expect_error(require_counts(tss_counts(cts), "Chao1"), "raw integer counts")
})

test_that("richness_source avoids normalised data", {
  expect_equal(richness_source(cts), "final")
  expect_equal(richness_source(tss_counts(cts), cts), "counts")
  expect_equal(richness_source(tss_counts(cts), NULL), "none")
  expect_equal(richness_source(tss_counts(cts), tss_counts(cts)), "none")
})

test_that("normalize_ps drops empty samples and keeps taxonomy aligned", {
  skip_if_not_installed("phyloseq")
  m <- matrix(c(10, 30, 60, 5, 0, 95, 0, 0, 0), 3, dimnames = list(c("t1", "t2", "t3"), c("s1", "s2", "s3")))
  for (rows in c(TRUE, FALSE)) {
    ps <- phyloseq::phyloseq(phyloseq::otu_table(if (rows) m else t(m), taxa_are_rows = rows),
      phyloseq::tax_table(matrix(c("A", "B", "C"), 3, dimnames = list(rownames(m), "Genus"))),
      phyloseq::sample_data(data.frame(g = 1:3, row.names = colnames(m))))
    r <- normalize_ps(ps, "tss")
    expect_equal(r$dropped, "s3")
    expect_equal(unname(phyloseq::sample_sums(r$ps)), c(1, 1))
    o <- as(phyloseq::otu_table(r$ps), "matrix"); if (!rows) o <- t(o)
    expect_equal(o["t2", "s1"], 0.3)
    expect_equal(length(unique(phyloseq::sample_sums(normalize_ps(ps, "rarefy")$ps))), 1)
    expect_equal(unname(phyloseq::sample_sums(normalize_ps(ps, "none")$ps)), c(100, 100))
  }
})

test_that("Jaccard is presence/absence whatever the normalization", {
  skip_if_not_installed("phyloseq"); skip_if_not_installed("vegan")
  m <- matrix(c(10, 30, 60, 5, 0, 95, 1, 1, 0), 3, dimnames = list(c("t1", "t2", "t3"), c("s1", "s2", "s3")))
  ps <- phyloseq::phyloseq(phyloseq::otu_table(m, taxa_are_rows = TRUE),
    phyloseq::sample_data(data.frame(g = 1:3, row.names = colnames(m))))
  expect_equal(as.vector(beta_distance(ps, "jaccard")), c(1 / 3, 1 / 3, 2 / 3))
  expect_equal(as.vector(beta_distance(normalize_ps(ps, "tss")$ps, "jaccard")), c(1 / 3, 1 / 3, 2 / 3))
})
