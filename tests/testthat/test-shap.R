test_that("SHAP values come from the model that was trained, and plots show genus names", {
  for (p in c("phyloseq", "xgboost", "SHAPforxgboost", "ggplot2", "Matrix", "dplyr", "tidyr")) skip_if_not_installed(p)
  suppressPackageStartupMessages(library(phyloseq))
  env <- new.env(parent = globalenv())
  suppressPackageStartupMessages(suppressWarnings(source(testthat::test_path("..", "..", "src", "shap.R"), local = env)))
  # T1 is absent from group b. Zeros must be treated as zeros, not as missing,
  # otherwise every sample gets the same SHAP value for T1.
  set.seed(3); n <- 16; g <- rep(c("a", "b"), each = n / 2)
  m <- matrix(rpois(20 * n, 50), 20, dimnames = list(paste0("T", 1:20), paste0("S", 1:n)))
  m["T1", ] <- ifelse(g == "a", 200, 0)
  ps <- phyloseq(otu_table(m, taxa_are_rows = TRUE),
    tax_table(matrix(c(rep("Bacteria", 20), paste0("Genus", 1:20)), 20, dimnames = list(rownames(m), c("Kingdom", "Genus")))),
    sample_data(data.frame(g = g, row.names = colnames(m))))
  r <- suppressWarnings(env$run_shap_analysis(ps, "g", "a", "b", top_n = 5))
  d <- as.data.frame(r$table); v <- d[d$variable == "T1", ]
  expect_gt(stats::sd(v$value), 0.5)
  expect_gt(r$cv$accuracy, 0.9)
  ax <- ggplot2::ggplot_build(r$plot)$layout$panel_params[[1]]$y$get_labels()
  expect_true("Genus1" %in% ax)
})
