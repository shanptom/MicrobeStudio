test_that("every palette gives enough distinct colours", {
  for (n in names(app_palettes)) {
    expect_length(palette_colours(n, 0), 0)
    for (k in c(1, 7, 20, 40)) expect_length(palette_colours(n, k), k)
    expect_equal(anyDuplicated(palette_colours(n, 20)), 0)
  }
})

test_that("apply_palette recolours groups, keeps neutral levels grey and keeps labels", {
  skip_if_not_installed("ggplot2"); library(ggplot2)
  d <- data.frame(x = 1:3, g = factor(c("a", "b", "Others"), levels = c("a", "b", "Others")))
  p <- ggplot(d, aes(x, x, fill = g)) + geom_col() +
    scale_fill_manual(values = c("red", "blue", "grey70"), name = "Taxon", labels = c("A", "B", "Rest"))
  b <- ggplot_build(apply_palette(p, "okabe"))
  expect_equal(b$data[[1]]$fill, c("#0072B2", "#E69F00", "#A6A6A6"))
  sc <- b$plot$scales$get_scales("fill")
  expect_equal(unname(unlist(sc$get_labels())), c("A", "B", "Rest"))
  expect_equal(sc$name, "Taxon")
  expect_identical(apply_palette(p, "original"), p)
  expect_identical(apply_palette(p, NULL), p)
})

test_that("zero stays neutral on a correlation heatmap even when limits are uneven", {
  skip_if_not_installed("ggplot2"); library(ggplot2)
  p <- ggplot(data.frame(x = 1:3, r = c(-0.2, 0, 1)), aes(x, 1, fill = r)) + geom_tile()
  f <- ggplot_build(apply_palette(p, "okabe"))$data[[1]]$fill
  expect_equal(toupper(f[2]), "#F7F7F7")
  expect_equal(toupper(f[3]), "#0072B2")
})
