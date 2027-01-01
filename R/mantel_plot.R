# Mantel plot: correlations between variables as an upper triangle, linked to
# each group's Mantel results. Same layout as the microeco/ggcor tutorial, drawn
# with ggplot2 only so it does not depend on the ggcor version.

mantel_p_levels <- c("< 0.01", "0.01 - 0.05", ">= 0.05")
mantel_r_levels <- c("< 0.3", "0.3 - 0.6", ">= 0.6")

#' Pairwise Pearson correlations above the diagonal.
#' @return data.frame: i, j (column numbers), r, p, stars
env_correlations <- function(env) {
  k <- ncol(env)
  pairs <- which(upper.tri(diag(k)), arr.ind = TRUE)
  res <- vapply(seq_len(nrow(pairs)), function(n) {
    tryCatch({
      ct <- suppressWarnings(stats::cor.test(env[[pairs[n, 1]]], env[[pairs[n, 2]]]))
      c(unname(ct$estimate), ct$p.value)
    }, error = function(e) c(NA_real_, NA_real_))
  }, numeric(2))
  stars <- cut(res[2, ], c(-Inf, 0.001, 0.01, 0.05, Inf), labels = c("***", "**", "*", ""))
  data.frame(i = pairs[, 1], j = pairs[, 2], r = res[1, ], p = res[2, ],
             stars = ifelse(is.na(stars), "", as.character(stars)))
}

#' @param env   data.frame of numeric variables (at least two)
#' @param links data.frame: spec (group), env (variable), r, p.value
plot_mantel <- function(env, links) {
  k <- ncol(env)
  if (k < 2) stop("Select at least two numeric columns.")
  cells <- env_correlations(env)
  cells$x <- cells$j
  cells$y <- k + 1 - cells$i
  cells$side <- sqrt(abs(cells$r)) # area shows the strength
  vars <- data.frame(name = colnames(env), x = seq_len(k), y = k + 1 - seq_len(k))

  # Groups sit on a line parallel to the diagonal, to the lower left
  groups <- unique(as.character(links$spec))
  n <- length(groups)
  step <- if (n > 1) min(max(k / 4, 0.9), k / (n - 1)) else 0
  shift <- (seq_len(n) - (n + 1) / 2) * step
  centre <- (k + 1) / 2 - (k / 4 + 0.35)
  nodes <- data.frame(name = groups, x = centre + shift, y = centre - shift)

  a <- match(links$spec, nodes$name)
  b <- match(links$env, vars$name)
  lines <- data.frame(
    x = nodes$x[a], y = nodes$y[a], xend = vars$x[b], yend = vars$y[b],
    p = cut(links$p.value, c(-Inf, 0.01, 0.05, Inf), labels = mantel_p_levels, right = FALSE),
    r = cut(links$r, c(-Inf, 0.3, 0.6, Inf), labels = mantel_r_levels, right = FALSE)
  )
  lines <- lines[stats::complete.cases(lines), ]
  lines <- lines[order(-as.integer(lines$p)), ] # significant links on top
  dots <- rbind(nodes, vars)
  space <- function(x) max(nchar(x)) * 6.5

  ggplot2::ggplot() +
    ggplot2::geom_tile(data = cells, ggplot2::aes(x, y), width = 1, height = 1, fill = "white", colour = "grey55", linewidth = 0.4) +
    ggplot2::geom_tile(data = cells[!is.na(cells$r), ], ggplot2::aes(x, y, width = side, height = side, fill = r), colour = "grey30", linewidth = 0.3) +
    ggplot2::geom_text(data = cells, ggplot2::aes(x, y, label = stars), size = 8, vjust = 0.75) +
    ggplot2::geom_segment(data = lines, ggplot2::aes(x, y, xend = xend, yend = yend, colour = p, linewidth = r), show.legend = TRUE) +
    ggplot2::geom_point(data = dots, ggplot2::aes(x, y), shape = 21, size = 3, fill = "red", colour = "blue", stroke = 0.8) +
    ggplot2::geom_text(data = nodes, ggplot2::aes(x, y, label = name), hjust = 1, nudge_x = -0.12, size = 4.6) +
    ggplot2::geom_text(data = vars[-1, ], ggplot2::aes(x, label = name), y = k + 0.62, angle = 45, hjust = 0, vjust = 0.3, size = 4.4) +
    ggplot2::geom_text(data = vars[-k, ], ggplot2::aes(y = y, label = name), x = k + 0.62, hjust = 0, size = 4.4) +
    ggplot2::scale_fill_distiller(palette = "RdBu", direction = 1, limits = c(-1, 1)) +
    # Fixed limits keep each colour and width tied to its meaning when a level is absent
    ggplot2::scale_colour_manual(values = stats::setNames(c("#D95F02", "#1B9E77", "#A6A6A6"), mantel_p_levels), limits = mantel_p_levels) +
    ggplot2::scale_linewidth_manual(values = stats::setNames(c(0.7, 1.6, 3), mantel_r_levels), limits = mantel_r_levels) +
    ggplot2::guides(
      colour = ggplot2::guide_legend(title = "Mantel's p (adjusted)", override.aes = list(linewidth = 1.2), order = 1),
      linewidth = ggplot2::guide_legend(title = "Mantel's r", override.aes = list(colour = "grey35"), order = 2),
      fill = ggplot2::guide_colourbar(title = "Pearson's r", order = 3)
    ) +
    ggplot2::coord_fixed(xlim = c(min(0.5, nodes$x - 0.2), k + 0.5), ylim = c(min(0.8, nodes$y - 0.2), k + 0.5), clip = "off", expand = FALSE) +
    ggplot2::theme_void(base_size = 13) +
    ggplot2::theme(
      plot.margin = ggplot2::margin(space(vars$name) * 0.95 + 20, 10, 15, space(nodes$name) + 15),
      legend.box.margin = ggplot2::margin(0, 0, 0, space(vars$name) + 20),
      legend.title = ggplot2::element_text(size = 13), legend.text = ggplot2::element_text(size = 11),
      legend.key.width = ggplot2::unit(28, "pt")
    )
}

#' Taxa at one rank, most abundant first. Unassigned taxa are left out.
taxa_by_abundance <- function(ps, rank) {
  name <- as.character(as(phyloseq::tax_table(ps), "matrix")[, rank])
  name <- sub("^[a-zA-Z]__", "", trimws(name))
  total <- tapply(phyloseq::taxa_sums(ps), name, sum) # drops NA names
  total <- total[nzchar(names(total)) & total > 0]
  names(sort(total, decreasing = TRUE))
}
