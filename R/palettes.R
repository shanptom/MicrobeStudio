# One colour palette for every plot in the app.

# `base`: group colours. `diverging`: negative and positive ends (correlations).
app_palettes <- list(
  okabe = list(label = "Colour-blind safe", diverging = c("#D55E00", "#0072B2"),
    base = c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#56B4E9", "#CC79A7", "#F0E442")),
  tableau = list(label = "Tableau", diverging = c("#E15759", "#4E79A7"),
    base = c("#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F", "#EDC948", "#B07AA1", "#FF9DA7", "#9C755F")),
  bright = list(label = "Bright", diverging = c("#E41A1C", "#377EB8"),
    base = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00", "#A65628", "#F781BF")),
  dark = list(label = "Dark", diverging = c("#D95F02", "#7570B3"),
    base = c("#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D")),
  soft = list(label = "Soft", diverging = c("#FC8D62", "#66C2A5"),
    base = c("#66C2A5", "#FC8D62", "#8DA0CB", "#E78AC3", "#A6D854", "#FFD92F", "#E5C494")),
  viridis = list(label = "Viridis", diverging = c("#FDE725", "#440154"),
    ramp = c("#440154", "#414487", "#2A788E", "#22A884", "#7AD151", "#FDE725")),
  grey = list(label = "Greyscale (print)", diverging = c("#E0E0E0", "#1A1A1A"), ramp = c("#1A1A1A", "#D0D0D0"))
)

# Levels that mean "nothing to highlight" stay grey in every palette
neutral_levels <- c("Others", ">= 0.05")

#' `n` distinct colours from a palette. Past the base colours, lighter and then
#' darker versions are used, which stay easier to tell apart than blends.
palette_colours <- function(name, n) {
  pal <- app_palettes[[name]]
  if (n < 1) return(character(0))
  if (!is.null(pal$ramp)) return(grDevices::colorRampPalette(pal$ramp)(n))
  mix <- function(cols, with, amount) {
    m <- grDevices::col2rgb(cols) * (1 - amount) + as.vector(grDevices::col2rgb(with)) * amount
    grDevices::rgb(t(round(m)), maxColorValue = 255)
  }
  all <- c(pal$base, mix(pal$base, "white", 0.5), mix(pal$base, "black", 0.4))
  if (n <= length(all)) all[seq_len(n)] else grDevices::colorRampPalette(all)(n)
}

#' Recolour a finished ggplot, keeping its labels, legends and breaks.
#' Unknown names (such as "original") leave the plot as it is.
apply_palette <- function(p, name) {
  if (is.null(name) || !name %in% names(app_palettes) || !inherits(p, "ggplot")) return(p)
  pal <- app_palettes[[name]]
  built <- ggplot2::ggplot_build(p)$plot$scales
  for (aes in c("colour", "fill")) {
    sc <- built$get_scales(aes)
    if (is.null(sc) || inherits(sc, c("ScaleDiscreteIdentity", "ScaleContinuousIdentity"))) next
    limits <- sc$get_limits()
    new <- sc$clone()
    new$n.breaks.cache <- NULL # the clone would otherwise reuse the old colours
    new$palette.cache <- NULL
    if (sc$is_discrete()) {
      neutral <- limits %in% neutral_levels
      cols <- rep("#A6A6A6", length(limits))
      cols[!neutral] <- palette_colours(name, sum(!neutral))
      new$palette <- local({ cols <- cols; function(n) cols[seq_len(n)] })
    } else {
      plain <- identical(sc$get_transformation()$name, "identity")
      if (plain && limits[1] < 0 && limits[2] > 0 && aes == "fill") {
        stops <- c(pal$diverging[1], if (is.null(pal$ramp)) "#F7F7F7", pal$diverging[2])
        if (name == "viridis") stops <- rev(pal$ramp)
        new$rescaler <- function(x, to = c(0, 1), from = range(x, na.rm = TRUE)) scales::rescale_mid(x, to, from, mid = 0)
      } else if (!is.null(pal$ramp)) {
        stops <- rev(pal$ramp)
      } else if (aes == "fill") {
        stops <- c("#F7F7F7", pal$base[1])
      } else {
        stops <- pal$diverging # points need both ends visible on white
      }
      new$palette <- scales::pal_gradient_n(stops)
    }
    p <- suppressMessages(p + new)
  }
  p
}

#' Selectize renderer that shows each palette's colours next to its name.
palette_menu_js <- function() {
  swatch <- vapply(names(app_palettes), function(n) {
    paste0('"', n, '":["', paste(palette_colours(n, 6), collapse = '","'), '"]')
  }, "")
  sprintf("(function(){var c={%s};function row(k){return function(d,esc){return '<div class=\"'+k+'\">'+(c[d.value]||[]).map(function(x){return '<span class=\"palette-dot\" style=\"background:'+x+'\"></span>'}).join('')+' '+esc(d.label)+'</div>'}}return {option:row('option'),item:row('item')}})()",
    paste(swatch, collapse = ","))
}
