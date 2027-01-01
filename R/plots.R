# Write any plot object to a PDF. ggplots, microeco plots and ggcor plots all
# need an explicit print() inside a function; without it the PDF is blank.
save_plot_pdf <- function(file, plot, width = 10, height = 8) {
  force(plot) # compute first, so a failure never leaves a half-written PDF
  grDevices::pdf(file, width = width, height = height)
  on.exit(grDevices::dev.off())
  print(plot)
  invisible(file)
}
