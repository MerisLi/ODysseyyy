#' @title Save a plot with predefined dimensions and resolution
#' @description
#' Save a ggplot object with dimensions of 9 × 6 inches and a resolution of 300 dpi.
#' @details
#' Users may save the plotting result as a ggplot object (e.g., `sample_p`) first, then call 
#' `save_plot()` on that object and define the saving path as the filename.
#' @param filename File path and name for the exported plot.
#' @param plot A plot object to save.
#' @return Saves the plot in a standardized format to the designated path.
#' @examples
#' \dontrun{
#' save_plot("/path/plot_name.png", plot = sample_p)
#' }
#' @export
save_plot <- function(filename, plot) {
  ggplot2::ggsave(
    filename = filename,
    plot = plot,
    width = 9,
    height = 6,
    units = "in",
    dpi = 300
  )
}