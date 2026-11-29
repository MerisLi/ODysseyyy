#' Plot summarized bacterial growth curves
#'
#' Visualizes mean optical density over time for different
#' experimental trials and treatments, with optional
#' uncertainty bands and customizable plot appearance.
#'
#' @param data A data frame containing summarized replicate
#'   measurements, typically returned by summarize_replicates().
#' @param error Character string specifying the uncertainty
#'   bands: "none", "sd", "se", or "ci". Defaults to "none".
#' @param time_unit Character string specifying the time units:
#'   "hours", "minutes", or "seconds". Defaults to "hours".
#' @param trials Optional vector of trial labels to display.
#'   Defaults to NULL, which displays all trials.
#' @param treatments Optional vector of treatment values to
#'   display. Defaults to NULL, which displays all treatments.
#' @param show_blank Logical indicating whether observations
#'   with missing treatment values are displayed.
#' @param title Character string specifying the plot title.
#' @param x_label Optional character string specifying the
#'   x-axis label. Defaults to the selected time unit.
#' @param y_label Character string specifying the y-axis label.
#' @param legend_title Character string specifying the legend title.
#' @param show_points Logical indicating whether individual
#'   summarized data points are displayed.
#'
#' @return A ggplot object displaying bacterial growth curves
#'   with separate panels for experimental trials.
#'
#' @details
#' Standard deviation and standard error bands are calculated
#' using the mean plus or minus the corresponding statistic.
#' Confidence interval bands use the supplied lower and upper
#' confidence limits. Missing treatment values are treated as
#' blank wells and displayed in gray.
#'
#' @examples
#' example_data <- data.frame(
#'   Time_s = c(0, 3600, 7200),
#'   trial = c("A", "A", "A"),
#'   treatment = c(0, 0, 0),
#'   mean_OD = c(0.1, 0.3, 0.6),
#'   se_OD = c(0.01, 0.02, 0.03)
#' )
#'
#' plot_summary(example_data)
#' plot_summary(example_data, error = "se")
#' plot_summary(example_data, time_unit = "minutes")
#'
#' @seealso [summarize_replicates()]
#' @export
plot_summary <- function(
    data,
    error = c("none", "sd", "se", "ci"),
    time_unit = c("hours", "minutes", "seconds"),
    trials = NULL,
    treatments = NULL,
    show_blank = TRUE,
    title = "Bacterial Growth Curves",
    x_label = NULL,
    y_label = "Mean Optical Density",
    legend_title = "Treatment",
    show_points = TRUE) {
  
  error <- match.arg(error)
  time_unit <- match.arg(time_unit)
  
  # Validate input data
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }
  
  required_cols <- c(
    "Time_s", "trial", "treatment", "mean_OD"
  )
  
  error_cols <- switch(
    error,
    none = character(0),
    sd = "sd_OD",
    se = "se_OD",
    ci = c("ci_lower", "ci_upper")
  )
  
  required_cols <- c(required_cols, error_cols)
  
  missing_cols <- setdiff(required_cols, names(data))
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  numeric_cols <- c("Time_s", "mean_OD", error_cols)
  
  for (col in numeric_cols) {
    if (!is.numeric(data[[col]])) {
      stop(col, " must be numeric.")
    }
  }
  
  if (!is.logical(show_blank) ||
      length(show_blank) != 1 ||
      is.na(show_blank)) {
    stop("show_blank must be TRUE or FALSE.")
  }
  
  if (!is.logical(show_points) ||
      length(show_points) != 1 ||
      is.na(show_points)) {
    stop("show_points must be TRUE or FALSE.")
  }
  
  # Define a high-contrast color palette
  palette <- c(
    "#0072B2",
    "#D55E00",
    "#009E73",
    "#CC79A7",
    "#E69F00",
    "#6A3D9A",
    "#56B4E9",
    "#A65628",
    "#E41A1C",
    "#1B7837",
    "#252525"
  )
  
  data$treatment <- factor(data$treatment)
  
  n_treatments <- nlevels(data$treatment)
  
  if (n_treatments > length(palette)) {
    palette <- grDevices::colorRampPalette(palette)(
      n_treatments
    )
  }
  
  # Assign colors before filtering
  palette <- stats::setNames(
    palette[seq_len(n_treatments)],
    levels(data$treatment)
  )
  
  # Filter selected trials
  if (!is.null(trials)) {
    data <- data[data$trial %in% trials, ]
  }
  
  # Filter selected treatments
  if (!is.null(treatments)) {
    data <- data[
      data$treatment %in% treatments |
        is.na(data$treatment),
    ]
  }
  
  # Remove blank wells if requested
  if (!show_blank) {
    data <- data[!is.na(data$treatment), ]
  }
  
  if (nrow(data) == 0) {
    stop("No data remains after filtering.")
  }
  
  # Convert time units
  divisor <- switch(
    time_unit,
    hours = 3600,
    minutes = 60,
    seconds = 1
  )
  
  if (is.null(x_label)) {
    x_label <- paste0("Time (", time_unit, ")")
  }
  
  # Create the base plot
  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = Time_s / divisor,
      y = mean_OD,
      color = treatment,
      group = treatment
    )
  )
  
  # Add standard deviation bands
  if (error == "sd") {
    p <- p + ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = mean_OD - sd_OD,
        ymax = mean_OD + sd_OD,
        fill = treatment
      ),
      alpha = 0.15,
      color = NA
    )
  }
  
  # Add standard error bands
  if (error == "se") {
    p <- p + ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = mean_OD - se_OD,
        ymax = mean_OD + se_OD,
        fill = treatment
      ),
      alpha = 0.15,
      color = NA
    )
  }
  
  # Add confidence interval bands
  if (error == "ci") {
    p <- p + ggplot2::geom_ribbon(
      ggplot2::aes(
        ymin = ci_lower,
        ymax = ci_upper,
        fill = treatment
      ),
      alpha = 0.15,
      color = NA
    )
  }
  
  # Add growth curves
  p <- p + ggplot2::geom_line(linewidth = 0.8)
  
  # Add optional data points
  if (show_points) {
    p <- p + ggplot2::geom_point(size = 1)
  }
  
  # Customize plot appearance
  p +
    ggplot2::facet_wrap(~trial) +
    ggplot2::labs(
      title = title,
      x = x_label,
      y = y_label,
      color = legend_title,
      fill = legend_title
    ) +
    ggplot2::scale_color_manual(
      values = palette,
      na.value = "grey50"
    ) +
    ggplot2::scale_fill_manual(
      values = palette,
      na.value = "grey50"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        face = "bold",
        size = 14
      ),
      axis.title = ggplot2::element_text(size = 12),
      strip.text = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}