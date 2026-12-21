#' @title Plot summarized bacterial growth curves
#'
#' @description
#' Visualizes mean optical density (OD) over time for different
#' experimental trials and treatments, with optional
#' uncertainty bands and customizable plot appearance.
#'
#' @param data A data frame containing summarized replicate
#'   measurements, typically returned by summarize_replicates().
#' @param error Character string specifying the uncertainty
#'   bands: "none", "sd", "se", or "ci". Defaults to "none".
#' @param time_unit Time unit for the x-axis. One of "hours",
#'   "minutes", or "seconds". Uses the corresponding existing
#'   column in the input data.
#' @param trials Optional vector of trial labels to display.
#'   Defaults to NULL, which displays all trials.
#' @param treatments Optional vector of treatment values to
#'   display. Defaults to NULL, which displays all treatments.
#' @param show_blank Logical indicating whether the sterile controls are displayed.
#' @param title Character string specifying the plot title.
#' @param subtitle Character string specifying the plot subtitle.
#' @param caption Character string specifying the plot caption
#' @param x_label Optional character string specifying the
#'   x-axis label. Defaults to the selected time unit.
#' @param y_label Character string specifying the y-axis label.
#' @param legend_title Character string specifying the legend title.
#' @param show_points Logical indicating whether individual
#'   summarized data points are displayed.
#' @importFrom rlang .data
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
#'   Time_m = c(0, 1, 2),
#'   Time_h = c(0, 0, 0),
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
    title = NULL,
    subtitle = NULL,
    caption = stringr::str_wrap("Growth control ~ 0; Blank ~ NA"),
    x_label = NULL,
    y_label = "Mean OD",
    legend_title = "Treatment",
    show_points = TRUE){
  
  error <- match.arg(error)
  time_unit <- match.arg(time_unit)
  
  time_col <- c(
    hours = "Time_h",
    minutes = "Time_m",
    seconds = "Time_s"
  )
  
  time_col <- unname(time_col[[time_unit]])

  # Validate input data
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }
  
  if (is.null(title) || !nzchar(trimws(title))) {
    warning(
      "No title provided. The plot will be generated without a title.",
      call. = FALSE
    )}
  
  if (is.null(trials)) {
    warning(
      "No trials specified. The plot will be generated using all available trials.",
      call. = FALSE
    )
  }
  
  required_cols <- c(
    "Time_s", "Time_m", "Time_h", "trial", "treatment", "mean_OD"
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
  
  numeric_cols <- c("Time_s", "Time_m", "Time_h", "mean_OD", error_cols)
  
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
    "#E6194B", "#3CB44B", "#4363D8", "#F58231",
    "#911EB4", "#42D4F4", "#F032E6", "#BFEF45",
    "#9A6324", "#FABED4", "#469990", "#DCBEFF",
    "#800000", "#AAFFC3", "#000075", "#FFD8B1"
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
  
  # Remove sterile control if requested
  if (!show_blank) {
    data <- data[!is.na(data$treatment), ]
  }
  
  if (nrow(data) == 0) {
    stop("No data remains after filtering.")
  }
  
  
  if (is.null(x_label)) {
    time_labels <- c(
      hours = "h",
      minutes = "min",
      seconds = "s"
    )
    
    x_label <- paste0("Time (", time_labels[[time_unit]], ")")
  }
  
  # Create the base plot
  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data[[time_col]],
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
  p <- p +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      caption = caption,
      x = x_label,
      y = y_label,
      color = legend_title
    ) +
    ggplot2::scale_color_manual(
      values = palette,
      na.value = "grey50"
    )
  
  # Add fill scale only when error bands are requested
  if (error != "none") {
    p <- p +
      ggplot2::labs(fill = legend_title) +
      ggplot2::scale_fill_manual(
        values = palette,
        na.value = "grey50"
      )
  }
  
  # Apply theme
  p +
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