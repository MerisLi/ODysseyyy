#' @title Summarize replicate optical density measurements
#'
#' @description
#' Calculates descriptive statistics for optical density (OD)
#' measurements grouped by time, experimental trial, and treatment.
#'
#' @param data A data frame containing Time_s, Time_m, Time_h,
#'   trial, treatment, and numeric OD columns.
#'
#' @return A tibble containing the number of valid replicates,
#'   mean, minimum, maximum, standard deviation, standard error,
#'   coefficient of variation (percent), and 95% confidence limits
#'   for each experimental group.
#'
#' @details Missing OD measurements are excluded from calculations.
#'   Missing treatment values are retained to preserve blank controls.
#'   Statistics requiring multiple replicates return NA when fewer
#'   than two valid measurements are available. Confidence intervals
#'   use Student's t-distribution and assume independent replicates.
#'
#' @examples
#' example_data <- data.frame(
#'   Time_s = c(0, 3600, 7200),
#'   Time_m = c(0, 60, 120),
#'   Time_h = c(0, 1, 2),
#'   trial = c("F", "F", "F"),
#'   treatment = c(0, 0, 0),
#'   OD = c(0.10, 0.12, 0.14)
#' )
#' summarize_replicates(example_data)
#'
#' @export
summarize_replicates <- function(data) {
  
  # Check that the input is a data frame
  if (!is.data.frame(data)) {
    stop("Input must be a data frame.")
  }
  
  # Check for required columns
  required_cols <- c("Time_s", "Time_m", "Time_h", "trial", "treatment", "OD")
  
  if (!all(required_cols %in% names(data))) {
    stop("Input is missing required columns.")
  }
  
  # Check that OD is numeric
  if (!is.numeric(data$OD)) {
    stop("OD must be numeric.")
  }
  
  # Calculate summary statistics
  data |>
    dplyr::group_by(Time_h, trial, treatment) |>
    dplyr::summarise(
      Time_m = dplyr::first(Time_m),
      Time_s = dplyr::first(Time_s),
      n = sum(!is.na(OD)),
      mean_OD = if (n > 0) mean(OD, na.rm = TRUE) else NA_real_,
      min_OD = if (n > 0) min(OD, na.rm = TRUE) else NA_real_,
      max_OD = if (n > 0) max(OD, na.rm = TRUE) else NA_real_,
      sd_OD = if (n > 1) stats::sd(OD, na.rm = TRUE) else NA_real_,
      se_OD = if (n > 1) sd_OD / sqrt(n) else NA_real_,
      cv_OD = if (n > 1 && mean_OD > 0) {
        (sd_OD / mean_OD) * 100
      } else {
        NA_real_
      },
      ci_lower = if (n > 1) {
        mean_OD - stats::qt(0.975, n - 1) * se_OD
      } else {
        NA_real_
      },
      ci_upper = if (n > 1) {
        mean_OD + stats::qt(0.975, n - 1) * se_OD
      } else {
        NA_real_
      },
      .groups = "drop"
    )
}