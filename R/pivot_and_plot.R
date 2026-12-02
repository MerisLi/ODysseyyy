#' @title Joins and graphs cleaned datasets from TECAN output 
#' @description
#' This function is designed to pivot longer the \strong{combined} dataframe so it can be easily plotted on a graph, with `Time [s]` as the x axis
#' and `OD` as the y axis.
#' @importFrom tidyr pivot_longer
#' @importFrom stats na.omit
#' @importFrom dplyr full_join mutate group_by summarise 
#' @importFrom ggplot2 ggplot aes geom_point scale_color_viridis_d facet_wrap
#' @importFrom rlang .data
#' @param combined_df,well_reference A combined dataframe containing measurements from initial 1.5 hour growth and overnight growth
#' and a dataframe that has references to what is in each well.
#' @returns A dataframe that has been pivoted longer, containing the combined measurements, with standardized 
#' column names (`Time_m`, `well_ID`, `OD`, `treatment`, `trial`, etc.) as well as an initial dot plot of the
#' different trials and averages the experimental replicates.
#' @export


pivot_and_plot <- function(combined_df, well_reference) {
  
  key <- makekey(well_reference)
  
  long_df <- tidyr::pivot_longer(combined_df, cols = -1, names_to = "well_ID", values_to = "OD")
  
  df_with_key <- dplyr::full_join(long_df, key)
  df_with_key <- df_with_key |>
    stats::na.omit() |>
    dplyr::mutate(Time_m = round(Time_s/60,1),
                  Time_h = round(Time_m/60,1)) |>
    dplyr::group_by(Time_m, treatment, trial) |>
    dplyr::summarise(OD_average = mean(OD))
  
  rough_plot <- ggplot2::ggplot(df_with_key, 
                                ggplot2::aes(x = Time_m, y = OD_average, color = treatment)) +
    ggplot2::geom_point() +
    ggplot2::scale_color_viridis_d(option = "turbo") +
    ggplot2::facet_wrap(~trial)
  
  print(rough_plot)
  df_with_key <<- dplyr::full_join(long_df, key) |>
    stats::na.omit() |>
    dplyr::mutate(Time_m = round(Time_s/60,1),
                  Time_h = round(Time_m/60,1))

}
