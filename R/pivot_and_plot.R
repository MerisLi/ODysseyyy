#' @title Joins and graphs cleaned datasets from TECAN output 
#' @description
#' This function is designed to pivot longer the \strong{combined} dataframe so it can be easily plotted on a graph, with `Time [s]` as the x axis
#' and `OD` as the y axis.
#' @importFrom tidyr pivot_longer
#' @importFrom stats na.omit
#' @importFrom dplyr full_join mutate group_by summarise 
#' @importFrom ggplot2 ggplot aes geom_point scale_color_viridis_d facet_wrap
#' @importFrom rlang .data
#' @importFrom stringr str_wrap
#' @importFrom tidyselect everything
#' @param df_cleaned,well_reference A combined dataframe containing measurements from initial 1.5 hour growth and overnight growth
#' and a dataframe that has references to what is in each well.
#' @returns A dataframe that has been pivoted longer, containing the combined measurements, with standardized 
#' column names (`Time_h`, `well_ID`, `OD`, `treatment`, `trial`, etc.) as well as an initial dot plot of the
#' different trials and averages the experimental replicates.
#' @examples
#' data("NewTECAN_rawOutput_List")
#' data("well_reference")
#' df_cleaned <- cleaner_T(NewTECAN_rawOutput_List)
#' pivot_and_plot(df_cleaned, well_reference)
#' @export


pivot_and_plot <- function(df_cleaned, well_reference) {
  
  key <- makekey(well_reference)
  
  long_df <- tidyr::pivot_longer(df_cleaned, cols = -1, names_to = "well_ID", values_to = "OD")
  
  df_with_key <- dplyr::full_join(long_df, key, by = "well_ID")
  df_with_key <- df_with_key |>
    dplyr::mutate(Time_m = round(Time_s/60,1),
                  Time_h = round(Time_m/60,1)) |>
    dplyr::group_by(Time_s, trial, treatment) |>
    dplyr::mutate(mean_OD = mean(OD, na.rm = TRUE)) |>
    select(Time_h, Time_m, tidyselect::everything())
  
  rough_plot <- ggplot2::ggplot(df_with_key, 
                                ggplot2::aes(x = Time_m, y = mean_OD, color = treatment)) +
    ggplot2::geom_point() +
    ggplot2::geom_line() +
    ggplot2::scale_color_viridis_d(option = "turbo",
                                   na.value = "grey50") +
    ggplot2::facet_wrap(~ trial)+
    ggplot2:: labs(
     title="Snapshot",
     x="Time: min",
     y="Mean OD",
     color="Treatments",
     caption = stringr::str_wrap("Growth control ~ 0; Blank ~ NA")
    )
  
  print(rough_plot)
  return(df_with_key)
}
