#' @title Clean up the new TECAN output
#' @description
#' This function is designed to clean-up the output of \strong{TECAN}
#' * Adjusts time stamps to maintain continuity across consecutive measurements
#' * Standardizes the column names of the original spreadsheet.
#' * For output of the new TECAN: combines measurements from multiple kinetic runs into a single continuous dataframe by stacking the input dataframes in their original order.
#' * Converts overflow readings ("OVER") to `NA`.
#' * Detects abnormal OD spikes (increases greater than 1.0 between consecutive measurements), marks subsequent readings in affected
#' @param output A \strong{list} of dataframes containing measurements from a series of kinetic cycles, ordered by measurement sequence, 
#' or a \strong{single dataframe} containing the raw output of the old TECAN.
#' @returns A dataframe containing the all measurements, with standardized time stamps - `Time_s`and the well ID columns.
#' Overflow readings and measurements following detected abnormal OD spikes are represented as `NA`.
#' @examples
#' #If calling the function on new TECAN data:
#' data("NewTECAN_rawOutput_List")
#' df_NEW <- cleaner_T(NewTECAN_rawOutput_List)
#' str(df_NEW)
#' 
#' #If calling the function on old TECAN data:
#' data("OldTECAN_rawOutput")
#' cleaned_OLD <- cleaner_T(OldTECAN_rawOutput)
#' str(cleaned_OLD)
#' @export
cleaner_T <- function(output) {
  
  if (is.data.frame(output)) {
    
    is_new <- any(stringr::str_detect(names(output), "^Cycle")) &&
      any(stringr::str_detect(names(output), "^Time"))
    
    if (is_new) {
      df <- clean_col(output)
      df <- dplyr::select(df, -dplyr::any_of(c("Cycle", "Temp")))
      
    } else {
      cols <- names(output)
      cols[1] <- "Time_s"
      
      df <- dplyr::as_tibble(output)
      names(df) <- cols
      
      df$Time_s <- stringr::str_remove(df$Time_s, "s")
    }
    
  } else if (is.list(output)) {
    cleaned_list <- purrr::map(output, clean_col)
    df <- dplyr::bind_rows(cleaned_list)
    df <- df[, !names(df) %in% c("Cycle", "Temp")]
    
  } else {
    stop("Input must be a dataframe or a list of dataframes.")
  }
  
  df$Time_s <- as.numeric(df$Time_s)
  
  df <- df[, !vapply(
    df,
    \(x) all(is.na(x) | trimws(as.character(x)) == ""),
    logical(1)
  )]
  
  df <- df |>
    dplyr::mutate(dplyr::across(
      -Time_s,
      \(x) as.numeric(dplyr::na_if(
        as.character(x), "OVER"
      ))
    ))
  
  od_cols <- setdiff(names(df), "Time_s")
  
  spike_info <- purrr::map(od_cols, \(col) {
    
    values <- df[[col]]
    
    jumps <- which(
      !is.na(values[-1]) &
        !is.na(values[-length(values)]) &
        diff(values) > 1.0
    ) + 1
    
    if (length(jumps) > 0) {
      list(
        well = col,
        first_spike = min(jumps)
      )
    } else {
      NULL
    }
    
  })
  
  spike_info <- purrr::compact(spike_info)
  
  if (length(spike_info) > 0) {
    
    for (spike in spike_info) {
      
      col <- spike$well
      first_spike <- spike$first_spike
      
      df[[col]][first_spike:nrow(df)] <- NA_real_
    }
    
    warning(
      "Abnormal OD spikes detected and corrected.\n",
      "Affected wells: ",
      paste(purrr::map_chr(spike_info, "well"),
            collapse = ", "),
      "\nData from the first detected spike onward ",
      "have been marked as NA.",
      call. = FALSE
    )
  }
  
  if (nrow(df) >= 3) {
    
    time_adj <- 0
    index <- NULL
    
    for (i in 2:nrow(df)) {
      
      if (df$Time_s[i] < df$Time_s[i-1]) {
        time_adj <- df$Time_s[i-1] + 
          (df$Time_s[i-1] - df$Time_s[i-2])
        
        index <- i
        break
      }
    }
    
    if (!is.null(index)) {
      df$Time_s[index:nrow(df)] <- 
        df$Time_s[index:nrow(df)] + time_adj
    }
  }
  
  return(df)
}