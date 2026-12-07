
test_that("pivot_and_plot pivots and joins data correctly", {
  
  df_cleaned <- tibble::tibble(
    Time_s = c(0, 3600),
    A1 = c(0.2, 0.3),
    A2 = c(0.4, 0.5),
    A3 = c(0.6, 0.7),
    B1 = c(0.8, 0.9),
    B2 = c(1.0, 1.1),
    B3 = c(1.2, 1.3)
  )
  
  well_reference <- tibble::tibble(
    well_ID = c("A1", "A2", "A3", "B1", "B2", "B3"),
    treatment = c(0.1, 0.1, 0.2, 0.1, 0.2, 0.2),
    trial = c("S4", "S4", "S4", "E2", "E2", "E2")
  )
  
  result <- pivot_and_plot(df_cleaned, well_reference)
  
  expect_s3_class(result, "data.frame")
  
  expect_named(
    result,
    c("Time_h", "Time_m", "Time_s", "well_ID", "OD",
      "trial", "treatment", "reps", "keys", "mean_OD")
  )
  
  expect_equal(nrow(result), 12)
  expect_equal(result$Time_m, c(0, 0, 0,0, 0, 0, 60, 60, 60, 60, 60, 60))
  expect_equal(result$Time_h, c(0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1))
})
