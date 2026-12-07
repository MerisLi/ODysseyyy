sample_data <- tibble::tibble(
    Time_s = rep(c(0, 60, 120), 2),
    Time_m = rep(c(0, 1, 2), 2),
    Time_h = rep(c(0, 0, 0), 2),
    trial = rep(c("S4", "E2"), each = 3),
    treatment = factor(rep(c(0.1, 0.2, NA), 2)),
    mean_OD = c(0.2, 0.4, 0.05, 0.3, 0.5, 0.06),
    sd_OD = rep(0.02, 6),
    se_OD = rep(0.01, 6),
    ci_lower = c(0.16, 0.36, 0.03, 0.26, 0.46, 0.04),
    ci_upper = c(0.24, 0.44, 0.07, 0.34, 0.54, 0.08)
  )


test_that("plot_summary returns a ggplot with correct labels", {
  
  p <- plot_summary(
    sample_data,
    title = "Growth curve",
    time_unit = "minutes",
    trials = "S4"
  )
  
  expect_s3_class(p, "ggplot")
  expect_equal(p$labels$title, "Growth curve")
  expect_equal(p$labels$y, "Mean OD")
  expect_equal(p$labels$x, "Time (min)")
  
})


test_that("plot_summary validates input and required columns", {
  df <- make_summary_data()
  
  expect_error(
    plot_summary(list()),
    "Input must be a data frame"
  )
  
  expect_error(
    plot_summary(dplyr::select(df, -mean_OD), title = "Test", trials = "S4"),
    "Missing required columns: mean_OD"
  )
  
  expect_error(
    plot_summary(dplyr::mutate(df, Time_s = as.character(Time_s)),
                 title = "Test", trials = "S4"),
    "Time_s must be numeric"
  )
  
  expect_error(
    plot_summary(df, trials = "X", title = "Test"),
    "No data remains after filtering"
  )
})