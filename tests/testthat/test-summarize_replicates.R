test_that("summarize_replicates calculates summary statistics correctly", {
  sample_data <- data.frame(
    Time_s = c(0, 3600, 7200),
    Time_m = c(0, 60, 120),
    Time_h = c(0, 1, 2),
    trial = c("F", "F", "F"),
    treatment = c(0, 0, 0),
    OD = c(0.10, 0.12, 0.14)
  )
  
  result <- summarize_replicates(sample_data)
  
  expect_equal(nrow(result), 3)
  expect_equal(result$n, c(1, 1, 1))
  expect_equal(result$mean_OD, c(0.10, 0.12, 0.14))
  expect_equal(result$min_OD, c(0.10, 0.12, 0.14))
  expect_equal(result$max_OD, c(0.10, 0.12, 0.14))
  
  expect_true(all(is.na(result$sd_OD)))
  expect_true(all(is.na(result$se_OD)))
  expect_true(all(is.na(result$cv_OD)))
  expect_true(all(is.na(result$ci_lower)))
  expect_true(all(is.na(result$ci_upper)))
})