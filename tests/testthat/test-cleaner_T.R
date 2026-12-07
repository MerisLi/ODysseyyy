test_that("Test cleaner_T with a dataframe of new TECAN output", {
  
  input <- data.frame(
    `Cycle Nr.` = 1:5,
    `Time [s]` = c(0, 60, 120, 0, 60),
    `Temp. [°C]` = rep(37, 5),
    A1 = c(0.1, 0.2, 0.3, 0.4, 0.5),
    check.names = FALSE
  )
  
  result <- cleaner_T(input)
  
  expect_s3_class(result, "data.frame")
  expect_named(result, c("Time_s", "A1"))
  expect_type(result$Time_s, "double")
  expect_equal(result$Time_s, c(0, 60, 120, 180, 240))
})


test_that("Test cleaner_T with a list of new TECAN output", {
  
  input <- list(
    
    data.frame(
      `Cycle Nr.` = 1:3,
      `Time [s]` = c(0, 60, 120),
      `Temp. [°C]` = rep(37, 3),
      A1 = c(0.1, 0.2, 0.3),
      check.names = FALSE
    ),
    
    data.frame(
      `Cycle Nr.` = 1:2,
      `Time [s]` = c(0, 60),
      `Temp. [°C]` = rep(37, 2),
      A1 = c(0.4, 0.5),
      check.names = FALSE
    )
  )
  
  result <- cleaner_T(input)
  
  expect_s3_class(result, "data.frame")
  expect_named(result, c("Time_s", "A1"))
  expect_equal(nrow(result), 5)
  expect_equal(result$Time_s, c(0, 60, 120, 180, 240))
})



test_that("Test cleaner_T with a dataframe from old TECAN output", {
  
  input <- data.frame(
    Time = c("0s", "60s", "120s"),
    A1 = c(0.1, 0.2, 0.3))
  
  result <- cleaner_T(input)
  
  expect_s3_class(result, "data.frame")
  expect_named(result, c("Time_s", "A1"))
  expect_type(result$Time_s, "double")
  expect_equal(result$Time_s, c(0, 60, 120))
})