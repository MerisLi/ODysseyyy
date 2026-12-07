
test_that("makekey generates the correct keys", {
  
  input <- tibble::tibble(
    well_ID = c("A1", "A2", "A3", "B1", "B2", "B3"),
    treatment = c(0.1, 0.2, 0.3, 0.1, 0.2, 0.3),
    trial = c("S4", "S4", "S4", "E2", "E2", "E2")
  )
  
  result <- makekey(input)
  
  expected <- tibble::tibble(
    well_ID = c("B1", "B2", "B3", "A1", "A2", "A3"),
    trial = c("E2", "E2", "E2", "S4", "S4", "S4"),
    treatment = factor(
      c(0.1, 0.2, 0.3, 0.1, 0.2, 0.3)
    ),
    reps = c(1, 1, 1, 1, 1, 1),
    keys = factor(
      c("E2_0.1_1", "E2_0.2_1", "E2_0.3_1",
        "S4_0.1_1", "S4_0.2_1", "S4_0.3_1"),
      levels = c("E2_0.1_1", "E2_0.2_1", "E2_0.3_1",
                 "S4_0.1_1", "S4_0.2_1", "S4_0.3_1")
    )
  )
  
  expect_equal(result, expected)
  expect_true(is.factor(result$treatment))
  
})


test_that("makekey stops when required columns are missing", {
  
  input <- tibble::tibble(
    well_ID = c("A1", "A2"),
    treatment = c(0.11, 0.22)
  )
  
  expect_error(
    makekey(input),
    "Missing required columns: trial"
  )
})
