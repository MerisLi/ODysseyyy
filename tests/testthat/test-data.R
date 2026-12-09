test_that("NewTECAN_rawOutput_List has the expected structure", {
  expect_type(NewTECAN_rawOutput_List, "list")
  expect_length(NewTECAN_rawOutput_List, 2)
  
  expect_s3_class(NewTECAN_rawOutput_List[[1]], "tbl_df")
  expect_s3_class(NewTECAN_rawOutput_List[[2]], "tbl_df")
  
  expect_equal(dim(NewTECAN_rawOutput_List[[1]]), c(90, 75))
  expect_equal(dim(NewTECAN_rawOutput_List[[2]]), c(180, 75))
})


test_that("OldTECAN_rawOutput has the expected structure", {
  expect_s3_class(OldTECAN_rawOutput, "tbl_df")
  expect_equal(dim(OldTECAN_rawOutput), c(272, 73))
})


test_that("well_reference has the expected structure", {
  expect_s3_class(well_reference, "tbl_df")
  expect_equal(dim(well_reference), c(72, 3))
})