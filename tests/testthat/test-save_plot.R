test_that("save_plot saves a plot successfully", {
  p <- ggplot2::ggplot(
    data.frame(x = 1:3, y = 1:3),
    ggplot2::aes(x, y)
  ) +
    ggplot2::geom_point()
  
  temp_file <- tempfile(fileext = ".png")
  
  save_plot(temp_file, p)
  
  expect_true(file.exists(temp_file))
  expect_gt(file.info(temp_file)$size, 0)
  
  unlink(temp_file)
})