skip_if_no_app()

test_that("the Data sidebar shows the logo above the file input", {
  html <- as.character(app_ui(NULL))
  logo <- regexpr('<img src="www/logo.png" alt="singlehit logo"', html, fixed = TRUE)
  file_input <- regexpr('id="upload-file"', html, fixed = TRUE)
  expect_gt(logo, 0)
  expect_gt(file_input, logo)
})

test_that("the app ships its logo and favicon", {
  expect_true(file.exists(system.file("app", "www", "logo.png", package = "singlehit")))
  expect_true(file.exists(system.file("app", "www", "favicon.ico", package = "singlehit")))
})
