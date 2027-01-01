# Tests for the sas_listing return class and its print method.

sl_test_tbl <- function() {
  d <- data.frame(grp = c("a", "b"), x = c(1.5, 2.5))
  attr(d$x, "label") <- "Value"
  sas_ods_table(d, name = "Summary", label = "Summary statistics")
}

test_that("sas_ods_listing returns a sas_listing character vector on every return path", {
  tbl <- sl_test_tbl()
  expected <- c("", "grp    Value", "", " a      1.5", " b      2.5")

  x <- sas_ods_listing(tbl)
  expect_s3_class(x, "sas_listing")
  expect_identical(class(x), c("sas_listing", "character"))
  expect_true(is.character(x))
  expect_identical(as.character(x), expected)
  expect_identical(unclass(x), expected)

  x_list <- sas_ods_listing(list(tbl))
  x_o <- sas_ods_listing(sas_ods(tbl))
  expect_s3_class(x_list, "sas_listing")
  expect_s3_class(x_o, "sas_listing")
  expect_identical(as.character(x_list), expected)
  expect_identical(as.character(x_o), expected)
  expect_identical(x_list, x)
  expect_identical(x_o, x)

  # file = writes bare lines and returns the sas_listing invisibly
  f <- withr::local_tempfile(fileext = ".txt")
  res <- withVisible(sas_ods_listing(tbl, file = f))
  expect_false(res$visible)
  expect_s3_class(res$value, "sas_listing")
  expect_identical(as.character(res$value), expected)
  expect_identical(readLines(f, warn = FALSE), expected)

  # plain character vector operations still work
  expect_identical(paste(x, collapse = "\n"), paste(expected, collapse = "\n"))
  expect_identical(length(x), length(expected))
  expect_identical(unlist(list(x)), expected)
})

test_that("print.sas_listing writes lines without indices or quotes and returns invisibly", {
  x <- sas_ods_listing(sl_test_tbl())
  expect_output(print(x), "grp    Value", fixed = TRUE)
  expect_invisible(print(x))
  captured <- capture.output(print(x))
  expect_false(any(grepl("[1]", captured, fixed = TRUE)))
  expect_false(any(grepl("\"", captured, fixed = TRUE)))
  expect_identical(captured, as.character(x))
  expect_identical(paste(captured, collapse = "\n"), paste(as.character(x), collapse = "\n"))
})

test_that("print.sas_listing on an empty sas_listing emits no stray output", {
  z <- sas_ods_listing(sas_ods(list()))
  expect_s3_class(z, "sas_listing")
  expect_length(z, 0L)
  expect_identical(as.character(z), character())
  expect_identical(capture.output(print(z)), character())
  expect_invisible(print(z))
})
