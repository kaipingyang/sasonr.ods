# Pure output tests moved from core tests/testthat/test-ods-html-align.R.

test_that("html_align() writes the style element and the justification", {
  expect_identical(html_align("header", "r b"), c("sas-header", "sas-r", "sas-b"))
  expect_identical(html_align("data"), "sas-data")
  expect_error(html_align("data", "x"), class = "sasonr_internal_error")
})

test_that("the style sheet maps the classes to the alignment and the colours", {
  css <- paste(readLines(system.file("css", "sasonr.css", package = "sasonr.ods")), collapse = "\n")
  rules <- c(
    ".sasonr-output table.sas-table .sas-l { text-align: left; }",
    ".sasonr-output table.sas-table .sas-c { text-align: center; }",
    ".sasonr-output table.sas-table .sas-r { text-align: right; }",
    ".sasonr-output table.sas-table .sas-t { vertical-align: top; }",
    ".sasonr-output table.sas-table .sas-m { vertical-align: middle; }",
    ".sasonr-output table.sas-table .sas-b { vertical-align: bottom; }",
    "background-color: #edf2f9; border-color: #b0b7bb; }",
    ".sasonr-output .sas-center table.sas-table, .sasonr-output .sas-center table.sas-layout { margin-left: auto; margin-right: auto; }"
  )
  for (rule in rules) {
    expect_match(css, rule, fixed = TRUE)
  }
  # a cell is top-aligned unless its class says otherwise
  expect_match(css, "text-align: left; vertical-align: top; }", fixed = TRUE)
  expect_no_match(css, "font-style: italic", fixed = TRUE)
})
