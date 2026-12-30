# Pure output tests moved from core tests/testthat/test-ods-rtf-titles.R.

test_that("title runs split the text around every field", {
  r <- rtf_inline_runs(1L, 1L, "l", strrep("x ^{thispage} ", 50), "^", "TITLE")
  expect_identical(sum(r$kind == "field"), 50L)
  expect_s3_class(
    validate_sasonr_render_doc(new_sasonr_render_doc(titles = r)),
    "sasonr_render_doc"
  )
})
