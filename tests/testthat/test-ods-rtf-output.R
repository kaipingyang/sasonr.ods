# The RTF renderer of one render table, without the engine.

test_that("a render table becomes a heading row and a data row in RTF", {
  m <- new_sasonr_render_table(
    nhead = 1L,
    nrowhead = 0L,
    cells = render_cells(
      r0 = c(1L, 2L),
      c0 = c(1L, 1L),
      c1 = c(1L, 1L),
      part = c("head", "body"),
      element = c("Header", "Data"),
      style = NA_integer_
    ),
    lines = c("Head", "Value"),
    rows = render_rows(2L, part = c("head", "body"), header = c(TRUE, FALSE)),
    cols = render_cols(1L),
    split = "print",
    frame = "print"
  )
  out <- sasonr.ods:::rtf_print_table(m, ods_style("RTF"))
  expect_true(any(grepl("{Head\\cell}", out, fixed = TRUE)))
  expect_true(any(grepl("{Value\\cell}", out, fixed = TRUE)))
  expect_identical(sum(grepl("\\trhdr", out, fixed = TRUE)), 1L)
  expect_identical(sum(grepl("{\\row}", out, fixed = TRUE)), 2L)
})
