# The HTML grid renderer, without the engine.

test_that("a grid renders headers and data cells and escapes cell text", {
  cells <- list(
    list(r0 = 1L, r1 = 1L, c0 = 1L, c1 = 1L, text = "Head", kind = "header", align = "l"),
    list(r0 = 2L, r1 = 2L, c0 = 1L, c1 = 1L, text = "<b>", kind = "data", align = "r")
  )
  html <- paste(render_html_grid(cells, 2L, 1L, "Example"), collapse = "\n")
  expect_match(html, '<table class="sas-table" summary="Example">', fixed = TRUE)
  expect_match(html, '<th class="sas-header sas-l" scope="col">Head</th>', fixed = TRUE)
  expect_match(html, '<td class="sas-data sas-r">&lt;b&gt;</td>', fixed = TRUE)
})
