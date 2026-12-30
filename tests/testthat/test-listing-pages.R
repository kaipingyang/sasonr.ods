# Pages of the listing and OPTIONS CENTER, without the engine.

test_that("listing pages keep the titles and the page marks", {
  lst <- lst_c(lst_title_mark("T"), lst_lines("a"), lst_page_break(), lst_lines("b"))
  pages <- lst_paginate(
    lst,
    list(formdlim = "", linesize = 80L, center = FALSE),
    first = TRUE
  )
  expect_identical(as.character(pages), c("T", "", "a", "\f", "T", "", "b"))
  expect_identical(as.character(lst_text(pages)), c("T", "", "a", "\fT", "", "b"))
  expect_identical(as.character(lst_console(pages)), c("T", "", "a", "", "T", "", "b"))
})

test_that("CENTER moves every listing unit to its own place", {
  expect_identical(
    as.character(lst_center(lst_lines(c("T", "abc")), 10L)),
    c("    T", "   abc")
  )
  expect_identical(
    as.character(lst_center(lst_unit(c("ab", "cd")), 10L)),
    c("    ab", "    cd")
  )
})
