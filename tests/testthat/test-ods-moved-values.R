# Value tests of ODS layout/render helpers moved from the core test suite
# (spec 23 section 15: execution values tested in the package computing them).

test_that("the render-table and renderer entry points draw HTML and RTF", {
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
  expect_s3_class(validate_sasonr_render_table(m), "sasonr_render_table")
  html <- paste(
    render_html_grid(
      list(list(
        r0 = 1L,
        r1 = 1L,
        c0 = 1L,
        c1 = 1L,
        text = "Head",
        kind = "header",
        align = "l"
      )),
      1L,
      1L,
      "Example"
    ),
    collapse = "\n"
  )
  expect_true(grepl('<th class="sas-header sas-l" scope="col">Head</th>', html, fixed = TRUE))
  out <- list(list(
    proc = "Print",
    titles = character(),
    footnotes = character(),
    title_segs = list(),
    footnote_segs = list(),
    nocenter = TRUE,
    center = FALSE,
    escapechar = "",
    tables = list(list(
      template = "base.print",
      by = NULL,
      table = NULL,
      render = m
    ))
  ))
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  rtf_write_document(out, f, bodytitle = FALSE)
  rtf <- readLines(f)
  expect_true(any(grepl("{Value\\cell}", rtf, fixed = TRUE)))
  expect_identical(sum(grepl("\\trhdr", rtf, fixed = TRUE)), 1L)
})

test_that("headings break at SPLIT= and at the column width", {
  expect_identical(
    report_heading_lines("Long heading here", 3L, "/", 1L),
    c("Lon", "g", "hea", "din", "g", "her", "e")
  )
  expect_identical(
    report_heading_lines("Long/Heading", 9L, "/", 1L),
    c("Long", "Heading")
  )
  expect_error(
    report_heading_lines("a b c", 3L, "/", 1L),
    class = "sasonr_unsupported"
  )
})

test_that("moved report layout model is valid and renders its listing lines", {
  ft <- b4_fixture_tables()
  tb <- ft$report
  m <- layout_report(tb, "listing")
  expect_silent(validate_sasonr_render_table(m))
  expect_true(all(m$cols$space >= 0L))
  a <- ods_table_get(tb, "report")
  expect_identical(
    as.character(report_listing_render(m, 132L, Inf, a$line, 0L, NA_integer_)),
    b4_expected_listing()$report
  )
})

test_that("FLOW breaks at the last blank among the first WIDTH characters", {
  w <- function(x, n, split = "/") {
    report_flow_lines(x, n, split, NULL)[[1L]]
  }
  expect_identical(w("short", 10L), "short")
  expect_identical(w("0123456789", 10L), "0123456789")
  expect_identical(w("exactly ten", 10L), c("exactly", "ten"))
  expect_identical(w("Skin and subcutaneous", 8L), c("Skin", "and", "subcutan", "eous"))
  expect_identical(w("two  blanks  between  words", 12L), c("two  blanks", " between", "words"))
  expect_identical(w("  leading blanks", 10L), c("  leading", "blanks"))
  expect_identical(w("well-known side", 8L), c("well-kno", "wn side"))
  expect_identical(w("first|second|third part", 8L, "|"), c("first", "second", "third", "part"))
  expect_identical(w("abc/def/ghi jkl/mno", 15L), c("abc", "def", "ghi jkl", "mno"))
  expect_identical(w("", 5L), "")
  expect_identical(w("Gastrointestinal disorders", 8L), c("Gastroin", "testinal", "disorder", "s"))
  expect_error(w(" Supercalifragilistic", 8L), class = "sasonr_unsupported")
  expect_error(w("a/ b", 8L), class = "sasonr_unsupported")
})

test_that("blank lines kept at the end of a page stay there", {
  x <- lst_keep_trailing_blanks(c("a", "b", "", ""))
  pg <- lst_paginate(
    lst_unit(x),
    list(formdlim = "", linesize = 80L, center = FALSE),
    TRUE
  )
  expect_identical(as.character(pg), c("a", "b", "", ""))
})

test_that("headings wrap at word boundaries and cut a long word with a hyphen", {
  fail <- function(what) stop(what)
  expect_identical(
    tab_wrap("A very long label for the analysis variable", 6L, fail, cut = TRUE),
    c("A very", "long", "label", "for", "the", "analy-", "sis", "varia-", "ble")
  )
  expect_identical(
    tab_wrap(
      "A long box text that must wrap in the row title area",
      31L,
      fail,
      cut = FALSE
    ),
    c("A long box text that must wrap", "in the row title area")
  )
  expect_error(tab_wrap(strrep("x", 32), 31L, fail, cut = FALSE))
})
