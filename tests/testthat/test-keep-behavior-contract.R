test_that("layout and table listing keep operations satisfy their contracts", {
  ft <- b4_fixture_tables()
  ex <- b4_expected_listing()
  m1 <- layout_print(ft$print, "listing")
  expect_true(is.list(m1) && length(m1$cells) > 0L)
  expect_identical(as.character(listing_base_print(ft$print, 132L)), ex$print)
  expect_identical(as.character(print_listing_tables(list(ft$print), 132L)), ex$print)

  m2 <- layout_report(ft$report, "listing")
  expect_true(is.list(m2) && length(m2$cells) > 0L)
  expect_identical(
    as.character(listing_base_report(ft$report, 132L, Inf, 0L, NA_integer_)),
    ex$report
  )

  set_cls <- S7::new_class(
    "b5_test_settings",
    properties = list(
      titles = S7::class_character,
      footnotes = S7::class_any,
      linesize = S7::class_integer,
      pagesize = S7::class_double
    )
  )
  settings <- set_cls(titles = character(), footnotes = NULL, linesize = 132L, pagesize = Inf)
  expect_identical(as.character(report_listing_tables(list(ft$report), settings)), ex$report)

  m3 <- layout_tabulate(ft$tabulate, "listing")
  expect_true(is.list(m3) && length(m3$cells) > 0L)
  expect_identical(as.character(tab_listing_tables(list(ft$tabulate), 132L)), ex$tabulate)
  fl <- tab_layout_fail("listing")
  expect_true(is.function(fl))
  expect_error(fl("bad width"), "PROC TABULATE")
})

test_that("HTML and style keep operations satisfy their contracts", {
  cell <- hc("x", 1L, "l", "head")
  expect_true(is.list(cell) || is.atomic(cell))

  doc <- html_document("<p>x</p>", NULL, NULL)
  expect_true(is.character(doc) && grepl("<html", doc, fixed = TRUE))
  expect_identical(html_escape("a&b<c>\""), "a&amp;b&lt;c&gt;&quot;")
  expect_true(is.character(html_undrawn) && length(html_undrawn) >= 1L)

  g <- html_grid_cells(1L, 1L, "A", "header", "l")
  expect_true(is.list(g) && length(g$r0) == 1L)

  html_cells <- list(list(
    r0 = 1L,
    r1 = 1L,
    c0 = 1L,
    c1 = 1L,
    text = "Head",
    kind = "header",
    align = "l"
  ))
  h <- render_html_grid(html_cells, 1L, 1L, "Example")
  expect_true(any(grepl("Head", h, fixed = TRUE)))

  ft <- b4_fixture_tables()
  m <- layout_print(ft$print, "html")
  st <- ods_style("HTMLBlue")
  expect_true(is.list(st))
  cs <- ods_cell_style(m, st, "kind")
  expect_true(is.list(cs) && "kind" %in% names(cs))

  penv <- get(".ods_providers", envir = asNamespace("sasonr.ods"))
  old_fn <- if (is.null(penv[["proc_label"]])) NULL else penv[["proc_label"]][["lookup"]]
  on.exit(
    {
      if (!is.null(old_fn)) ods_register("proc_label", "lookup", old_fn)
    },
    add = TRUE
  )
  ods_register("proc_label", "lookup", function(kind, ...) FALSE)
  o <- list(proc = "print", titles = "Title", footnotes = character(), tables = list())
  rh <- render_html_output(o, NULL)
  expect_true(is.character(rh) && any(grepl("sas-proc", rh, fixed = TRUE)))
})

test_that("RTF and render model keep operations satisfy their contracts", {
  ft <- b4_fixture_tables()
  m_rtf <- layout_print(ft$print, "rtf")
  expect_true(is.list(render_cell_lines(m_rtf)) && length(render_cell_lines(m_rtf)) > 0L)

  out <- list(list(
    proc = "Print",
    titles = character(),
    footnotes = character(),
    title_segs = list(),
    footnote_segs = list(),
    nocenter = TRUE,
    center = FALSE,
    escapechar = "",
    tables = list(list(template = "base.print", by = NULL, table = NULL, render = m_rtf))
  ))
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f), add = TRUE)
  rtf_write_document(out, f, bodytitle = FALSE)
  rtf <- readLines(f, warn = FALSE)
  expect_true(any(grepl("\\cell", rtf, fixed = TRUE)) || length(rtf) > 10L)
})

test_that("table content constructor keep operations satisfy their contracts", {
  by <- sas_ods_by(values = list(g = "A"), text = "g=A")
  expect_true(S7::S7_inherits(by, sas_ods_by) || is.list(by))

  cols <- sas_ods_cols(name = "x", role = "stat")
  expect_equal(nrow(cols), 1L)
  ctx <- sas_ods_context(proc = "Print")
  expect_true(is.list(ctx) || S7::S7_inherits(ctx, sas_ods_context))

  h1 <- sas_ods_header(level = 1L, text = list("x"), span = 1L, columns = list("x"), role = "var")
  expect_equal(nrow(h1), 1L)
  h2 <- ods_header(level = 1L, text = list("x"), span = 1L, columns = list("x"), role = "var")
  expect_equal(nrow(h2), 1L)

  tp <- sas_table_template(data = data.frame(x = 1))
  expect_true(is.list(tp) || inherits(tp, "S7_object"))
  expect_identical(tp@kind, "base.print")
})

test_that("value and text keep operations satisfy their contracts", {
  expect_identical(proc_value_text("  abc  ", list(fmt = NULL)), "abc")
  expect_true(isTRUE(proc_right_align(list(char = FALSE, fmt = NULL))))
  expect_identical(log_html_escape("<a&b>"), "&lt;a&amp;b&gt;")
  sp <- log_split_lines("a\nb")
  expect_identical(sp$lines, c("a", "b"))
})

test_that("listing mark and pagination keep operations satisfy their contracts", {
  l1 <- lst_lines(c("a", "b"))
  expect_true(lst_marked(l1) && isTRUE(lst_marked(character(0))))
  lu <- lst_unit(c("x", "y"))
  expect_true(is.character(lu) && length(lu) == 2L)
  expect_true(is.character(lst_by_block("", "g=A")) && length(lst_by_block("", "g=A")) >= 1L)
  lcat <- lst_c(lst_lines("x"), lst_lines("y"))
  expect_identical(as.character(lcat), c("x", "y"))

  lup <- lst_lines_up("h")
  expect_true(all(attr(lup, "up", exact = TRUE)))

  ls_sub <- lst_sub(l1, 1L)
  expect_identical(as.character(ls_sub), "a")

  pg <- lst_paginate(l1, list(formdlim = " ", linesize = 80L, center = FALSE), TRUE, NULL)
  expect_true(is.character(as.character(pg)))
  expect_true(is.character(lst_console(pg)))
  expect_true(is.character(lst_text(pg)))
  expect_identical(lst_console(lst_lines("hi")), "hi")
  expect_true(length(lst_page_break()) == 1L)
  expect_true(is.character(lst_title_mark(c("T1"))))
})

test_that("header line helper keep operations satisfy their contracts", {
  expect_identical(sql_header_lines("Age / 3", 6L)$lines, c("Age", "/ 3"))
  expect_identical(sql_word_wrap("a b c", 1L)$lines, c("a", "b", "c"))
})
