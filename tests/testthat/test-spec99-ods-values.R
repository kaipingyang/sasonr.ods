# Unit tests of the pure S7 settings, destination and context stamping values.

spec99_test_segments <- function() {
  s <- vector("list", 10L)
  s[[1L]] <- list(
    just = c("l", NA_character_),
    text = c("Part one ", "part two"),
    other = FALSE,
    styled = TRUE
  )
  s[[3L]] <- list(just = "c", text = "Third line", other = FALSE)
  s
}

spec99_test_options <- function(...) {
  base <- list(
    center_set = TRUE,
    center = FALSE,
    landscape = FALSE,
    margins_set = FALSE
  )
  modifyList(base, list(...))
}

test_that("sas_ods_context segment slots default cleanly and round-trip", {
  c0 <- sas_ods_context(proc = "Means")
  expect_identical(c0@title_segs, list())
  expect_identical(c0@footnote_segs, list())

  segs <- spec99_test_segments()
  fsegs <- rev(segs)
  c1 <- sas_ods_context(proc = "Means", title_segs = segs, footnote_segs = fsegs)
  expect_identical(c1@title_segs, segs)
  expect_identical(c1@footnote_segs, fsegs)
  cnull <- sas_ods_context(title_segs = NULL, footnote_segs = NULL)
  expect_null(cnull@title_segs)
  expect_null(cnull@footnote_segs)
  expect_identical(c1@title_segs[[1L]]$just, c("l", NA_character_))

  expect_error(sas_ods_context(title_segs = 1), "title_segs")
  expect_error(sas_ods_context(footnote_segs = vector("list", 11L)), "footnote_segs")
  expect_error(sas_ods_context(title_segs = list("bad")), "title_segs")
  bad_other <- list(list(just = "l", text = "a", other = c(TRUE, FALSE)))
  expect_error(sas_ods_context(title_segs = bad_other), "title_segs")
  bad_na_other <- list(list(just = "l", text = "a", other = NA))
  expect_error(sas_ods_context(footnote_segs = bad_na_other), "footnote_segs")
  bad_just <- list(list(just = "x", text = "a", other = FALSE))
  expect_error(sas_ods_context(title_segs = bad_just), "title_segs")
  bad_len <- list(list(just = c("l", "c"), text = "a", other = FALSE))
  expect_error(sas_ods_context(footnote_segs = bad_len), "footnote_segs")
})

test_that("ods_table_get and ods_table_set route context segments away from options", {
  df <- data.frame(x = c(1, 2, 3))
  tb <- sas_ods_table(df, name = "Print", options = list(freq = list(level = "x")))
  opts0 <- tb@template@options
  segs <- spec99_test_segments()
  fsegs <- spec99_test_segments()

  tb2 <- ods_table_set(tb, "title_segs", segs)
  tb2 <- ods_table_set(tb2, "footnote_segs", fsegs)
  expect_identical(ods_table_get(tb2, "title_segs"), segs)
  expect_identical(ods_table_get(tb2, "footnote_segs"), fsegs)
  expect_identical(tb2@context@title_segs, segs)
  expect_identical(tb2@template@options, opts0)
  expect_false("title_segs" %in% names(tb2@template@options))
  expect_false("footnote_segs" %in% names(tb2@template@options))

  tb3 <- ods_table_set(tb, "titles", c("New title"))
  expect_identical(tb3@context@titles, "New title")
  expect_identical(tb3@template@options, opts0)

  tb4 <- ods_table_set(tb2, "title_segs", NULL)
  expect_null(tb4@context@title_segs)
  expect_identical(ods_table_get(tb4, "title_segs"), NULL)

  tb5 <- ods_table_set(tb, "freq", list(level = "y"))
  expect_identical(tb5@template@options$freq, list(level = "y"))
  expect_identical(ods_table_get(tb5, "freq"), list(level = "y"))
})

test_that("sas_ods_settings defaults match session shapes and validate", {
  s <- sas_ods_settings()
  expect_true(S7::S7_inherits(s, sas_ods_settings))
  expect_identical(s@titles, sasonr.functions::settings_default_titles())
  expect_identical(s@footnotes, character())
  expect_null(s@titles_styled)
  expect_null(s@footnotes_styled)
  expect_null(s@title_segs)
  expect_null(s@footnote_segs)
  expect_identical(s@escapechar, "")
  expect_null(s@proclabel)
  expect_identical(s@ods_output, list())
  expect_identical(s@ods_trace, FALSE)

  flags <- rep(c(TRUE, FALSE), 5L)
  segs <- spec99_test_segments()
  reqs <- list(list(object = c("Summary"), ds = "m", line = 4L, match_all = FALSE))
  s2 <- sas_ods_settings(
    titles = c("T1", "T2"),
    footnotes = "F1",
    titles_styled = flags,
    footnotes_styled = rep(FALSE, 10L),
    title_segs = segs,
    footnote_segs = segs,
    escapechar = "^",
    proclabel = "Label one",
    ods_output = reqs,
    ods_trace = TRUE
  )
  expect_identical(s2@titles_styled, flags)
  expect_identical(s2@title_segs, segs)
  expect_identical(s2@ods_output, reqs)
  expect_identical(s2@escapechar, "^")

  expect_error(sas_ods_settings(titles = NA_character_), "titles")
  expect_error(sas_ods_settings(titles = as.character(1:11)), "titles")
  expect_error(sas_ods_settings(footnotes = c("ok", NA_character_)), "footnotes")
  expect_error(sas_ods_settings(titles_styled = c(TRUE, FALSE)), "titles_styled")
  expect_error(sas_ods_settings(footnotes_styled = rep(NA, 10L)), "footnotes_styled")
  expect_error(
    sas_ods_settings(title_segs = list(list(just = 1, text = "a", other = FALSE))),
    "title_segs"
  )
  expect_error(sas_ods_settings(escapechar = "ab"), "escapechar")
  expect_error(sas_ods_settings(escapechar = NA_character_), "escapechar")
  expect_error(sas_ods_settings(escapechar = character()), "escapechar")
  expect_error(sas_ods_settings(proclabel = c("a", "b")), "proclabel")
  expect_error(sas_ods_settings(proclabel = 1L), "proclabel")
  expect_error(sas_ods_settings(ods_output = data.frame(x = 1)))
  expect_error(sas_ods_settings(ods_trace = c(TRUE, FALSE)), "ods_trace")
  expect_error(sas_ods_settings(ods_trace = NA), "ods_trace")
})

test_that("ods_settings_set updates immutably via S7 set_props", {
  s <- sas_ods_settings(titles = "First")
  s2 <- ods_settings_set(s, titles = c("A", "B"), ods_trace = TRUE, escapechar = "~")
  expect_true(S7::S7_inherits(s2, sas_ods_settings))
  expect_identical(s2@titles, c("A", "B"))
  expect_true(s2@ods_trace)
  expect_identical(s2@escapechar, "~")
  expect_identical(s@titles, "First")
  expect_false(s@ods_trace)
  expect_identical(s@escapechar, "")
  expect_identical(ods_settings_set(s), s)
  s3 <- ods_settings_set(s, proclabel = NULL)
  expect_null(s3@proclabel)

  expect_error(ods_settings_set(s, escapechar = "ab"), "escapechar")
  expect_error(ods_settings_set(s, not_a_prop = 1))
  expect_error(ods_settings_set(list(), titles = "X"), "sas_ods_settings")
})

test_that("sas_ods_dest defaults and validators exclude log carry fields", {
  d <- sas_ods_dest()
  expect_true(S7::S7_inherits(d, sas_ods_dest))
  expect_true(d@listing_open)
  expect_true(d@html_open)
  expect_null(d@html_file)
  expect_null(d@rtf_file)
  expect_identical(d@lst_page_count, 0L)
  expect_identical(
    S7::prop_names(d),
    c("listing_open", "html_open", "html_file", "rtf_file", "lst_page_count")
  )
  expect_false("page_carry" %in% S7::prop_names(d))
  expect_false("printed_pages" %in% S7::prop_names(d))

  expect_error(sas_ods_dest(listing_open = NA), "listing_open")
  expect_error(sas_ods_dest(html_open = c(TRUE, FALSE)), "html_open")
  expect_error(sas_ods_dest(lst_page_count = -1L), "lst_page_count")
  expect_error(sas_ods_dest(lst_page_count = 1.5), "lst_page_count")
  expect_error(sas_ods_dest(lst_page_count = "a"))
  expect_error(sas_ods_dest(html_file = list(file = c("a", "b"), outputs = list())), "html_file")
  expect_error(sas_ods_dest(html_file = list(file = "a.html")), "html_file")
  bad_rf <- list(file = "a.rtf", outputs = list(), bodytitle = NA)
  expect_error(sas_ods_dest(rtf_file = bad_rf), "rtf_file")
})

test_that("ods_dest_set_open and ods_dest_with_pages are pure", {
  d <- sas_ods_dest()
  d1 <- ods_dest_set_open(d, "listing", FALSE)
  expect_false(d1@listing_open)
  expect_true(d1@html_open)
  expect_true(d@listing_open)

  d2 <- ods_dest_set_open(d, c("listing", "html"), FALSE)
  expect_false(d2@listing_open)
  expect_false(d2@html_open)

  d3 <- ods_dest_with_pages(d, 3L)
  expect_identical(d3@lst_page_count, 3L)
  expect_identical(d@lst_page_count, 0L)
  d4 <- ods_dest_with_pages(d3, 2)
  expect_identical(d4@lst_page_count, 5L)

  expect_error(ods_dest_set_open(d, "pdf", TRUE))
  expect_error(ods_dest_set_open(d, "listing", 1), "open")
  expect_error(ods_dest_with_pages(d, -1), "n_new")
  expect_error(ods_dest_with_pages(d, 1.5), "n_new")
  expect_error(ods_dest_with_pages(list(), 1), "sas_ods_dest")
})

test_that("ods_dest_open_file and ods_dest_close_file honour execute flag", {
  tmpdir <- withr::local_tempdir()
  fh <- file.path(tmpdir, "out.html")
  fr <- file.path(tmpdir, "out.rtf")

  dh <- ods_dest_open_file(sas_ods_dest(html_open = FALSE), "html", fh, line = 3L)
  expect_true(dh@html_open)
  expect_identical(dh@html_file, list(file = fh, outputs = list()))
  expect_error(ods_dest_open_file(dh, "html", fh), "while an HTML file is open")
  bad_dir <- file.path(tmpdir, "no_such_dir", "x.html")
  expect_error(ods_dest_open_file(sas_ods_dest(), "html", bad_dir), "does not exist")

  dh_closed_virtual <- ods_dest_close_file(dh, "html", execute = FALSE)
  expect_null(dh_closed_virtual@html_file)
  expect_false(dh_closed_virtual@html_open)
  expect_false(file.exists(fh))
  expect_true(dh@html_open)

  d_plain_html <- ods_dest_close_file(sas_ods_dest(html_open = TRUE), "html")
  expect_false(d_plain_html@html_open)
  expect_null(d_plain_html@html_file)

  dr <- ods_dest_open_file(sas_ods_dest(), "rtf", fr, bodytitle = TRUE)
  expect_identical(dr@rtf_file$bodytitle, TRUE)
  expect_error(ods_dest_open_file(dr, "rtf", fr), "while the RTF destination is open")
  dr_closed <- ods_dest_close_file(dr, "rtf", execute = FALSE)
  expect_null(dr_closed@rtf_file)
  expect_false(file.exists(fr))
  expect_true(dr_closed@listing_open)
  expect_true(dr_closed@html_open)

  expect_error(ods_dest_open_file(sas_ods_dest(), "rtf", file = NA_character_), "file")
  expect_error(ods_dest_open_file(sas_ods_dest(), "rtf", file = fh, bodytitle = NA), "bodytitle")
  expect_error(ods_dest_close_file(sas_ods_dest(), "html", execute = c(TRUE, FALSE)), "execute")
})

test_that("ods_dest_add_step, html_string and file close build valid documents", {
  penv <- get(".ods_providers", envir = asNamespace("sasonr.ods"))
  old_html <- if (is.null(penv[["html_template"]])) NULL else penv[["html_template"]][["print"]]
  old_proc <- if (is.null(penv[["proc_label"]])) NULL else penv[["proc_label"]][["lookup"]]
  on.exit(
    {
      e_html <- penv[["html_template"]]
      if (!is.null(e_html)) {
        e_html[["print"]] <- old_html
      }
      e_proc <- penv[["proc_label"]]
      if (!is.null(e_proc)) {
        e_proc[["lookup"]] <- old_proc
      }
    },
    add = TRUE
  )
  ods_register("html_template", "print", function(tb) {
    "<table class=\"sas-table\"><tr><td>1.5</td></tr></table>"
  })
  ods_register("proc_label", "lookup", function(kind, ...) FALSE)
  ft <- b4_fixture_tables()
  tb <- ft$print
  tmpdir <- withr::local_tempdir()
  fh <- file.path(tmpdir, "step.html")
  fr <- file.path(tmpdir, "step.rtf")

  s <- sas_ods_settings(
    titles = "Top title",
    footnotes = "Bottom note",
    proclabel = "Demog label",
    title_segs = vector("list", 10L)
  )
  tseg <- vector("list", 10L)
  tseg[[1L]] <- list(just = "l", text = "Top title", other = FALSE)
  s <- ods_settings_set(s, title_segs = tseg)
  so <- spec99_test_options()

  d0 <- sas_ods_dest()
  d1 <- ods_dest_open_file(d0, "html", fh)
  d1 <- ods_dest_open_file(d1, "rtf", fr, bodytitle = FALSE)
  res <- ods_dest_add_step(d1, list(tb), s, so, proc = "print", line = 7L)

  expect_identical(names(res), c("dest", "html_out"))
  expect_length(res$html_out, 1L)
  expect_identical(res$html_out[[1]]$proc, "print")
  expect_identical(res$html_out[[1]]$titles, "Top title")
  expect_identical(res$html_out[[1]]$footnotes, "Bottom note")
  expect_identical(res$html_out[[1]]$proclabel, "Demog label")
  expect_false(res$html_out[[1]]$center)
  expect_false(res$html_out[[1]]$styled)

  # input dest value is not mutated
  expect_length(d1@html_file$outputs, 0L)
  expect_length(d1@rtf_file$outputs, 0L)
  d2 <- res$dest
  expect_length(d2@html_file$outputs, 1L)
  expect_length(d2@rtf_file$outputs, 1L)
  expect_null(d2@rtf_file$outputs[[1]]$escapechar)

  doc <- ods_dest_html_string(d2)
  expect_true(is.character(doc) && length(doc) == 1L)
  expect_match(doc, "<!DOCTYPE html>", fixed = TRUE)
  expect_match(doc, "Top title", fixed = TRUE)
  expect_match(doc, "Bottom note", fixed = TRUE)
  expect_match(doc, "1.5", fixed = TRUE)

  fh2 <- file.path(tmpdir, "preview.html")
  pv <- ods_dest_html_string(d2, file = fh2)
  expect_identical(pv, doc)
  expect_identical(paste(readLines(fh2, warn = FALSE), collapse = "\n"), doc)

  d3 <- ods_dest_close_file(d2, "html", execute = TRUE)
  d4 <- ods_dest_close_file(d3, "rtf", execute = TRUE)
  expect_null(d4@html_file)
  expect_null(d4@rtf_file)
  expect_false(d4@html_open)
  expect_true(d4@listing_open)
  expect_true(file.exists(fh))
  expect_true(file.exists(fr))
  expect_identical(paste(readLines(fh, warn = FALSE), collapse = "\n"), doc)
  rtf_lines <- readLines(fr, warn = FALSE)
  expect_true(any(grepl("\\cell", rtf_lines, fixed = TRUE)))

  s_esc <- ods_settings_set(s, escapechar = "^")
  d_esc <- ods_dest_add_step(
    ods_dest_open_file(sas_ods_dest(), "rtf", fr),
    list(tb),
    s_esc,
    so,
    proc = "print",
    line = 7L
  )
  expect_identical(d_esc$dest@rtf_file$outputs[[1]]$escapechar, "^")
  d_esc_closed <- ods_dest_close_file(d_esc$dest, "rtf", execute = FALSE)
  expect_null(d_esc_closed@rtf_file)

  # closed HTML destination receives no blocks
  d_closed <- ods_dest_set_open(sas_ods_dest(), "html", FALSE)
  r_closed <- ods_dest_add_step(d_closed, list(tb), s, so, proc = "print", line = 7L)
  expect_identical(r_closed$html_out, list())
  expect_null(r_closed$dest@html_file)

  # gates: landscape RTF, other title options, undrawn HTML file tables
  so_land <- spec99_test_options(landscape = TRUE)
  d_rtf_open <- ods_dest_open_file(sas_ods_dest(), "rtf", file.path(tmpdir, "land.rtf"))
  expect_error(
    ods_dest_add_step(d_rtf_open, list(tb), s, so_land, proc = "print", line = 5L),
    "ORIENTATION="
  )
  tseg_other <- tseg
  tseg_other[[1L]]$other <- TRUE
  s_other <- ods_settings_set(s, title_segs = tseg_other)
  expect_error(
    ods_dest_add_step(d_rtf_open, list(tb), s_other, so, proc = "print", line = 5L),
    "other than J="
  )

  undrawn <- sas_ods_table(tibble::tibble(), name = "Freq", kind = "base.freq.lines")
  d_html_open <- ods_dest_open_file(sas_ods_dest(), "html", file.path(tmpdir, "gated.html"))
  expect_error(
    ods_dest_add_step(
      d_html_open,
      list(tb),
      s,
      so,
      proc = "freq",
      line = 9L,
      html_extra_tables = list(undrawn)
    ),
    "HTML output of PROC FREQ"
  )
  d_html_virtual <- ods_dest_add_step(
    sas_ods_dest(),
    list(tb),
    s,
    so,
    proc = "print",
    html_extra_tables = list(undrawn)
  )
  expect_length(d_html_virtual$html_out, 1L)
  expect_null(d_html_virtual$dest@html_file)

  expect_error(ods_dest_add_step(sas_ods_dest(), list(1), s, so, proc = "print"), "tables")
  expect_error(
    ods_dest_add_step(sas_ods_dest(), list(tb), list(), so, proc = "print"),
    "ods_settings"
  )
  expect_error(ods_dest_html_string(sas_ods_dest()), "No HTML file destination")
})

test_that("context stamping helpers update table and sas_ods contexts purely", {
  ft <- b4_fixture_tables()
  tb <- ft$print
  segs <- spec99_test_segments()

  tb1 <- ods_table_stamp_context(
    tb,
    titles = "Stamped title",
    footnotes = "Stamped foot",
    title_segs = segs,
    footnote_segs = segs,
    proclabel = "Stamped label",
    step = 4,
    line = 12,
    escapechar = ""
  )
  expect_true(S7::S7_inherits(tb1, sas_ods_table))
  expect_identical(tb1@context@titles, "Stamped title")
  expect_identical(tb1@context@title_segs, segs)
  expect_identical(tb1@context@step, 4L)
  expect_identical(tb1@context@line, 12L)
  expect_null(tb1@context@escapechar)
  expect_identical(tb1@data, tb@data)
  expect_identical(tb1@template, tb@template)
  expect_identical(tb@context@titles, character())
  expect_identical(ods_table_stamp_context(tb), tb)

  lst1 <- ods_stamp_tables(list(tb, tb), titles = "List title")
  expect_length(lst1, 2L)
  expect_true(all(vapply(lst1, function(t) S7::S7_inherits(t, sas_ods_table), logical(1))))
  expect_identical(lst1[[1L]]@context@titles, "List title")
  expect_identical(ods_table_get(lst1[[2L]], "titles"), "List title")

  one1 <- ods_stamp_tables(tb, footnotes = "One foot")
  expect_true(S7::S7_inherits(one1, sas_ods_table))
  expect_identical(one1@context@footnotes, "One foot")

  o <- sas_ods(list(tb, tb))
  o1 <- ods_stamp_tables(o, titles = c("T1", "T2"), title_segs = segs)
  expect_true(S7::S7_inherits(o1, sas_ods))
  expect_identical(o1@names, o@names)
  expect_identical(o1@tables[[1L]]@context@titles, c("T1", "T2"))
  expect_identical(o1@tables[[1L]]@context@title_segs, segs)
  expect_identical(o@tables[[1L]]@context@titles, character())

  expect_error(ods_table_stamp_context(list(), titles = "x"), class = "sasonr_error")
  expect_error(ods_stamp_tables(list(1), titles = "x"), class = "sasonr_error")
})

test_that("internal_api.txt manifest lists sorted exported names with exact header count", {
  p <- system.file("internal_api.txt", package = "sasonr.ods")
  expect_true(nzchar(p) && file.exists(p))
  lines <- readLines(p, warn = FALSE)
  hdr_n <- as.integer(regmatches(lines[2L], regexpr("[0-9]+", lines[2L])))
  nms <- lines[!grepl("^#", lines) & nzchar(lines)]
  expect_identical(length(nms), hdr_n)
  expect_identical(nms, sort(nms))
  expect_false(anyDuplicated(nms) > 0L)
  exports <- getNamespaceExports("sasonr.ods")
  expect_true(all(nms %in% exports))
})
