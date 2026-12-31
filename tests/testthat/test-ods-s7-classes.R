# The S7 value classes of block B1 (spec 26 sections 9-10): the table, its
# template, the per-step context and the style; constructors, validators,
# print() and as.data.frame(). The legacy S3 table stays as the shim.

s7_example_df <- function() {
  data.frame(grp = c("a", "b"), x = c(1.5, 3.5), stringsAsFactors = FALSE)
}

test_that("sas_ods_table() derives a default base.print template from the data", {
  df <- s7_example_df()
  tbl <- sas_ods_table(df)
  expect_true(S7::S7_inherits(tbl, sas_ods_table))
  expect_identical(tbl@data, df)
  expect_identical(tbl@name, "")
  expect_identical(tbl@label, "")
  expect_identical(tbl@path, "")
  expect_null(tbl@by)
  expect_true(S7::S7_inherits(tbl@context, sasonr.ods:::sas_ods_context))
  context <- tbl@context
  expect_identical(context@proc, "")
  expect_null(context@proc_title)
  expect_null(context@proclabel)
  expect_identical(context@step, 0L)
  expect_identical(context@titles, character())
  expect_identical(context@footnotes, character())
  expect_null(context@title_runs)
  expect_null(context@footnote_runs)
  expect_null(context@center)
  expect_null(context@nocenter)
  expect_false(context@styled)
  expect_null(context@escapechar)
  expect_null(context@line)
  expect_null(context@listing)

  tpl <- tbl@template
  expect_true(S7::S7_inherits(tpl, sasonr.ods:::sas_table_template))
  expect_null(tpl@name)
  expect_identical(tpl@kind, "base.print")
  expect_identical(tpl@cols$name, names(df))
  expect_identical(tpl@cols$align, c("left", "right"))
  expect_identical(tpl@cols$role, c("var", "var"))
  expect_false(any(tpl@cols$hidden))
  expect_true(all(is.na(tpl@cols$width)))
  expect_true(all(vapply(tpl@cols$format, is.null, logical(1))))
  expect_true(all(is.na(tpl@cols$label)))
  expect_null(tpl@display)
  expect_null(tpl@rows)
  expect_identical(tpl@notes, character())
  expect_identical(tpl@options, list())
  expect_identical(tpl@header$level, c(1L, 1L))
  expect_identical(tpl@header$text, as.list(names(df)))
  expect_identical(tpl@header$span, c(1L, 1L))
  expect_identical(tpl@header$columns, as.list(names(df)))
  expect_identical(tpl@header$role, c("var", "var"))
})

test_that("a template, a BY group and a context are kept on the table", {
  df <- s7_example_df()
  cols <- sasonr.ods:::sas_ods_cols(
    name = c("grp", "x"),
    label = c("Group", "Value"),
    align = c("left", "right"),
    role = c("class", "stat"),
    width = c(4, 8),
    var = c(NA, "x"),
    stat = c(NA, "mean")
  )
  display <- data.frame(grp = c("a", "b"), x = c("1.5", "3.5"), stringsAsFactors = FALSE)
  tpl <- sasonr.ods:::sas_table_template(
    df,
    kind = "base.summary",
    cols = cols,
    display = display,
    rows = data.frame(row = c(2L, 1L), page_before = c(FALSE, TRUE)),
    notes = "a note",
    options = list(noobs = TRUE, nkey = 2L),
    name = "my_table"
  )
  expect_identical(tpl@name, "my_table")
  expect_identical(tpl@kind, "base.summary")
  expect_identical(tpl@cols, cols)
  expect_identical(tpl@display, display)
  expect_identical(tpl@header$text, list("Group", "Value"))
  expect_identical(tpl@header$role, c("class", "stat"))
  # the body plan got its default columns, in order
  expect_identical(tpl@rows$row, c(2L, 1L))
  expect_identical(tpl@rows$part, c("body", "body"))
  expect_identical(tpl@rows$header, c(FALSE, FALSE))
  expect_identical(tpl@rows$keep_next, c(FALSE, FALSE))
  expect_identical(tpl@rows$page_before, c(FALSE, TRUE))
  expect_identical(tpl@rows$group, c(NA_integer_, NA_integer_))
  expect_identical(tpl@rows$listing_only, c(FALSE, FALSE))
  expect_identical(tpl@notes, "a note")
  expect_identical(tpl@options, list(noobs = TRUE, nkey = 2L))

  by <- sasonr.ods:::sas_ods_by(
    values = list(grp = "a"),
    text = "grp=a",
    group = 1L
  )
  runs <- data.frame(
    line = 1L,
    seg = 1L,
    just = "c",
    kind = "text",
    text = "Table 1",
    stringsAsFactors = FALSE
  )
  ctx <- sasonr.ods:::sas_ods_context(
    proc = "Summary",
    proc_title = "The SUMMARY Procedure",
    proclabel = "Summary",
    step = 3L,
    titles = c("Table 1", "Safety"),
    footnotes = "Note",
    title_runs = runs,
    footnote_runs = data.frame(
      line = 1L,
      seg = 1L,
      just = "l",
      kind = "field",
      text = "page",
      stringsAsFactors = FALSE
    ),
    center = TRUE,
    styled = FALSE,
    escapechar = "^",
    line = 12L,
    listing = list(
      pagesize = 20,
      linesize = 80L,
      date = FALSE,
      number = FALSE,
      formdlim = "",
      page = 1L
    )
  )
  expect_identical(ctx@title_runs, runs)
  expect_identical(ctx@listing$linesize, 80L)
  tbl <- sas_ods_table(
    df,
    template = tpl,
    name = "Summary",
    label = "Summary statistics",
    path = "Summary.Summary",
    by = by,
    context = ctx
  )
  expect_identical(tbl@template, tpl)
  expect_identical(tbl@by, by)
  expect_identical(tbl@context, ctx)
  expect_identical(tbl@name, "Summary")
  expect_identical(tbl@label, "Summary statistics")
  expect_identical(tbl@path, "Summary.Summary")
  expect_identical(as.data.frame(tbl), df)
})

test_that("sas_ods_table() forwards ... to the template constructor", {
  df <- s7_example_df()
  tbl <- sas_ods_table(
    df,
    kind = "base.summary",
    notes = "n",
    options = list(label = TRUE)
  )
  expect_identical(tbl@template@kind, "base.summary")
  expect_identical(tbl@template@notes, "n")
  expect_identical(tbl@template@options, list(label = TRUE))
  expect_error(
    sas_ods_table(df, template = tbl@template, notes = "x"),
    "must be empty"
  )
  expect_error(sas_ods_table(df, bogus = 1), "bogus")
})

test_that("as.data.frame() returns the raw data and print() shows identity and context", {
  df <- s7_example_df()
  ctx <- sasonr.ods:::sas_ods_context(
    proc = "Print",
    step = 2L,
    titles = "Table 1",
    center = TRUE
  )
  tbl <- sas_ods_table(
    df,
    name = "Print",
    label = "Data Set",
    path = "Print.Print",
    context = ctx
  )
  expect_identical(as.data.frame(tbl), df)
  out <- capture.output(print(tbl))
  expect_identical(out[1L], "<sas_ods_table> Print (Data Set)")
  expect_identical(out[2L], "  path:     Print.Print")
  expect_identical(out[3L], "  data:     2 rows x 2 columns")
  expect_true(any(grepl("^  context:  proc Print; step 2; titles 1;", out)))
  expect_true("  title:    Table 1" %in% out)
  expect_identical(capture.output(print(tbl)), out)
})

test_that("the legacy S3 table constructor and validator still work", {
  x <- tibble::tibble(grp = c("a", "b"), x = c(1, 2))
  tb <- sasonr.ods::new_sasonr_ods_table(
    x,
    name = "Legacy",
    label = "Legacy",
    path = "Legacy.Legacy",
    proc = "Print",
    template = "base.print",
    cols = sasonr.ods:::ods_cols(names(x), role = "var"),
    header = sasonr.ods:::ods_header(
      level = 1L,
      text = list("grp", "x"),
      span = 1L,
      columns = list("grp", "x"),
      role = "var"
    )
  )
  expect_s3_class(tb, "sasonr_ods_table")
  expect_invisible(sasonr.ods:::validate_sasonr_ods_table(tb))
  expect_false(S7::S7_inherits(tb, sas_ods_table))
})

test_that("table validation names the bad property", {
  df <- s7_example_df()
  expect_error(sas_ods_table(1:3), "data")
  expect_error(sas_ods_table(df, name = c("a", "b")), "name")
  expect_error(sas_ods_table(df, label = NA_character_), "label")
  expect_error(sas_ods_table(df, path = 1), "path")
  expect_error(sas_ods_table(df, template = "base.print"), "template")
  expect_error(sas_ods_table(df, context = list()), "context")
  expect_error(sas_ods_table(df, by = "grp"), "by")
  tpl <- sasonr.ods:::sas_table_template(
    kind = "base.print",
    cols = sasonr.ods:::sas_ods_cols("zz", role = "var", align = "left")
  )
  expect_error(sas_ods_table(df, template = tpl), "cols")
  # a display that is not the shape of the data
  tpl <- sasonr.ods:::sas_table_template(
    kind = "base.print",
    cols = sasonr.ods:::sas_ods_cols(
      c("grp", "x"),
      role = c("class", "stat"),
      align = c("left", "right")
    ),
    display = data.frame(grp = "a", x = "1.5", stringsAsFactors = FALSE)
  )
  expect_error(sas_ods_table(df, template = tpl), "display")
})

test_that("template validation covers kind, columns, header, display, rows and options", {
  df <- s7_example_df()
  cols <- sasonr.ods:::sas_ods_cols(
    c("grp", "x"),
    role = c("class", "stat"),
    align = c("left", "right")
  )
  disp <- data.frame(grp = c("a", "b"), x = c("1.5", "3.5"), stringsAsFactors = FALSE)
  mk <- function(...) {
    sasonr.ods:::sas_table_template(kind = "base.print", cols = cols, ...)
  }
  expect_error(sasonr.ods:::sas_table_template(kind = "base.nope"), "kind")
  expect_error(
    sasonr.ods:::sas_table_template(
      kind = "base.print",
      cols = sasonr.ods:::sas_ods_cols("grp", role = "bogus", align = "left")
    ),
    "role"
  )
  expect_error(
    sasonr.ods:::sas_table_template(
      kind = "base.print",
      cols = sasonr.ods:::sas_ods_cols("grp", role = "var", align = "sideways")
    ),
    "align"
  )
  expect_error(
    mk(
      header = sasonr.ods:::sas_ods_header(
        level = 1L,
        text = list("h"),
        span = 1L,
        columns = list("zz"),
        role = "var"
      )
    ),
    "header"
  )
  expect_error(
    mk(
      header = sasonr.ods:::sas_ods_header(
        level = 0L,
        text = list("h"),
        span = 1L,
        columns = list("x"),
        role = "var"
      )
    ),
    "header"
  )
  expect_error(mk(display = data.frame(grp = 1, x = 2)), "display")
  expect_error(
    mk(display = data.frame(grp = c("a", "b"), z = c("1", "2"), stringsAsFactors = FALSE)),
    "display"
  )
  expect_error(mk(display = disp, rows = data.frame(row = 3L)), "rows")
  expect_error(mk(rows = data.frame(row = 1L)), "rows")
  expect_error(
    mk(display = disp, rows = data.frame(row = 1L, bogus = TRUE)),
    "rows"
  )
  expect_error(mk(options = list(bogus = 1)), "options")
  expect_error(mk(options = list(noobs = "yes")), "options")
  expect_error(mk(notes = NA_character_), "notes")
  expect_error(mk(name = c("a", "b")), "name")
  expect_error(
    sasonr.ods:::sas_table_template(
      df,
      cols = sasonr.ods:::sas_ods_cols("grp", role = "var", align = "left")
    ),
    "cols"
  )
  expect_no_error(mk(display = disp[1L, , drop = FALSE]))
  expect_error(
    sasonr.ods:::sas_table_template(df, cols = cols, display = disp[1L, , drop = FALSE]),
    "display"
  )
  # the valid template and body plan are accepted
  tpl <- mk(display = disp, rows = data.frame(row = 1L))
  expect_identical(tpl@rows$row, 1L)
})

test_that("context validation names the bad property", {
  ctx <- function(...) sasonr.ods:::sas_ods_context(...)
  expect_error(ctx(proc = c("a", "b")), "proc")
  expect_error(ctx(proc_title = 1), "proc_title")
  expect_error(ctx(proclabel = c("a", "b")), "proclabel")
  expect_error(ctx(step = "one"), "step")
  expect_error(ctx(step = -1L), "step")
  expect_error(ctx(titles = NA_character_), "titles")
  expect_error(ctx(footnotes = NA_character_), "footnotes")
  expect_error(ctx(center = "yes"), "center")
  expect_error(ctx(center = TRUE, nocenter = TRUE), "center")
  expect_error(ctx(styled = NA), "styled")
  expect_error(ctx(escapechar = "ab"), "escapechar")
  expect_error(ctx(line = -1L), "line")
  expect_error(
    ctx(
      title_runs = data.frame(
        line = 1L,
        seg = 1L,
        just = "x",
        kind = "text",
        text = "a",
        stringsAsFactors = FALSE
      )
    ),
    "title_runs"
  )
  expect_error(
    ctx(
      footnote_runs = data.frame(
        line = 1L,
        seg = 1L,
        just = "c",
        kind = "field",
        text = "bogus",
        stringsAsFactors = FALSE
      )
    ),
    "footnote_runs"
  )
  expect_error(ctx(listing = list(bogus = 1)), "listing")
  expect_error(ctx(listing = list(pagesize = 0)), "pagesize")
  expect_error(ctx(listing = list(linesize = -1)), "linesize")
  expect_error(ctx(listing = list(date = "yes")), "date")
})

test_that("BY groups validate their value object and keep whole group ids", {
  by <- sasonr.ods:::sas_ods_by(
    values = list(grp = "a"),
    text = "grp=a",
    group = 1
  )
  expect_identical(by@group, 1L)
  expect_identical(by@text, "grp=a")
  expect_error(sasonr.ods:::sas_ods_by(text = c("a", "b")), "text")
  expect_error(sasonr.ods:::sas_ods_by(values = 1), "values")
  expect_error(sasonr.ods:::sas_ods_by(group = c(1, 2)), "group")
})

test_that("style values carry elements, fonts and colours and fail loud", {
  st <- sas_style("RTF")
  expect_true(S7::S7_inherits(st, sas_style))
  expect_identical(st@name, "RTF")
  expect_null(st@parent)
  expect_true(is.data.frame(st@elements))
  expect_identical(nrow(st@elements), 12L)
  expect_true(all(c("slot", "family", "pitch", "charset", "name") %in% names(st@fonts)))
  expect_true(all(c("index", "red", "green", "blue") %in% names(st@colors)))
  expect_identical(sas_style("RTF"), st)

  hb <- sas_style("HTMLBlue")
  expect_true(S7::S7_inherits(hb, sas_style))
  expect_identical(hb@name, "HTMLBlue")
  expect_null(hb@fonts)
  expect_null(hb@colors)
  expect_identical(
    hb@elements$kind,
    c("header", "rowheader", "data", "header", "header", "linecontent")
  )
  expect_identical(sasonr.ods:::sas_style_names(), c("RTF", "HTMLBlue"))
  expect_error(sas_style("Journal"), "Journal", class = "sasonr_unsupported")
  expect_error(sas_style(1), "name")
})

test_that("style validation covers elements, fonts, colours and the parent", {
  el <- data.frame(element = "Data", kind = "data", stringsAsFactors = FALSE)
  st <- sasonr.ods:::sas_style_new("Custom", elements = el, parent = "RTF")
  expect_true(S7::S7_inherits(st, sas_style))
  expect_identical(st@name, "Custom")
  expect_identical(st@parent, "RTF")
  expect_identical(st@elements, el)
  expect_null(st@fonts)
  expect_null(st@colors)
  expect_error(
    sasonr.ods:::sas_style_new("Custom", elements = data.frame(kind = "data")),
    "elements"
  )
  expect_error(
    sasonr.ods:::sas_style_new(
      "Custom",
      elements = data.frame(element = c("Data", "Data"), stringsAsFactors = FALSE)
    ),
    "elements"
  )
  expect_error(
    sasonr.ods:::sas_style_new(
      "Custom",
      elements = data.frame(element = "Bogus", stringsAsFactors = FALSE)
    ),
    "elements"
  )
  expect_error(sasonr.ods:::sas_style_new("", elements = el), "name")
  expect_error(
    sasonr.ods:::sas_style_new("Custom", elements = el, parent = c("a", "b")),
    "parent"
  )
  expect_error(
    sasonr.ods:::sas_style_new("Custom", elements = el, fonts = data.frame(slot = 1L)),
    "fonts"
  )
  expect_error(
    sasonr.ods:::sas_style_new("Custom", elements = el, colors = data.frame(index = 1L)),
    "colors"
  )
  fonts <- data.frame(
    slot = 1L,
    family = "roman",
    pitch = 2L,
    charset = 0L,
    name = "Times",
    stringsAsFactors = FALSE
  )
  colors <- data.frame(index = 1L, red = 0L, green = 0L, blue = 0L)
  st2 <- sasonr.ods:::sas_style_new(
    "Custom",
    elements = el,
    fonts = fonts,
    colors = colors,
    parent = "RTF"
  )
  expect_identical(st2@fonts, fonts)
  expect_identical(st2@colors, colors)
})

test_that("the template helpers build the cols and header frames", {
  cols <- sasonr.ods:::sas_ods_cols(
    c("a", "b"),
    label = c("A", "B"),
    align = "left",
    role = c("class", "stat"),
    width = c(4, 8)
  )
  expect_identical(names(cols), sasonr.ods:::sas_ods_col_names)
  expect_identical(cols$name, c("a", "b"))
  expect_identical(cols$label, c("A", "B"))
  expect_identical(cols$align, c("left", "left"))
  expect_identical(cols$role, c("class", "stat"))
  expect_identical(cols$hidden, c(FALSE, FALSE))
  expect_identical(cols$width, c(4, 8))
  expect_identical(
    sasonr.ods:::sas_ods_cols(),
    tibble::tibble(
      name = character(),
      label = character(),
      format = list(),
      align = character(),
      role = character(),
      hidden = logical(),
      width = double(),
      var = character(),
      stat = character(),
      info = list()
    )
  )
  expect_identical(sasonr.ods:::sas_ods_header(), sasonr.ods:::ods_header())
  expect_identical(
    sasonr.ods:::sas_ods_header(
      level = 1,
      text = list("a", c("N", "Obs")),
      span = 1,
      columns = list("a", "b"),
      role = "stat"
    ),
    sasonr.ods:::ods_header(
      level = 1,
      text = list("a", c("N", "Obs")),
      span = 1,
      columns = list("a", "b"),
      role = "stat"
    )
  )
})

test_that("validators run when a property is set", {
  tbl <- sas_ods_table(s7_example_df())
  expect_error(
    {
      tbl@name <- c("a", "b")
      tbl
    },
    "name"
  )
  tpl <- tbl@template
  expect_error(
    {
      tpl@kind <- "base.nope"
      tpl
    },
    "kind"
  )
})
