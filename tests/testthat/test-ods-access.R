# Reading the legacy table and the S7 table through the same accessors (B2
# transition): the old attribute names are the template options of the S7
# table, and the procedure context lives on its context object.

test_that("the accessors read the legacy table attributes", {
  df <- data.frame(x = c(1, 2))
  cols <- ods_cols(c("x"), role = "var")
  tb <- new_sasonr_ods_table(
    df,
    name = "Print",
    label = "Data Set",
    path = "Print.Print",
    proc = "Print",
    template = "base.print",
    by = list(values = list(x = 1), text = "x=1", group = 1L),
    cols = cols,
    header = ods_header(1L, list("x"), 1L, list("x"), "var"),
    notes = "a note"
  )
  attr(tb, "print") <- list(n = 2L)
  expect_identical(ods_table_get(tb, "name"), "Print")
  expect_identical(ods_table_get(tb, "label"), "Data Set")
  expect_identical(ods_table_get(tb, "path"), "Print.Print")
  expect_identical(ods_table_get(tb, "proc"), "Print")
  expect_identical(ods_table_get(tb, "template"), "base.print")
  expect_identical(ods_table_get(tb, "cols"), cols)
  expect_identical(ods_table_get(tb, "header"), attr(tb, "header", exact = TRUE))
  expect_identical(ods_table_get(tb, "notes"), "a note")
  expect_identical(ods_table_get(tb, "print"), list(n = 2L))
  expect_identical(ods_table_get(tb, "by")$group, 1L)
  expect_identical(ods_table_get(tb, "missing", "fallback"), "fallback")
  expect_identical(ods_table_data(tb), tb)
})

test_that("the accessors read the S7 table fields, template options and context", {
  df <- data.frame(x = c(1, 2))
  ctx <- sas_ods_context(proc = "Print", titles = "A title", step = 3L)
  by <- sas_ods_by(
    values = list(x = 1),
    text = "x=1",
    group = 1L,
    info = list(disp = "X")
  )
  tb <- sas_ods_table(
    df,
    name = "Print",
    label = "Data Set",
    path = "Print.Print",
    by = by,
    context = ctx,
    options = list(print = list(n = 2L))
  )
  expect_identical(ods_table_get(tb, "name"), "Print")
  expect_identical(ods_table_get(tb, "label"), "Data Set")
  expect_identical(ods_table_get(tb, "path"), "Print.Print")
  expect_identical(ods_table_get(tb, "proc"), "Print")
  expect_identical(ods_table_get(tb, "template"), "base.print")
  expect_identical(ods_table_get(tb, "cols"), tb@template@cols)
  expect_identical(ods_table_get(tb, "header"), tb@template@header)
  expect_identical(ods_table_get(tb, "notes"), character())
  expect_identical(ods_table_get(tb, "print"), list(n = 2L))
  expect_identical(ods_table_get(tb, "titles"), "A title")
  expect_identical(ods_table_get(tb, "step"), 3L)
  expect_identical(
    ods_table_get(tb, "by"),
    list(
      values = list(x = 1),
      text = "x=1",
      group = 1L,
      info = list(disp = "X")
    )
  )
  expect_identical(ods_table_get(tb, "missing"), NULL)
  expect_identical(ods_table_data(tb), df)
})

test_that("a BY value object carries the grouping id and its display info", {
  by <- sas_ods_by(list(x = 1), "x=1", group = 2L, info = list(disp = "X"))
  expect_identical(by@group, 2L)
  expect_identical(by@info, list(disp = "X"))
  expect_error(sas_ods_by(list(x = 1), "x=1", info = "not a list"), "`info`")
})

test_that("ods_table_set() updates the S7 options and the legacy attributes", {
  df <- data.frame(x = c(1, 2))
  tb <- sas_ods_table(df, name = "Print", label = "Data Set", path = "Print.Print")
  tb <- ods_table_set(tb, "freq", list(level = "x"))
  expect_identical(ods_table_get(tb, "freq"), list(level = "x"))
  tb <- ods_table_set(
    tb,
    "by",
    list(
      values = list(x = 1),
      text = "x=1",
      group = 1L,
      info = list(disp = "X")
    )
  )
  expect_identical(ods_table_get(tb, "by")$group, 1L)
  expect_identical(ods_table_get(tb, "by")$info, list(disp = "X"))
  tb <- ods_table_set(tb, "label", "Other")
  expect_identical(tb@label, "Other")
  tb <- ods_table_set(tb, "proc", "Freq")
  expect_identical(ods_table_get(tb, "proc"), "Freq")
  expect_identical(ods_table_get(tb, "freq"), list(level = "x"))
  old <- new_sasonr_ods_table(df, name = "Print", proc = "Print", template = "base.print")
  old <- ods_table_set(old, "freq", list(level = "x"))
  expect_identical(attr(old, "freq", exact = TRUE), list(level = "x"))
})
