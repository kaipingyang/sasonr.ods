# Pure output tests moved from core tests/testthat/test-ods-table.R.

ods_example <- function() {
  x <- tibble::tibble(grp = c("a", "b"), NObs = c(2, 2), x_Mean = c(1.5, 3.5))
  cols <- sasonr.ods:::sas_ods_cols(
    name = c("grp", "NObs", "x_Mean"),
    label = c(NA, "N Obs", "Mean"),
    role = c("class", "stat", "stat"),
    var = c(NA, NA, "x"),
    stat = c(NA, "nobs", "mean")
  )
  header <- sasonr.ods:::sas_ods_header(
    level = c(1, 1, 1),
    text = list("grp", c("N", "Obs"), "Mean"),
    span = c(1, 1, 1),
    columns = list("grp", "NObs", "x_Mean"),
    role = c("class", "stat", "stat")
  )
  sas_ods_table(
    x,
    name = "Summary",
    label = "Summary statistics",
    path = "Means.Summary",
    context = sas_ods_context(proc = "Means"),
    kind = "base.summary",
    cols = cols,
    header = header
  )
}

test_that("an sas_ods_table is an S7 value with its metadata", {
  t <- ods_example()
  expect_true(S7::S7_inherits(t, sas_ods_table))
  expect_identical(t@path, "Means.Summary")
  expect_identical(t@data$x_Mean, c(1.5, 3.5))
  expect_identical(ods_table_get(t, "proc"), "Means")
})

test_that("the S7 validator rejects inconsistent metadata", {
  expect_error(ods_table_set(ods_example(), "path", character()), "path")
  x <- ods_example()@data
  bad_cols <- sasonr.ods:::sas_ods_cols(
    name = c("grp", "nobs", "x_Mean"),
    role = c("class", "stat", "stat")
  )
  expect_error(sas_ods_table(x, name = "Summary", kind = "base.summary", cols = bad_cols), "cols")
  bad_header <- sasonr.ods:::sas_ods_header(
    level = c(1, 1),
    text = list("grp", "zz"),
    span = c(1, 1),
    columns = list("grp", "zz"),
    role = c("class", "stat")
  )
  good_cols <- ods_example()@template@cols
  expect_error(
    sas_ods_table(
      x,
      name = "Summary",
      kind = "base.summary",
      cols = good_cols,
      header = bad_header
    ),
    "header"
  )
})

test_that("print shows name, path, template, context and rows", {
  out <- capture.output(print(ods_example()))
  expect_identical(
    out[1:4],
    c(
      "<sas_ods_table> Summary (Summary statistics)",
      "  path:     Means.Summary",
      "  data:     2 rows x 3 columns",
      "  template: base.summary"
    )
  )
  expect_true(grepl("proc Means", out[5], fixed = TRUE))
})

test_that("ods_cols() and ods_header() build what tibble::tibble() builds", {
  info <- list(disp = "x", label = "The x", fmt = list(name = "best", w = 8))
  args <- list(
    name = c("x_N", "x_Mean"),
    label = c(a = "N", b = "Mean"),
    format = list(list(engine = "count"), NULL),
    role = "stat",
    var = "x",
    stat = c("n", "mean"),
    info = list(info)
  )
  n <- length(args$name)
  ref <- tibble::tibble(
    name = args$name,
    label = vctrs::vec_recycle(args$label, n),
    format = vctrs::vec_recycle(args$format, n),
    hidden = vctrs::vec_recycle(FALSE, n),
    role = vctrs::vec_recycle(args$role, n),
    var = vctrs::vec_recycle(args$var, n),
    stat = vctrs::vec_recycle(args$stat, n),
    info = vctrs::vec_recycle(args$info, n)
  )
  expect_identical(do.call(sasonr.ods:::ods_cols, args), ref)
  expect_identical(
    sasonr.ods:::ods_cols(),
    tibble::tibble(
      name = character(),
      label = character(),
      format = list(),
      hidden = logical(),
      role = character(),
      var = character(),
      stat = character(),
      info = list()
    )
  )
  expect_identical(
    sasonr.ods:::ods_cols("a", var = NULL),
    tibble::tibble(
      name = "a",
      label = NA_character_,
      format = list(NULL),
      hidden = FALSE,
      role = "stat",
      stat = NA_character_,
      info = list(NULL)
    )
  )
  expect_identical(
    sasonr.ods:::ods_header(
      level = 1,
      text = list("a", c("N", "Obs")),
      span = 1,
      columns = list("a", "b"),
      role = "stat"
    ),
    tibble::tibble(
      level = 1L,
      text = list("a", c("N", "Obs")),
      span = 1L,
      columns = list("a", "b"),
      role = "stat"
    )
  )
  expect_identical(
    sasonr.ods:::ods_header(),
    tibble::tibble(
      level = integer(),
      text = list(),
      span = integer(),
      columns = list(),
      role = character()
    )
  )
})
