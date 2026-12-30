# Pure output tests moved from core tests/testthat/test-ods-table.R.

ods_example <- function() {
  x <- tibble::tibble(grp = c("a", "b"), NObs = c(2, 2), x_Mean = c(1.5, 3.5))
  cols <- sasonr.ods:::ods_cols(
    name = c("grp", "NObs", "x_Mean"),
    label = c(NA, "N Obs", "Mean"),
    role = c("class", "stat", "stat"),
    var = c(NA, NA, "x"),
    stat = c(NA, "nobs", "mean")
  )
  header <- sasonr.ods:::ods_header(
    level = c(1, 1, 1),
    text = list("grp", c("N", "Obs"), "Mean"),
    span = c(1, 1, 1),
    columns = list("grp", "NObs", "x_Mean"),
    role = c("class", "stat", "stat")
  )
  sasonr.ods:::new_sasonr_ods_table(
    x,
    name = "Summary",
    label = "Summary statistics",
    path = "Means.Summary",
    proc = "Means",
    template = "base.summary",
    cols = cols,
    header = header
  )
}

test_that("a sasonr_ods_table is a tibble with its metadata", {
  t <- ods_example()
  expect_s3_class(t, c("sasonr_ods_table", "tbl_df"))
  expect_identical(attr(t, "path"), "Means.Summary")
  expect_identical(t$x_Mean, c(1.5, 3.5))
  expect_invisible(sasonr.ods:::validate_sasonr_ods_table(t))
})

test_that("the validator rejects inconsistent metadata", {
  t <- ods_example()
  attr(t, "path") <- character()
  expect_error(sasonr.ods:::validate_sasonr_ods_table(t), "path")
  t <- ods_example()
  attr(t, "cols")$name[2] <- "nobs"
  expect_error(sasonr.ods:::validate_sasonr_ods_table(t), "cols")
  t <- ods_example()
  attr(t, "header")$columns[[1]] <- "zz"
  expect_error(sasonr.ods:::validate_sasonr_ods_table(t), "header")
})

test_that("print shows name, path, columns with roles and rows", {
  out <- capture.output(print(ods_example()))
  expect_identical(
    out[1:3],
    c(
      "<sasonr_ods_table> Summary (Summary statistics)",
      "  path:     Means.Summary",
      "  proc:     Means, template base.summary"
    )
  )
  expect_true("    grp [class]" %in% out)
  expect_true("    x_Mean [stat] \"Mean\"" %in% out)
  expect_identical(out[length(out)], "  rows:     2")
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
