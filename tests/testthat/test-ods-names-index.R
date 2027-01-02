# Base-generic methods `names()` and `[[` on the `sas_ods` container.

make_index_test_tables <- function() {
  list(
    sas_ods_table(
      data.frame(grp = c("a", "b"), mean = c(1.5, 3.5)),
      name = "Summary",
      path = "Means.Summary"
    ),
    sas_ods_table(data.frame(n = 4), name = "Moments", path = "Univariate.Moments")
  )
}

test_that("names() on sas_ods returns the table names and @names still works", {
  o <- sas_ods(make_index_test_tables())
  expect_identical(names(o), c("Summary", "Moments"))
  expect_identical(names(o), o@names)
  expect_true(is.character(names(o)))
})

test_that("[[ on sas_ods returns data frames by name and position", {
  tabs <- make_index_test_tables()
  o <- sas_ods(tabs)
  expect_identical(o[["Summary"]], tabs[[1L]]@data)
  expect_identical(o[["Summary"]], o@output[["Summary"]])
  expect_false(S7::S7_inherits(o[["Summary"]], sas_ods_table))
  expect_identical(o[[1L]], tabs[[1L]]@data)
  expect_identical(o[[2]], tabs[[2L]]@data)

  tib <- sas_ods_table(tibble::tibble(x = 1:2), name = "Print", path = "P")
  ot <- sas_ods(list(tib))
  expect_true(tibble::is_tibble(ot[["Print"]]))
  expect_true(tibble::is_tibble(ot[[1]]))
})

test_that("character [[ uses @output stacking", {
  t1 <- sas_ods_table(data.frame(v = 1), name = "Summary", path = "A.Summary")
  t2 <- sas_ods_table(data.frame(v = 2), name = "Summary", path = "B.Summary")
  o <- sas_ods(list(t1, t2))
  expect_identical(o[["Summary"]], data.frame(v = c(1, 2)))
  expect_identical(o[["Summary"]], o@output[["Summary"]])
  expect_identical(o[[1]], data.frame(v = 1))
})

test_that("[[ fails loud listing known names and handles invalid subscripts", {
  o <- sas_ods(make_index_test_tables())
  expect_error(o[["NoSuchTable"]], class = "sasonr_error")
  err <- tryCatch(o[["NoSuchTable"]], error = function(e) e)
  expect_match(conditionMessage(err), "Summary", fixed = TRUE)
  expect_match(conditionMessage(err), "Moments", fixed = TRUE)
  expect_match(conditionMessage(err), "NoSuchTable", fixed = TRUE)
  err_empty <- tryCatch(sas_ods()[["Summary"]], error = function(e) e)
  expect_true(inherits(err_empty, "sasonr_error"))
  expect_match(conditionMessage(err_empty), "none", fixed = TRUE)
  expect_error(o[[99L]])
  for (bad in list(
    -1L,
    0L,
    1.5,
    TRUE,
    c("Summary", "Moments"),
    c(1, 2),
    NA_character_,
    NA_integer_,
    NULL
  )) {
    expect_error(o[[bad]], class = "sasonr_error")
  }

  empty <- sas_ods()
  expect_identical(names(empty), character())
  expect_error(empty[["Summary"]])
  expect_error(empty[[1L]])
})

test_that("base names and [[ are not shadowed by the package namespace", {
  ns <- asNamespace("sasonr.ods")
  expect_false(exists("names", envir = ns, inherits = FALSE))
  expect_false(exists("[[", envir = ns, inherits = FALSE))

  expect_identical(names(list(a = 1L)), "a")
  expect_identical(list(a = 1L)[[1L]], 1L)
  df <- data.frame(x = 1:2)
  expect_identical(df[1, ], 1L)
  expect_identical(df[1, , drop = FALSE], data.frame(x = 1L))

  local_check <- evalq(
    list(n = names(list(b = 2L)), idx = list(b = 2L)[[1L]]),
    envir = ns
  )
  expect_identical(local_check, list(n = "b", idx = 2L))
  o <- sas_ods(make_index_test_tables())
  expect_identical(names(o@output), c("Summary", "Moments"))
})
