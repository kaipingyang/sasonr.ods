test_that("B4 layouts render PRINT, REPORT and TABULATE table models in ODS", {
  ft <- b4_fixture_tables()
  m1 <- layout_print(ft$print, "listing")
  expect_true(is.list(m1) && length(m1$cells) > 0L)
  m2 <- layout_report(ft$report, "listing")
  expect_true(is.list(m2) && length(m2$cells) > 0L)
  m3 <- layout_tabulate(ft$tabulate, "listing")
  expect_true(is.list(m3) && length(m3$cells) > 0L)
})

test_that("sas_ods_listing() renders PRINT, REPORT and TABULATE tables standalone", {
  # runs in the sasonr.ods namespace without attaching sasonr
  expect_false("sasonr" %in% loadedNamespaces())
  ft <- b4_fixture_tables()
  ex <- b4_expected_listing()

  expect_identical(as.character(sas_ods_listing(ft$print)), ex$print)
  expect_identical(as.character(sas_ods_listing(list(ft$report))), ex$report)
  expect_identical(as.character(sas_ods_listing(ft$tabulate)), ex$tabulate)

  # S7 container sas_ods and mixed-template list combine consecutive runs
  o <- sas_ods(list(ft$print, ft$report, ft$tabulate))
  got_o <- as.character(sas_ods_listing(o))
  expect_identical(got_o, c(ex$print, ex$report, ex$tabulate))

  # writing to a file writes the lines and returns invisibly with the lines
  f <- tempfile(fileext = ".lst")
  on.exit(unlink(f), add = TRUE)
  ret <- withVisible(sas_ods_listing(ft$print, file = f))
  expect_false(ret$visible)
  expect_identical(readLines(f, warn = FALSE), ex$print)

  expect_error(sas_ods_listing(42), "must be a sas_ods_table")
  expect_error(sas_ods_listing(list(1, 2)), "expects ODS tables")
})
