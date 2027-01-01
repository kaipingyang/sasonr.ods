test_that("sas_ods @listing computes listing lines of PRINT, REPORT and TABULATE tables", {
  expect_false("sasonr" %in% loadedNamespaces())
  ft <- b4_fixture_tables()
  ex <- b4_expected_listing()

  o <- sas_ods(list(ft$print, ft$report, ft$tabulate))
  expect_identical(o@listing, as.character(sas_ods_listing(o)))
  expect_identical(o@listing, c(ex$print, ex$report, ex$tabulate))
  expect_true(is.character(o@listing))

  # each single-table container renders its own template
  expect_identical(sas_ods(ft$print)@listing, ex$print)
  expect_identical(sas_ods(ft$report)@listing, ex$report)
  expect_identical(sas_ods(ft$tabulate)@listing, ex$tabulate)
  expect_identical(sas_ods()@listing, character())
})

test_that("@listing is computed from @tables on every read and is read-only", {
  ft <- b4_fixture_tables()
  ex <- b4_expected_listing()
  o <- sas_ods(list(ft$print, ft$tabulate))
  expect_false(any(nzchar(o@listing) & grepl("^  g          v$", o@listing)))

  # replace stored tables: computed listing reflects the new tables (not stored/cached)
  o2 <- o
  o2@tables <- list(ft$report)
  expect_identical(o2@listing, ex$report)
  expect_identical(o@listing, c(ex$print, ex$tabulate))

  expect_error(o@listing <- "x", "read-only")
})

test_that("a sas_ods subclass overriding @output inherits the computed @listing", {
  ft <- b4_fixture_tables()
  ex <- b4_expected_listing()
  sub_cls <- S7::new_class(
    "b5_proc_ods",
    parent = sas_ods,
    properties = list(
      output = S7::new_property(
        S7::class_list,
        getter = function(self) list(custom_only = self@tables[[1L]]@data)
      )
    )
  )
  sub <- sub_cls(list(ft$print, ft$report))
  expect_identical(names(sub@output), "custom_only")
  expect_identical(sub@listing, c(ex$print, ex$report))
})

test_that("@listing fails loud for table templates ODS listing does not render yet", {
  t_other <- sas_ods_table(data.frame(x = 1), name = "Summary", kind = "base.summary")
  expect_error(sas_ods(t_other)@listing, "does not render ODS template")
  expect_false(is.null(sas_ods_output_default(list(t_other))))
})
