test_that("sas_ods_rtf() renders an ODS table to RTF text and writes a file without core", {
  expect_false("sasonr" %in% loadedNamespaces())
  opts <- list(
    print = list(
      cols = list(list(name = "x", head = "x", char = FALSE, obs = FALSE, minw = 1L)),
      text = list(list(values = c("1", "2"))),
      sums = character(),
      data_label = "",
      last = TRUE,
      row_header = FALSE
    )
  )
  tb <- sas_ods_table(
    data.frame(x = c(1, 2)),
    kind = "base.print",
    options = opts
  )
  rtf <- sas_ods_rtf(tb, style = "RTF")
  expect_true(is.character(rtf) && length(rtf) > 5L)
  expect_true(startsWith(rtf[1L], "{\\rtf1"))
  expect_true(any(grepl("x", rtf, fixed = TRUE)))

  # sas_ods container and list of tables also work
  expect_true(length(sas_ods_rtf(list(tb))) > 5L)
  expect_true(length(sas_ods_rtf(sas_ods(list(tb)))) > 5L)

  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f), add = TRUE)
  ret <- withVisible(sas_ods_rtf(tb, file = f, style = "RTF"))
  expect_false(ret$visible)
  expect_identical(readLines(f, warn = FALSE), rtf)
  expect_error(sas_ods_rtf(42), "must be an ODS table")
})

test_that("sas_proc_template() is exported, fails loud and its example runs", {
  expect_true("sas_proc_template" %in% getNamespaceExports("sasonr.ods"))
  cls <- tryCatch(
    sasonr.ods::sas_proc_template("proc template; run;"),
    error = function(e) class(e)[1L]
  )
  expect_identical(cls, "sasonr_unsupported")
  expect_error(sas_proc_template(NA_character_), "must be a character vector")
})
