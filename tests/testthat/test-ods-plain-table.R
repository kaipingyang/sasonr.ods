# Standalone default rendering of plain data-frame sas_ods_table values.

test_that("plain numeric and character table renders in listing, RTF and HTML", {
  d <- data.frame(grp = c("a", "b"), x = c(1.25, 2))
  tbl <- sas_ods_table(d, name = "Summary", label = "Summary")

  lines <- sas_ods_listing(tbl)
  expect_true(is.character(lines) && length(lines) > 0L)
  txt <- paste(lines, collapse = "\n")
  expect_match(txt, "grp", fixed = TRUE)
  expect_match(txt, "x", fixed = TRUE)
  expect_match(txt, "1.25", fixed = TRUE)
  expect_match(txt, "2", fixed = TRUE)

  f_lst <- withr::local_tempfile(fileext = ".txt")
  out_l <- sas_ods_listing(tbl, file = f_lst)
  expect_identical(out_l, lines)
  expect_s3_class(lines, "sas_listing")
  expect_identical(readLines(f_lst, warn = FALSE), as.character(lines))

  rtf <- sas_ods_rtf(tbl)
  expect_true(is.character(rtf) && length(rtf) > 3L)
  expect_match(paste(rtf, collapse = "\n"), "grp", fixed = TRUE)
  f_rtf <- withr::local_tempfile(fileext = ".rtf")
  out_r <- sas_ods_rtf(tbl, file = f_rtf)
  expect_identical(out_r, rtf)
  expect_true(file.exists(f_rtf))

  doc <- sas_ods_html(tbl)
  expect_length(doc, 1L)
  expect_match(doc, "<table", fixed = TRUE)
  expect_match(doc, ">grp<", fixed = TRUE)
  expect_match(doc, ">1.25<", fixed = TRUE)
  expect_match(doc, ">a<", fixed = TRUE)
  f_html <- withr::local_tempfile(fileext = ".html")
  out_h <- sas_ods_html(tbl, file = f_html)
  expect_identical(out_h, doc)
  expect_identical(paste(readLines(f_html, warn = FALSE), collapse = "\n"), doc)

  o <- sas_ods(list(tbl))
  expect_identical(sas_ods_listing(o), lines)
  expect_match(sas_ods_html(o), "1.25", fixed = TRUE)
  expect_true(all(c("grp", "x") %in% names(o@output$Summary)))
})

test_that("plain table uses variable labels when non-empty and column formats", {
  d <- data.frame(
    grp = c("a", "b"),
    x = c(1.25, 2),
    day = as.Date(c("2027-01-01", "2027-01-02")),
    y = c(3, 4)
  )
  attr(d$grp, "label") <- "Group name"
  attr(d$x, "label") <- "Measured value"
  attr(d$x, "haven_meta") <- sas_var_meta(format = "8.2")
  attr(d$day, "haven_meta") <- sas_var_meta(format = "DATE9.")
  attr(d$y, "label") <- ""

  tbl <- sas_ods_table(d, name = "Demo", label = "Demo table")
  doc <- sas_ods_html(tbl)
  expect_match(doc, ">Group name<", fixed = TRUE)
  expect_match(doc, ">Measured value<", fixed = TRUE)
  expect_match(doc, ">day<", fixed = TRUE)
  expect_match(doc, ">y<", fixed = TRUE)
  expect_match(doc, ">1.25<", fixed = TRUE)
  expect_match(doc, ">2.00<", fixed = TRUE)
  expect_match(doc, ">01JAN2027<", fixed = TRUE)
  expect_match(doc, ">02JAN2027<", fixed = TRUE)

  rtf <- paste(sas_ods_rtf(tbl), collapse = "\n")
  expect_match(rtf, "Group name", fixed = TRUE)
  expect_match(rtf, "2.00", fixed = TRUE)
  expect_match(rtf, "01JAN2027", fixed = TRUE)

  lst <- paste(sas_ods_listing(tbl), collapse = "\n")
  expect_match(lst, "Group", fixed = TRUE)
  expect_match(lst, "2.00", fixed = TRUE)
  expect_match(lst, "01JAN2027", fixed = TRUE)
})

test_that("plain table with zero rows renders cleanly", {
  tbl <- sas_ods_table(data.frame(x = numeric(), s = character()))
  doc <- sas_ods_html(tbl)
  expect_match(doc, "<table", fixed = TRUE)
  expect_match(doc, ">x<", fixed = TRUE)
  expect_true(length(sas_ods_listing(tbl)) > 0L)
  expect_true(length(sas_ods_rtf(tbl)) > 0L)
})

test_that("unknown and unsupported options on plain tables fail loud", {
  d <- data.frame(x = c(1, 2))
  expect_error(
    sas_ods_table(d, options = list(no_such_option_c4xyz = 1)),
    "unknown options"
  )

  t_opt <- sas_ods_table(d, options = list(report = list(unused = 1)))
  expect_error(sas_ods_listing(t_opt), class = "sasonr_unsupported")
  expect_error(sas_ods_rtf(t_opt), class = "sasonr_unsupported")
  expect_error(sas_ods_html(t_opt), class = "sasonr_unsupported")
  expect_error(sas_ods_html(sas_ods(list(t_opt))), class = "sasonr_unsupported")
  expect_error(sas_ods_html(list(t_opt)), class = "sasonr_unsupported")

  t_empty_cols <- sas_ods_table(data.frame(a = 1)[, FALSE])
  expect_error(sas_ods_html(t_empty_cols), class = "sasonr_unsupported")
  expect_error(sas_ods_listing(t_empty_cols), class = "sasonr_unsupported")
  expect_error(sas_ods_rtf(t_empty_cols), class = "sasonr_unsupported")
})

test_that("tables carrying a print options bag never take the plain default path", {
  d <- data.frame(x = c(1, 2))
  t_proc <- sas_ods_table(d, options = list(print = list(marker = 1L)))
  expect_false(sasonr.ods:::ods_plain_table_p(t_proc))

  old <- .ods_providers[["html_template"]][["print"]]
  on.exit(
    {
      e <- .ods_providers[["html_template"]]
      e[["print"]] <- old
    },
    add = TRUE
  )
  ods_register("html_template", "print", function(tb) {
    "<table class=\"sas-table\"><tr><td>provider path</td></tr></table>"
  })
  expect_match(sas_ods_html(t_proc), "provider path", fixed = TRUE)
  expect_false(ods_table_get(t_proc, "print") %in% c(NA))
})
