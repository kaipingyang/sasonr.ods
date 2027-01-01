# Context titles and footnotes in sas_ods_html for sas_ods and sas_ods_table.

ohc_ctx_table <- function(name = "Summary", x = c(1, 2)) {
  sas_ods_table(
    data.frame(grp = c("a", "b"), x = x),
    name = name,
    label = name,
    path = paste0("Means.", name),
    context = sas_ods_context(proc = "Means")
  )
}

ohc_register_labels <- function() {
  old <- .ods_providers[["proc_label"]][["lookup"]]
  ods_register("proc_label", "lookup", function(what, name = NULL) {
    if (identical(what, "proctitle")) TRUE else FALSE
  })
  function() {
    e <- .ods_providers[["proc_label"]]
    e[["lookup"]] <- old
  }
}

test_that("sas_ods_html on a stamped sas_ods_table renders its context titles and footnotes", {
  restore <- ohc_register_labels()
  on.exit(restore(), add = TRUE)

  t1 <- ods_table_stamp_context(
    ohc_ctx_table("Summary", c(1, 2)),
    titles = "Single step title",
    footnotes = "Single step foot",
    proclabel = "My Proc Label",
    step = 1L
  )
  doc <- sas_ods_html(t1)
  expect_true(is.character(doc))
  expect_length(doc, 1L)
  expect_match(doc, '<div class="sas-title">Single step title</div>', fixed = TRUE)
  expect_match(doc, '<div class="sas-footnote">Single step foot</div>', fixed = TRUE)
  expect_identical(length(gregexpr('class="sas-title"', doc, fixed = TRUE)[[1L]]), 1L)
  expect_identical(length(gregexpr('class="sas-footnote"', doc, fixed = TRUE)[[1L]]), 1L)
  expect_identical(length(gregexpr("<table", doc, fixed = TRUE)[[1L]]), 1L)

  # Unstamped plain table still matches the bare-list rendering path
  plain <- ohc_ctx_table("Plain")
  expect_identical(sas_ods_html(plain), sas_ods_html(list(plain)))
})

test_that("sas_ods_html on a sas_ods container draws shared context titles once per step group", {
  restore <- ohc_register_labels()
  on.exit(restore(), add = TRUE)

  mk <- function(name, titles, foot, step, proclabel = NULL) {
    ods_table_stamp_context(
      ohc_ctx_table(name),
      titles = titles,
      footnotes = foot,
      proclabel = proclabel,
      step = step
    )
  }
  t1 <- mk("Summary", "Alpha title", "Alpha foot", 1L, "First label")
  t2 <- mk("Summary", "Alpha title", "Alpha foot", 1L, "First label")
  t3 <- mk("OneWayFreqs", "Beta title", "Beta foot", 2L, "Second label")
  o <- sas_ods(list(t1, t2, t3))

  doc <- sas_ods_html(o)
  expect_identical(length(gregexpr('class="sas-title"', doc, fixed = TRUE)[[1L]]), 2L)
  expect_identical(length(gregexpr('class="sas-footnote"', doc, fixed = TRUE)[[1L]]), 2L)
  expect_identical(length(gregexpr('class="sas-proctitle"', doc, fixed = TRUE)[[1L]]), 2L)
  expect_identical(length(gregexpr("<table", doc, fixed = TRUE)[[1L]]), 3L)
  expect_match(doc, '<div class="sas-title">Alpha title</div>', fixed = TRUE)
  expect_match(doc, '<div class="sas-title">Beta title</div>', fixed = TRUE)
  expect_match(doc, '<div class="sas-footnote">Alpha foot</div>', fixed = TRUE)
  expect_match(doc, '<div class="sas-footnote">Beta foot</div>', fixed = TRUE)
  # Order: alpha title, alpha footnote, then beta title, beta footnote
  expect_lt(
    regexpr("Alpha foot", doc, fixed = TRUE)[[1L]],
    regexpr("Beta title", doc, fixed = TRUE)[[1L]]
  )

  # File argument writes the document and returns it invisibly
  f_out <- withr::local_tempfile(fileext = ".html")
  res <- withVisible(sas_ods_html(o, file = f_out))
  expect_false(res$visible)
  expect_identical(paste(readLines(f_out, warn = FALSE), collapse = "\n"), doc)

  # Styled titles fail loud on sas_ods HTML rendering too
  st <- ods_table_stamp_context(
    ohc_ctx_table("Styled"),
    titles = "Styled title",
    footnotes = character(),
    step = 1L,
    styled = TRUE,
    line = 4L
  )
  expect_error(sas_ods_html(sas_ods(list(st))), "TITLE or FOOTNOTE options")
  expect_error(sas_ods_html(st), "TITLE or FOOTNOTE options")
})

test_that("ODS package registers no session HTML method and default error names results", {
  expect_false(
    exists("sas_ods_html.SasSession", envir = asNamespace("sasonr.ods"), inherits = FALSE)
  )
  ns_lines <- readLines(system.file("NAMESPACE", package = "sasonr.ods"), warn = FALSE)
  expect_false(any(grepl("SasSession", ns_lines)))
  r_dir <- testthat::test_path("..", "..", "R")
  if (dir.exists(r_dir)) {
    r_txt <- unlist(lapply(
      list.files(r_dir, pattern = "\\.R$", full.names = TRUE),
      readLines,
      warn = FALSE
    ))
    expect_false(any(grepl("SasSession", r_txt)))
  }

  e1 <- tryCatch(sas_ods_html(42), error = function(e) e)
  expect_true(inherits(e1, "sasonr_error"))
  expect_match(conditionMessage(e1), "result")
  expect_no_match(conditionMessage(e1), "session")
  expect_error(sas_ods_html(list()), "result", class = "sasonr_error")
  expect_error(sas_ods_html(sas_ods(list())), "result", class = "sasonr_error")
})
