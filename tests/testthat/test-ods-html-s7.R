ods_html_test_provider <- function() {
  ods_register("proc_label", "lookup", function(kind, ...) {
    if (identical(kind, "proctitle")) TRUE else character()
  })
}

ods_html_test_cols <- function() {
  sasonr.ods:::sas_ods_cols(
    name = c("grp", "NObs", "x_Mean", "y_Mean"),
    label = c(NA, "N Obs", "Mean", "Mean"),
    format = list(
      NULL,
      list(text = c("2", "2")),
      list(text = c("1.5", "3.5")),
      list(text = c("2.5", "4.5"))
    ),
    align = c("left", "right", "right", "right"),
    role = c("class", "stat", "stat", "stat"),
    width = rep(NA_real_, 4L),
    var = c(NA, NA, "x", "y"),
    stat = c(NA, "nobs", "mean", "mean"),
    info = list(
      list(disp = "grp", label = "Group", char = TRUE),
      list(disp = "NObs", label = "N Obs", char = FALSE),
      list(disp = "x", label = "x", char = FALSE),
      list(disp = "y", label = "y", char = FALSE)
    )
  )
}

ods_html_test_header <- function() {
  ods_header(
    level = c(1L, 1L, 2L, 2L, 2L, 2L),
    text = list("grp", "Summary", "grp", "NObs", "Mean", "Mean"),
    span = c(1L, 3L, 1L, 1L, 1L, 1L),
    columns = list(
      "grp",
      c("NObs", "x_Mean", "y_Mean"),
      "grp",
      "NObs",
      "x_Mean",
      "y_Mean"
    ),
    role = c("class", "title", "class", "stat", "stat", "stat")
  )
}

ods_html_test_df <- function() {
  tibble::tibble(
    grp = c("a", "b"),
    NObs = c(2, 2),
    x_Mean = c(1.5, 3.5),
    y_Mean = c(2.5, 4.5)
  )
}

ods_html_test_new <- function() {
  df <- ods_html_test_df()
  template <- sasonr.ods:::sas_table_template(
    df,
    kind = "base.summary",
    cols = ods_html_test_cols(),
    header = ods_html_test_header(),
    notes = c("A note", "Another note"),
    options = list(print = list(n = 2L))
  )
  sas_ods_table(
    df,
    template = template,
    name = "Summary",
    label = "Summary statistics",
    path = "Means.Summary",
    by = sasonr.ods:::sas_ods_by(
      values = list(grp = "a"),
      text = "grp=a",
      group = 1L,
      info = list(disp = "grp")
    ),
    context = sasonr.ods:::sas_ods_context(proc = "Means")
  )
}

ods_html_test_freq_new <- function() {
  df <- tibble::tibble(
    grp = c("a", "b"),
    Frequency = c(10L, 15L),
    Percent = c(40, 60)
  )
  cols <- sasonr.ods:::sas_ods_cols(
    name = c("grp", "Frequency", "Percent"),
    label = c("grp", "Frequency", "Percent"),
    format = list(
      NULL,
      list(text = c("10", "15")),
      list(text = c("40.00", "60.00"))
    ),
    align = c("left", "right", "right"),
    role = c("class", "stat", "stat"),
    width = rep(NA_real_, 3L),
    var = rep(NA_character_, 3L),
    stat = rep(NA_character_, 3L),
    info = list(NULL, NULL, NULL)
  )
  header <- ods_header(
    level = rep(1L, 3L),
    text = list("grp", "Frequency", "Percent"),
    span = rep(1L, 3L),
    columns = list("grp", "Frequency", "Percent"),
    role = c("class", "stat", "stat")
  )
  freq <- list(test = NULL, text = c("a", "b"), disp = "grp")
  template <- sasonr.ods:::sas_table_template(
    df,
    kind = "base.freq.oneway",
    cols = cols,
    header = header,
    options = list(freq = freq)
  )
  sas_ods_table(
    df,
    template = template,
    name = "Oneway",
    label = "One-way frequencies",
    path = "Freq.OneWay",
    context = sasonr.ods:::sas_ods_context(proc = "Freq")
  )
}

test_that("an S7 summary table renders its heading rows, values and notes", {
  ods_html_test_provider()
  new <- ods_html_test_new()
  frag <- paste(sasonr.ods:::render_html(new), collapse = "\n")
  expect_match(frag, 'summary="Procedure Means: Summary statistics"', fixed = TRUE)
  expect_match(
    frag,
    '<th class="sas-header sas-c sas-b" scope="colgroup" colspan="3">Summary</th>',
    fixed = TRUE
  )
  expect_match(frag, '<td class="sas-data sas-r">1.5</td>', fixed = TRUE)
  expect_match(frag, '<p class="sas-note-text">A note</p>', fixed = TRUE)
  doc <- sas_ods_html(new)
  expect_match(doc, "<html", fixed = TRUE)
  expect_match(doc, "grp=a", fixed = TRUE)
})

test_that("an S7 FREQ table renders through its template option", {
  ods_html_test_provider()
  new <- ods_html_test_freq_new()
  frag <- paste(sasonr.ods:::render_html(new), collapse = "\n")
  expect_match(frag, "One-way frequencies", fixed = TRUE)
  expect_match(frag, "15", fixed = TRUE)
  expect_match(frag, "60.00", fixed = TRUE)
})

test_that("a bare list of S7 tables renders as one document", {
  ods_html_test_provider()
  new <- list(ods_html_test_new(), ods_html_test_freq_new())
  doc <- sas_ods_html(new)
  expect_identical(
    doc,
    sas_ods_html(structure(new, class = "sasonr_ods_list"))
  )
  expect_match(doc, "Summary statistics", fixed = TRUE)
  expect_match(doc, "One-way frequencies", fixed = TRUE)
})

test_that("a result whose tables are S7 tables gives HTML", {
  ods_html_test_provider()
  res <- structure(
    list(),
    class = "sasonr_result",
    html_output = list(list(
      proc = "Means",
      titles = "A title",
      footnotes = "A footnote",
      tables = list(ods_html_test_new(), ods_html_test_freq_new())
    ))
  )
  doc <- sas_ods_html(res)
  expect_match(doc, "A title", fixed = TRUE)
  expect_match(doc, "One-way frequencies", fixed = TRUE)
})

test_that("only a bare list of ODS tables is rendered as a table collection", {
  ods_html_test_provider()
  expect_error(sas_ods_html(list()), class = "sasonr_error")
  expect_error(sas_ods_html(list(list(x = 1))), class = "sasonr_error")
  data <- structure(list(Summary = tibble::tibble(x = 1)), class = c("sasonr_ods_data", "list"))
  expect_error(sas_ods_html(data), class = "sasonr_error")
  expect_true(grepl("<html", sas_ods_html(list(ods_html_test_new())), fixed = TRUE))
})
