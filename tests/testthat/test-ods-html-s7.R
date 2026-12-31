# The HTML renderer reads an ODS table only through ods_table_get() and
# ods_table_data(): the legacy S3 table and the S7 table render identically
# (B2 transition).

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

ods_html_test_legacy <- function() {
  tb <- new_sasonr_ods_table(
    ods_html_test_df(),
    name = "Summary",
    label = "Summary statistics",
    path = "Means.Summary",
    proc = "Means",
    template = "base.summary",
    by = list(
      values = list(grp = "a"),
      text = "grp=a",
      group = 1L,
      info = list(disp = "grp")
    ),
    cols = ods_cols(
      name = c("grp", "NObs", "x_Mean", "y_Mean"),
      label = c(NA, "N Obs", "Mean", "Mean"),
      format = list(
        NULL,
        list(text = c("2", "2")),
        list(text = c("1.5", "3.5")),
        list(text = c("2.5", "4.5"))
      ),
      role = c("class", "stat", "stat", "stat"),
      var = c(NA, NA, "x", "y"),
      stat = c(NA, "nobs", "mean", "mean"),
      info = list(
        list(disp = "grp", label = "Group", char = TRUE),
        list(disp = "NObs", label = "N Obs", char = FALSE),
        list(disp = "x", label = "x", char = FALSE),
        list(disp = "y", label = "y", char = FALSE)
      )
    ),
    header = ods_html_test_header(),
    notes = c("A note", "Another note")
  )
  attr(tb, "print") <- list(n = 2L)
  tb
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

ods_html_test_freq_legacy <- function() {
  df <- tibble::tibble(
    grp = c("a", "b"),
    Frequency = c(10L, 15L),
    Percent = c(40, 60)
  )
  cols <- ods_cols(
    name = c("grp", "Frequency", "Percent"),
    label = c("grp", "Frequency", "Percent"),
    format = list(
      NULL,
      list(text = c("10", "15")),
      list(text = c("40.00", "60.00"))
    ),
    role = c("class", "stat", "stat")
  )
  header <- ods_header(
    level = rep(1L, 3L),
    text = list("grp", "Frequency", "Percent"),
    span = rep(1L, 3L),
    columns = list("grp", "Frequency", "Percent"),
    role = c("class", "stat", "stat")
  )
  tb <- new_sasonr_ods_table(
    df,
    name = "Oneway",
    label = "One-way frequencies",
    path = "Freq.OneWay",
    proc = "Freq",
    template = "base.freq.oneway",
    cols = cols,
    header = header
  )
  freq <- list(test = NULL, text = c("a", "b"), disp = "grp")
  attr(tb, "freq") <- freq
  tb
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

test_that("the legacy table and the S7 table give the same HTML", {
  ods_html_test_provider()
  old <- ods_html_test_legacy()
  new <- ods_html_test_new()
  expect_identical(ods_table_get(new, "print"), ods_table_get(old, "print"))
  expect_identical(sas_ods_html(new), sas_ods_html(old))
  expect_identical(
    sasonr.ods:::render_html(new),
    sasonr.ods:::render_html(old)
  )
})

test_that("the template options read through the accessor render identically", {
  ods_html_test_provider()
  old <- ods_html_test_freq_legacy()
  new <- ods_html_test_freq_new()
  expect_identical(ods_table_get(new, "freq"), ods_table_get(old, "freq"))
  expect_identical(sas_ods_html(new), sas_ods_html(old))
  expect_identical(
    sasonr.ods:::render_html(new),
    sasonr.ods:::render_html(old)
  )
})

test_that("a list of S7 tables and a list of legacy tables give the same HTML", {
  ods_html_test_provider()
  old <- list(ods_html_test_legacy(), ods_html_test_freq_legacy())
  new <- list(ods_html_test_new(), ods_html_test_freq_new())
  expect_identical(sas_ods_html(new), sas_ods_html(old))
  expect_identical(
    sas_ods_html(new),
    sas_ods_html(structure(old, class = "sasonr_ods_list"))
  )
})

test_that("a result whose tables are S7 tables gives the same HTML", {
  ods_html_test_provider()
  result <- function(tables) {
    structure(
      list(),
      class = "sasonr_result",
      html_output = list(list(
        proc = "Means",
        titles = "A title",
        footnotes = "A footnote",
        tables = tables
      ))
    )
  }
  old <- result(list(ods_html_test_legacy(), ods_html_test_freq_legacy()))
  new <- result(list(ods_html_test_new(), ods_html_test_freq_new()))
  expect_identical(sas_ods_html(new), sas_ods_html(old))
})

test_that("only a bare list of ODS tables is rendered as a table collection", {
  ods_html_test_provider()
  expect_error(sas_ods_html(list()), class = "sasonr_error")
  expect_error(sas_ods_html(list(list(x = 1))), class = "sasonr_error")
  # the data list of a procedure result is not a table collection
  data <- structure(list(Summary = tibble::tibble(x = 1)), class = c("sasonr_ods_data", "list"))
  expect_error(sas_ods_html(data), class = "sasonr_error")
  expect_true(grepl("<html", sas_ods_html(list(ods_html_test_new())), fixed = TRUE))
})
