# Pure ODS table fixtures built by our R engine on invented data (B4 tests).
# Reconstructs sasonr.ods tables using only ODS constructors.
b4_fixture_tables <- function() {
  specs <- list(
    list(
      data = structure(
        list(Obs = 1:4, g = c("A", "B", "A", "B"), i = c(1, 2, 3, 4), v = c(10, 20, 30, 40)),
        row.names = c(NA, -4L),
        class = c("tbl_df", "tbl", "data.frame")
      ),
      props = list(
        name = NULL,
        kind = "base.print",
        cols = structure(
          list(
            name = c("Obs", "g", "i", "v"),
            label = c(NA_character_, NA_character_, NA_character_, NA_character_),
            format = list(NULL, NULL, NULL, NULL),
            align = c("right", "left", "right", "right"),
            role = c("var", "var", "var", "var"),
            hidden = c(FALSE, FALSE, FALSE, FALSE),
            width = c(NA_real_, NA_real_, NA_real_, NA_real_),
            var = c(NA_character_, NA_character_, NA_character_, NA_character_),
            stat = c(NA_character_, NA_character_, NA_character_, NA_character_),
            info = list(NULL, NULL, NULL, NULL)
          ),
          row.names = c(NA, -4L),
          class = c("tbl_df", "tbl", "data.frame")
        ),
        header = structure(
          list(
            level = c(1L, 1L, 1L, 1L),
            text = list("Obs", "g", "i", "v"),
            span = c(1L, 1L, 1L, 1L),
            columns = list(
              "Obs",
              "g",
              "i",
              "v"
            ),
            role = c("var", "var", "var", "var")
          ),
          row.names = c(NA, -4L),
          class = c("tbl_df", "tbl", "data.frame")
        ),
        display = NULL,
        rows = NULL,
        notes = character(0),
        options = list(
          print = list(
            cols = list(
              list(name = "Obs", head = "Obs", char = FALSE, obs = TRUE, minw = 1L),
              list(
                name = "g",
                head = "g",
                label = FALSE,
                char = TRUE,
                fw = NULL,
                label_fmt = FALSE,
                label_fmt_w = FALSE,
                minw = NULL
              ),
              list(
                name = "i",
                head = "i",
                label = FALSE,
                char = FALSE,
                fw = NULL,
                label_fmt = FALSE,
                label_fmt_w = FALSE,
                minw = NULL
              ),
              list(
                name = "v",
                head = "v",
                label = FALSE,
                char = FALSE,
                fw = NULL,
                label_fmt = FALSE,
                label_fmt_w = FALSE,
                minw = NULL
              )
            ),
            text = list(
              list(values = c("1", "2", "3", "4")),
              list(
                values = c("A", "B", "A", "B"),
                sub = NULL,
                grand = NULL,
                rounded = NULL,
                dec = NULL,
                sfw = NULL,
                hdec = NULL
              ),
              list(
                values = c("1", "2", "3", "4"),
                sub = NULL,
                grand = NULL,
                rounded = NULL,
                dec = NULL,
                sfw = 1L,
                hdec = FALSE
              ),
              list(
                values = c("10", "20", "30", "40"),
                sub = NULL,
                grand = NULL,
                rounded = NULL,
                dec = NULL,
                sfw = 2L,
                hdec = FALSE
              )
            ),
            sums = character(0),
            data_label = "Data Set WORK.T",
            sub_label = NULL,
            last = TRUE,
            n = NULL,
            split = NULL,
            first = TRUE,
            row_header = TRUE,
            id_n = 0L
          )
        )
      ),
      tname = "Print"
    ),
    list(
      data = structure(
        list("_BREAK_" = c("", "")),
        row.names = c(NA, -2L),
        class = c("tbl_df", "tbl", "data.frame")
      ),
      props = list(
        name = NULL,
        kind = "base.report",
        cols = structure(
          list(
            name = "_BREAK_",
            label = NA_character_,
            format = list(NULL),
            align = "left",
            role = "var",
            hidden = FALSE,
            width = NA_real_,
            var = NA_character_,
            stat = NA_character_,
            info = list(NULL)
          ),
          row.names = c(NA, -1L),
          class = c("tbl_df", "tbl", "data.frame")
        ),
        header = structure(
          list(
            level = 1L,
            text = list("_BREAK_"),
            span = 1L,
            columns = list(
              "_BREAK_"
            ),
            role = "var"
          ),
          row.names = c(NA, -1L),
          class = c("tbl_df", "tbl", "data.frame")
        ),
        display = NULL,
        rows = NULL,
        notes = character(0),
        options = list(
          report = list(
            items = list(
              list(
                var = "g",
                alias = "g",
                char = TRUE,
                usage = "group",
                stat = NULL,
                fmt = NULL,
                width = 1L,
                heading = "g",
                just = "l",
                just_set = FALSE,
                spacing = 2L,
                order = "formatted",
                descending = FALSE,
                missing = FALSE,
                noprint = FALSE,
                flow = FALSE,
                line = 3L
              ),
              list(
                var = "v",
                alias = "v",
                char = FALSE,
                usage = "analysis",
                stat = "sum",
                fmt = NULL,
                width = 9L,
                heading = "v",
                just = "r",
                just_set = FALSE,
                spacing = 2L,
                order = "formatted",
                descending = FALSE,
                missing = FALSE,
                noprint = FALSE,
                flow = FALSE,
                line = 3L
              )
            ),
            kind = c("data", "data"),
            rule = c(NA_character_, NA_character_),
            text = list(
              c("A", "B"),
              c("40", "60")
            ),
            full = list(c("A", "B"), c(NA_character_, NA_character_)),
            ltext = c(NA_character_, NA_character_),
            lcol = c(NA_integer_, NA_integer_),
            valued = structure(c(TRUE, TRUE, TRUE, TRUE), dim = c(2L, 2L)),
            headline = FALSE,
            headskip = FALSE,
            noheader = FALSE,
            split = "/",
            line = 3L,
            page_lines = list(before = NULL, after = NULL)
          )
        )
      ),
      tname = "Report"
    ),
    list(
      data = structure(
        list(g = c("A", "B"), "_C1_" = c(20, 30)),
        row.names = c(NA, -2L),
        class = c("tbl_df", "tbl", "data.frame")
      ),
      props = list(
        name = NULL,
        kind = "base.tabulate",
        cols = structure(
          list(
            name = c("g", "_C1_"),
            label = c(NA_character_, NA_character_),
            format = list(NULL, list(name = "", w = 12L, d = 2L, char = FALSE, text = "12.2")),
            align = c("left", "left"),
            role = c("class", "stat"),
            hidden = c(TRUE, FALSE),
            width = c(NA_real_, NA_real_),
            var = c("g", "v"),
            stat = c(NA, "mean"),
            info = list(
              list(
                name = "g",
                disp = "g",
                char = TRUE,
                len = 1L,
                fmt = NULL,
                informat = NULL,
                label = NULL
              ),
              NULL
            )
          ),
          row.names = c(NA, -2L),
          class = c("tbl_df", "tbl", "data.frame")
        ),
        header = structure(
          list(
            level = 1:2,
            text = list("v", "Mean"),
            span = c(1L, 1L),
            columns = list(
              "_C1_",
              "_C1_"
            ),
            role = c("var", "stat"),
            rowspan = c(1L, 1L)
          ),
          row.names = c(NA, -2L),
          class = c("tbl_df", "tbl", "data.frame")
        ),
        display = NULL,
        rows = NULL,
        notes = character(0),
        options = list(
          row_header = structure(
            list(
              row = c(1L, 1L, 2L),
              nrow = c(2L, 1L, 1L),
              col = c(1L, 1L, 1L),
              ncol = c(1L, 1L, 1L),
              text = list("g", "A", "B"),
              role = c("title", "class", "class"),
              heading = c(TRUE, FALSE, FALSE)
            ),
            row.names = c(NA, -3L),
            class = c("tbl_df", "tbl", "data.frame")
          ),
          formats = list(list(
            list(name = "", w = 12L, d = 2L, char = FALSE, text = "12.2"),
            list(name = "", w = 12L, d = 2L, char = FALSE, text = "12.2")
          )),
          cell_stats = list(
            c("mean", "mean")
          ),
          format_source = list(c("default", "default")),
          page = NULL,
          box = NULL,
          misstext = ".",
          table = 1L,
          cells = list(
            list(row = 1L, col = 1L, key = c(g = 1L), var = "v", stat = "mean", n = 2L, value = 20),
            list(
              row = 2L,
              col = 1L,
              key = c(g = 2L),
              var = "v",
              stat = "mean",
              n = 2L,
              value = 30
            )
          ),
          page_number = 1L,
          levels = list(g = c("A", "B"))
        )
      ),
      tname = "Table"
    )
  )
  out <- lapply(specs, function(sp) {
    tp <- do.call(sasonr.ods::sas_table_template, c(list(data = sp$data), sp$props))
    sasonr.ods::sas_ods_table(data = sp$data, template = tp, name = sp$tname)
  })
  names(out) <- c('print', 'report', 'tabulate')
  out
}

b4_expected_listing <- function() {
  list(
    print = c(
      "",
      "Obs    g    i     v",
      "",
      " 1     A    1    10",
      " 2     B    2    20",
      " 3     A    3    30",
      " 4     B    4    40"
    ),
    report = c("  g          v", "  A         40", "  B         60"),
    tabulate = c(
      "----------------------------------------------",
      "|                               |     v      |",
      "|                               |------------|",
      "|                               |    Mean    |",
      "|-------------------------------+------------|",
      "|g                              |            |",
      "|-------------------------------|            |",
      "|A                              |       20.00|",
      "|-------------------------------+------------|",
      "|B                              |       30.00|",
      "----------------------------------------------"
    )
  )
}
