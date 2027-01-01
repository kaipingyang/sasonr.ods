# PROC PRINT destination layout and listing rendering (spec 26 section 10 R3).
# Owned by sasonr.ods; core procedures only fill table content.

# The layout builder of PROC PRINT (spec 14 M3): one table of the step
# (template base.print, one per BY group) -> one sasonr_render_table
# (R/ods_render_model.R). The listing (listing_base_print(), proc_print.R),
# HTML (html_base_print(), proc_print_form.R) and RTF (rtf_print_table(),
# ods_rtf.R) renderers read only the model.
#
# The grid: one heading row, one row per observation, the subtotal row of a
# BY group and the grand-total row (SUM), and the N line (N option). The
# Obs or first ID column comes first; it is the row-heading column. Cells:
#   part "head"    the heading of a column (its lines: the label split at the
#                  SPLIT= character, or the heading lines of the destination)
#   part "rowhead" a value of the Obs or ID column
#   part "body"    a value of the other columns
#   part "summary" a cell of a total row; in the first column of the
#                  subtotal row the BY label; `value_chr` holds the total of
#                  a SUM column (also under the BY label), NA elsewhere
#   part "line"    the N line, one cell over all columns
#
# The text of a cell depends on the destination: the listing and RTF keep
# the text as formatted (the listing pads it to the field); HTML trims it.
# The heading lines depend on the destination as well. So the builder takes
# the destination; the checks of the table that are specific to one
# destination fail loud here.
#
# Besides the fields of the model, the columns carry what the listing lays
# out by: `name`, `head` (the heading text), `label` (a label heading),
# `char`, `label_fmt` (a number under a user-defined format), `label_fmt_w`
# (... with a width given), `fw` (format width of a formatted number),
# `has_fw`, `minw` (minimum field width), `sum` (a SUM column), `rounded`,
# `dec`, `sfw`, `hdec` (the layout of an unformatted number); `lst_width` is
# the field width of the listing. The rows carry `total` ("sub", "grand" or
# ""); the table carries `id_n`, the number of ID variables (the first of
# them is the row-heading column).
#
# Work is linear in the number of cells: the cells are built as column
# vectors, column by column.

# `dest`: "listing", "html" or "rtf".
layout_print <- function(tb, dest) {
  a <- ods_table_get(tb, "print")
  ac <- a$cols
  nc <- length(ac)
  nr <- length(a$text[[1L]]$values)
  sums <- a$sums
  role1 <- isTRUE(a$row_header)
  id_n <- a$id_n %||% 0L
  is_obs <- vapply(ac, function(c) isTRUE(c$obs), NA)
  char <- vapply(ac, function(c) isTRUE(c$char), NA)
  label_fmt <- vapply(ac, function(c) isTRUE(c$label_fmt), NA)
  fws <- if (dest == "rtf") rep(NA_integer_, nc) else as.integer(print_field_widths(a))
  heads <- print_layout_heads(a, dest, fws)
  if (dest == "html" && role1 && id_n > 0L && !char[1L]) {
    abort_unsupported("the HTML output of PROC PRINT with a numeric ID variable")
  }

  # the totals: the subtotal of a BY group, the grand total after the last
  totals <- character()
  if (length(sums) > 0L) {
    if (!is.null(a$sub_label)) {
      totals <- "sub"
    }
    if (isTRUE(a$last)) {
      totals <- c(totals, "grand")
    }
  }
  nt <- length(totals)
  has_n <- !is.null(a$n)
  nrow <- 1L + nr + nt + has_n
  is_sum <- vapply(ac, function(c) c$name %in% sums, NA)

  # body text, column by column
  vals <- vector("list", nc)
  for (j in seq_len(nc)) {
    v <- a$text[[j]]$values
    if (is.null(v)) {
      v <- character()
    }
    s <- if (dest == "html") trimws(v) else v
    s[is.na(v)] <- ""
    vals[[j]] <- s
  }
  # total rows: displayed text and the total of each SUM column
  tot_text <- vector("list", nt)
  tot_value <- vector("list", nt)
  for (k in seq_len(nt)) {
    what <- totals[k]
    raw <- vapply(
      seq_len(nc),
      function(j) {
        x <- if (is_sum[j]) a$text[[j]][[what]] else NULL
        if (length(x) && !is.na(x[1L])) x[1L] else NA_character_
      },
      ""
    )
    shown <- raw
    shown[is.na(shown)] <- ""
    if (dest == "html") {
      shown <- trimws(shown)
    }
    if (what == "sub") {
      shown[1L] <- a$sub_label
    }
    tot_text[[k]] <- shown
    tot_value[[k]] <- raw
  }

  nb <- nc * nr
  ncell <- nc + nb + nt * nc + has_n
  r0 <- c(
    rep(1L, nc),
    rep(seq_len(nr) + 1L, nc),
    rep(1L + nr + seq_len(nt), each = nc),
    if (has_n) nrow
  )
  c0 <- c(seq_len(nc), rep(seq_len(nc), each = nr), rep(seq_len(nc), nt), if (has_n) 1L)
  c1 <- c0
  if (has_n) {
    c1[ncell] <- nc
  }
  body_part <- rep(ifelse(seq_len(nc) == 1L & role1, "rowhead", "body"), each = nr)
  part <- c(rep("head", nc), body_part, rep("summary", nt * nc), if (has_n) "line")
  element <- c(
    head = "Header",
    rowhead = "RowHeader",
    body = "Data",
    summary = "Total",
    line = "LineContent"
  )[part]
  just_col <- ifelse(char, "l", "r")
  just <- c(just_col, rep(just_col, each = nr), rep(just_col, nt), if (has_n) "l")
  hl <- lengths(heads)
  cells <- render_cells(
    r0 = r0,
    c0 = c0,
    c1 = c1,
    part = unname(part),
    nline = c(hl, rep(1L, ncell - nc)),
    value_chr = c(
      rep(NA_character_, nc),
      unlist(lapply(a$text, function(t) t$values %||% character()), use.names = FALSE),
      unlist(tot_value, use.names = FALSE),
      if (has_n) NA_character_
    ),
    type = ifelse(c(char, rep(char, each = nr), rep(char, nt), if (has_n) TRUE), "char", "num"),
    just = just,
    valign = ifelse(part == "head", "b", "t"),
    element = unname(element)
  )
  lines <- c(
    unlist(heads, use.names = FALSE),
    unlist(vals, use.names = FALSE),
    unlist(tot_text, use.names = FALSE),
    if (has_n) paste0("N = ", a$n)
  )

  rpart <- c("head", rep("body", nr), rep("summary", nt), if (has_n) "line")
  grp <- ods_table_get(tb, "by")$group %||% NA_integer_
  rows <- render_rows(nrow, part = rpart, header = seq_len(nrow) == 1L, group = grp)
  rows$total <- c("", rep("", nr), totals, if (has_n) "")

  role <- rep("var", nc)
  if (role1) {
    role[1L] <- if (is_obs[1L]) "obs" else "id"
  }
  cols <- render_cols(nc, role = role, repeated = seq_len(nc) == 1L & role1, lst_width = fws)
  int_or_na <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
  cols$name <- vapply(ac, function(c) c$name, "")
  cols$head <- vapply(ac, function(c) c$head, "")
  cols$label <- vapply(ac, function(c) isTRUE(c$label), NA)
  cols$char <- char
  cols$label_fmt <- label_fmt
  cols$label_fmt_w <- vapply(ac, function(c) isTRUE(c$label_fmt_w), NA)
  cols$has_fw <- vapply(ac, function(c) !is.null(c$fw), NA)
  cols$fw <- vapply(ac, function(c) int_or_na(c$fw), 1L)
  cols$minw <- vapply(ac, function(c) int_or_na(c$minw), 1L)
  cols$sum <- is_sum
  cols$rounded <- vapply(a$text, function(t) as.logical(t$rounded %||% FALSE), NA)
  cols$dec <- vapply(a$text, function(t) as.integer(t$dec %||% 0L), 1L)
  cols$sfw <- vapply(a$text, function(t) !is.null(t$sfw), NA)
  cols$hdec <- vapply(a$text, function(t) isTRUE(t$hdec), NA)

  m <- new_sasonr_render_table(
    nhead = 1L,
    nrowhead = as.integer(role1),
    cells = cells,
    lines = lines,
    rows = rows,
    cols = cols,
    split = "print",
    frame = "print",
    label = paste0("Procedure Print: ", a$data_label %||% "Data Set")
  )
  m$id_n <- as.integer(id_n)
  validate_sasonr_render_table(m)
}

# The heading lines of each column for the destination.
#   listing: print_heading() (labels split at SPLIT= or at blanks, names
#            split by print_header_lines());
#   HTML:    the label with its SPLIT= parts on lines of their own (one
#            string, the parts separated by newlines), the name otherwise; a
#            name the listing writes on several lines is not covered;
#   RTF:     the label split at SPLIT=, the text otherwise.
print_layout_heads <- function(a, dest, fws) {
  ac <- a$cols
  nc <- length(ac)
  split <- a$split
  heads <- vector("list", nc)
  for (j in seq_len(nc)) {
    c <- ac[[j]]
    h <- switch(
      dest,
      listing = print_heading(c, fws[j], split),
      html = {
        if (identical(c$name, "Obs") && j == 1L && a$row_header && a$id_n == 0L) {
          c$head
        } else if (isTRUE(c$label)) {
          if (is.null(split)) c$head else gsub(split, "\n", c$head, fixed = TRUE)
        } else {
          if (length(print_heading(c, fws[j], split)) > 1L) {
            abort_unsupported(paste0(
              "the HTML heading of PROC PRINT column ",
              toupper(c$head),
              ", written on several lines in the listing"
            ))
          }
          c$head
        }
      },
      rtf = {
        if (!is.null(split) && isTRUE(c$label)) {
          strsplit(c$head, split, fixed = TRUE)[[1L]]
        } else {
          c$head
        }
      }
    )
    # an empty label split at SPLIT= is one empty line
    heads[[j]] <- if (length(h)) h else ""
  }
  heads
}

# The parts of a PROC PRINT render model that the renderers read, column by
# column: the heading lines, the values, the subtotal and grand-total cells
# (text and total; NULL when the row is absent), the N line (NULL without).
print_model_parts <- function(m) {
  cl <- m$cells
  nc <- nrow(m$cols)
  # the lines of cells `i`, all in one vector (no list of every cell)
  lstart <- cumsum(cl$nline) - cl$nline
  lines_of <- function(i) m$lines[sequence(cl$nline[i], lstart[i] + 1L)]
  head <- which(cl$part == "head")
  head <- head[order(cl$c0[head])]
  body <- which(cl$part %in% c("body", "rowhead"))
  body <- body[order(cl$c0[body], cl$r0[body])]
  values <- split(lines_of(body), factor(cl$c0[body], seq_len(nc)))
  names(values) <- NULL
  total <- function(what) {
    r <- which(m$rows$total == what)
    if (!length(r)) {
      return(NULL)
    }
    i <- which(cl$part == "summary" & cl$r0 == r)
    i <- i[order(cl$c0[i])]
    list(text = lines_of(i), value = cl$value_chr[i])
  }
  ln <- which(cl$part == "line")
  list(
    nr = sum(m$rows$part == "body"),
    heads = lapply(head, lines_of),
    values = values,
    sub = total("sub"),
    grand = total("grand"),
    n_line = if (length(ln)) lines_of(ln) else NULL
  )
}

# The heading lines of one column: a label split at the SPLIT= character, a
# label split at blanks when it is wider than the field,
# a variable name split by print_header_lines().
print_heading <- function(c, fw, split) {
  h <- c$head
  if (isTRUE(c$label) && !is.null(split)) {
    return(strsplit(h, split, fixed = TRUE)[[1]])
  }
  if (isTRUE(c$label)) {
    if (nchar(h) <= fw) {
      return(h)
    }
    w <- strsplit(trimws(h), " +")[[1]]
    if (length(w) <= 2L) {
      return(w)
    }
    # (up to 5 words) the narrowest width at which the words, put on
    # lines greedily, take at most three lines
    if (length(w) > 5L) {
      abort_unsupported("a PROC PRINT label of more than five words without SPLIT=")
    }
    for (wd in seq.int(max(nchar(w)), nchar(h))) {
      lines <- character()
      cur <- ""
      for (x in w) {
        if (!nzchar(cur)) {
          cur <- x
        } else if (nchar(cur) + 1L + nchar(x) <= wd) {
          cur <- paste(cur, x)
        } else {
          lines <- c(lines, cur)
          cur <- x
        }
      }
      lines <- c(lines, cur)
      if (length(lines) <= 3L) return(lines)
    }
    return(h)
  }
  if (c$name == "Obs" && is.null(c$label)) {
    return(h)
  }
  print_header_lines(h, fw)$lines
}

# The field width of each column of a PROC PRINT table (`a` its "print"
# attribute): its widest entry (values, sums, the BY label of a subtotal in
# the first column; one more position for the sign of an unformatted number),
# at least the width of its format.
print_field_widths <- function(a) {
  sums <- a$sums
  label_first <- !is.null(a$sub_label)
  vapply(
    seq_along(a$cols),
    function(j) {
      t <- a$text[[j]]
      e <- c(
        t$values,
        if (a$cols[[j]]$name %in% sums) c(t$sub, t$grand),
        if (label_first && j == 1L) a$sub_label
      )
      # an unformatted number: one more position when a value is negative
      sw <- if (!is.null(t$sfw) && length(e)) {
        max(nchar(sub("^-", "", e))) + any(startsWith(e, "-"), na.rm = TRUE)
      } else {
        0L
      }
      max(0L, nchar(e), a$cols[[j]]$fw, a$cols[[j]]$minw, sw)
    },
    1L
  )
}

listing_base_print <- function(tb, ls) {
  print_listing_render(layout_print(tb, "listing"), ods_table_get(tb, "by"), ls)
}

# The listing of one PROC PRINT table from its render model
# (layout_print(tb, "listing")); `by` the BY line of the table or NULL.
print_listing_render <- function(m, by, ls) {
  p <- print_model_parts(m)
  mc <- m$cols
  nc <- nrow(mc)
  fws <- mc$lst_width
  heads <- p$heads
  widths <- pmax(fws, vapply(heads, function(h) max(nchar(h)), 1L))
  # the gap between columns: 4, or the widest of 3, 2, 1 that fits the table
  # on the line; a table that does not fit with a gap of
  # 1 is split into column panels, which is not implemented
  gap <- print_fit_gap(widths, ls)
  panels <- NULL
  if (is.na(gap)) {
    wide <- print_wide_plan(m, p, heads, fws, widths, by, ls)
    heads <- wide$heads
    widths <- wide$widths
    panels <- wide$panels
    gap <- wide$gap
  }
  # c: character, f: formatted number (the field is the format width), n: unformatted number or Obs
  rounded <- mc$rounded
  if (
    anyNA(rounded) &&
      any(vapply(heads, function(h) max(nchar(h)), 1L)[is.na(rounded)] < fws[is.na(rounded)])
  ) {
    abort_unsupported("the PROC PRINT heading of an unformatted numeric column of large magnitudes")
  }
  # an unformatted column rounded to decimals held at 2 is laid out like a formatted one
  kind <- vapply(
    seq_len(nc),
    function(j) {
      if (mc$char[j] || mc$label_fmt[j]) {
        "c"
      } else if (mc$has_fw[j] || isTRUE(rounded[j])) {
        "f"
      } else {
        "n"
      }
    },
    ""
  )
  off <- ifelse(kind == "n", ceiling((widths - fws) / 2), floor((widths - fws) / 2))
  # a heading narrower than a character column whose non-blank values are
  # uneven starts in the first position when the shortest value is more than
  # D(fw) narrower than the widest; D by the widest value fw = 5..16 (wider
  # columns of uneven values depend on the heading too: fail loud)
  char_left <- vapply(
    seq_len(nc),
    function(j) {
      if (kind[j] != "c") {
        return(FALSE)
      }
      lf <- mc$label_fmt[j]
      if (max(nchar(heads[[j]])) >= fws[j]) {
        return(FALSE)
      }
      # a character column that its format makes wider than its widest value
      tv <- nchar(p$values[[j]])
      if (!is.na(mc$minw[j]) && mc$minw[j] > max(0L, tv)) {
        return(TRUE)
      }
      # the values of a number under a user-defined format count without
      # the blanks that pad them to the format width
      tx <- chr_rtrim(p$values[[j]])
      tx <- tx[nzchar(tx)]
      v <- nchar(tx)
      if (lf) {
        # a number under a user-defined format, the heading narrower than the
        # field: with a width given, the heading starts in the first position
        if (mc$label_fmt_w[j]) {
          return(TRUE)
        }
        # texts that start with blanks (a nested numeric format, a picture,
        # a label): centred when the widest text starts with blanks or all
        # texts are as wide; otherwise not supported
        blank <- startsWith(tx, " ")
        if (any(blank) && length(v) >= 2L && min(v) < max(v)) {
          if (any(blank[v == max(v)])) {
            return(FALSE)
          }
          abort_unsupported(paste0(
            "the PROC PRINT heading of a column under a user-defined format ",
            "with texts of uneven widths that start with blanks"
          ))
        }
      }
      if (length(v) < 2L) {
        return(FALSE)
      }
      if (min(v) == fws[j]) {
        return(FALSE)
      }
      # a one-character heading: D one more at fw = 9 and 12, the same at
      # fw = 5 and 6; other widths where the two differ are not supported
      d <- c(2L, 2L, 2L, 2L, 2L, 3L, 3L, 3L, 4L, 4L, 4L, 5L)[fws[j] - 4L]
      if (max(nchar(heads[[j]])) == 1L && fws[j] >= 5L && fws[j] <= 16L) {
        if (fws[j] %in% c(9L, 12L)) {
          d <- d + 1L
        } else if (!fws[j] %in% c(5L, 6L) && fws[j] - min(v) == d + 1L) {
          abort_unsupported(paste0(
            "the PROC PRINT heading of one character over a character column ",
            fws[j],
            " wide with values of several widths"
          ))
        }
      }
      if (fws[j] < 5L || fws[j] > 16L) {
        abort_unsupported(paste0(
          "the PROC PRINT heading of a character column ",
          fws[j],
          " wide with values of several widths"
        ))
      }
      fws[j] - min(v) > d
    },
    TRUE
  )
  # a heading narrower than an unformatted numeric field: right-aligned over uneven
  # values (the sums do not count): integers whose widths without the sign
  # differ by 2 or more, decimals whose widths differ by 3 or more; otherwise
  # centred rounding up, over integers without the sign position (hpos())
  num_head <- lapply(seq_len(nc), function(j) {
    vals <- p$values[[j]]
    if (!mc$sfw[j] || kind[j] != "n") {
      return(NULL)
    }
    # (the ordinary missing value: '.' or the MISSING= character)
    ord <- unique(c(".", trimws(miss_text(1L))))
    miss <- function(x) is.na(x) | grepl("^(\\.[A-Z_]?|[A-Z_])$", x) | trimws(x) %in% ord
    # a special missing value (one letter) counts as a value one position
    # wide in the comparison of widths; the ordinary missing value does not
    v <- vals[!(is.na(vals) | trimws(vals) %in% ord)]
    if (length(v) == 0L) {
      return(NULL)
    }
    dec <- mc$hdec[j]
    w <- if (dec) nchar(v) else nchar(sub("^-", "", v))
    # (a total that is not printed is NA and counts as missing)
    e <- c(vals, p$sub$value[j], p$grand$value[j])
    e <- e[!miss(e)]
    uw_old <- if (dec) fws[j] else max(nchar(sub("^-", "", e)))
    # the rule of the widths of the values, and the rules below; where the
    # placements differ outside the values they were derived on, fail loud
    nh <- list(
      right = max(w) - min(w) >= (if (dec) 3L else 2L),
      minus0 = FALSE,
      unsure = NULL,
      uw = uw_old
    )
    old <- nh
    nv <- v[grepl("^-?[0-9]+\\.[0-9]+$", v)]
    if (dec && length(nv) == length(v)) {
      # decimals: the widths count without the zero before the point
      # (0.10 is 3 wide); right-aligned also when a sign position, the
      # widest integer part and the decimals make a field wider than the
      # widest value (-1.50 0.25 12.00: 6 > 5) and the values are of several
      # widths with two decimals, centred when they are as wide with one
      # decimal (-1.5 12.0); other such fields are not supported.  A
      # one-character heading is right-aligned over a column with a value
      # -0.d.  Values: up to 3 integer digits and 3 decimals, with negative
      # values up to 2 integer digits and 2 decimals; headings up to 4 wide.
      u <- nchar(sub("^(-?)0\\.", "\\1.", nv))
      d <- nchar(sub("^[^.]*\\.", "", nv[1L]))
      neg <- any(startsWith(nv, "-"))
      ip <- max(nchar(sub("\\..*$", "", sub("^-", "", nv))))
      wide <- neg + ip + 1L + d
      nh$right <- max(u) - min(u) >= 3L
      if (!nh$right && wide > max(nchar(nv))) {
        if (d >= 2L && max(u) > min(u)) {
          nh$right <- TRUE
        } else if (!(d == 1L && max(u) == min(u))) {
          nh$unsure <- paste(nv, collapse = " ")
        }
      }
      nh$minus0 <- d == 1L && any(grepl("^-0\\.[0-9]$", nv))
      nh$domain <- if (neg) ip <= 2L && d <= 2L else ip <= 3L && d <= 3L
    } else if (!dec && length(iv <- e[grepl("^-?[0-9]+$", e)]) && all(startsWith(iv, "-"))) {
      # integers that are all negative: the sign is part of every value
      # (up to 2 digits)
      nh$uw <- max(nchar(iv))
      nh$domain <- max(nchar(iv)) <= 3L
    }
    nh$old <- old
    nh
  })
  hpos <- function(j, h, gap) {
    # the Obs heading is right-aligned over a wider field
    if (mc$role[j] == "obs" && max(nchar(heads[[j]])) < fws[j]) {
      return(gap)
    }
    nh <- num_head[[j]]
    if (is.null(nh) || max(nchar(heads[[j]])) >= fws[j]) {
      return(ceiling(gap / 2))
    }
    hw <- max(nchar(heads[[j]]))
    place <- function(r) {
      if (r$right || (r$minus0 && hw == 1L)) {
        return(gap)
      }
      # a field with a sign position beside its widest values (a placement not
      # implemented for these values): only where centring and right-aligning agree
      if (!is.null(r$unsure) && gap != ceiling(gap / 2)) {
        abort_unsupported(paste0(
          "the PROC PRINT heading of an unformatted numeric column with a sign position ",
          "beside its widest values (",
          r$unsure,
          ")"
        ))
      }
      if (nchar(h) > r$uw) {
        return(ceiling(gap / 2))
      }
      (fws[j] - r$uw) + ceiling((r$uw - nchar(h)) / 2)
    }
    pos <- place(nh)
    if (!is.null(nh$domain) && !(nh$domain && hw <= 4L) && pos != place(nh$old)) {
      abort_unsupported(paste0(
        "the PROC PRINT heading of an unformatted numeric column of these widths, ",
        "decimals and signs under a heading ",
        hw,
        " wide"
      ))
    }
    pos
  }
  # a missing value of an unformatted number sits in the decimal point column
  miss_pad <- mc$dec
  # the cells of column `j` for values `s` (a vector: a whole column at once)
  cell <- function(j, s) {
    out <- rep(strrep(" ", widths[j]), length(s))
    ok <- which(!is.na(s) & nzchar(s))
    if (!length(ok)) {
      return(out)
    }
    v <- s[ok]
    if (miss_pad[j] > 0L) {
      m <- grepl("^(\\.[A-Z_]?|[A-Z_])$", v)
      v[m] <- paste0(v[m], strrep(" ", miss_pad[j]))
    }
    f <- if (kind[j] == "c") text_pad_right(v, fws[j]) else text_pad_left(v, fws[j])
    out[ok] <- text_pad_right(paste0(strrep(" ", off[j]), f), widths[j])
    out
  }
  # the cells of columns `js` joined by the gaps after each but the last (a
  # line of blank values stays a line of the page: its blanks are kept)
  line_of <- function(cells, gaps = rep(gap, length(cells) - 1L)) {
    l <- paste0(cells, c(strrep(" ", gaps), ""), collapse = "")
    t <- chr_rtrim(l)
    if (nzchar(t)) t else l
  }
  head_of <- function(js, gaps) {
    nl <- max(vapply(heads[js], length, 1L))
    vapply(
      seq_len(nl),
      function(i) {
        line_of(
          vapply(
            js,
            function(j) {
              h <- c(rep("", nl - length(heads[[j]])), heads[[j]])[i]
              if (!nzchar(h)) {
                return(strrep(" ", widths[j]))
              }
              gap <- widths[j] - nchar(h)
              # a formatted number: right-aligned, centred rounding down when its
              # widest heading line is as wide as the field or wider
              pos <- if (kind[j] == "f") {
                (if (max(nchar(heads[[j]])) >= fws[j]) floor(gap / 2) else gap)
              } else if (kind[j] == "n") {
                hpos(j, h, gap)
              } else if (char_left[j]) {
                0L
              } else {
                floor(gap / 2)
              }
              text_pad_right(paste0(strrep(" ", pos), h), widths[j])
            },
            ""
          ),
          gaps
        )
      },
      ""
    )
  }
  nr <- p$nr
  # the lines of the observations: each column padded once, one paste per line
  body_of <- function(js, gaps) {
    if (nr == 0L) {
      return(character())
    }
    pieces <- vector("list", 2L * length(js) - 1L)
    pieces[seq(1L, by = 2L, length.out = length(js))] <- lapply(js, function(j) {
      cell(j, p$values[[j]])
    })
    if (length(js) > 1L) {
      pieces[seq(2L, by = 2L, length.out = length(js) - 1L)] <- as.list(strrep(" ", gaps))
    }
    l <- do.call(paste0, pieces)
    t <- chr_rtrim(l)
    ifelse(nzchar(t), t, l)
  }
  if (!is.null(panels)) {
    # column panels, one after the other, a blank line between them
    lines <- unlist(lapply(seq_along(panels), function(k) {
      pn <- panels[[k]]
      c(if (k > 1L) "", head_of(pn$cols, pn$gaps), "", body_of(pn$cols, pn$gaps))
    }))
    return(lst_c(lst_lines(""), lst_unit(lines)))
  }
  all_gaps <- rep(gap, nc - 1L)
  head_lines <- head_of(seq_len(nc), all_gaps)
  body <- body_of(seq_len(nc), all_gaps)
  rule <- function(ch, first) {
    line_of(vapply(
      seq_len(nc),
      function(j) {
        if (mc$sum[j] || (first && j == 1L)) {
          strrep(ch, widths[j])
        } else {
          strrep(" ", widths[j])
        }
      },
      ""
    ))
  }
  # a total row: its cells (the BY label in the first cell of the subtotal,
  # blanks where nothing is printed)
  totals <- function(tt) {
    line_of(vapply(seq_len(nc), function(j) cell(j, tt[j]), ""))
  }
  out <- c(
    if (!is.null(p$sub)) c(rule("-", TRUE), totals(p$sub$text)),
    if (!is.null(p$grand)) c(rule("=", FALSE), totals(p$grand$text))
  )
  # two empty lines between BY groups
  first <- identical(m$rows$group[1L], 1L)
  top <- if (is.null(by)) lst_lines("") else lst_by_block(c(if (!first) "", ""), by$text)
  # the N line is centred on its own under CENTER
  lst_c(
    top,
    lst_unit(c(head_lines, "", body, out)),
    if (!is.null(p$n_line)) lst_lines(c("", p$n_line))
  )
}

print_listing_tables <- function(tables, ls) {
  do.call(lst_c, lapply(tables, listing_base_print, ls = ls))
}

# The gap between columns of widths `w`: 4, or the widest of 3, 2, 1 that fits
# the columns on the line; NA when none does.
print_fit_gap <- function(w, ls) {
  g <- (4:1)[vapply(4:1, function(g) sum(w) + g * (length(w) - 1L) <= ls, NA)]
  if (length(g)) g[1] else NA_integer_
}

# A PROC PRINT table of one observation that does not fit the line with a gap
# of 1:
#   - variable names wider than their values (values one position wide): the
#     names are written down the columns, one character a line, and the gap is
#     chosen again for the narrower columns;
#   - otherwise column panels: as many as the columns need at a gap of 1, the
#     columns filled in order, ceiling(columns / panels) a panel (40 columns
#     in 14, 14, 12), the ID
#     column at the start of every panel; each panel has its own gap, the ID
#     column keeps the gap of the first panel.
# Returns list(heads, widths, gap, panels = NULL or list(list(cols, gaps))).
# Everything else (more than one observation, BY groups, sums, N, the Obs
# column, columns of different widths, names of different lengths, names in
# panels wider than the values ...) is not supported: fail loud.
print_wide_plan <- function(m, p, heads, fws, widths, by, ls) {
  mc <- m$cols
  nc <- nrow(mc)
  nr <- p$nr
  row_header <- mc$role[1L] %in% c("obs", "id")
  no <- function(what) abort_unsupported(paste0("a PROC PRINT table wider than LINESIZE ", what))
  if (nr != 1L || !is.null(by) || any(mc$sum) || !is.null(p$n_line)) {
    no(
      "with more than one observation, BY groups, SUM or N (column panels are implemented for one observation)"
    )
  }
  if (mc$role[1L] == "obs") {
    no("with the Obs column (column panels are implemented with NOOBS or ID only)")
  }
  lab <- mc$label
  char <- mc$char
  nms <- mc$head
  if (!any(lab) && all(char) && all(fws == 1L) && !row_header) {
    # names down the columns
    if (length(unique(nchar(nms))) != 1L) {
      no("with vertical headings of names of different lengths")
    }
    heads <- lapply(nms, function(h) strsplit(h, "", fixed = TRUE)[[1]])
    widths <- rep(1L, nc)
    gap <- print_fit_gap(widths, ls)
    if (is.na(gap)) {
      no("with vertical headings that do not fit either")
    }
    return(list(heads = heads, widths = widths, gap = gap, panels = NULL))
  }
  if (!(all(lab) || (!any(lab) && all(widths == fws)))) {
    no("with names wider than their values in column panels")
  }
  id <- row_header && m$id_n == 1L
  if (row_header && !id) {
    no("with more than one ID variable")
  }
  rest <- if (id) seq.int(2L, length.out = nc - 1L) else seq_len(nc)
  if (length(unique(widths[rest])) != 1L) {
    no("with columns of different widths (column panels)")
  }
  w <- widths[rest[1]]
  room <- ls + 1L - (if (id) widths[1] + 1L else 0L)
  cap <- room %/% (w + 1L)
  if (cap < 1L) {
    no("with a column wider than the line")
  }
  np <- ceiling(length(rest) / cap)
  per <- ceiling(length(rest) / np)
  ends <- pmin(seq_len(np) * per, length(rest))
  size <- diff(c(0L, ends))
  if (any(size < 1L)) {
    no("with an empty last column panel")
  }
  panels <- lapply(seq_len(np), function(k) {
    cols <- c(if (id) 1L, rest[seq.int(ends[k] - size[k] + 1L, ends[k])])
    list(cols = cols, gap = print_fit_gap(widths[cols], ls))
  })
  g1 <- panels[[1]]$gap
  panels <- lapply(panels, function(pn) {
    if (is.na(pn$gap) || (id && pn$gap < g1)) {
      no("with a later column panel narrower than the first")
    }
    n <- length(pn$cols) - 1L
    pn$gaps <- if (id) c(g1, rep(pn$gap, n - 1L)) else rep(pn$gap, n)
    pn
  })
  list(heads = heads, widths = widths, gap = g1, panels = panels)
}

# PROC PRINT splits a mixed-case variable name that is wider than its data at
# a lower-to-upper case boundary into two lines (ToadName -> Toad / Name,
# MeanDaysRain -> Mean / DaysRain: the shortest widest line, the earliest
# split on ties); other names follow sql_header_lines().
print_header_lines <- function(h, dw) {
  n <- nchar(h)
  ch <- strsplit(h, "")[[1]]
  cut <- which(ch[-n] %in% letters & ch[-1] %in% LETTERS)
  # (x_SumWgt over a narrow column is written x_ / Sum / Wgt)
  if (n > dw && length(cut) > 0 && grepl("_", h, fixed = TRUE)) {
    abort_unsupported(paste0(
      "the heading of the variable ",
      h,
      " (an underscore and a lowercase-uppercase change, wider than its values)"
    ))
  }
  # one lowercase-uppercase change: split there when the name is longer than
  # the values and than 4 (AbCd stays whole); more changes split at places
  # not yet known
  if (n > max(dw, 4L) && length(cut) > 1L && !grepl("_", h, fixed = TRUE)) {
    abort_unsupported(paste0(
      "the heading of the variable ",
      h,
      " (several lowercase-uppercase changes, wider than its values)"
    ))
  }
  if (n > max(dw, 4L) && length(cut) > 0 && !grepl("_", h, fixed = TRUE)) {
    m <- vapply(cut, function(i) max(i, n - i), 1L)
    i <- cut[which.min(m)]
    return(list(lines = c(substr(h, 1L, i), substr(h, i + 1L, n)), width = max(dw, min(m))))
  }
  w <- max(dw, 8L)
  lines <- print_split_underscore(h, w)
  if (length(lines) <= 2L) {
    return(sql_header_lines(h, w))
  }
  if (dw > 8L) {
    abort_unsupported(paste0(
      "the heading of the variable ",
      h,
      " (more than two lines over a column wider than 8)"
    ))
  }
  list(lines = lines, width = max(w, nchar(lines)))
}

# A name without a lowercase-uppercase change splits like a PROC SQL header
# (sql_header_lines), and each piece longer than the column without its
# trailing underscore splits again (abcd_efgh_ijkl: abcd_ / efgh_ / ijkl).
print_split_underscore <- function(h, w) {
  if (nchar(sub("_+$", "", h)) <= w) {
    return(h)
  }
  r <- sql_header_lines(h, 0L)
  if (length(r$lines) < 2L) {
    return(h)
  }
  c(print_split_underscore(r$lines[1], w), print_split_underscore(r$lines[2], w))
}
