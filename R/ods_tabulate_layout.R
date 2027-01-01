# PROC TABULATE destination layout and listing rendering (spec 26 section 10 R3).

# The layout builder of PROC TABULATE (spec 14 M2): one table of the step
# (template base.tabulate) -> one sasonr_render_table (R/ods_render_model.R).
# The listing (proc_tabulate_listing.R), HTML and RTF renderers read only the
# model.
#
# The grid: the column heading rows (1..nhead), then the body rows; a body
# row may be preceded by the heading row of the row class variables. The
# row-title columns (1..nrowhead) come first, then one leaf column per data
# column. Cells:
#   part "head"    a column heading (centred, at the bottom)
#   part "box"     the corner over the row titles below the heading rows
#                  (only with heading rows and row titles); its text is the
#                  BOX= text in the listing, empty elsewhere
#   part "rowhead" a row title or a class-variable heading (left, top)
#   part "body"    a data cell (right, bottom); in a body row that follows a
#                  class-variable heading row it covers that row too
#
# The text of a data cell depends on the destination: the listing
# keeps the formatted value as wide as its format (and the MISSTEXT padded
# to it); HTML and RTF trim it and print N and NMISS without decimals
# (tab_html_format()). So the builder takes the destination; the checks of
# the table that are specific to one destination fail loud here, with that
# destination's message.
#
# Work is linear in the number of cells: the cells are built as column
# vectors, the body positions by findInterval().

# `dest`: "listing", "html" or "rtf".
layout_tabulate <- function(tb, dest) {
  fail <- tab_layout_fail(dest)
  df <- ods_table_data(tb)
  g <- tab_grid_parts(tb, fail)
  box <- g$box
  misstext <- ods_table_get(tb, "misstext") %||% "."
  page <- ods_table_get(tb, "page")
  corner <- g$nh > 0L && g$has_rows
  if (dest == "listing") {
    rh <- ods_table_get(tb, "row_header")
    if (!is.null(box) && !identical(box$kind, "text")) {
      fail("BOX= with a variable")
    }
    if (chr_any_wide(c(misstext, unlist(g$header$text), unlist(rh$text), box$value, page$text))) {
      fail("text with characters outside ASCII")
    }
  } else if (dest == "html") {
    if (any(g$head_at != 1L)) {
      fail("a class-variable heading row inside the row dimension")
    }
    if (!is.null(box) && corner) {
      fail("a BOX= text")
    }
  } else {
    if (!is.null(ods_table_get(tb, "by"))) {
      fail("BY groups")
    }
    if (!is.null(box) && corner) {
      fail("a BOX= text")
    }
  }
  np <- length(g$scols)
  widths <- if (dest == "rtf") rep(NA_integer_, np) else tab_leaf_widths(tb, fail)
  data <- tab_layout_data(tb, g, dest, widths, misstext, fail)

  k <- g$k
  nh <- g$nh
  nr <- g$nr
  # the grid row of body row i: after the heading rows and the class-variable
  # heading rows above it
  body <- function(i) nh + i + findInterval(i, g$head_at)
  # heading cells
  hd <- g$header
  hl_min <- vapply(g$hleaf, min, 1L)
  hl_max <- vapply(g$hleaf, max, 1L)
  head_text <- vapply(hd$text, paste, "", collapse = " ", USE.NAMES = FALSE)
  # class-variable heading cells and row titles
  heads <- g$heads
  levels <- g$levels
  heads_text <- vapply(heads$text, paste, "", collapse = " ", USE.NAMES = FALSE)
  levels_text <- vapply(levels$text, paste, "", collapse = " ", USE.NAMES = FALSE)
  # data cells, row by row
  di <- rep(seq_len(nr), each = np)
  dq <- rep(seq_len(np), times = nr)
  dtop <- body(di) - (di %in% g$head_at)
  nb <- if (corner) 1L else 0L

  n_h <- nrow(hd)
  n_c <- nrow(heads)
  n_l <- nrow(levels)
  n_d <- length(di)
  part <- rep(c("head", "box", "rowhead", "body"), c(n_h, nb, n_c + n_l, n_d))
  just <- c(head = "c", box = "c", rowhead = "l", body = "r")[part]
  valign <- c(head = "b", box = "m", rowhead = "t", body = "b")[part]
  element <- c(head = "Header", box = "BoxHeader", rowhead = "RowHeader", body = "Data")[part]
  # the raw values, row by row like the data cells
  values <- matrix(as.double(unlist(lapply(g$scols, function(nm) df[[nm]]))), nr, np)
  cells <- render_cells(
    r0 = c(hd$level, rep(1L, nb), body(heads$row) - 1L, body(levels$row), dtop),
    r1 = c(
      hd$level + g$hspan - 1L,
      rep(nh, nb),
      body(heads$row) - 1L,
      body(levels$row + levels$nrow - 1L),
      body(di)
    ),
    c0 = c(k + hl_min, rep(1L, nb), heads$col, levels$col, k + dq),
    c1 = c(k + hl_max, rep(k, nb), heads$col, levels$col + levels$ncol - 1L, k + dq),
    part = unname(part),
    value_num = c(rep(NA_real_, n_h + nb + n_c + n_l), as.vector(t(values))),
    type = ifelse(part == "body", "num", "char"),
    just = unname(just),
    valign = unname(valign),
    element = unname(element)
  )
  box_text <- if (dest == "listing" && !is.null(box)) box$value else ""
  lines <- c(
    head_text,
    rep(box_text, nb),
    heads_text,
    levels_text,
    as.vector(t(data))
  )
  tab_layout_coverage(cells, g$nrow, k + np, fail)

  rpart <- rep("body", g$nrow)
  rpart[seq_len(nh)] <- "head"
  rpart[body(g$head_at) - 1L] <- "rowhead"
  m <- new_sasonr_render_table(
    nhead = nh,
    nrowhead = k,
    cells = cells,
    lines = lines,
    rows = render_rows(g$nrow, part = rpart, header = seq_len(g$nrow) <= nh),
    cols = render_cols(
      k + np,
      role = c(rep("rowtitle", k), rep("stat", np)),
      lst_width = c(rep(NA_integer_, k), widths)
    ),
    split = "tabulate",
    frame = "tabulate",
    caption = if (is.null(page)) character() else paste(page$text, collapse = " "),
    label = paste0(
      "Procedure ",
      ods_table_get(tb, "proc"),
      ": ",
      ods_table_get(tb, "label")
    ),
    box = if (is.null(box)) NA_character_ else as.character(box$value %||% NA_character_)
  )
  validate_sasonr_render_table(m)
}

# The text of every data cell for the destination: a matrix (body rows x
# leaves). The cells are formatted in the order the destination wrote them
# before (listing: column by column; HTML/RTF: row by row), so the first
# cell that fails loud is the same.
tab_layout_data <- function(tb, g, dest, widths, misstext, fail) {
  nr <- g$nr
  np <- length(g$scols)
  fmts <- ods_table_get(tb, "formats")
  df <- ods_table_data(tb)
  x <- lapply(g$scols, function(nm) df[[nm]])
  out <- matrix("", nr, np)
  if (dest == "listing") {
    for (j in seq_len(np)) {
      w <- widths[j]
      xj <- x[[j]]
      fj <- fmts[[j]]
      out[, j] <- vapply(
        seq_len(nr),
        function(i) {
          if (is.na(xj[i])) {
            if (nchar(misstext) <= w) {
              return(formatC(misstext, width = w))
            }
            return(substr(misstext, 1L, w))
          }
          s <- sas_fmt_apply(xj[i], fj[[i]])
          if (nchar(s) != w) {
            fail("a cell value that is not as wide as its format")
          }
          s
        },
        ""
      )
    }
    return(out)
  }
  cstat <- ods_table_get(tb, "cell_stats")
  fsrc <- ods_table_get(tb, "format_source")
  for (i in seq_len(nr)) {
    out[i, ] <- vapply(
      seq_len(np),
      function(j) {
        v <- x[[j]][i]
        if (is.na(v)) {
          if (dest == "html" && nchar(misstext) > widths[j]) {
            fail("a MISSTEXT longer than its column")
          }
          return(misstext)
        }
        trimws(sas_fmt_apply(v, tab_html_format(fmts[[j]][[i]], cstat[[j]][i], fsrc[[j]][i], fail)))
      },
      ""
    )
  }
  out
}

# Every grid position is covered by exactly one cell; fails loud otherwise
# (before the validator, whose error is internal).
tab_layout_coverage <- function(cells, nrow, ncol, fail) {
  p <- render_cell_positions(cells, nrow)
  count <- tabulate(p$pos, nbins = nrow * ncol)
  if (any(count > 1L)) {
    fail("overlapping cells")
  }
  if (any(count == 0L)) {
    fail("a grid position without a cell")
  }
}

# The width of each leaf column: the width of its cell formats.
tab_leaf_widths <- function(tb, fail) {
  fmts <- ods_table_get(tb, "formats")
  cols <- ods_table_get(tb, "cols")
  scols <- cols$name[cols$role == "stat"]
  widths <- vapply(
    seq_along(scols),
    function(j) {
      w <- unique(vapply(fmts[[j]], function(f) as.integer(fmt_width(f, FALSE)), 1L))
      if (length(w) != 1L || is.na(w)) {
        fail("a column whose cell formats have different widths")
      }
      w
    },
    1L
  )
  if (any(widths < 1L)) {
    fail("a column of width 0")
  }
  widths
}

# The parts of the grid of one table: the leaf columns, the column heading
# cells (level, rowspan, leaves), the row-title columns, the class-variable
# heading rows and the row-title cells.
tab_grid_parts <- function(tb, fail) {
  cols <- ods_table_get(tb, "cols")
  header <- ods_table_get(tb, "header")
  rh <- ods_table_get(tb, "row_header")
  scols <- cols$name[cols$role == "stat"]
  nr <- nrow(ods_table_data(tb))
  if (nr == 0L) {
    fail("a table without body rows")
  }
  has_rows <- nrow(rh) > 0L
  k <- if (has_rows) max(rh$col + rh$ncol - 1L) else 0L
  # body logical rows: a class-variable heading row goes before the body row
  # it heads (`head_at`, the body rows that have one)
  heads <- rh[rh$heading, ]
  levels <- rh[!rh$heading, ]
  head_at <- sort(unique(heads$row))
  for (r in head_at) {
    hc <- heads$col[heads$row == r]
    if (!setequal(hc, seq_len(k)) || anyDuplicated(hc)) {
      fail("a class-variable heading row that does not cover every row-title column")
    }
  }
  hlev <- header$level
  hspan <- header$rowspan %||% rep(1L, nrow(header))
  hleaf <- lapply(header$columns, function(cc) match(cc, scols))
  for (l in hleaf) {
    if (anyNA(l) || !identical(l, seq(min(l), max(l)))) {
      fail("a heading over columns that are not adjacent")
    }
  }
  nh <- if (nrow(header)) max(hlev + hspan - 1L) else 0L
  list(
    header = header,
    hlev = hlev,
    hspan = hspan,
    hleaf = hleaf,
    nh = nh,
    scols = scols,
    nr = nr,
    has_rows = has_rows,
    k = k,
    heads = heads,
    levels = levels,
    head_at = head_at,
    box = ods_table_get(tb, "box"),
    nrow = nh + length(head_at) + nr
  )
}

# The HTML format of a cell.  N and NMISS under the default format or the
# PROC FORMAT= format print without decimals (12.2 -> 12., DOLLAR9.2 ->
# DOLLAR9.); the listing keeps the decimals.  F= on a count cell and other
# format names on a count cell are not supported.
tab_html_format <- function(f, stat, src, fail) {
  if (!stat %in% c("n", "nmiss")) {
    return(f)
  }
  if (identical(src, "f")) {
    fail("an N or NMISS cell with F=")
  }
  if (!f$name %in% c("", "dollar")) {
    fail(paste0("an N or NMISS cell with the format ", f$text))
  }
  f$d <- 0L
  f$text <- paste0(toupper(f$name), f$w, ".")
  f
}

# Listing template base.tabulate: the printed PROC TABULATE table.
#
# A table is drawn on a grid of logical rows (the column heading rows, then
# the body rows; a body row may be preceded by the heading row of the row
# class variables) and logical columns (the row-title columns, then one leaf
# column per data column).  Every cell of the table is a rectangle on that
# grid; tab_draw() writes the cells and their borders on a character canvas:
#   - outer frame: a line of `-` above and below, `|` at both ends of every
#     other line; the first heading row follows the top frame directly
#   - between two logical rows a rule line: `-` under every cell that ends
#     there, the text of a cell that continues
#   - a crossing on a rule line is `+` when rules meet from both sides and
#     the vertical border continues above and below, `-` when rules meet
#     from both sides and no border continues on one side, `|` when only one
#     side is a rule
# Layout:
#   - row-title area RTS = floor(LINESIZE / 4) including its two border
#     characters; k row-title columns share the inner width minus the k - 1
#     separators: floor(w / k) each, the last one the remainder
#   - a leaf column is as wide as its cell format; headings are centred (odd
#     remainder to the right) and wrapped at word boundaries, a word longer
#     than the column is cut after width - 1 characters followed by `-`
#   - the BOX= text fills the corner cell from the top, wrapped to the inner
#     RTS width; without column heading rows there is no corner and no BOX
#   - numbers right-aligned in the format width; an empty cell prints the
#     MISSTEXT, right-aligned when it fits, else cut to the column width
#   - leaves flow over panels of at most LINESIZE characters; each panel
#     repeats the row titles and the heading rows (cut to the panel's
#     leaves); a non-last panel is followed by a blank line and
#     `(Continued)`; each panel and each table starts a new page (a
#     page-break element, listing_pages.R)
# Shapes outside these rules fail loud.

# The listing of the tables of one step.  Returns the lines with attribute
# `pages` (the number of pages written).
tab_listing_tables <- function(tables, ls) {
  out <- character()
  pages <- 0L
  # BY groups: the BY line and a blank line above the first page of a group;
  # `groups` gives the line of each BY line, its values and the number of
  # pages of the group (tab_listing_titles() puts the titles above it)
  groups <- list()
  group <- NULL
  # centring units (listing_center.R): each page one unit (with its
  # "(Continued)" line), the BY line written between dashes
  units <- integer()
  byl <- logical()
  add <- function(lines, by_line = FALSE, own = FALSE) {
    out <<- c(out, lines)
    u <- if (own) {
      max(c(0L, units)) + seq_along(lines)
    } else {
      rep(max(c(0L, units)) + 1L, length(lines))
    }
    units <<- c(units, u)
    byl <<- c(byl, rep(by_line, length(lines)))
  }
  for (tb in tables) {
    by <- ods_table_get(tb, "by")
    panels <- tab_listing_render(layout_tabulate(tb, "listing"), ls)
    for (k in seq_along(panels)) {
      if (pages > 0L) {
        add(as.character(lst_page_break()), own = TRUE)
      }
      if (k == 1L && !is.null(by) && !identical(by$group, group)) {
        groups[[length(groups) + 1L]] <- list(
          at = length(out) + 1L,
          values = by$values,
          info = by$info,
          pages = 0L
        )
        add(by$text, by_line = TRUE)
        add("", own = TRUE)
        group <- by$group
      }
      if (length(groups)) {
        groups[[length(groups)]]$pages <- groups[[length(groups)]]$pages + 1L
      }
      add(c(panels[[k]], if (k < length(panels)) c("", "(Continued)")))
      pages <- pages + 1L
    }
  }
  structure(out, pages = pages, groups = if (length(groups)) groups, units = units, by = byl)
}

# The panels of one table, from its render model (layout_tabulate(tb,
# "listing")): a list of character vectors (one per panel).
tab_listing_render <- function(m, ls) {
  fail <- tab_layout_fail("listing")
  cells <- m$cells
  k <- m$grid$nrowhead
  nh <- m$grid$nhead
  widths <- m$cols$lst_width[m$cols$role == "stat"]
  text <- render_cell_lines(m)
  kind <- unname(c(head = "center", box = "box", rowhead = "left", body = "raw")[cells$part])
  bottom <- cells$valign == "b"

  # row titles
  has_rows <- k > 0L
  rts <- if (has_rows) ls %/% 4L else 0L
  rt_w <- integer()
  if (has_rows) {
    inner <- rts - 2L - (k - 1L)
    rt_w <- c(rep(inner %/% k, k - 1L), inner - (inner %/% k) * (k - 1L))
    if (any(rt_w < 1L)) fail("more row-title columns than fit in the row-title area")
  }

  # panels
  avail <- ls - (if (has_rows) rts else 1L)
  # the panel of each column (preallocated; columns split in one pass)
  used <- 0L
  pid <- integer(length(widths))
  p <- 1L
  for (j in seq_along(widths)) {
    if (widths[j] + 1L > avail) {
      fail("a column wider than the line")
    }
    if (used + widths[j] + 1L > avail) {
      p <- p + 1L
      used <- 0L
    }
    pid[j] <- p
    used <- used + widths[j] + 1L
  }
  panels <- if (length(widths)) unname(split(seq_along(widths), pid)) else list(integer())
  if (length(panels) > 1L) {
    if (!is.na(m$box)) fail("several panels with a BOX= text")
  }

  # a panel holds the row-title cells and the cells over its leaves lo..hi,
  # cut to them
  lc0 <- cells$c0 - k
  lc1 <- cells$c1 - k
  rt <- cells$c1 <= k
  lapply(panels, function(pj) {
    lo <- pj[1L]
    hi <- pj[length(pj)]
    keep <- rt | (lc1 >= lo & lc0 <= hi)
    # a panel in which some heading row starts no cell: SAS lays the heading
    # of that panel out again with fewer rows, which is not supported
    if (length(panels) > 1L && nh > 0L) {
      starts <- cells$r0[keep & cells$part == "head"]
      if (!all(seq_len(nh) %in% starts)) {
        fail("a panel whose heading would have fewer rows than the table")
      }
    }
    pc <- list(
      r0 = cells$r0[keep],
      r1 = cells$r1[keep],
      c0 = ifelse(rt, cells$c0, k + pmax(lc0, lo) - lo + 1L)[keep],
      c1 = ifelse(rt, cells$c1, k + pmin(lc1, hi) - lo + 1L)[keep],
      text = text[keep],
      kind = kind[keep],
      bottom = bottom[keep]
    )
    tab_draw(pc, nrow(m$rows), c(rt_w, widths[pj]), fail, if (length(m$caption)) m$caption)
  })
}

# Lines of the text of one cell, `w` characters wide.
tab_cell_lines <- function(text, align, w, fail) {
  text <- paste(text, collapse = " ")
  switch(
    align,
    raw = text,
    left = {
      if (nchar(text) > w) {
        fail("a row title longer than its column")
      }
      formatC(text, width = -w)
    },
    box = {
      if (!nzchar(text)) {
        return(strrep(" ", w))
      }
      formatC(tab_wrap(text, w, fail, cut = FALSE), width = -w)
    },
    center = {
      vapply(
        tab_wrap(text, w, fail, cut = TRUE),
        function(s) {
          left <- (w - nchar(s)) %/% 2L
          paste0(strrep(" ", left), s, strrep(" ", w - nchar(s) - left))
        },
        "",
        USE.NAMES = FALSE
      )
    }
  )
}

# Word wrap to `w` characters.  `cut`: a word longer than `w` is cut after
# w - 1 characters followed by `-` (column headings); otherwise it fails loud.
tab_wrap <- function(text, w, fail, cut) {
  if (!nzchar(text)) {
    return("")
  }
  if (grepl("  ", text, fixed = TRUE) || grepl("^ | $", text)) {
    if (nchar(text) > w) {
      fail("a wrapped text with leading, trailing or repeated blanks")
    }
    return(text)
  }
  words <- strsplit(text, " ", fixed = TRUE)[[1]]
  out <- character()
  cur <- ""
  for (wd in words) {
    while (nchar(wd) > w) {
      if (!cut || w < 2L) {
        fail("a word longer than its column")
      }
      if (nzchar(cur)) {
        out <- c(out, cur)
        cur <- ""
      }
      out <- c(out, paste0(substr(wd, 1L, w - 1L), "-"))
      wd <- substr(wd, w, nchar(wd))
    }
    if (!nzchar(cur)) {
      cur <- wd
    } else if (nchar(cur) + 1L + nchar(wd) <= w) {
      cur <- paste(cur, wd)
    } else {
      out <- c(out, cur)
      cur <- wd
    }
  }
  c(out, cur)
}

# Draw the cells (column vectors r0, r1, c0, c1, text, kind, bottom; logical
# rows 1..nrow, columns of widths `cw`; the cells cover the grid once) on a
# canvas.
tab_draw <- function(cells, nrow, cw, fail, page_line = NULL) {
  nc <- length(cw)
  n <- length(cells$r0)
  owner <- matrix(0L, nrow, nc)
  p <- render_cell_positions(cells, nrow)
  owner[p$pos] <- p$cell
  xs <- cumsum(c(2L, cw[-nc] + 1L))
  xe <- xs + cw - 1L
  lines <- lapply(seq_len(n), function(ci) {
    tab_cell_lines(
      cells$text[[ci]],
      cells$kind[ci],
      xe[cells$c1[ci]] - xs[cells$c0[ci]] + 1L,
      fail
    )
  })
  nl <- lengths(lines)
  # row heights: from the cells within one row; a cell over several rows
  # must fit the lines of its rows
  one <- cells$r0 == cells$r1
  rows <- factor(cells$r0, levels = seq_len(nrow))
  h <- vapply(split(nl[one], rows[one]), function(v) max(c(1L, v)), 1L, USE.NAMES = FALSE)
  same <- one & cells$kind != "box"
  if (any(vapply(split(nl[same], rows[same]), function(v) length(unique(v)) > 1L, TRUE))) {
    fail("a heading row whose headings wrap to different numbers of lines")
  }
  ys <- cumsum(c(2L, h[-nrow] + 1L))
  ye <- ys + h - 1L
  W <- xe[nc] + 1L
  H <- ye[nrow] + 1L
  cv <- matrix(" ", H, W)
  for (ci in seq_len(n)) {
    y0 <- ys[cells$r0[ci]]
    y1 <- ye[cells$r1[ci]]
    ln <- lines[[ci]]
    if (length(ln) > y1 - y0 + 1L) {
      fail("a cell text with more lines than its rows")
    }
    if (length(ln) > 1L && cells$r0[ci] != cells$r1[ci] && cells$kind[ci] != "box") {
      fail("a wrapped heading over several heading rows")
    }
    at <- if (cells$bottom[ci]) y1 - length(ln) + 1L else y0
    x <- xs[cells$c0[ci]]:xe[cells$c1[ci]]
    for (q in seq_along(ln)) {
      cv[at + q - 1L, x] <- strsplit(ln[q], "", fixed = TRUE)[[1]]
    }
  }
  cv[c(1L, H), ] <- "-"
  cv[2:(H - 1L), c(1L, W)] <- "|"
  for (r in seq_len(nrow)) {
    for (q in seq_len(nc - 1L)) {
      if (owner[r, q] != owner[r, q + 1L]) cv[ys[r]:ye[r], xe[q] + 1L] <- "|"
    }
    if (r == nrow) {
      next
    }
    y <- ye[r] + 1L
    rule <- owner[r, ] != owner[r + 1L, ]
    for (q in seq_len(nc)) {
      if (rule[q]) cv[y, xs[q]:xe[q]] <- "-"
    }
    for (q in seq_len(nc - 1L)) {
      up <- owner[r, q] != owner[r, q + 1L]
      down <- owner[r + 1L, q] != owner[r + 1L, q + 1L]
      x <- xe[q] + 1L
      if (rule[q] && rule[q + 1L]) {
        cv[y, x] <- if (up && down) "+" else "-"
      } else if (rule[q] || rule[q + 1L] || up) {
        cv[y, x] <- "|"
      }
    }
  }
  c(page_line, apply(cv, 1L, paste, collapse = ""))
}
