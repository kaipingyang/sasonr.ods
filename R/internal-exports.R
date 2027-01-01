# The internal ODS API imported by sasonr.
# Only ODS operations called by core code or its contract tests are exported here.
#
#' Internal ODS API used by sasonr
#'
#' Internal functions exported for the core's ODS operations and contract tests.
#' Each entry below documents its return value or fail-loud rule; argument
#' names are checked by the package's signature contract test.
#'
#' @name sasonr.ods-internal-api
#' @aliases hc html_document html_escape html_grid_cells html_undrawn
#' @aliases layout_print layout_report layout_tabulate listing_base_print
#' @aliases listing_base_report log_html_escape log_split_lines
#' @aliases lst_by_block lst_c lst_console lst_lines lst_lines_up
#' @aliases lst_marked lst_page_break lst_paginate lst_sub lst_text
#' @aliases lst_title_mark lst_unit ods_cell_style ods_header ods_style
#' @aliases print_listing_tables proc_right_align proc_value_text
#' @aliases render_cell_lines render_html_grid render_html_output
#' @aliases report_listing_tables rtf_write_document sas_ods_by
#' @aliases sas_ods_cols sas_ods_context sas_ods_header sas_table_template
#' @aliases sql_header_lines sql_word_wrap tab_layout_fail
#' @aliases tab_listing_tables
#' @details
#' ## Contracts of the exported internal ODS operations
#'
#' - \code{hc}: Build one HTML grid cell record (text, column span cs, align,
#'   kind) for the HTML grid builder; returns a list of cell fields.
#' - \code{html_document}: Wrap HTML body and optional log_html in the HTML document with the
#'   embedded ODS stylesheet; returns character string or writes file
#'   invisibly.
#' - \code{html_escape}: Escape &, <, > and double quotes in text for HTML markup; returns
#'   character vector.
#' - \code{html_grid_cells}: Validate and normalise HTML grid cell vectors (r0, c0 with
#'   optional r1, c1 spans, text, kind, align, attrs); returns the
#'   normalised list structure.
#' - \code{html_undrawn}: Character constant of ODS template kinds that have no HTML view
#'   and fail loud in HTML rendering.
#' - \code{layout_print}: Destination layout of a PROC PRINT table tb for dest (listing,
#'   html or rtf); returns render-table model list; fails loud on
#'   unsupported headings or widths.
#' - \code{layout_report}: Destination layout of a PROC REPORT table tb for dest (listing or
#'   rtf, rtf via layout_report_rtf); returns render model; fails loud
#'   on unsupported headings or options.
#' - \code{layout_tabulate}: Destination grid layout of a PROC TABULATE table tb for dest
#'   (listing, html or rtf); returns list with cells, cols, rows and
#'   grid; fails loud on unsupported cells.
#' - \code{listing_base_print}: Listing lines of one PROC PRINT table tb at linesize ls
#'   (print_listing_render of layout_print); returns marked listing
#'   lines.
#' - \code{listing_base_report}: Listing lines of one PROC REPORT table tb at linesize ls and
#'   pagesize ps with ntitle/nfoot title/footnote counts; returns
#'   marked listing lines.
#' - \code{log_html_escape}: Escape &, < and > (not quotes) in text for HTML log fragments;
#'   returns character vector.
#' - \code{log_split_lines}: Split log lines x on newlines (marking put lines where put is
#'   TRUE); returns list(lines, put); NA lines abort with an internal
#'   error.
#' - \code{lst_by_block}: Build a BY-group header block listing piece with blank_before
#'   blank line control; returns marked listing.
#' - \code{lst_c}: Concatenate marked listing pieces keeping unit/BY/page mark
#'   attributes aligned; returns combined marked listing.
#' - \code{lst_console}: Console view of page-marked listing x: page marks become one blank
#'   line between pages; returns plain character vector.
#' - \code{lst_lines}: Mark character lines as listing lines with sequential unit
#'   numbers; returns marked listing.
#' - \code{lst_lines_up}: Mark lines as listing lines centred with round-up offset (up
#'   attribute TRUE); returns marked listing.
#' - \code{lst_marked}: TRUE when listing has listing-unit marks or is empty; logical
#'   scalar used to distinguish marked listings from plain vectors.
#' - \code{lst_page_break}: One-element page-break mark element for listings; combine with
#'   lst_c().
#' - \code{lst_paginate}: Paginate marked listing lst under options list o (formdlim,
#'   linesize, center) with first-page flag and source line; returns
#'   page-marked listing, fails loud on bad lines/marks.
#' - \code{lst_sub}: Subset listing lines lst by indices i preserving listing mark
#'   attributes; returns marked listing.
#' - \code{lst_text}: Render page marks of a page-marked listing into listing-file lines
#'   (form feed prefix on first line of page); returns plain character
#'   vector.
#' - \code{lst_title_mark}: Mark TITLE lines as listing title elements so pagination places
#'   them above page body; returns marked listing.
#' - \code{lst_unit}: Group lines into one centring unit of a listing (units = 1);
#'   returns marked listing.
#' - \code{ods_cell_style}: Style attribute list of render model cells under style object
#'   style and attrs; fails loud on unsupported cell style overrides.
#' - \code{ods_header}: Build header tibble (level, text, span, columns, role) directly
#'   without tibble overhead; returns tibble data frame.
#' - \code{ods_style}: Cached named ODS style object (RTF or HTMLBlue); unknown style
#'   names fail loud with sasonr_unsupported.
#' - \code{print_listing_tables}: Concatenated listing lines of PROC PRINT tables tables at linesize
#'   ls (via lst_c of listing_base_print); returns marked listing.
#' - \code{proc_right_align}: Whether column info list formats values right-aligned (numeric
#'   without user label format); returns one logical.
#' - \code{proc_value_text}: Display string of value x under column info$fmt (trimmed and
#'   formatted); returns character scalar.
#' - \code{render_cell_lines}: List of line vectors per cell of render model x (split x$lines by
#'   cells$nline); returns list of character vectors.
#' - \code{render_html_grid}: Render HTML table markup from grid cells, nrow, nhead and summary
#'   caption; returns character vector of HTML lines.
#' - \code{render_html_output}: Render procedure output list o (proc, titles, footnotes, tables,
#'   format flags) to HTML under titles and BY lines; fails loud on
#'   styled title/footnote runs.
#' - \code{report_listing_tables}: Listing lines of PROC REPORT tables tables under settings (S7
#'   settings with titles, footnotes, linesize, pagesize); returns
#'   marked listing via lst_c.
#' - \code{rtf_write_document}: Write procedure outputs list outputs to RTF file file (bodytitle
#'   flag); writes file and returns invisibly.
#' - \code{sas_ods_by}: S7 BY-line value object (values list, text line, group id, info
#'   list); validated S7 value.
#' - \code{sas_ods_cols}: Column-specification tibble for ODS tables (name, label, format,
#'   align, role, hidden, width, var, stat, info); validates columns
#'   and lengths.
#' - \code{sas_ods_context}: S7 context value of an ODS table (proc label, titles/footnotes,
#'   centring, listing options and other context fields); validated S7
#'   value.
#' - \code{sas_ods_header}: Validated header tibble constructor for ODS tables (level, text,
#'   span, columns, role); returns S7-compatible tibble.
#' - \code{sas_table_template}: S7 table template object (name, kind, cols, header, display, rows,
#'   notes, options); default kind base.print and default cols/header
#'   from data.
#' - \code{sql_header_lines}: Split heading h into 1-2 lines at underscore or blanks with word
#'   wrap; returns list(lines, width); fails loud on unsupported
#'   multiple-blank splits.
#' - \code{sql_word_wrap}: Wrap blank-separated label h at blanks only to width max(width,
#'   longest word); returns list(lines, width); fails loud on
#'   consecutive blanks.
#' - \code{tab_layout_fail}: Return a function raising sasonr_unsupported for destination dest
#'   (listing, html, rtf) with a message naming that destination.
#' - \code{tab_listing_tables}: Listing lines of PROC TABULATE tables at linesize ls (panels, BY
#'   lines, page breaks and Continued lines); returns marked listing
#'   with pages/groups/units/by attributes.
#'
#' @keywords internal
#' @export hc
#' @export html_document
#' @export html_escape
#' @export html_grid_cells
#' @export html_undrawn
#' @export layout_print
#' @export layout_report
#' @export layout_tabulate
#' @export listing_base_print
#' @export listing_base_report
#' @export log_html_escape
#' @export log_split_lines
#' @export lst_by_block
#' @export lst_c
#' @export lst_console
#' @export lst_lines
#' @export lst_lines_up
#' @export lst_marked
#' @export lst_page_break
#' @export lst_paginate
#' @export lst_sub
#' @export lst_text
#' @export lst_title_mark
#' @export lst_unit
#' @export ods_cell_style
#' @export ods_header
#' @export ods_style
#' @export print_listing_tables
#' @export proc_right_align
#' @export proc_value_text
#' @export render_cell_lines
#' @export render_html_grid
#' @export render_html_output
#' @export report_listing_tables
#' @export rtf_write_document
#' @export sas_ods_by
#' @export sas_ods_cols
#' @export sas_ods_context
#' @export sas_ods_header
#' @export sas_table_template
#' @export sql_header_lines
#' @export sql_word_wrap
#' @export tab_layout_fail
#' @export tab_listing_tables
NULL
