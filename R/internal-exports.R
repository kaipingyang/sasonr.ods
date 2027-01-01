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
#' @aliases ods_dest_add_step ods_dest_close_file ods_dest_html_string ods_dest_open_file
#' @aliases ods_dest_set_open ods_dest_with_pages ods_settings_set ods_stamp_tables
#' @aliases ods_table_stamp_context sas_ods_dest sas_ods_settings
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
#' - \code{ods_dest_add_step}: Build HTML blocks and RTF entries of one step's ODS tables
#'   from dest, ods_settings, options and proc; appends to open file buffers on a returned
#'   sas_ods_dest and returns list(dest, html_out); fails loud on unsupported layouts or
#'   options.
#' - \code{ods_dest_close_file}: Close one destination file buffer on dest (writing HTML or
#'   RTF with the document writers only when execute is TRUE and clearing the file slot;
#'   for HTML also sets html_open FALSE); returns updated sas_ods_dest.
#' - \code{ods_dest_html_string}: Render the open HTML file blocks of dest into one HTML
#'   document string (or write file when non-NULL and return invisibly); fails loud when
#'   no HTML file destination is open on the value.
#' - \code{ods_dest_open_file}: Open an HTML or RTF file buffer on dest (list(file, outputs)
#'   or list(file, outputs, bodytitle)) without writing a file; fails loud when that file
#'   destination is already open or for HTML when dirname(file) does not exist; returns
#'   updated sas_ods_dest (for HTML also sets html_open TRUE).
#' - \code{ods_dest_set_open}: Set listing_open or html_open of dest (which is listing or
#'   html, open one logical); returns updated sas_ods_dest with validated properties.
#' - \code{ods_dest_with_pages}: Add n_new non-negative whole pages to lst_page_count of
#'   dest; returns updated sas_ods_dest with integer page count.
#' - \code{ods_header}: Build header tibble (level, text, span, columns, role) directly
#'   without tibble overhead; returns tibble data frame.
#' - \code{ods_settings_set}: Update named properties of a sas_ods_settings value via S7
#'   set_props with type and validator checks; returns a new sas_ods_settings value and
#'   leaves its input unchanged.
#' - \code{ods_stamp_tables}: Stamp named context properties (via ...) onto tables in a
#'   list, in one sas_ods_table or in tables of a sas_ods container; returns new values of
#'   the same outer shape without mutating its input.
#' - \code{ods_style}: Cached named ODS style object (RTF or HTMLBlue); unknown style
#'   names fail loud with sasonr_unsupported.
#' - \code{ods_table_stamp_context}: Return a new sas_ods_table with context properties
#'   given by named ... arguments updated on its context via S7 set_props (step and line
#'   coerced to integer and "" escapechar mapped to NULL as in the context constructor);
#'   leaves the other table properties unchanged.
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
#' - \code{sas_ods_dest}: S7 destination value (listing_open, html_open, html_file,
#'   rtf_file and lst_page_count, defaults TRUE, TRUE and 0L for the flags and count);
#'   validated S7 value updated by the pure destination helpers.
#' - \code{sas_ods_header}: Validated header tibble constructor for ODS tables (level, text,
#'   span, columns, role); returns S7-compatible tibble.
#' - \code{sas_ods_settings}: S7 ODS settings value (titles, footnotes, styled flags,
#'   segment lists, escapechar default empty string, proclabel default NULL, ods_output
#'   list and ods_trace default FALSE); validated S7 value updated via ods_settings_set.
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
#' @export ods_dest_add_step
#' @export ods_dest_close_file
#' @export ods_dest_html_string
#' @export ods_dest_open_file
#' @export ods_dest_set_open
#' @export ods_dest_with_pages
#' @export ods_header
#' @export ods_settings_set
#' @export ods_stamp_tables
#' @export ods_style
#' @export ods_table_stamp_context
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
#' @export sas_ods_dest
#' @export sas_ods_header
#' @export sas_ods_settings
#' @export sas_table_template
#' @export sql_header_lines
#' @export sql_word_wrap
#' @export tab_layout_fail
#' @export tab_listing_tables
NULL
