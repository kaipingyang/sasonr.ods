# Internal ODS API used by sasonr

Internal functions exported for the core's ODS operations and contract
tests. Each entry below documents its return value or fail-loud rule;
argument names are checked by the package's signature contract test.

## Details

### Contracts of the exported internal ODS operations

  - `hc`: Build one HTML grid cell record (text, column span cs, align,
    kind) for the HTML grid builder; returns a list of cell fields.

  - `html_document`: Wrap HTML body and optional log\_html in the HTML
    document with the embedded ODS stylesheet; returns character string
    or writes file invisibly.

  - `html_escape`: Escape &, \<, \> and double quotes in text for HTML
    markup; returns character vector.

  - `html_grid_cells`: Validate and normalise HTML grid cell vectors
    (r0, c0 with optional r1, c1 spans, text, kind, align, attrs);
    returns the normalised list structure.

  - `html_undrawn`: Character constant of ODS template kinds that have
    no HTML view and fail loud in HTML rendering.

  - `layout_print`: Destination layout of a PROC PRINT table tb for dest
    (listing, html or rtf); returns render-table model list; fails loud
    on unsupported headings or widths.

  - `layout_report`: Destination layout of a PROC REPORT table tb for
    dest (listing or rtf, rtf via layout\_report\_rtf); returns render
    model; fails loud on unsupported headings or options.

  - `layout_tabulate`: Destination grid layout of a PROC TABULATE table
    tb for dest (listing, html or rtf); returns list with cells, cols,
    rows and grid; fails loud on unsupported cells.

  - `listing_base_print`: Listing lines of one PROC PRINT table tb at
    linesize ls (print\_listing\_render of layout\_print); returns
    marked listing lines.

  - `listing_base_report`: Listing lines of one PROC REPORT table tb at
    linesize ls and pagesize ps with ntitle/nfoot title/footnote counts;
    returns marked listing lines.

  - `log_html_escape`: Escape &, \< and \> (not quotes) in text for HTML
    log fragments; returns character vector.

  - `log_split_lines`: Split log lines x on newlines (marking put lines
    where put is TRUE); returns list(lines, put); NA lines abort with an
    internal error.

  - `lst_by_block`: Build a BY-group header block listing piece with
    blank\_before blank line control; returns marked listing.

  - `lst_c`: Concatenate marked listing pieces keeping unit/BY/page mark
    attributes aligned; returns combined marked listing.

  - `lst_console`: Console view of page-marked listing x: page marks
    become one blank line between pages; returns plain character vector.

  - `lst_lines`: Mark character lines as listing lines with sequential
    unit numbers; returns marked listing.

  - `lst_lines_up`: Mark lines as listing lines centred with round-up
    offset (up attribute TRUE); returns marked listing.

  - `lst_marked`: TRUE when listing has listing-unit marks or is empty;
    logical scalar used to distinguish marked listings from plain
    vectors.

  - `lst_page_break`: One-element page-break mark element for listings;
    combine with lst\_c().

  - `lst_paginate`: Paginate marked listing lst under options list o
    (formdlim, linesize, center) with first-page flag and source line;
    returns page-marked listing, fails loud on bad lines/marks.

  - `lst_sub`: Subset listing lines lst by indices i preserving listing
    mark attributes; returns marked listing.

  - `lst_text`: Render page marks of a page-marked listing into
    listing-file lines (form feed prefix on first line of page); returns
    plain character vector.

  - `lst_title_mark`: Mark TITLE lines as listing title elements so
    pagination places them above page body; returns marked listing.

  - `lst_unit`: Group lines into one centring unit of a listing (units =
    1); returns marked listing.

  - `ods_cell_style`: Style attribute list of render model cells under
    style object style and attrs; fails loud on unsupported cell style
    overrides.

  - `ods_dest_add_step`: Build HTML blocks and RTF entries of one step's
    ODS tables from dest, ods\_settings, options and proc; appends to
    open file buffers on a returned sas\_ods\_dest and returns
    list(dest, html\_out); fails loud on unsupported layouts or options.

  - `ods_dest_close_file`: Close one destination file buffer on dest
    (writing HTML or RTF with the document writers only when execute is
    TRUE and clearing the file slot; for HTML also sets html\_open
    FALSE); returns updated sas\_ods\_dest.

  - `ods_dest_html_string`: Render the open HTML file blocks of dest
    into one HTML document string (or write file when non-NULL and
    return invisibly); fails loud when no HTML file destination is open
    on the value.

  - `ods_dest_open_file`: Open an HTML or RTF file buffer on dest
    (list(file, outputs) or list(file, outputs, bodytitle)) without
    writing a file; fails loud when that file destination is already
    open or for HTML when dirname(file) does not exist; returns updated
    sas\_ods\_dest (for HTML also sets html\_open TRUE).

  - `ods_dest_set_open`: Set listing\_open or html\_open of dest (which
    is listing or html, open one logical); returns updated
    sas\_ods\_dest with validated properties.

  - `ods_dest_with_pages`: Add n\_new non-negative whole pages to
    lst\_page\_count of dest; returns updated sas\_ods\_dest with
    integer page count.

  - `ods_header`: Build header tibble (level, text, span, columns, role)
    directly without tibble overhead; returns tibble data frame.

  - `ods_settings_set`: Update named properties of a sas\_ods\_settings
    value via S7 set\_props with type and validator checks; returns a
    new sas\_ods\_settings value and leaves its input unchanged.

  - `ods_stamp_tables`: Stamp named context properties (via ...) onto
    tables in a list, in one sas\_ods\_table or in tables of a sas\_ods
    container; returns new values of the same outer shape without
    mutating its input.

  - `ods_style`: Cached named ODS style object (RTF or HTMLBlue);
    unknown style names fail loud with sasonr\_unsupported.

  - `ods_table_stamp_context`: Return a new sas\_ods\_table with context
    properties given by named ... arguments updated on its context via
    S7 set\_props (step and line coerced to integer and "" escapechar
    mapped to NULL as in the context constructor); leaves the other
    table properties unchanged.

  - `print_listing_tables`: Concatenated listing lines of PROC PRINT
    tables tables at linesize ls (via lst\_c of listing\_base\_print);
    returns marked listing.

  - `proc_right_align`: Whether column info list formats values
    right-aligned (numeric without user label format); returns one
    logical.

  - `proc_value_text`: Display string of value x under column info$fmt
    (trimmed and formatted); returns character scalar.

  - `render_cell_lines`: List of line vectors per cell of render model x
    (split x$lines by cells$nline); returns list of character vectors.

  - `render_html_grid`: Render HTML table markup from grid cells, nrow,
    nhead and summary caption; returns character vector of HTML lines.

  - `render_html_output`: Render procedure output list o (proc, titles,
    footnotes, tables, format flags) to HTML under titles and BY lines;
    fails loud on styled title/footnote runs.

  - `report_listing_tables`: Listing lines of PROC REPORT tables tables
    under settings (S7 settings with titles, footnotes, linesize,
    pagesize); returns marked listing via lst\_c.

  - `rtf_write_document`: Write procedure outputs list outputs to RTF
    file file (bodytitle flag); writes file and returns invisibly.

  - `sas_ods_by`: S7 BY-line value object (values list, text line, group
    id, info list); validated S7 value.

  - `sas_ods_cols`: Column-specification tibble for ODS tables (name,
    label, format, align, role, hidden, width, var, stat, info);
    validates columns and lengths.

  - `sas_ods_context`: S7 context value of an ODS table (proc label,
    titles/footnotes, centring, listing options and other context
    fields); validated S7 value.

  - `sas_ods_dest`: S7 destination value (listing\_open, html\_open,
    html\_file, rtf\_file and lst\_page\_count, defaults TRUE, TRUE and
    0L for the flags and count); validated S7 value updated by the pure
    destination helpers.

  - `sas_ods_header`: Validated header tibble constructor for ODS tables
    (level, text, span, columns, role); returns S7-compatible tibble.

  - `sas_ods_settings`: S7 ODS settings value (titles, footnotes, styled
    flags, segment lists, escapechar default empty string, proclabel
    default NULL, ods\_output list and ods\_trace default FALSE);
    validated S7 value updated via ods\_settings\_set.

  - `sas_table_template`: S7 table template object (name, kind, cols,
    header, display, rows, notes, options); default kind base.print and
    default cols/header from data.

  - `sql_header_lines`: Split heading h into 1-2 lines at underscore or
    blanks with word wrap; returns list(lines, width); fails loud on
    unsupported multiple-blank splits.

  - `sql_word_wrap`: Wrap blank-separated label h at blanks only to
    width max(width, longest word); returns list(lines, width); fails
    loud on consecutive blanks.

  - `tab_layout_fail`: Return a function raising sasonr\_unsupported for
    destination dest (listing, html, rtf) with a message naming that
    destination.

  - `tab_listing_tables`: Listing lines of PROC TABULATE tables at
    linesize ls (panels, BY lines, page breaks and Continued lines);
    returns marked listing with pages/groups/units/by attributes.
