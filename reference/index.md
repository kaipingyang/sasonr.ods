# Package index

## ODS output

The output of the ODS destinations.

<!-- end list -->

  - `sas_ods_table()` : ODS table
  - `sas_ods()` : ODS output of a step result, a session or a program
    result
  - `sas_ods_listing()` : Listing text of ODS tables
  - `sas_ods_rtf()` : Render ODS tables as RTF text
  - `sas_ods_html()` : Render ODS tables as an HTML document
  - `sas_ods_style()` : ODS style

## Internal

<!-- end list -->

  - `ods_register()` : Register an ODS provider
  - `ods_table_data()` `ods_table_is()` `ods_table_get()`
    `ods_table_set()` : Read an ODS table through either table class
  - `sas_rt_lst_c()` : Append the listing of a procedure to the step's
    listing, keeping the centring units of both
  - `sas_rt_print_file()` : Write the PUT output of a step to the print
    file (FILE PRINT)
  - `sasonr.ods-internal-api` `hc` `html_document` `html_escape`
    `html_grid_cells` `html_undrawn` `layout_print` `layout_report`
    `layout_tabulate` `listing_base_print` `listing_base_report`
    `log_html_escape` `log_split_lines` `lst_by_block` `lst_c`
    `lst_console` `lst_lines` `lst_lines_up` `lst_marked`
    `lst_page_break` `lst_paginate` `lst_sub` `lst_text`
    `lst_title_mark` `lst_unit` `ods_cell_style` `ods_header`
    `ods_style` `print_listing_tables` `proc_right_align`
    `proc_value_text` `render_cell_lines` `render_html_grid`
    `render_html_output` `report_listing_tables` `rtf_write_document`
    `sas_ods_by` `sas_ods_cols` `sas_ods_context` `sas_ods_header`
    `sas_table_template` `sql_header_lines` `sql_word_wrap`
    `tab_layout_fail` `tab_listing_tables` `ods_dest_add_step`
    `ods_dest_close_file` `ods_dest_html_string` `ods_dest_open_file`
    `ods_dest_set_open` `ods_dest_with_pages` `ods_settings_set`
    `ods_stamp_tables` `ods_table_stamp_context` `sas_ods_dest`
    `sas_ods_settings` : Internal ODS API used by sasonr
