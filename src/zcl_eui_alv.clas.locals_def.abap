*"* use this source file for any type of declarations (class
*"* definitions, interfaces or type declarations) you need for
*"* components in the private section

CLASS lcl_protocol DEFINITION INHERITING FROM cl_gui_alv_grid FINAL.
  PUBLIC SECTION.
    CLASS-DATA:
      mo_protocol TYPE REF TO cl_alv_changed_data_protocol READ-ONLY,
      mo_grid     TYPE REF TO cl_gui_alv_grid.

    CLASS-METHODS:
      clear,

      init
        IMPORTING
          io_grid TYPE REF TO cl_gui_alv_grid,

      show.
ENDCLASS.

CLASS lcl_helper DEFINITION FINAL.
  PUBLIC SECTION.
    " Replaces standard 'Copy row' for tables with ranges & tables
    CONSTANTS mc_copy_row TYPE ui_func VALUE 'EUI_COPY_ROW'.

    DATA:
      " Owner class
      mo_eui_alv            TYPE REF TO zcl_eui_alv,
      ms_field_desc         TYPE REF TO zcl_eui_type=>ts_field_desc,

      " Own field catalog
      mt_sub_field          TYPE zcl_eui_type=>tt_field_desc,

      " F4 & dropdown
      mt_f4_table           TYPE zcl_eui_alv=>tt_f4_table,
      mv_drdn_hndl          TYPE i,

      " Own table
      mr_table              TYPE REF TO data,

      " TOP_OF_PAGE
      mv_top_of_page_height TYPE i,
      mo_dyndoc             TYPE REF TO cl_dd_document,

      mt_sorted_key         TYPE SORTED TABLE OF fieldname WITH UNIQUE KEY table_line.
    METHODS:
      constructor
        IMPORTING
          io_eui_alv TYPE REF TO zcl_eui_alv,

      set_field_desc
        IMPORTING
          is_field_desc TYPE REF TO zcl_eui_type=>ts_field_desc,

      prepare_layout
        CHANGING
          cs_layout TYPE lvc_s_layo,

      prepare_variant
        CHANGING
          cs_variant TYPE disvariant,

      get_field_catalog
        RETURNING VALUE(rt_fieldcat) TYPE lvc_t_fcat,
      _set_dropdown_4_domain_values  CHANGING cs_fieldcat TYPE lvc_s_fcat,

      is_editable
        RETURNING VALUE(rv_editable) TYPE abap_bool,

      pbo_init
        IMPORTING
          io_container TYPE REF TO cl_gui_container,

      after_close
        IMPORTING
          iv_close_cmd TYPE syucomm
        CHANGING
          cv_close     TYPE abap_bool,

      on_data_changed FOR EVENT data_changed OF cl_gui_alv_grid
        IMPORTING
          sender
          er_data_changed
          e_onf4
          e_onf4_before
          e_onf4_after
          e_ucomm,

      on_data_changed_finished FOR EVENT data_changed_finished OF cl_gui_alv_grid
        IMPORTING
          sender
          e_modified
          et_good_cells,

      on_double_click FOR EVENT double_click OF cl_gui_alv_grid
        IMPORTING
          sender
          e_row
          e_column
          es_row_no,

      on_hotspot_click FOR EVENT hotspot_click OF cl_gui_alv_grid
        IMPORTING
          sender
          e_row_id
          e_column_id
          es_row_no,

      on_toolbar FOR EVENT toolbar OF cl_gui_alv_grid
        IMPORTING
          sender
          e_object
          e_interactive,

      on_menu_button FOR EVENT menu_button OF cl_gui_alv_grid
        IMPORTING
          sender
          e_object
          e_ucomm,

      on_top_of_page FOR EVENT top_of_page OF cl_gui_alv_grid
        IMPORTING
          sender
          e_dyndoc_id
          table_index,

      on_user_command FOR EVENT user_command OF cl_gui_alv_grid
        IMPORTING
          sender
          e_ucomm,

      on_button_click FOR EVENT button_click OF cl_gui_alv_grid
        IMPORTING
          sender
          es_col_id
          es_row_no,

      on_after_refresh FOR EVENT after_refresh OF cl_gui_alv_grid
        IMPORTING
          sender,

      on_context_menu_request FOR EVENT context_menu_request OF cl_gui_alv_grid
        IMPORTING
          sender
          e_object,

      on_f4 FOR EVENT onf4 OF cl_gui_alv_grid
        IMPORTING
          sender
          e_fieldname
          e_fieldvalue
          es_row_no
          er_event_data
          et_bad_cells
          e_display,

      on_delayed_changed_selection FOR EVENT delayed_changed_sel_callback OF cl_gui_alv_grid
        IMPORTING
          sender,

      _check_f4_table
        IMPORTING
          io_grid     TYPE REF TO cl_gui_alv_grid
        CHANGING
          ct_fieldcat TYPE lvc_t_fcat,

      _self_f4
        IMPORTING
                  io_grid        TYPE REF TO cl_gui_alv_grid
                  iv_fieldname   TYPE csequence
                  is_row_no      TYPE lvc_s_roid
        RETURNING VALUE(rv_self) TYPE abap_bool,

      _get_std_table
        IMPORTING
                  ir_ant_table TYPE REF TO data
        EXPORTING er_std_table TYPE REF TO data
                  et_std_field TYPE tttext255,

      _fill_std_corresponding
        IMPORTING
          ir_any_f4_table TYPE REF TO data
          ir_std_f4_table TYPE REF TO data,

      _sort_source_table_by_key
        IMPORTING
          ir_table_desc TYPE REF TO cl_abap_tabledescr,

      _has_complex_fields
        RETURNING VALUE(rv_has) TYPE abap_bool,

      _copy_rows
        IMPORTING
          io_grid TYPE REF TO cl_gui_alv_grid.
ENDCLASS.

CLASS lcl_gui_alv_grid DEFINITION INHERITING FROM cl_gui_alv_grid FINAL.
  PUBLIC SECTION.
    METHODS:
      constructor IMPORTING i_parent   TYPE REF TO cl_gui_container
                            io_eui_alv TYPE REF TO zcl_eui_alv.
  PROTECTED SECTION.
    METHODS:
      on_before_send REDEFINITION.
  PRIVATE SECTION.
    DATA:
      mo_eui_alv TYPE REF TO zcl_eui_alv.
ENDCLASS.

CLASS zcl_eui_alv DEFINITION LOCAL FRIENDS lcl_helper.
CLASS zcl_eui_alv DEFINITION LOCAL FRIENDS lcl_gui_alv_grid.
