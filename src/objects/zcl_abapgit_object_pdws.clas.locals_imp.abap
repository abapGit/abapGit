CLASS lcl_language_scope DEFINITION
  FINAL
  CREATE PUBLIC.

* Rows in languages outside of the repository settings are neither serialized nor changed or deleted by a pull

  PUBLIC SECTION.
    METHODS constructor
      IMPORTING
        iv_main_language TYPE spras
        io_i18n_params   TYPE REF TO zcl_abapgit_i18n_params.

    METHODS get_condition
      IMPORTING
        iv_table            TYPE csequence
      RETURNING
        VALUE(rv_condition) TYPE string.

    METHODS remove_other_languages
      IMPORTING
        iv_table TYPE csequence
      CHANGING
        ct_data  TYPE STANDARD TABLE.

  PRIVATE SECTION.
    DATA mv_main_language TYPE spras.
    DATA mv_main_language_only TYPE abap_bool.
    DATA mt_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

    METHODS get_language_field
      IMPORTING
        iv_table        TYPE csequence
      RETURNING
        VALUE(rv_field) TYPE fieldname.

    METHODS is_in_scope
      IMPORTING
        iv_language   TYPE spras
      RETURNING
        VALUE(rv_yes) TYPE abap_bool.

ENDCLASS.

CLASS lcl_language_scope IMPLEMENTATION.

  METHOD constructor.

    mv_main_language      = iv_main_language.
    mv_main_language_only = io_i18n_params->ms_params-main_language_only.
    IF mv_main_language_only = abap_false.
      mt_filter = io_i18n_params->build_language_filter( ).
    ENDIF.

  ENDMETHOD.

  METHOD get_language_field.

*   SWDSHEADER-LANGUAGE is missing on purpose: it is an attribute of the workflow, not a text key
    CASE iv_table.
      WHEN 'HRS1000' OR 'HRS1002' OR 'HRS1206' OR 'HRS1211' OR 'SWDSPRECONT_TXT'.
        rv_field = 'LANGU'.
      WHEN 'SWDSTEXT' OR 'SWDSWFCTXT' OR 'SWDSFLXRUTX'.
        rv_field = 'LANGUAGE'.
    ENDCASE.

  ENDMETHOD.

  METHOD is_in_scope.

    IF iv_language IS INITIAL OR iv_language = mv_main_language.
      rv_yes = abap_true.
    ELSEIF mv_main_language_only = abap_false.
      rv_yes = boolc( iv_language IN mt_filter ).
    ENDIF.

  ENDMETHOD.

  METHOD get_condition.

*   Has to select the same rows as IS_IN_SCOPE. The filter consists of single values,
*   which are either all included or all excluded

    DATA: lv_field   TYPE fieldname,
          lv_exclude TYPE string.

    FIELD-SYMBOLS <ls_filter> LIKE LINE OF mt_filter.

    lv_field = get_language_field( iv_table ).
    IF lv_field IS INITIAL OR ( mv_main_language_only = abap_false AND mt_filter IS INITIAL ).
      RETURN.
    ENDIF.

    rv_condition = |{ lv_field } = ' ' OR { lv_field } = '{ mv_main_language }'|.

    LOOP AT mt_filter ASSIGNING <ls_filter>.
      IF <ls_filter>-sign = 'I'.
        rv_condition = |{ rv_condition } OR { lv_field } = '{ <ls_filter>-low }'|.
      ELSEIF lv_exclude IS INITIAL.
        lv_exclude = |{ lv_field } <> '{ <ls_filter>-low }'|.
      ELSE.
        lv_exclude = |{ lv_exclude } AND { lv_field } <> '{ <ls_filter>-low }'|.
      ENDIF.
    ENDLOOP.

    IF lv_exclude IS NOT INITIAL.
      rv_condition = |{ rv_condition } OR ( { lv_exclude } )|.
    ENDIF.

    rv_condition = |( { rv_condition } )|.

  ENDMETHOD.

  METHOD remove_other_languages.

    DATA: lv_field    TYPE fieldname,
          lv_language TYPE spras,
          lv_tabix    TYPE i.

    FIELD-SYMBOLS: <ls_row>   TYPE any,
                   <lv_value> TYPE any.

    lv_field = get_language_field( iv_table ).
    IF lv_field IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT ct_data ASSIGNING <ls_row>.
      lv_tabix = sy-tabix.
      ASSIGN COMPONENT lv_field OF STRUCTURE <ls_row> TO <lv_value>.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      lv_language = <lv_value>.
      IF is_in_scope( lv_language ) = abap_false.
        DELETE ct_data INDEX lv_tabix.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

ENDCLASS.

CLASS lcl_field_rules DEFINITION
  FINAL
  CREATE PUBLIC.

* Adds what cannot be expressed as a rule for a single field

  PUBLIC SECTION.
    INTERFACES zif_abapgit_field_rules.

    METHODS constructor
      IMPORTING
        ii_rules TYPE REF TO zif_abapgit_field_rules
        io_scope TYPE REF TO lcl_language_scope.

  PRIVATE SECTION.
    DATA mi_rules TYPE REF TO zif_abapgit_field_rules.
    DATA mo_scope TYPE REF TO lcl_language_scope.

    METHODS clear_container_change_data
      CHANGING
        ct_data TYPE STANDARD TABLE.

    METHODS clear_document
      CHANGING
        ct_document TYPE STANDARD TABLE.

    METHODS remove_change_data
      IMPORTING
        iv_xdata        TYPE xstring
      RETURNING
        VALUE(rv_xdata) TYPE xstring.

ENDCLASS.

CLASS lcl_field_rules IMPLEMENTATION.

  METHOD constructor.
    mi_rules = ii_rules.
    mo_scope = io_scope.
  ENDMETHOD.

  METHOD zif_abapgit_field_rules~add.
    mi_rules->add(
      iv_table     = iv_table
      iv_field     = iv_field
      iv_fill_rule = iv_fill_rule ).
    ro_self = me.
  ENDMETHOD.

  METHOD zif_abapgit_field_rules~apply_clear_logic.

    mo_scope->remove_other_languages(
      EXPORTING
        iv_table = iv_table
      CHANGING
        ct_data  = ct_data ).

    mi_rules->apply_clear_logic(
      EXPORTING
        iv_table = iv_table
      CHANGING
        ct_data  = ct_data ).

    IF iv_table = 'HRSCONT' OR iv_table = 'SWDSCONT'.
      clear_container_change_data( CHANGING ct_data = ct_data ).
    ENDIF.

  ENDMETHOD.

  METHOD zif_abapgit_field_rules~apply_fill_logic.

    mo_scope->remove_other_languages(
      EXPORTING
        iv_table = iv_table
      CHANGING
        ct_data  = ct_data ).

    mi_rules->apply_fill_logic(
      EXPORTING
        iv_table                 = iv_table
        iv_package               = iv_package
        iv_abap_language_version = iv_abap_language_version
      CHANGING
        ct_data                  = ct_data ).

  ENDMETHOD.

  METHOD clear_container_change_data.

*   Each container is one XML document, split over rows with ascending TABIX.
*   SWDSCONT has several containers per workflow, TABIX starts again for each of them

    DATA: lr_rows     TYPE REF TO data,
          lr_document TYPE REF TO data,
          lv_previous TYPE i.

    FIELD-SYMBOLS: <lt_rows>     TYPE STANDARD TABLE,
                   <lt_document> TYPE STANDARD TABLE,
                   <ls_row>      TYPE any,
                   <lv_tabix>    TYPE any.

    CREATE DATA lr_rows LIKE ct_data.
    ASSIGN lr_rows->* TO <lt_rows>.
    CREATE DATA lr_document LIKE ct_data.
    ASSIGN lr_document->* TO <lt_document>.

    <lt_rows> = ct_data.
    CLEAR ct_data.

    LOOP AT <lt_rows> ASSIGNING <ls_row>.
      ASSIGN COMPONENT 'TABIX' OF STRUCTURE <ls_row> TO <lv_tabix>.
      ASSERT sy-subrc = 0.
      IF <lv_tabix> <= lv_previous.
        clear_document( CHANGING ct_document = <lt_document> ).
        APPEND LINES OF <lt_document> TO ct_data.
        CLEAR <lt_document>.
      ENDIF.
      APPEND <ls_row> TO <lt_document>.
      lv_previous = <lv_tabix>.
    ENDLOOP.

    clear_document( CHANGING ct_document = <lt_document> ).
    APPEND LINES OF <lt_document> TO ct_data.

  ENDMETHOD.

  METHOD clear_document.

    DATA: lv_xdata   TYPE xstring,
          lv_cleared TYPE xstring,
          lv_length  TYPE i,
          lv_size    TYPE i,
          lv_offset  TYPE i,
          lv_tabix   TYPE i,
          lr_row     TYPE REF TO data.

    FIELD-SYMBOLS: <ls_first>  TYPE any,
                   <ls_row>    TYPE any,
                   <lv_tabix>  TYPE any,
                   <lv_length> TYPE any,
                   <lv_data>   TYPE x.

    LOOP AT ct_document ASSIGNING <ls_row>.
      ASSIGN COMPONENT 'LENGTH' OF STRUCTURE <ls_row> TO <lv_length>.
      ASSERT sy-subrc = 0.
      ASSIGN COMPONENT 'DATA' OF STRUCTURE <ls_row> TO <lv_data>.
      ASSERT sy-subrc = 0.
      lv_length = <lv_length>.
      CONCATENATE lv_xdata <lv_data>(lv_length) INTO lv_xdata IN BYTE MODE.
    ENDLOOP.

    lv_cleared = remove_change_data( lv_xdata ).
    IF lv_cleared = lv_xdata.
      RETURN.
    ENDIF.

    READ TABLE ct_document ASSIGNING <ls_first> INDEX 1.
    ASSERT sy-subrc = 0.
    CREATE DATA lr_row LIKE <ls_first>.
    ASSIGN lr_row->* TO <ls_row>.
    <ls_row> = <ls_first>.

    ASSIGN COMPONENT 'TABIX' OF STRUCTURE <ls_row> TO <lv_tabix>.
    ASSERT sy-subrc = 0.
    ASSIGN COMPONENT 'LENGTH' OF STRUCTURE <ls_row> TO <lv_length>.
    ASSERT sy-subrc = 0.
    ASSIGN COMPONENT 'DATA' OF STRUCTURE <ls_row> TO <lv_data>.
    ASSERT sy-subrc = 0.
    DESCRIBE FIELD <lv_data> LENGTH lv_size IN BYTE MODE.

    CLEAR ct_document.
    WHILE lv_offset < xstrlen( lv_cleared ).
      lv_tabix  = lv_tabix + 1.
      lv_length = xstrlen( lv_cleared ) - lv_offset.
      IF lv_length > lv_size.
        lv_length = lv_size.
      ENDIF.
      <lv_tabix>  = lv_tabix.
      <lv_length> = lv_length.
      <lv_data>   = lv_cleared+lv_offset(lv_length).
      APPEND <ls_row> TO ct_document.
      lv_offset = lv_offset + lv_length.
    ENDWHILE.

  ENDMETHOD.

  METHOD remove_change_data.

*   CHGDTA holds release, time and user of the creation and last change of a container element.
*   Depending on the release that saved the container, it is an XML element or an attribute

    DATA: lv_xml     TYPE string,
          lv_changed TYPE abap_bool.

    rv_xdata = iv_xdata.

    TRY.
        lv_xml = zcl_abapgit_convert=>xstring_to_string_utf8( iv_xdata ).

        REPLACE ALL OCCURRENCES OF REGEX '<CHGDTA>[^<]*</CHGDTA>' IN lv_xml WITH '<CHGDTA/>' ##REGEX_POSIX.
        IF sy-subrc = 0.
          lv_changed = abap_true.
        ENDIF.
        REPLACE ALL OCCURRENCES OF REGEX ' CHGDTA="[^"]*"' IN lv_xml WITH '' ##REGEX_POSIX.
        IF sy-subrc = 0.
          lv_changed = abap_true.
        ENDIF.

        IF lv_changed = abap_true.
*         The document can be padded with spaces, how many depends on the removed data
          SHIFT lv_xml RIGHT DELETING TRAILING ` `.
          SHIFT lv_xml LEFT DELETING LEADING ` `.
          rv_xdata = zcl_abapgit_convert=>string_to_xstring_utf8( lv_xml ).
        ENDIF.
      CATCH zcx_abapgit_exception.
        rv_xdata = iv_xdata. " Keep the container as it is
    ENDTRY.

  ENDMETHOD.

ENDCLASS.

CLASS lcl_generic_pdws DEFINITION
  INHERITING FROM zcl_abapgit_objects_generic
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS set_language_scope
      IMPORTING
        io_scope TYPE REF TO lcl_language_scope.
    METHODS delete_tables
      RAISING
        zcx_abapgit_exception.

  PROTECTED SECTION.
    METHODS after_import REDEFINITION.
    METHODS get_where_clause REDEFINITION.

  PRIVATE SECTION.
    DATA mo_scope TYPE REF TO lcl_language_scope.

ENDCLASS.

CLASS lcl_generic_pdws IMPLEMENTATION.

  METHOD after_import.
*   RH_ACTIVATE_WFOBJECT_AFTER_IMP calls TR_FLUSH_LOG which displays a classic list
*   (SAPMSSY0 0120) outside of CTS/tp. Activation is performed directly in
*   ZCL_ABAPGIT_OBJECT_PDWS=>ACTIVATE_WORKFLOW instead.
    RETURN.
  ENDMETHOD.

  METHOD set_language_scope.
    mo_scope = io_scope.
  ENDMETHOD.

  METHOD delete_tables.

*   Like DELETE of the superclass, but without CORR_INSERT: that records the object
*   in mode 'I', which locks it and makes TADIR deletion fail in transportable packages.
*   Also deletes the texts in all languages.

    DATA lv_where TYPE string.

    FIELD-SYMBOLS <ls_table> LIKE LINE OF mt_object_table.

    CLEAR mo_scope.

    LOOP AT mt_object_table ASSIGNING <ls_table>.
      lv_where = get_where_clause( <ls_table>-tobj_name ).
      ASSERT lv_where IS NOT INITIAL.

      DELETE FROM (<ls_table>-tobj_name) WHERE (lv_where).
    ENDLOOP.

  ENDMETHOD.

  METHOD get_where_clause.

    DATA lv_condition TYPE string.

    rv_where = super->get_where_clause( iv_tobj_name ).

    IF mo_scope IS BOUND.
      lv_condition = mo_scope->get_condition( iv_tobj_name ).
      IF lv_condition IS NOT INITIAL.
        rv_where = |{ rv_where } AND { lv_condition }|.
      ENDIF.
    ENDIF.

*   SWDSCNTIDX has OBJSL key 'WS/&/*' which matches all local runtime versions (0000..9998).
*   Only serialize/replace workflow-level ('') and transport version ('9999') index rows
*   so local runtime versions do not cause diffs across systems or get deleted on update.
    IF iv_tobj_name = 'SWDSCNTIDX'.
      rv_where = rv_where && ` AND ( VERSION = '' OR VERSION = '9999' )`.
    ENDIF.

  ENDMETHOD.

ENDCLASS.
