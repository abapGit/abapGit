CLASS ltc_pdws DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zif_abapgit_object.

    METHODS setup RAISING zcx_abapgit_exception.
    METHODS simple_methods FOR TESTING RAISING cx_static_check.
    METHODS not_exists FOR TESTING RAISING cx_static_check.
    METHODS changed_by_unknown FOR TESTING RAISING cx_static_check.
    METHODS is_not_active FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltc_pdws IMPLEMENTATION.

  METHOD setup.

    DATA ls_item TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = 'PDWS'.
    ls_item-obj_name = '99999999'.

    CREATE OBJECT mo_cut TYPE zcl_abapgit_object_pdws
      EXPORTING
        is_item     = ls_item
        iv_language = sy-langu.

  ENDMETHOD.

  METHOD simple_methods.

    DATA lt_all_objects TYPE zif_abapgit_definitions=>ty_items_tt.

    mo_cut->get_comparator( ).
    mo_cut->get_deserialize_order( lt_all_objects ).
    mo_cut->get_deserialize_steps( ).
    mo_cut->get_metadata( ).
    mo_cut->is_locked( ).

  ENDMETHOD.

  METHOD not_exists.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->exists( )
      exp = abap_false ).

  ENDMETHOD.

  METHOD changed_by_unknown.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->changed_by( )
      exp = zcl_abapgit_objects_super=>c_user_unknown ).

  ENDMETHOD.

  METHOD is_not_active.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( )
      exp = abap_false ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_language_scope DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    TYPES: BEGIN OF ty_text,
             objid TYPE c LENGTH 8,
             langu TYPE spras,
             stext TYPE c LENGTH 40,
           END OF ty_text.
    TYPES ty_texts TYPE STANDARD TABLE OF ty_text WITH DEFAULT KEY.

    METHODS create_cut
      IMPORTING
        iv_main_language_only TYPE abap_bool DEFAULT abap_false
        iv_translation        TYPE laiso OPTIONAL
      RETURNING
        VALUE(ro_cut)         TYPE REF TO lcl_language_scope.

    METHODS get_languages
      IMPORTING
        io_cut              TYPE REF TO lcl_language_scope
        iv_table            TYPE string
      RETURNING
        VALUE(rv_languages) TYPE string.

    METHODS main_language_only FOR TESTING RAISING cx_static_check.
    METHODS translation_languages FOR TESTING RAISING cx_static_check.
    METHODS other_table FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_language_scope IMPLEMENTATION.

  METHOD create_cut.

    DATA: lt_languages TYPE zif_abapgit_definitions=>ty_languages,
          lo_params    TYPE REF TO zcl_abapgit_i18n_params.

    IF iv_translation IS NOT INITIAL.
      APPEND iv_translation TO lt_languages.
    ENDIF.

    lo_params = zcl_abapgit_i18n_params=>new(
      iv_main_language      = 'E'
      iv_main_language_only = iv_main_language_only
      it_translation_langs  = lt_languages ).

    CREATE OBJECT ro_cut
      EXPORTING
        iv_main_language = 'E'
        io_i18n_params   = lo_params.

  ENDMETHOD.

  METHOD get_languages.

    DATA: lt_texts TYPE ty_texts,
          ls_text  TYPE ty_text.

    ls_text-objid = '99999999'.
    ls_text-langu = 'D'.
    APPEND ls_text TO lt_texts.
    ls_text-langu = 'E'.
    APPEND ls_text TO lt_texts.
    ls_text-langu = 'F'.
    APPEND ls_text TO lt_texts.

    io_cut->remove_other_languages(
      EXPORTING
        iv_table = iv_table
      CHANGING
        ct_data  = lt_texts ).

    LOOP AT lt_texts INTO ls_text.
      rv_languages = rv_languages && ls_text-langu.
    ENDLOOP.

  ENDMETHOD.

  METHOD main_language_only.

    DATA lo_cut TYPE REF TO lcl_language_scope.

    lo_cut = create_cut( iv_main_language_only = abap_true ).

    cl_abap_unit_assert=>assert_equals(
      act = get_languages( io_cut   = lo_cut
                           iv_table = 'HRS1000' )
      exp = 'E' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_cut->get_condition( 'SWDSTEXT' )
      exp = `( LANGUAGE = ' ' OR LANGUAGE = 'E' )` ).

  ENDMETHOD.

  METHOD translation_languages.

    DATA lo_cut TYPE REF TO lcl_language_scope.

    lo_cut = create_cut( iv_translation = 'DE' ).

    cl_abap_unit_assert=>assert_equals(
      act = get_languages( io_cut   = lo_cut
                           iv_table = 'HRS1000' )
      exp = 'DE' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_cut->get_condition( 'HRS1000' )
      exp = `( LANGU = ' ' OR LANGU = 'E' OR LANGU = 'D' )` ).

  ENDMETHOD.

  METHOD other_table.

*   SWDSHEADER has a language, but it is not a text table

    DATA lo_cut TYPE REF TO lcl_language_scope.

    lo_cut = create_cut( iv_main_language_only = abap_true ).

    cl_abap_unit_assert=>assert_equals(
      act = get_languages( io_cut   = lo_cut
                           iv_table = 'SWDSHEADER' )
      exp = 'DEF' ).

    cl_abap_unit_assert=>assert_initial( lo_cut->get_condition( 'SWDSHEADER' ) ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_field_rules DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    TYPES ty_data TYPE x LENGTH 20.
    TYPES: BEGIN OF ty_container,
             objid  TYPE c LENGTH 8,
             tabix  TYPE n LENGTH 6,
             length TYPE i,
             data   TYPE ty_data,
           END OF ty_container.
    TYPES ty_containers TYPE STANDARD TABLE OF ty_container WITH DEFAULT KEY.

    METHODS split
      IMPORTING
        iv_xml         TYPE string
      RETURNING
        VALUE(rt_rows) TYPE ty_containers
      RAISING
        zcx_abapgit_exception.

    METHODS clear
      CHANGING
        ct_rows TYPE ty_containers.

    METHODS container_change_data FOR TESTING RAISING cx_static_check.
    METHODS container_change_attribute FOR TESTING RAISING cx_static_check.
    METHODS several_containers FOR TESTING RAISING cx_static_check.
    METHODS container_unchanged FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_field_rules IMPLEMENTATION.

  METHOD split.

    DATA: lv_xdata  TYPE xstring,
          lv_offset TYPE i,
          ls_row    TYPE ty_container.

    lv_xdata = zcl_abapgit_convert=>string_to_xstring_utf8( iv_xml ).
    ls_row-objid = '99999999'.

    WHILE lv_offset < xstrlen( lv_xdata ).
      ls_row-tabix  = ls_row-tabix + 1.
      ls_row-length = xstrlen( lv_xdata ) - lv_offset.
      IF ls_row-length > 20.
        ls_row-length = 20.
      ENDIF.
      ls_row-data = lv_xdata+lv_offset(ls_row-length).
      APPEND ls_row TO rt_rows.
      lv_offset = lv_offset + ls_row-length.
    ENDWHILE.

  ENDMETHOD.

  METHOD clear.

    DATA: lo_scope TYPE REF TO lcl_language_scope,
          li_cut   TYPE REF TO zif_abapgit_field_rules.

    CREATE OBJECT lo_scope
      EXPORTING
        iv_main_language = 'E'
        io_i18n_params   = zcl_abapgit_i18n_params=>new( iv_main_language_only = abap_true ).

    CREATE OBJECT li_cut TYPE lcl_field_rules
      EXPORTING
        ii_rules = zcl_abapgit_field_rules=>create( )
        io_scope = lo_scope.

    li_cut->apply_clear_logic(
      EXPORTING
        iv_table = 'HRSCONT'
      CHANGING
        ct_data  = ct_rows ).

  ENDMETHOD.

  METHOD container_change_data.

    DATA: lt_act TYPE ty_containers,
          lt_exp TYPE ty_containers.

    lt_act = split( `<A><CHGDTA>758:20261222124355:DEVELOPER</CHGDTA><B>x y</B><CHGDTA>7</CHGDTA></A>     ` ).
    lt_exp = split( `<A><CHGDTA/><B>x y</B><CHGDTA/></A>` ).

    clear( CHANGING ct_rows = lt_act ).

    cl_abap_unit_assert=>assert_equals(
      act = lt_act
      exp = lt_exp ).

  ENDMETHOD.

  METHOD container_change_attribute.

    DATA: lt_act TYPE ty_containers,
          lt_exp TYPE ty_containers.

    lt_act = split( `<A><B NAME="X" CHGDTA="630:20020612114612:DEVELOPER::00000000000000:"/></A>` ).
    lt_exp = split( `<A><B NAME="X"/></A>` ).

    clear( CHANGING ct_rows = lt_act ).

    cl_abap_unit_assert=>assert_equals(
      act = lt_act
      exp = lt_exp ).

  ENDMETHOD.

  METHOD several_containers.

    DATA: lt_act  TYPE ty_containers,
          lt_exp  TYPE ty_containers,
          lt_rows TYPE ty_containers.

    lt_act = split( `<A><CHGDTA>758:20261222124355:DEVELOPER</CHGDTA></A>` ).
    lt_rows = split( `<B>second container, unchanged</B>` ).
    APPEND LINES OF lt_rows TO lt_act.
    lt_rows = split( `<C CHGDTA="630:20020612114612:DEVELOPER"/>` ).
    APPEND LINES OF lt_rows TO lt_act.

    lt_exp = split( `<A><CHGDTA/></A>` ).
    lt_rows = split( `<B>second container, unchanged</B>` ).
    APPEND LINES OF lt_rows TO lt_exp.
    lt_rows = split( `<C/>` ).
    APPEND LINES OF lt_rows TO lt_exp.

    clear( CHANGING ct_rows = lt_act ).

    cl_abap_unit_assert=>assert_equals(
      act = lt_act
      exp = lt_exp ).

  ENDMETHOD.

  METHOD container_unchanged.

    DATA: lt_act TYPE ty_containers,
          lt_exp TYPE ty_containers.

    lt_act = split( `<A><B>no change data in here</B></A>     ` ).
    lt_exp = lt_act.

    clear( CHANGING ct_rows = lt_act ).

    cl_abap_unit_assert=>assert_equals(
      act = lt_act
      exp = lt_exp ).

  ENDMETHOD.

ENDCLASS.
