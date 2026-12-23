CLASS lth_object_pdxx DEFINITION INHERITING FROM zcl_abapgit_object_pdxx_super
  FINAL
  FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PUBLIC SECTION.
    METHODS get_objkey RETURNING VALUE(rv_result) TYPE hrsobject.
ENDCLASS.

CLASS lth_object_pdxx IMPLEMENTATION.

  METHOD get_objkey.
    rv_result = ms_objkey.
  ENDMETHOD.

ENDCLASS.

CLASS ltc_lock DEFINITION
  FINAL
  FOR TESTING
  DURATION MEDIUM
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.

    CONSTANTS c_dummy_otype TYPE hr_sotype VALUE 'XX'.

    METHODS enqueue_is_detected FOR TESTING RAISING cx_static_check.
    METHODS lock_object IMPORTING iv_taskid TYPE hrobjid.

ENDCLASS.


CLASS ltc_lock IMPLEMENTATION.

  METHOD enqueue_is_detected.

    CONSTANTS lc_dummy TYPE hrobjid VALUE '99999999'.

    DATA: lo_cut  TYPE REF TO zif_abapgit_object,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

    lock_object( lc_dummy ).

    ls_item-obj_type = 'PDXX'.
    ls_item-obj_name = 'XX' && lc_dummy.

    CREATE OBJECT lo_cut TYPE lth_object_pdxx
      EXPORTING
        is_item     = ls_item
        iv_language = sy-langu.

    cl_abap_unit_assert=>assert_equals( act = lo_cut->is_locked( )
                                        exp = abap_true ).

    CALL FUNCTION 'DEQUEUE_HRSOBJECT'
      EXPORTING
        objid   = lc_dummy
        otype   = c_dummy_otype
        x_objid = ' '
        x_otype = ' '
        _scope  = '2'.

  ENDMETHOD.


  METHOD lock_object.

    CALL FUNCTION 'ENQUEUE_HRSOBJECT'
      EXPORTING
        objid          = iv_taskid
        otype          = c_dummy_otype
        x_objid        = ' '
        x_otype        = ' '
        _scope         = '2'
        _wait          = ' '
      EXCEPTIONS
        foreign_lock   = 1
        system_failure = 2
        OTHERS         = 3.

    cl_abap_unit_assert=>assert_subrc( exp = 0
                                       act = sy-subrc ).

  ENDMETHOD.

ENDCLASS.

CLASS ltc_general_tests DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      hrobj_derived_from_otype FOR TESTING RAISING cx_static_check.
ENDCLASS.


CLASS ltc_general_tests IMPLEMENTATION.

  METHOD hrobj_derived_from_otype.
    DATA: lo_cut  TYPE REF TO lth_object_pdxx,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = 'PDZZ'.
    ls_item-obj_name = 'ZZ99999999'.

    CREATE OBJECT lo_cut TYPE lth_object_pdxx
      EXPORTING
        is_item     = ls_item
        iv_language = sy-langu.

    cl_abap_unit_assert=>assert_equals( act = lo_cut->get_objkey( )-otype
                                        exp = 'ZZ' ).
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


CLASS ltcl_container DEFINITION FINAL FOR TESTING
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


CLASS ltcl_container IMPLEMENTATION.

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

    lcl_container=>clear_change_data( CHANGING ct_data = ct_rows ).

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


CLASS lth_generic DEFINITION INHERITING FROM lcl_generic
  FINAL
  FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PUBLIC SECTION.
    METHODS get_where
      IMPORTING
        iv_table        TYPE objsl-tobj_name
      RETURNING
        VALUE(rv_where) TYPE string
      RAISING
        zcx_abapgit_exception.
ENDCLASS.


CLASS lth_generic IMPLEMENTATION.

  METHOD get_where.
    rv_where = get_where_clause( iv_table ).
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_generic DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS create_cut
      IMPORTING
        iv_obj_type   TYPE zif_abapgit_definitions=>ty_item-obj_type
      RETURNING
        VALUE(ro_cut) TYPE REF TO lth_generic
      RAISING
        zcx_abapgit_exception.

    METHODS where_clause_language FOR TESTING RAISING cx_static_check.
    METHODS where_clause_versions FOR TESTING RAISING cx_static_check.
    METHODS where_clause_rule FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltcl_generic IMPLEMENTATION.

  METHOD create_cut.

    DATA ls_item TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = iv_obj_type.
    ls_item-obj_name = '90000001'.

    CREATE OBJECT ro_cut
      EXPORTING
        is_item        = ls_item
        iv_language    = 'E'
        io_field_rules = zcl_abapgit_field_rules=>create( )
        io_i18n_params = zcl_abapgit_i18n_params=>new(
                           iv_main_language      = 'E'
                           iv_main_language_only = abap_true ).

  ENDMETHOD.

  METHOD where_clause_language.

    DATA lo_cut TYPE REF TO lth_generic.

    lo_cut = create_cut( 'PDWS' ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_cut->get_where( 'HRS1000' )
      exp = `OTYPE = 'WS' AND OBJID = '90000001' AND ( LANGU = ' ' OR LANGU = 'E' )` ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_cut->get_where( 'HRSOBJECT' )
      exp = `OTYPE = 'WS' AND OBJID = '90000001'` ).

  ENDMETHOD.

  METHOD where_clause_versions.

*   Versions other than '' and '9999' are local runtime versions

    cl_abap_unit_assert=>assert_char_cp(
      act = create_cut( 'PDWS' )->get_where( 'SWDSCNTIDX' )
      exp = `* AND ( VERSION = '' OR VERSION = '9999' )` ).

  ENDMETHOD.

  METHOD where_clause_rule.

    cl_abap_unit_assert=>assert_equals(
      act = create_cut( 'PDAC' )->get_where( 'HRS1000' )
      exp = `OTYPE = 'AC' AND OBJID = '90000001' AND ( LANGU = ' ' OR LANGU = 'E' )` ).

  ENDMETHOD.

ENDCLASS.
