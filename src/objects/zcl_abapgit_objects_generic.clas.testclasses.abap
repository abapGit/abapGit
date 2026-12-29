CLASS ltd_corr_insert_fails DEFINITION
  INHERITING FROM zcl_abapgit_objects_generic
  FOR TESTING FINAL.

* Recording in the transport fails. The WHERE clause is needed for every deletion, it fails too:
* the test never deletes anything, even if the order is wrong

  PUBLIC SECTION.
    DATA mv_delete_started TYPE abap_bool READ-ONLY.

  PROTECTED SECTION.
    METHODS corr_insert REDEFINITION.
    METHODS get_where_clause REDEFINITION.

ENDCLASS.


CLASS ltd_corr_insert_fails IMPLEMENTATION.

  METHOD corr_insert.
    zcx_abapgit_exception=>raise( 'Locked in another request' ).
  ENDMETHOD.

  METHOD get_where_clause.
    mv_delete_started = abap_true.
    zcx_abapgit_exception=>raise( 'Deletion started' ).
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_test DEFINITION DEFERRED.
CLASS zcl_abapgit_objects_generic DEFINITION LOCAL FRIENDS ltcl_test.
CLASS ltcl_test DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      serialize FOR TESTING RAISING zcx_abapgit_exception,
      delete_records_first FOR TESTING RAISING zcx_abapgit_exception,
      get_primary_table FOR TESTING RAISING zcx_abapgit_exception,
      get_key_fields FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_composite FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_multi_comp FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_suffix FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_like_escape FOR TESTING RAISING zcx_abapgit_exception,
      objnamelen_pad_within_field FOR TESTING RAISING zcx_abapgit_exception,
      objnamelen_pad_keeps_literal FOR TESTING RAISING zcx_abapgit_exception,
      objnamelen_spill_next_field FOR TESTING RAISING zcx_abapgit_exception,
      objnamelen_spill_wildcard FOR TESTING RAISING zcx_abapgit_exception,
      objnamelen_initial FOR TESTING RAISING zcx_abapgit_exception,
      objnamelen_name_longer FOR TESTING RAISING zcx_abapgit_exception.

    METHODS create_cut_tadir
      IMPORTING
        iv_obj_name   TYPE csequence
        iv_objnamelen TYPE objh-objnamelen
        iv_tobjkey    TYPE objsl-tobjkey
      RETURNING
        VALUE(ro_cut) TYPE REF TO zcl_abapgit_objects_generic
      RAISING
        zcx_abapgit_exception.

ENDCLASS.


CLASS ltcl_test IMPLEMENTATION.

  METHOD serialize.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          li_xml  TYPE REF TO zif_abapgit_xml_output,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

* assumption: this object exists in all SAP systems
    ls_item-obj_type = 'ASFC'.
    ls_item-obj_name = 'SAP_AS_TEST_001'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item = ls_item.

    CREATE OBJECT li_xml TYPE zcl_abapgit_xml_output.

    lo_cut->serialize( li_xml ).
* checks that it does not dump

  ENDMETHOD.

  METHOD delete_records_first.

    DATA: lo_cut   TYPE REF TO ltd_corr_insert_fails,
          lx_error TYPE REF TO zcx_abapgit_exception,
          ls_item  TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = 'NSPC'.
    ls_item-obj_name = '/BIC/'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    TRY.
        lo_cut->delete( iv_package   = 'ZTEST'
                        iv_transport = '' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          exp = 'Locked in another request'
          act = lx_error->get_text( ) ).
    ENDTRY.

    cl_abap_unit_assert=>assert_equals(
      exp = abap_false
      act = lo_cut->mv_delete_started ).

  ENDMETHOD.

  METHOD get_primary_table.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

* assumption: this object exists in all SAP systems
    ls_item-obj_type = 'ACGR'.
    ls_item-obj_name = 'SAP_BC_BASIS_ADMIN'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = 'AGR_DEFINE'
      act = lo_cut->get_primary_table( ) ).

  ENDMETHOD.

  METHOD get_key_fields.

    DATA: lo_cut        TYPE REF TO zcl_abapgit_objects_generic,
          ls_item       TYPE zif_abapgit_definitions=>ty_item,
          ls_keys       TYPE dfies,
          lt_key_fields TYPE ddfields.

* assumption: this object exists in all SAP systems
    ls_item-obj_type = 'ACGR'.
    ls_item-obj_name = 'SAP_BC_BASIS_ADMIN'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    lt_key_fields = lo_cut->get_key_fields( 'AGR_HIER' ).

    cl_abap_unit_assert=>assert_equals(
      exp = 3
      act = lines( lt_key_fields ) ).

    READ TABLE lt_key_fields INTO ls_keys INDEX 3.

    cl_abap_unit_assert=>assert_equals(
      exp = 'OBJECT_ID'
      act = ls_keys-fieldname ).

  ENDMETHOD.

  METHOD get_where_clause.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

* assumption: this object exists in all SAP systems
    ls_item-obj_type = 'NSPC'.
    ls_item-obj_name = '/BIC/'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = `NAMESPACE = '/BIC/'`
      act = lo_cut->get_where_clause( 'TRNSPACET' ) ).

    cl_abap_unit_assert=>assert_equals(
      exp = `NAMESPACE = '/BIC/' AND SPRAS = 'E'`
      act = lo_cut->get_where_clause( 'TRNSPACETT' ) ).

  ENDMETHOD.

  METHOD get_where_clause_composite.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

*   PDWS uses composite key masks like 'WS/&' and 'WS/&9999/*' where 'WS' + '/&'
*   fill a single 10-char WFD_ID field in SWDS* tables and two fields (OTYPE+OBJID) in HRS* tables
    ls_item-obj_type = 'PDWS'.
    ls_item-obj_name = '90000001'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = `OTYPE = 'WS' AND OBJID = '90000001'`
      act = lo_cut->get_where_clause( 'HRSOBJECT' ) ).

    cl_abap_unit_assert=>assert_equals(
      exp = `OTYPE = 'WS' AND OBJID = '90000001'`
      act = lo_cut->get_where_clause( 'HRS1000' ) ).

    cl_abap_unit_assert=>assert_equals(
      exp = `WFD_ID = 'WS90000001' AND VERSION = '9999'`
      act = lo_cut->get_where_clause( 'SWDSHEADER' ) ).

    cl_abap_unit_assert=>assert_equals(
      exp = `WFD_ID = 'WS90000001'`
      act = lo_cut->get_where_clause( 'SWDSGLOBAL' ) ).

  ENDMETHOD.

  METHOD get_where_clause_multi_comp.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

*   WDCC packs CONFIG_ID (32) + CONFIG_TYPE (2) + CONFIG_VAR (6) into a 40-char object name
    ls_item-obj_type = 'WDCC'.
    ls_item-obj_name = 'WDR_CHIP_TEST'.
    ls_item-obj_name+32 = '09'.
    ls_item-obj_name+34 = 'TEST'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = `CONFIG_ID = 'WDR_CHIP_TEST' AND CONFIG_TYPE = '09' AND CONFIG_VAR = 'TEST'`
      act = lo_cut->get_where_clause( 'WDY_CONFIG_DATA' ) ).

*   Empty CONFIG_VAR must not shift /L into CONFIG_VAR on WDY_CONFIG_DATT ('/&/L')
    CLEAR ls_item-obj_name+34(6).

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = `CONFIG_ID = 'WDR_CHIP_TEST' AND CONFIG_TYPE = '09' AND CONFIG_VAR = ''`
      act = lo_cut->get_where_clause( 'WDY_CONFIG_DATT' ) ).

  ENDMETHOD.

  METHOD get_where_clause_suffix.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

*   ASFC uses '/&S' and '/&S/*' where literal 'S' fills ITYPE after 15-char ARCHINDEX
    ls_item-obj_type = 'ASFC'.
    ls_item-obj_name = 'SAP_AS_TEST_002'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = `ARCHINDEX = 'SAP_AS_TEST_002' AND ITYPE = 'S'`
      act = lo_cut->get_where_clause( 'AIND_STR1' ) ).

    cl_abap_unit_assert=>assert_equals(
      exp = `ARCHINDEX = 'SAP_AS_TEST_002' AND ITYPE = 'S'`
      act = lo_cut->get_where_clause( 'AIND_STR4' ) ).

  ENDMETHOD.

  METHOD get_where_clause_like_escape.

    DATA: lo_cut  TYPE REF TO zcl_abapgit_objects_generic,
          ls_item TYPE zif_abapgit_definitions=>ty_item.

*   AQQU ('AQQU/&/*', OBJNAMELEN = 26) fills RELID='AQ' and partial SRTFD (CHAR 60) with wildcard:
*   internal spaces, trailing OBJNAMELEN padding, and '_' wildcards must be preserved/escaped
    ls_item-obj_type = 'AQQU'.
    ls_item-obj_name = 'MIRO        MIRO_PO'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    cl_abap_unit_assert=>assert_equals(
      exp = `RELID = 'AQ' AND SRTFD LIKE 'QUMIRO        MIRO#_PO       %' ESCAPE '#'`
      act = lo_cut->get_where_clause( 'AQGDB' ) ).

  ENDMETHOD.

  METHOD create_cut_tadir.

    DATA: ls_item         TYPE zif_abapgit_definitions=>ty_item,
          ls_object_table TYPE objsl.

*   Any logical transport object works for construction, OBJNAMELEN and the key mask
*   are replaced below. TADIR has the stable key PGMID (C4), OBJECT (C4), OBJ_NAME (C40).
    ls_item-obj_type = 'NSPC'.
    ls_item-obj_name = iv_obj_name.

    CREATE OBJECT ro_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    ro_cut->ms_object_header-objnamelen = iv_objnamelen.

    ls_object_table-tobj_name = 'TADIR'.
    ls_object_table-tobjkey   = iv_tobjkey.
    CLEAR ro_cut->mt_object_table.
    APPEND ls_object_table TO ro_cut->mt_object_table.

  ENDMETHOD.

  METHOD objnamelen_pad_within_field.

*   Name shorter than OBJNAMELEN, padding stays inside OBJ_NAME: no extra condition
    cl_abap_unit_assert=>assert_equals(
      exp = `PGMID = 'R3TR' AND OBJECT = 'PROG' AND OBJ_NAME = 'ZTEST'`
      act = create_cut_tadir(
        iv_obj_name   = 'ZTEST'
        iv_objnamelen = 40
        iv_tobjkey    = 'R3TRPROG/&' )->get_where_clause( 'TADIR' ) ).

  ENDMETHOD.

  METHOD objnamelen_pad_keeps_literal.

*   Padding to OBJNAMELEN keeps a literal after /& aligned to its own field.
*   Without padding, 'ZTEST' would shift into OBJECT.
    cl_abap_unit_assert=>assert_equals(
      exp = `PGMID = 'R3TR' AND OBJECT = 'PRO' AND OBJ_NAME = 'ZTEST'`
      act = create_cut_tadir(
        iv_obj_name   = 'PRO'
        iv_objnamelen = 4
        iv_tobjkey    = 'R3TR/&ZTEST' )->get_where_clause( 'TADIR' ) ).

  ENDMETHOD.

  METHOD objnamelen_spill_next_field.

*   OBJNAMELEN longer than the name field: the padding lands in the next key field,
*   which is then restricted to initial. Pins the current behavior when OBJNAMELEN exceeds the key field length.
    cl_abap_unit_assert=>assert_equals(
      exp = `PGMID = 'R3TR' AND OBJECT = ''`
      act = create_cut_tadir(
        iv_obj_name   = 'R3TR'
        iv_objnamelen = 8
        iv_tobjkey    = '/&' )->get_where_clause( 'TADIR' ) ).

  ENDMETHOD.

  METHOD objnamelen_spill_wildcard.

*   Same as above with /*, padding ends inside OBJECT: blanks kept in the LIKE prefix
    cl_abap_unit_assert=>assert_equals(
      exp = `PGMID = 'R3TR' AND OBJECT LIKE '  %' ESCAPE '#'`
      act = create_cut_tadir(
        iv_obj_name   = 'R3TR'
        iv_objnamelen = 6
        iv_tobjkey    = '/&/*' )->get_where_clause( 'TADIR' ) ).

  ENDMETHOD.

  METHOD objnamelen_initial.

*   No OBJNAMELEN maintained: the name is used with its actual length, no padding
    cl_abap_unit_assert=>assert_equals(
      exp = `PGMID = 'ABZZ'`
      act = create_cut_tadir(
        iv_obj_name   = 'AB'
        iv_objnamelen = 0
        iv_tobjkey    = '/&ZZ' )->get_where_clause( 'TADIR' ) ).

  ENDMETHOD.

  METHOD objnamelen_name_longer.

*   Name longer than OBJNAMELEN: the full name is used, nothing is truncated
    cl_abap_unit_assert=>assert_equals(
      exp = `PGMID = 'R3TR' AND OBJECT = 'PROG'`
      act = create_cut_tadir(
        iv_obj_name   = 'R3TR'
        iv_objnamelen = 2
        iv_tobjkey    = '/&PROG' )->get_where_clause( 'TADIR' ) ).

  ENDMETHOD.

ENDCLASS.
