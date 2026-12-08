CLASS ltcl_test DEFINITION DEFERRED.
CLASS zcl_abapgit_objects_generic DEFINITION LOCAL FRIENDS ltcl_test.
CLASS ltcl_test DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      serialize FOR TESTING RAISING zcx_abapgit_exception,
      get_primary_table FOR TESTING RAISING zcx_abapgit_exception,
      get_key_fields FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_composite FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_multi_comp FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_suffix FOR TESTING RAISING zcx_abapgit_exception,
      get_where_clause_like_escape FOR TESTING RAISING zcx_abapgit_exception,
      skip_tables FOR TESTING RAISING zcx_abapgit_exception.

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

  METHOD skip_tables.

    DATA: lo_cut         TYPE REF TO zcl_abapgit_objects_generic,
          ls_item        TYPE zif_abapgit_definitions=>ty_item,
          lt_skip_tables TYPE string_table.

    ls_item-obj_type = 'AQQU'.
    ls_item-obj_name = 'MIRO        MIRO_PO'.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item     = ls_item
        iv_language = zif_abapgit_definitions=>c_english.

    READ TABLE lo_cut->mt_object_table TRANSPORTING NO FIELDS WITH KEY tobj_name = 'AQGDB'.
    cl_abap_unit_assert=>assert_subrc(
      exp = 0
      act = sy-subrc ).

    APPEND 'AQGDB' TO lt_skip_tables.

    CREATE OBJECT lo_cut
      EXPORTING
        is_item        = ls_item
        iv_language    = zif_abapgit_definitions=>c_english
        it_skip_tables = lt_skip_tables.

    READ TABLE lo_cut->mt_object_table TRANSPORTING NO FIELDS WITH KEY tobj_name = 'AQGDB'.
    cl_abap_unit_assert=>assert_subrc(
      exp = 4
      act = sy-subrc ).

    READ TABLE lo_cut->mt_object_table TRANSPORTING NO FIELDS WITH KEY tobj_name = 'AQGQCAT'.
    cl_abap_unit_assert=>assert_subrc(
      exp = 0
      act = sy-subrc ).

  ENDMETHOD.

ENDCLASS.
