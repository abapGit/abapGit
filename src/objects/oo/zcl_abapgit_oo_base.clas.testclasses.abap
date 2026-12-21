CLASS ltcl_cs DEFINITION DEFERRED.
CLASS zcl_abapgit_oo_base DEFINITION LOCAL FRIENDS ltcl_cs.

CLASS ltcl_cs DEFINITION FINAL FOR TESTING DURATION SHORT RISK LEVEL HARMLESS.
  PRIVATE SECTION.
    CONSTANTS c_cs TYPE progname VALUE 'ZCL_TEST======================CS'.
    DATA mt_includes TYPE zcl_abapgit_oo_base=>ty_includes.
    METHODS setup.
    METHODS add_include IMPORTING iv_suffix TYPE string
                                  iv_date   TYPE d DEFAULT '20260101'
                                  iv_time   TYPE t DEFAULT '120000'.
    METHODS is_current IMPORTING iv_methods      TYPE i DEFAULT 1
                       RETURNING VALUE(rv_valid) TYPE abap_bool.
    METHODS equal_timestamps FOR TESTING.
    METHODS no_methods FOR TESTING.
    METHODS newer_method FOR TESTING.
    METHODS newer_section FOR TESTING.
    METHODS extra_method FOR TESTING.
    METHODS missing_method FOR TESTING.
    METHODS missing_section FOR TESTING.
    METHODS missing_cs FOR TESTING.
    METHODS unknown_date FOR TESTING.
    METHODS clear_preload FOR TESTING.
ENDCLASS.

CLASS ltcl_cs IMPLEMENTATION.
  METHOD setup.
    add_include( 'CS' ).
    add_include( 'CU' ).
    add_include( 'CI' ).
    add_include( 'CO' ).
  ENDMETHOD.

  METHOD add_include.
    DATA ls_include LIKE LINE OF mt_includes.
    CONCATENATE c_cs(30) iv_suffix INTO ls_include-progname.
    ls_include-udat = iv_date.
    ls_include-utime = iv_time.
    INSERT ls_include INTO TABLE mt_includes.
  ENDMETHOD.

  METHOD is_current.
    rv_valid = zcl_abapgit_oo_base=>is_cs_current(
      iv_cs_name      = c_cs
      iv_method_count = iv_methods
      it_includes     = mt_includes ).
  ENDMETHOD.

  METHOD equal_timestamps.
    add_include( 'CM00A' ).
    add_include( iv_suffix = 'CCAU'
                 iv_date   = '20260102' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_true ).
  ENDMETHOD.

  METHOD no_methods.
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_true ).
  ENDMETHOD.

  METHOD newer_method.
    add_include( iv_suffix = 'CM001'
                 iv_time   = '120001' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD newer_section.
    DELETE mt_includes WHERE progname+30 = 'CU'.
    add_include( iv_suffix = 'CU'
                 iv_date   = '20260102' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD extra_method.
    add_include( 'CM001' ).
    add_include( 'CM002' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD missing_method.
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD missing_section.
    DELETE mt_includes WHERE progname+30 = 'CI'.
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD missing_cs.
    DELETE mt_includes WHERE progname = c_cs.
    cl_abap_unit_assert=>assert_equals( act = is_current( 0 )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD unknown_date.
    add_include( iv_suffix = 'CM001'
                 iv_date   = '00000000' ).
    cl_abap_unit_assert=>assert_equals( act = is_current( )
                                       exp = abap_false ).
  ENDMETHOD.

  METHOD clear_preload.
    DATA lv_clsname TYPE seoclsname VALUE 'ZCL_TEST'.
    zcl_abapgit_oo_base=>gv_preloaded = abap_true.
    INSERT lv_clsname INTO TABLE zcl_abapgit_oo_base=>gt_preloaded_cs_valid.
    zcl_abapgit_oo_base=>clear_preload( ).
    cl_abap_unit_assert=>assert_initial( zcl_abapgit_oo_base=>gt_preloaded_cs_valid ).
  ENDMETHOD.
ENDCLASS.
