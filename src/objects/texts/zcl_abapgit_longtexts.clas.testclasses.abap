CLASS ltcl_longtexts DEFINITION FOR TESTING RISK LEVEL HARMLESS
  DURATION SHORT FINAL.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zcl_abapgit_longtexts.

    METHODS:
      setup,
      escape_name FOR TESTING,
      serialize_multiple_empty FOR TESTING RAISING zcx_abapgit_exception,
      serialize_multiple_invalid FOR TESTING,
      serialize_multiple_empty_id FOR TESTING,
      split_by_id FOR TESTING,
      split_by_id_default_name FOR TESTING.

ENDCLASS.

CLASS zcl_abapgit_longtexts DEFINITION LOCAL FRIENDS ltcl_longtexts.

CLASS ltcl_longtexts IMPLEMENTATION.

  METHOD setup.
    CREATE OBJECT mo_cut.
  ENDMETHOD.

  METHOD escape_name.

    DATA lv_act TYPE dokil-object.

    " no sub-objects
    lv_act = mo_cut->escape_name(
      iv_longtext_id = 'CL'
      iv_object_name = 'ZTEST' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_act
      exp = 'ZTEST' ).

    lv_act = mo_cut->escape_name(
      iv_longtext_id = 'CL'
      iv_object_name = 'ZCL_TEST_TEXT' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_act
      exp = 'ZCL#_TEST#_TEXT' ).

    " with sub-objects
    lv_act = mo_cut->escape_name(
      iv_longtext_id = 'CA'
      iv_object_name = 'ZTEST' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_act
      exp = 'ZTEST                         %' ).

    lv_act = mo_cut->escape_name(
      iv_longtext_id = 'CA'
      iv_object_name = 'ZCL_TEST_TEXT' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_act
      exp = 'ZCL#_TEST#_TEXT                 %' ).

  ENDMETHOD.

  METHOD serialize_multiple_empty.

    DATA li_xml          TYPE REF TO zif_abapgit_xml_output.
    DATA li_xml_empty    TYPE REF TO zif_abapgit_xml_output.
    DATA lo_i18n_params  TYPE REF TO zcl_abapgit_i18n_params.
    DATA lt_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids.

    CREATE OBJECT li_xml TYPE zcl_abapgit_xml_output.
    CREATE OBJECT li_xml_empty TYPE zcl_abapgit_xml_output.
    lo_i18n_params = zcl_abapgit_i18n_params=>new( ).

    mo_cut->zif_abapgit_longtexts~serialize_multiple(
      iv_object_name  = 'ZCL_TEST'
      it_longtext_ids = lt_longtext_ids
      ii_xml          = li_xml
      io_i18n_params  = lo_i18n_params ).

    cl_abap_unit_assert=>assert_equals(
      act = li_xml->render( )
      exp = li_xml_empty->render( ) ).

  ENDMETHOD.

  METHOD serialize_multiple_invalid.

    DATA li_xml          TYPE REF TO zif_abapgit_xml_output.
    DATA lo_i18n_params  TYPE REF TO zcl_abapgit_i18n_params.
    DATA lt_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids.
    DATA ls_longtext_id  LIKE LINE OF lt_longtext_ids.
    DATA lx_error        TYPE REF TO zcx_abapgit_exception.

    CREATE OBJECT li_xml TYPE zcl_abapgit_xml_output.
    lo_i18n_params = zcl_abapgit_i18n_params=>new( ).

    ls_longtext_id-id   = 'CA'.
    ls_longtext_id-name = 'LONGTEXTS_CA'.
    APPEND ls_longtext_id TO lt_longtext_ids.

    TRY.
        mo_cut->zif_abapgit_longtexts~serialize_multiple(
          iv_object_name  = 'ZCL#TEST'
          it_longtext_ids = lt_longtext_ids
          ii_xml          = li_xml
          io_i18n_params  = lo_i18n_params ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Invalid name for longtext: CA ZCL#TEST' ).
    ENDTRY.

  ENDMETHOD.

  METHOD serialize_multiple_empty_id.

    DATA li_xml          TYPE REF TO zif_abapgit_xml_output.
    DATA lo_i18n_params  TYPE REF TO zcl_abapgit_i18n_params.
    DATA lt_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids.
    DATA ls_longtext_id  LIKE LINE OF lt_longtext_ids.
    DATA lx_error        TYPE REF TO zcx_abapgit_exception.

    CREATE OBJECT li_xml TYPE zcl_abapgit_xml_output.
    lo_i18n_params = zcl_abapgit_i18n_params=>new( ).

    ls_longtext_id-name = 'LONGTEXTS_CA'.
    APPEND ls_longtext_id TO lt_longtext_ids.

    TRY.
        mo_cut->zif_abapgit_longtexts~serialize_multiple(
          iv_object_name  = 'ZCL_TEST'
          it_longtext_ids = lt_longtext_ids
          ii_xml          = li_xml
          io_i18n_params  = lo_i18n_params ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'serialize_longtexts parameter error' ).
    ENDTRY.

  ENDMETHOD.

  METHOD split_by_id.

    DATA lt_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids.
    DATA ls_longtext_id  LIKE LINE OF lt_longtext_ids.
    DATA lt_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA ls_dokil        LIKE LINE OF lt_dokil.
    DATA lt_split        TYPE zcl_abapgit_longtexts=>ty_dokil_by_id_tt.
    DATA ls_split        LIKE LINE OF lt_split.
    DATA ls_dokil_act    LIKE LINE OF lt_dokil.

    ls_longtext_id-id   = 'CA'.
    ls_longtext_id-name = 'LONGTEXTS_CA'.
    APPEND ls_longtext_id TO lt_longtext_ids.
    ls_longtext_id-id   = 'CO'.
    ls_longtext_id-name = 'LONGTEXTS_CO'.
    APPEND ls_longtext_id TO lt_longtext_ids.
    ls_longtext_id-id   = 'CE'.
    ls_longtext_id-name = 'LONGTEXTS_CE'.
    APPEND ls_longtext_id TO lt_longtext_ids.

    " rows as one SELECT returns them: sorted by ID, no CE rows
    ls_dokil-id     = 'CA'.
    ls_dokil-object = 'ZCL_TEST                      ATTR1'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-id     = 'CA'.
    ls_dokil-object = 'ZCL_TEST                      ATTR2'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-id     = 'CO'.
    ls_dokil-object = 'ZCL_TEST                      METH1'.
    APPEND ls_dokil TO lt_dokil.

    lt_split = mo_cut->split_by_id(
      it_longtext_ids = lt_longtext_ids
      it_dokil        = lt_dokil ).

    " CE has no rows and is left out
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_split )
      exp = 2 ).

    READ TABLE lt_split INTO ls_split INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_split-id
      exp = 'CA' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_split-name
      exp = 'LONGTEXTS_CA' ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( ls_split-dokil )
      exp = 2 ).
    READ TABLE ls_split-dokil INTO ls_dokil_act INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil_act-object
      exp = 'ZCL_TEST                      ATTR2' ).

    READ TABLE lt_split INTO ls_split INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = ls_split-id
      exp = 'CO' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_split-name
      exp = 'LONGTEXTS_CO' ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( ls_split-dokil )
      exp = 1 ).
    READ TABLE ls_split-dokil INTO ls_dokil_act INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil_act-id
      exp = 'CO' ).

  ENDMETHOD.

  METHOD split_by_id_default_name.

    DATA lt_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids.
    DATA ls_longtext_id  LIKE LINE OF lt_longtext_ids.
    DATA lt_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA ls_dokil        LIKE LINE OF lt_dokil.
    DATA lt_split        TYPE zcl_abapgit_longtexts=>ty_dokil_by_id_tt.
    DATA ls_split        LIKE LINE OF lt_split.

    ls_longtext_id-id = 'CL'.
    APPEND ls_longtext_id TO lt_longtext_ids.

    ls_dokil-id     = 'CL'.
    ls_dokil-object = 'ZCL_TEST'.
    APPEND ls_dokil TO lt_dokil.

    lt_split = mo_cut->split_by_id(
      it_longtext_ids = lt_longtext_ids
      it_dokil        = lt_dokil ).

    READ TABLE lt_split INTO ls_split INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_split-name
      exp = 'LONGTEXTS' ).

  ENDMETHOD.

ENDCLASS.
