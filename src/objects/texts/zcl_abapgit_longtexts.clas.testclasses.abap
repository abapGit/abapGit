CLASS ltd_environment DEFINITION FOR TESTING.

  PUBLIC SECTION.
    INTERFACES zif_abapgit_environment.

    METHODS set_system_language_filter
      IMPORTING
        it_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

  PRIVATE SECTION.
    DATA mt_system_language_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

ENDCLASS.

CLASS ltd_environment IMPLEMENTATION.

  METHOD set_system_language_filter.
    mt_system_language_filter = it_filter.
  ENDMETHOD.

  METHOD zif_abapgit_environment~check_parallel_processing.
  ENDMETHOD.

  METHOD zif_abapgit_environment~compare_with_inactive.
  ENDMETHOD.

  METHOD zif_abapgit_environment~get_available_user_sessions.
  ENDMETHOD.

  METHOD zif_abapgit_environment~get_basis_release.
  ENDMETHOD.

  METHOD zif_abapgit_environment~get_system_language_filter.
    rt_system_language_filter = mt_system_language_filter.
  ENDMETHOD.

  METHOD zif_abapgit_environment~init_parallel_processing.
  ENDMETHOD.

  METHOD zif_abapgit_environment~is_merged.
  ENDMETHOD.

  METHOD zif_abapgit_environment~is_repo_object_changes_allowed.
  ENDMETHOD.

  METHOD zif_abapgit_environment~is_restart_required.
  ENDMETHOD.

  METHOD zif_abapgit_environment~is_sap_cloud_platform.
  ENDMETHOD.

  METHOD zif_abapgit_environment~is_sap_object_allowed.
  ENDMETHOD.

  METHOD zif_abapgit_environment~is_variant_maintenance.
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_longtexts DEFINITION FOR TESTING RISK LEVEL HARMLESS
  DURATION SHORT FINAL.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zcl_abapgit_longtexts.

    METHODS:
      setup,
      teardown,
      escape_name FOR TESTING,
      filter_dokil_main_lang_only FOR TESTING,
      filter_dokil_exclude_tech_lang FOR TESTING,
      filter_dokil_translation_langs FOR TESTING,
      filter_dokil_aff_fallback FOR TESTING,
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

  METHOD teardown.
    DATA li_environment TYPE REF TO zif_abapgit_environment.
    zcl_abapgit_injector=>set_environment( li_environment ).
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

  METHOD filter_dokil_main_lang_only.

    DATA lo_i18n_params TYPE REF TO zcl_abapgit_i18n_params.
    DATA lt_dokil       TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA ls_dokil       LIKE LINE OF lt_dokil.

    lo_i18n_params = zcl_abapgit_i18n_params=>new(
      iv_main_language      = 'E'
      iv_main_language_only = abap_true ).

    " repo main language even when masterlang is false
    ls_dokil-id         = 'CL'.
    ls_dokil-object     = 'ZCL_TEST'.
    ls_dokil-langu      = 'E'.
    ls_dokil-masterlang = abap_false.
    APPEND ls_dokil TO lt_dokil.

    " object masterlang differs from repo main language -> must be excluded
    ls_dokil-langu      = 'D'.
    ls_dokil-masterlang = abap_true.
    APPEND ls_dokil TO lt_dokil.

    ls_dokil-langu      = 'F'.
    ls_dokil-masterlang = abap_false.
    APPEND ls_dokil TO lt_dokil.

    mo_cut->filter_dokil(
      EXPORTING
        io_i18n_params = lo_i18n_params
      CHANGING
        ct_dokil       = lt_dokil ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_dokil )
      exp = 1 ).

    READ TABLE lt_dokil INTO ls_dokil INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil-langu
      exp = 'E' ).

  ENDMETHOD.

  METHOD filter_dokil_exclude_tech_lang.

    DATA lo_env         TYPE REF TO ltd_environment.
    DATA lt_filter      TYPE zif_abapgit_environment=>ty_system_language_filter.
    DATA ls_filter      LIKE LINE OF lt_filter.
    DATA lo_i18n_params TYPE REF TO zcl_abapgit_i18n_params.
    DATA lt_dokil       TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA ls_dokil       LIKE LINE OF lt_dokil.

    ls_filter-sign   = 'E'.
    ls_filter-option = 'EQ'.
    ls_filter-low    = '1'.
    APPEND ls_filter TO lt_filter.
    ls_filter-low    = '2'.
    APPEND ls_filter TO lt_filter.

    CREATE OBJECT lo_env.
    lo_env->set_system_language_filter( lt_filter ).
    zcl_abapgit_injector=>set_environment( lo_env ).

    lo_i18n_params = zcl_abapgit_i18n_params=>new(
      iv_main_language      = 'E'
      iv_main_language_only = abap_false ).

    ls_dokil-id     = 'CL'.
    ls_dokil-object = 'ZCL_TEST'.
    ls_dokil-langu  = 'E'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-langu  = 'D'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-langu  = '1'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-langu  = '2'.
    APPEND ls_dokil TO lt_dokil.

    mo_cut->filter_dokil(
      EXPORTING
        io_i18n_params = lo_i18n_params
      CHANGING
        ct_dokil       = lt_dokil ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_dokil )
      exp = 2 ).

    READ TABLE lt_dokil INTO ls_dokil INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil-langu
      exp = 'E' ).

    READ TABLE lt_dokil INTO ls_dokil INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil-langu
      exp = 'D' ).

  ENDMETHOD.

  METHOD filter_dokil_translation_langs.

    DATA lt_trans_langs TYPE zif_abapgit_definitions=>ty_languages.
    DATA lo_i18n_params TYPE REF TO zcl_abapgit_i18n_params.
    DATA lt_dokil       TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA ls_dokil       LIKE LINE OF lt_dokil.

    APPEND 'DE' TO lt_trans_langs.

    lo_i18n_params = zcl_abapgit_i18n_params=>new(
      iv_main_language      = 'E'
      iv_main_language_only = abap_false
      it_translation_langs  = lt_trans_langs ).

    ls_dokil-id     = 'CL'.
    ls_dokil-object = 'ZCL_TEST'.
    ls_dokil-langu  = 'E'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-langu  = 'D'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-langu  = 'F'.
    APPEND ls_dokil TO lt_dokil.
    ls_dokil-langu  = '1'.
    APPEND ls_dokil TO lt_dokil.

    mo_cut->filter_dokil(
      EXPORTING
        io_i18n_params = lo_i18n_params
      CHANGING
        ct_dokil       = lt_dokil ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_dokil )
      exp = 2 ).

    READ TABLE lt_dokil INTO ls_dokil INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil-langu
      exp = 'E' ).

    READ TABLE lt_dokil INTO ls_dokil INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil-langu
      exp = 'D' ).

  ENDMETHOD.

  METHOD filter_dokil_aff_fallback.

    DATA lt_dokil TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA ls_dokil LIKE LINE OF lt_dokil.

    ls_dokil-id         = 'DO'.
    ls_dokil-object     = 'ZDOMA'.
    ls_dokil-langu      = 'E'.
    ls_dokil-masterlang = abap_false.
    APPEND ls_dokil TO lt_dokil.

    ls_dokil-langu      = 'D'.
    ls_dokil-masterlang = abap_true.
    APPEND ls_dokil TO lt_dokil.

    mo_cut->filter_dokil(
      EXPORTING
        iv_main_lang_only = abap_true
      CHANGING
        ct_dokil          = lt_dokil ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_dokil )
      exp = 1 ).

    READ TABLE lt_dokil INTO ls_dokil INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_dokil-langu
      exp = 'D' ).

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
