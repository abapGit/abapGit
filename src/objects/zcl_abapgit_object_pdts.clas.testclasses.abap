CLASS ltc_ci DEFINITION FINAL FOR TESTING
  DURATION MEDIUM
  RISK LEVEL CRITICAL.

  PRIVATE SECTION.
    METHODS run_ci FOR TESTING RAISING cx_static_check.
ENDCLASS.


CLASS ltc_ci IMPLEMENTATION.

  METHOD run_ci.

    DATA lv_repo_url TYPE string.

    IF zcl_abapgit_feature=>is_enabled( 'PDTS' ) = abap_false.
      RETURN.
    ENDIF.

    "Use STVARV to optionally override repo in local system
    SELECT SINGLE low
      INTO lv_repo_url
      FROM tvarvc
      WHERE name = 'ABAPGIT_TEST_URL_PDTS'  ##WARN_OK.

    zcl_abapgit_objects_ci_tests=>run(
        iv_object = 'PDTS'
        iv_url  = lv_repo_url ).

  ENDMETHOD.

ENDCLASS.



CLASS ltc_smoke_test DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.

    DATA mo_cut TYPE REF TO zif_abapgit_object.

    METHODS setup.
    METHODS run_simple_methods FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltc_smoke_test IMPLEMENTATION.

  METHOD setup.

    DATA ls_item TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = 'PDTS'.
    ls_item-obj_name = '99999999'.

    TRY.
        CREATE OBJECT mo_cut TYPE zcl_abapgit_object_pdts
          EXPORTING
            is_item     = ls_item
            iv_language = sy-langu.
      CATCH zcx_abapgit_exception.
        cl_abap_unit_assert=>fail( ).
    ENDTRY.

  ENDMETHOD.

  METHOD run_simple_methods.

    DATA lt_all_objects TYPE zif_abapgit_definitions=>ty_items_tt.
    DATA ls_metadata TYPE zif_abapgit_definitions=>ty_metadata.

    mo_cut->get_comparator( ).
    mo_cut->get_deserialize_order( lt_all_objects ).
    mo_cut->get_deserialize_steps( ).
    ls_metadata = mo_cut->get_metadata( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_metadata-version
      exp = 'v1.1.0' ).
    mo_cut->is_active( ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->exists( )
      exp = abap_false ).
    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->changed_by( )
      exp = zcl_abapgit_objects_super=>c_user_unknown ).
  ENDMETHOD.

ENDCLASS.


CLASS ltd_cts_api_locked DEFINITION FINAL FOR TESTING.

* Recording in the transport fails

  PUBLIC SECTION.
    INTERFACES zif_abapgit_cts_api.

ENDCLASS.


CLASS ltd_cts_api_locked IMPLEMENTATION.

  METHOD zif_abapgit_cts_api~insert_transport_object.
    zcx_abapgit_exception=>raise( 'Locked in another request' ).
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~confirm_transport_messages.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~create_transport_entries.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~get_r3tr_obj_for_limu_obj.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~get_transports_for_list.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~get_transport_for_object.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~is_chrec_possible_for_package.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~list_open_requests.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~list_r3tr_by_request.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~read.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~read_description.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~read_creation_dates.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~read_user.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~validate_transport_request.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~change_transport_type.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~read_request_and_tasks.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_cts_api~is_object_type_customizing.
    RETURN.
  ENDMETHOD.

ENDCLASS.


CLASS ltc_delete DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.

    CONSTANTS c_otype TYPE hrsobject-otype VALUE 'TS'.
    CONSTANTS c_objid TYPE hrsobject-objid VALUE '99999999'.

    DATA mi_previous_cts_api TYPE REF TO zif_abapgit_cts_api.

    METHODS setup.
    METHODS teardown.
    METHODS records_first FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltc_delete IMPLEMENTATION.

  METHOD setup.

    DATA lo_cts_api TYPE REF TO ltd_cts_api_locked.

    mi_previous_cts_api = zcl_abapgit_factory=>get_cts_api( ).
    CREATE OBJECT lo_cts_api.
    zcl_abapgit_injector=>set_cts_api( lo_cts_api ).

  ENDMETHOD.

  METHOD teardown.

    " The test row is never committed
    ROLLBACK WORK.
    zcl_abapgit_injector=>set_cts_api( mi_previous_cts_api ).

  ENDMETHOD.

  METHOD records_first.

    DATA: li_cut    TYPE REF TO zif_abapgit_object,
          li_log    TYPE REF TO zif_abapgit_log,
          lx_error  TYPE REF TO zcx_abapgit_exception,
          ls_item   TYPE zif_abapgit_definitions=>ty_item,
          ls_object TYPE hrsobject.

    ls_object-otype = c_otype.
    ls_object-objid = c_objid.
    INSERT hrsobject FROM ls_object.
    cl_abap_unit_assert=>assert_subrc( ).

    ls_item-obj_type = 'PDTS'.
    ls_item-obj_name = c_objid.

    CREATE OBJECT li_cut TYPE zcl_abapgit_object_pdts
      EXPORTING
        is_item     = ls_item
        iv_language = sy-langu.

    TRY.
        li_cut->delete( iv_package   = 'ZTEST'
                        iv_transport = ''
                        ii_log       = li_log ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          exp = 'Locked in another request'
          act = lx_error->get_text( ) ).
    ENDTRY.

    SELECT SINGLE * FROM hrsobject INTO ls_object
      WHERE otype = c_otype AND objid = c_objid.
    cl_abap_unit_assert=>assert_subrc( msg = 'Task deleted although it could not be recorded' ).

  ENDMETHOD.

ENDCLASS.
