CLASS ltd_sap_package DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_sap_package.
    DATA mv_exists TYPE abap_bool.
ENDCLASS.

CLASS ltd_sap_package IMPLEMENTATION.

  METHOD zif_abapgit_sap_package~get.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~validate_name.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~create.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~create_local.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~list_subpackages.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~list_superpackages.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~read_parent.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~read_description.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~read_responsible.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~read_namespace.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~create_child.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~exists.
    rv_bool = mv_exists.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~are_changes_recorded_in_tr_req.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~get_transport_type.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~get_default_transport_layer.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~check_object_type.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_sap_package~update_tree.
    RETURN.
  ENDMETHOD.

ENDCLASS.


CLASS ltd_empty_git_transport DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_git_transport.
ENDCLASS.

CLASS ltd_empty_git_transport IMPLEMENTATION.

  METHOD zif_abapgit_git_transport~branches.
    CREATE OBJECT ri_branch_list TYPE zcl_abapgit_git_branch_list
      EXPORTING
        iv_data = |001e# service=git-upload-pack\n00000000|.
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_check_package_exists DEFINITION DEFERRED.
CLASS zcl_abapgit_services_repo DEFINITION LOCAL FRIENDS ltcl_check_package_exists.

CLASS ltcl_check_package_exists DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    CONSTANTS c_package TYPE devclass VALUE '$TEST_MISSING'.

    DATA mo_package TYPE REF TO ltd_sap_package.
    DATA mt_remote TYPE zif_abapgit_git_definitions=>ty_files_tt.

    METHODS setup.
    METHODS teardown.
    METHODS check
      RETURNING
        VALUE(rx_missing) TYPE REF TO zcx_abapgit_package_missing.

    METHODS missing_everywhere FOR TESTING.
    METHODS missing_but_in_remote FOR TESTING.
    METHODS existing FOR TESTING.
    METHODS empty_remote_missing_package FOR TESTING.
ENDCLASS.

CLASS ltcl_check_package_exists IMPLEMENTATION.

  METHOD setup.
    CREATE OBJECT mo_package.
    zcl_abapgit_injector=>set_sap_package(
      iv_package     = c_package
      ii_sap_package = mo_package ).
  ENDMETHOD.

  METHOD teardown.
    zcl_abapgit_injector=>clear_sap_package( ).
    zcl_abapgit_git_injector=>set_git_transport( ).
  ENDMETHOD.

  METHOD check.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    TRY.
        zcl_abapgit_services_repo=>check_package_exists(
          iv_package = c_package
          it_remote  = mt_remote ).
      CATCH zcx_abapgit_package_missing INTO rx_missing.
        RETURN.
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>fail( lx_error->get_text( ) ).
    ENDTRY.

  ENDMETHOD.

  METHOD missing_everywhere.

    DATA lx_missing TYPE REF TO zcx_abapgit_package_missing.

    lx_missing = check( ).

    cl_abap_unit_assert=>assert_bound( lx_missing ).
    cl_abap_unit_assert=>assert_equals(
      act = lx_missing->get_text( )
      exp = |Package { c_package } does not exist and there's no package included in the repository| ).
    cl_abap_unit_assert=>assert_equals(
      act = lx_missing->get_longtext( )
      exp = 'Either select an existing package, create a new one, or add a package to the repository' ).

  ENDMETHOD.

  METHOD missing_but_in_remote.

    DATA ls_file LIKE LINE OF mt_remote.

    ls_file-path     = '/src/'.
    ls_file-filename = zcl_abapgit_filename_logic=>c_package_file.
    INSERT ls_file INTO TABLE mt_remote.

    cl_abap_unit_assert=>assert_not_bound( check( ) ).

  ENDMETHOD.

  METHOD existing.

    mo_package->mv_exists = abap_true.

    cl_abap_unit_assert=>assert_not_bound( check( ) ).

  ENDMETHOD.

  METHOD empty_remote_missing_package.

    DATA lo_transport TYPE REF TO ltd_empty_git_transport.
    DATA lv_branch    TYPE string.
    DATA lx_missing   TYPE REF TO zcx_abapgit_package_missing.
    DATA lx_error     TYPE REF TO zcx_abapgit_exception.

    CREATE OBJECT lo_transport.
    zcl_abapgit_git_injector=>set_git_transport( lo_transport ).

    TRY.
        zcl_abapgit_services_repo=>init_empty_remote(
          EXPORTING
            iv_url         = 'https://example.com/empty.git'
            iv_package     = c_package
          CHANGING
            cv_branch_name = lv_branch ).
        cl_abap_unit_assert=>fail( 'Expected zcx_abapgit_package_missing' ).
      CATCH zcx_abapgit_package_missing INTO lx_missing.
        cl_abap_unit_assert=>assert_bound( lx_missing ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>fail( lx_error->get_text( ) ).
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
