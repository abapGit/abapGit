CLASS ltcl_inspection DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_code_inspector.
  PRIVATE SECTION.
    CONSTANTS c_package TYPE devclass VALUE '$TEST_SCI'.
    DATA mi_repo TYPE REF TO zif_abapgit_repo.
    METHODS setup RAISING zcx_abapgit_exception.
    METHODS teardown.
    METHODS skip_empty FOR TESTING RAISING zcx_abapgit_exception.
    METHODS show_findings FOR TESTING RAISING zcx_abapgit_exception.
    METHODS propagate_failure FOR TESTING RAISING zcx_abapgit_exception.
ENDCLASS.

CLASS ltcl_inspection IMPLEMENTATION.
  METHOD setup.
    DATA ls_repo TYPE zif_abapgit_persistence=>ty_repo.
    ls_repo-key = '1'.
    ls_repo-package = c_package.
    CREATE OBJECT mi_repo TYPE zcl_abapgit_repo_offline EXPORTING is_data = ls_repo.
    zcl_abapgit_code_inspector=>set_code_inspector(
      iv_package        = c_package
      ii_code_inspector = me ).
  ENDMETHOD.

  METHOD teardown.
    DATA li_empty TYPE REF TO zif_abapgit_code_inspector.
    zcl_abapgit_code_inspector=>set_code_inspector(
      iv_package        = c_package
      ii_code_inspector = li_empty ).
  ENDMETHOD.

  METHOD zif_abapgit_code_inspector~run.
    DATA ls_result LIKE LINE OF rt_list.
    CASE iv_variant.
      WHEN 'FAIL'.
        zcx_abapgit_exception=>raise( 'Inspection failed' ).
      WHEN 'WARN'.
        ls_result-kind = 'W'.
        APPEND ls_result TO rt_list.
    ENDCASE.
  ENDMETHOD.

  METHOD zif_abapgit_code_inspector~get_summary.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~is_successful.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~validate_check_variant.
  ENDMETHOD.
  METHOD zif_abapgit_code_inspector~list_global_variants.
  ENDMETHOD.

  METHOD skip_empty.
    cl_abap_unit_assert=>assert_initial( zcl_abapgit_gui_page_code_insp=>create(
      ii_repo                 = mi_repo
      iv_check_variant        = 'EMPTY'
      iv_skip_when_no_results = abap_true ) ).
  ENDMETHOD.

  METHOD show_findings.
    cl_abap_unit_assert=>assert_bound( zcl_abapgit_gui_page_code_insp=>create(
      ii_repo                 = mi_repo
      iv_check_variant        = 'WARN'
      iv_skip_when_no_results = abap_true ) ).
  ENDMETHOD.

  METHOD propagate_failure.
    DATA lx_error TYPE REF TO zcx_abapgit_exception.
    TRY.
        zcl_abapgit_gui_page_code_insp=>create(
          ii_repo                 = mi_repo
          iv_check_variant        = 'FAIL'
          iv_skip_when_no_results = abap_true ).
        cl_abap_unit_assert=>fail( 'Inspection failure was ignored' ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Inspection failed' ).
    ENDTRY.
  ENDMETHOD.
ENDCLASS.
