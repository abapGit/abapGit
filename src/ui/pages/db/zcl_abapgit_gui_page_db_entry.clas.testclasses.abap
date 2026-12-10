CLASS ltcl_db_entry DEFINITION DEFERRED.
CLASS zcl_abapgit_gui_page_db_entry DEFINITION LOCAL FRIENDS ltcl_db_entry.

CLASS ltcl_db_entry DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS rejects_edit_other_user FOR TESTING.
    METHODS rejects_update_other_user FOR TESTING.
    METHODS allows_own_user_and_repo FOR TESTING.

ENDCLASS.


CLASS ltcl_db_entry IMPLEMENTATION.

  METHOD rejects_edit_other_user.

    DATA ls_key TYPE zif_abapgit_persistence=>ty_content.

    ls_key-type  = zcl_abapgit_persistence_db=>c_type_user.
    ls_key-value = 'OTHER_USER_X'.

    TRY.
        zcl_abapgit_gui_page_db_entry=>create(
          is_key       = ls_key
          iv_edit_mode = abap_true ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD rejects_update_other_user.

    DATA ls_content TYPE zif_abapgit_persistence=>ty_content.

    ls_content-type     = zcl_abapgit_persistence_db=>c_type_user.
    ls_content-value    = 'OTHER_USER_X'.
    ls_content-data_str = '<USER/>'.

    TRY.
        zcl_abapgit_gui_page_db_entry=>do_update( ls_content ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD allows_own_user_and_repo.

    DATA ls_key TYPE zif_abapgit_persistence=>ty_content.

    ls_key-type  = zcl_abapgit_persistence_db=>c_type_user.
    ls_key-value = sy-uname.
    cl_abap_unit_assert=>assert_equals(
      exp = abap_false
      act = zcl_abapgit_gui_page_db_entry=>is_other_user_record( ls_key ) ).

    ls_key-type  = zcl_abapgit_persistence_db=>c_type_repo.
    ls_key-value = '000000000001'.
    cl_abap_unit_assert=>assert_equals(
      exp = abap_false
      act = zcl_abapgit_gui_page_db_entry=>is_other_user_record( ls_key ) ).

  ENDMETHOD.

ENDCLASS.
