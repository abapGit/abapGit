CLASS ltc_pdws DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zif_abapgit_object.

    METHODS setup RAISING zcx_abapgit_exception.
    METHODS simple_methods FOR TESTING RAISING cx_static_check.
    METHODS not_exists FOR TESTING RAISING cx_static_check.
    METHODS changed_by_unknown FOR TESTING RAISING cx_static_check.
    METHODS is_not_active FOR TESTING RAISING cx_static_check.

ENDCLASS.


CLASS ltc_pdws IMPLEMENTATION.

  METHOD setup.

    DATA ls_item TYPE zif_abapgit_definitions=>ty_item.

    ls_item-obj_type = 'PDWS'.
    ls_item-obj_name = '99999999'.

    CREATE OBJECT mo_cut TYPE zcl_abapgit_object_pdws
      EXPORTING
        is_item     = ls_item
        iv_language = sy-langu.

  ENDMETHOD.

  METHOD simple_methods.

    DATA lt_all_objects TYPE zif_abapgit_definitions=>ty_items_tt.

    mo_cut->get_comparator( ).
    mo_cut->get_deserialize_order( lt_all_objects ).
    mo_cut->get_deserialize_steps( ).
    mo_cut->get_metadata( ).
    mo_cut->is_locked( ).

  ENDMETHOD.

  METHOD not_exists.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->exists( )
      exp = abap_false ).

  ENDMETHOD.

  METHOD changed_by_unknown.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->changed_by( )
      exp = zcl_abapgit_objects_super=>c_user_unknown ).

  ENDMETHOD.

  METHOD is_not_active.

    cl_abap_unit_assert=>assert_equals(
      act = mo_cut->is_active( )
      exp = abap_false ).

  ENDMETHOD.

ENDCLASS.
