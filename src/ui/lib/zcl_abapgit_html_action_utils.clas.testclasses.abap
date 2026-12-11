CLASS ltcl_test DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS dir_encode FOR TESTING.
ENDCLASS.


CLASS ltcl_test IMPLEMENTATION.

  METHOD dir_encode.

    DATA lv_encoded TYPE string.

    lv_encoded = zcl_abapgit_html_action_utils=>dir_encode( '/hello.,()[]' ).

    cl_abap_unit_assert=>assert_equals(
      act = to_upper( lv_encoded )
      exp = 'PATH=%2FHELLO.%2C%28%29%5B%5D' ).

  ENDMETHOD.

ENDCLASS.
