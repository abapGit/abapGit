
CLASS ltcl_test DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      adler32 FOR TESTING,
      adler32_long FOR TESTING,
      adler32_worst_case FOR TESTING,
      sha1 FOR TESTING RAISING zcx_abapgit_exception,
      sha1_raw_valid FOR TESTING RAISING zcx_abapgit_exception,
      sha1_raw_empty FOR TESTING RAISING zcx_abapgit_exception.

    METHODS generate_raw
      IMPORTING
        iv_bytes         TYPE i
        iv_seed          TYPE x
      RETURNING
        VALUE(rv_result) TYPE xstring.
ENDCLASS.


CLASS ltcl_test IMPLEMENTATION.

  METHOD adler32.

    DATA: lv_adler TYPE zif_abapgit_git_definitions=>ty_adler32.

    lv_adler = zcl_abapgit_hash=>adler32( '1122334455667788' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_adler
      exp = '08000265' ).

  ENDMETHOD.

  METHOD generate_raw.

    DATA:
      lv_length TYPE i,
      lv_take   TYPE i.

    ASSERT iv_bytes > 0.

    rv_result  = iv_seed.
    IF iv_bytes < xstrlen( rv_result ).
      rv_result = rv_result(iv_bytes).
    ENDIF.
    lv_length = xstrlen( rv_result ).
    WHILE lv_length < iv_bytes.
      lv_take = iv_bytes - lv_length.
      IF lv_take > lv_length.
        lv_take = lv_length.
      ENDIF.
      CONCATENATE rv_result rv_result(lv_take) INTO rv_result IN BYTE MODE.
      lv_length = lv_length + lv_take.
    ENDWHILE.

  ENDMETHOD.

  METHOD adler32_long.

    CONSTANTS lc_seed TYPE x LENGTH 16 VALUE '00112233445566778899AABBCCDDEEFF'.

    DATA lv_input TYPE xstring.

    lv_input = generate_raw(
      iv_bytes = 10000
      iv_seed  = lc_seed ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_hash=>adler32( lv_input )
      exp = 'CC057596' ).

    lv_input = generate_raw(
      iv_bytes = 1048576  " 1 MB
      iv_seed  = lc_seed ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_hash=>adler32( lv_input )
      exp = 'F4F27789' ).

  ENDMETHOD.

  METHOD adler32_worst_case.

    DATA lv_input TYPE xstring.

    " Check against overflows
    lv_input = generate_raw(
      iv_bytes = 8000
      iv_seed  = 'FFFFFFFF' ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_hash=>adler32( lv_input )
      exp = 'E9C52292' ).

  ENDMETHOD.

  METHOD sha1.

    DATA: lv_sha1 TYPE zif_abapgit_git_definitions=>ty_sha1.

    lv_sha1 = zcl_abapgit_hash=>sha1(
      iv_type = zif_abapgit_git_definitions=>c_type-commit
      iv_data = '112211221122' ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_sha1
      exp = 'af2261a340c5188baf86a64a581d22012303023c' ).

  ENDMETHOD.


  METHOD sha1_raw_valid.

    DATA: lv_sha1  TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_input TYPE xstring.

    lv_input = 'C5188BAF86A64A581D2201'.
    lv_sha1 = zcl_abapgit_hash=>sha1_raw( lv_input ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_sha1
      exp = '0ec2eba75071f87988ced3237cae5ec7c5efd795' ).

  ENDMETHOD.

  METHOD sha1_raw_empty.

    DATA: lv_sha1  TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_input TYPE xstring.

* a value like 'LOREM_IPSUM' will get an empty xstring,
    lv_input = ''.
    lv_sha1 = zcl_abapgit_hash=>sha1_raw( lv_input ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_sha1
      exp = 'da39a3ee5e6b4b0d3255bfef95601890afd80709' ).

  ENDMETHOD.

ENDCLASS.
