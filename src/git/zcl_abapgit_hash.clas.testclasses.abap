
CLASS ltcl_test DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      adler32 FOR TESTING,
      adler32_long FOR TESTING,
      sha1 FOR TESTING RAISING zcx_abapgit_exception,
      sha1_raw_valid FOR TESTING RAISING zcx_abapgit_exception,
      sha1_raw_empty FOR TESTING RAISING zcx_abapgit_exception.

    METHODS generate_raw
      IMPORTING
        iv_bytes         TYPE i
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

    CONSTANTS lc_seed TYPE x LENGTH 16 VALUE '00112233445566778899AABBCCDDEEFF'.

    DATA:
      lv_length TYPE i,
      lv_take   TYPE i,
      lv_first  TYPE i.

    " Repeat the same seed up to the requested size before starting the timer.
    rv_result  = lc_seed.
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

    DATA:
      lv_adler  TYPE zif_abapgit_git_definitions=>ty_adler32,
      lv_input  TYPE xstring.

    lv_input = generate_raw( 10000 ).

    lv_adler = zcl_abapgit_hash=>adler32( lv_input ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_adler
      exp = 'CC057596' ).

    lv_input = generate_raw( 1048576 ). " 1 MB

    lv_adler = zcl_abapgit_hash=>adler32( lv_input ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_adler
      exp = 'F4F27789' ).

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
