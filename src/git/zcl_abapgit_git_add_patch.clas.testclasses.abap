CLASS ltcl_calculate_patch DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      single_insert FOR TESTING RAISING cx_static_check,
      multiple_adjacent_insert FOR TESTING RAISING cx_static_check,
      multiple_non_adjacent_insert FOR TESTING RAISING cx_static_check,
      multiple_partial_insert FOR TESTING RAISING cx_static_check,

      single_delete FOR TESTING RAISING cx_static_check,
      multiple_adjacend_delete FOR TESTING RAISING cx_static_check,
      multiple_non_adjacent_delete FOR TESTING RAISING cx_static_check,
      multiple_partial_delete FOR TESTING RAISING cx_static_check,

      single_update FOR TESTING RAISING cx_static_check,
      multiple_adjacend_update FOR TESTING RAISING cx_static_check,
      multiple_non_adjacent_update FOR TESTING RAISING cx_static_check,
      multiple_partial_update FOR TESTING RAISING cx_static_check,

      mixed FOR TESTING RAISING cx_static_check,

      no_diff FOR TESTING RAISING cx_static_check,

      no_newline_marker_removed FOR TESTING RAISING cx_static_check,
      mixed_final_newline FOR TESTING RAISING cx_static_check,
      newline_added_not_ticked FOR TESTING RAISING cx_static_check,
      newline_added_ticked FOR TESTING RAISING cx_static_check,
      newline_removed_ticked FOR TESTING RAISING cx_static_check,
      both_without_final_newline FOR TESTING RAISING cx_static_check,
      last_lines_deleted FOR TESTING RAISING cx_static_check,
      last_lines_not_deleted FOR TESTING RAISING cx_static_check,
      all_lines_deleted FOR TESTING RAISING cx_static_check,
      form_feed_in_file_is_kept FOR TESTING RAISING cx_static_check,
      bom_is_kept FOR TESTING RAISING cx_static_check,

      unknown_result_type FOR TESTING RAISING cx_static_check.

    METHODS:
      given_diff
        IMPORTING
          iv_patch_flag TYPE zif_abapgit_definitions=>ty_diff-patch_flag
          iv_new_num    TYPE zif_abapgit_definitions=>ty_diff-new_num
          iv_new        TYPE zif_abapgit_definitions=>ty_diff-new
          iv_result     TYPE zif_abapgit_definitions=>ty_diff-result
          iv_old_num    TYPE zif_abapgit_definitions=>ty_diff-old_num
          iv_old        TYPE zif_abapgit_definitions=>ty_diff-old
          iv_short      TYPE zif_abapgit_definitions=>ty_diff-short DEFAULT 'X'
          iv_beacon     TYPE zif_abapgit_definitions=>ty_diff-beacon DEFAULT 1,

      when_patch_is_calculated
        IMPORTING
          iv_new TYPE string OPTIONAL
          iv_old TYPE string OPTIONAL
        RAISING
          zcx_abapgit_exception,

      then_patch_should_be
        IMPORTING
          iv_exp_patch TYPE string,
      then_exception_is_raised,

      " Tick the given lines of the new and the old file, and return the new content
      patch_content
        IMPORTING
          iv_old            TYPE string
          iv_new            TYPE string
          iv_tick_new       TYPE i OPTIONAL
          iv_tick_old       TYPE i OPTIONAL
        RETURNING
          VALUE(rv_content) TYPE string
        RAISING
          zcx_abapgit_exception.

    DATA:
      mt_diff  TYPE zif_abapgit_definitions=>ty_diffs_tt,
      mt_patch TYPE string_table,
      mx_error TYPE REF TO zcx_abapgit_exception.

ENDCLASS.


CLASS ltcl_calculate_patch IMPLEMENTATION.

  METHOD single_insert.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Test`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    2'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Test`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_adjacent_insert.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Test`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    3'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    4'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    2'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Test`.\n| &&
      |write: `Hello world`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_non_adjacent_insert.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Test`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    2'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    4'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    5'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Test`.\n| &&
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_partial_insert.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Test`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    2'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    4'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    5'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Test`.\n| &&
      |\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD single_delete.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    2'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be( |\n\n| ).

  ENDMETHOD.

  METHOD multiple_adjacend_delete.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    3'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    2'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    4'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be( |\n\n| ).

  ENDMETHOD.

  METHOD multiple_non_adjacent_delete.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    3'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    4'
                iv_old        = 'write: `Hello 123`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    2'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    5'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_partial_delete.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    3'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    4'
                iv_old        = 'write: `Hello 123`.' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '     '
                iv_new        = ' '
                iv_result     = 'D'
                iv_old_num    = '    5'
                iv_old        = 'write: `Hello test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    2'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    6'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.\n| &&
      |write: `Hello 123`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD single_update.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'U'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).


    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_adjacend_update.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'U'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    3'
                iv_new        = 'write: `Test`.'
                iv_result     = 'U'
                iv_old_num    = '    3'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    4'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    4'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.\n| &&
      |write: `Test`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_non_adjacent_update.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'U'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    4'
                iv_new        = 'write: `Test`.'
                iv_result     = 'U'
                iv_old_num    = '    4'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    5'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    5'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| &&
      |write: `Test`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD multiple_partial_update.


    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'U'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    4'
                iv_new        = 'write: `Test`.'
                iv_result     = 'U'
                iv_old_num    = '    4'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    5'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    5'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| ).

  ENDMETHOD.

  METHOD mixed.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    2'
                iv_new        = 'write: `Hello world`.'
                iv_result     = 'U'
                iv_old_num    = '    2'
                iv_old        = 'write: `Test`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    3'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    3'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    4'
                iv_new        = 'write: `Test`.'
                iv_result     = 'U'
                iv_old_num    = '    4'
                iv_old        = 'write: `Hello world`.' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    5'
                iv_new        = ' '
                iv_result     = ' '
                iv_old_num    = '    5'
                iv_old        = ' ' ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    6'
                iv_new        = 'write: `newline`.'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_patch_should_be(
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| &&
      |write: `Hello world`.\n| &&
      |\n| &&
      |write: `newline`.\n| ).

  ENDMETHOD.


  METHOD no_diff.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = '" new'
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = '" old' ).

    when_patch_is_calculated( ).

    then_patch_should_be( |" old| ).

  ENDMETHOD.


  METHOD unknown_result_type.

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = ' '
                iv_result     = 'X'
                iv_old_num    = '    1'
                iv_old        = ' ' ).

    when_patch_is_calculated( ).

    then_exception_is_raised( ).

  ENDMETHOD.

  METHOD no_newline_marker_removed.

    DATA lv_line TYPE string.

    " the diff marks a last line without newline with a form feed when only
    " the other side has one; the marker must not get into the file
    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    1'
                iv_new        = 'a'
                iv_result     = ' '
                iv_old_num    = '    1'
                iv_old        = 'a' ).

    given_diff( iv_patch_flag = ' '
                iv_new_num    = '    2'
                iv_new        = 'b'
                iv_result     = 'U'
                iv_old_num    = '    2'
                iv_old        = |b{ cl_abap_char_utilities=>form_feed }| ).

    given_diff( iv_patch_flag = 'X'
                iv_new_num    = '    3'
                iv_new        = 'c'
                iv_result     = 'I'
                iv_old_num    = '     '
                iv_old        = ' ' ).

    when_patch_is_calculated(
      iv_new = |a\nb\nc\n|
      iv_old = |a\nb| ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_patch )
      exp = 3 ).
    READ TABLE mt_patch INDEX 2 INTO lv_line.
    cl_abap_unit_assert=>assert_equals(
      act = lv_line
      exp = `b` ).

  ENDMETHOD.


  METHOD mixed_final_newline.

    " Git: a b without final newline; system: a b c with one. Staging only
    " the added c must give a b c, not a b<form feed> c
    DATA: lo_diff     TYPE REF TO zif_abapgit_diff,
          lo_patch    TYPE REF TO zcl_abapgit_git_add_patch,
          lv_old      TYPE string,
          lv_new      TYPE string,
          lv_patched  TYPE string.

    lv_old = |a{ cl_abap_char_utilities=>newline }b|.
    lv_new = |a{ cl_abap_char_utilities=>newline }b{ cl_abap_char_utilities=>newline }c{ cl_abap_char_utilities=>newline }|.

    lo_diff = zcl_abapgit_diff_factory=>get( )->create(
      iv_new = zcl_abapgit_convert=>string_to_xstring_utf8( lv_new )
      iv_old = zcl_abapgit_convert=>string_to_xstring_utf8( lv_old ) ).
    lo_diff->set_patch_new( iv_line_new   = 3
                            iv_patch_flag = abap_true ).

    CREATE OBJECT lo_patch
      EXPORTING
        it_diff = lo_diff->get( )
        iv_new  = zcl_abapgit_convert=>string_to_xstring_utf8( lv_new )
        iv_old  = zcl_abapgit_convert=>string_to_xstring_utf8( lv_old ).
    lv_patched = zcl_abapgit_convert=>xstring_to_string_utf8( lo_patch->get_patch_binary( ) ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_patched
      exp = lv_new ).

  ENDMETHOD.


  METHOD patch_content.

    DATA: li_diff  TYPE REF TO zif_abapgit_diff,
          lo_patch TYPE REF TO zcl_abapgit_git_add_patch,
          lv_old   TYPE xstring,
          lv_new   TYPE xstring.

    lv_old = zcl_abapgit_convert=>string_to_xstring_utf8( iv_old ).
    lv_new = zcl_abapgit_convert=>string_to_xstring_utf8( iv_new ).

    li_diff = zcl_abapgit_diff_factory=>get( )->create(
      iv_new = lv_new
      iv_old = lv_old ).

    IF iv_tick_new IS NOT INITIAL.
      li_diff->set_patch_new(
        iv_line_new   = iv_tick_new
        iv_patch_flag = abap_true ).
    ENDIF.
    IF iv_tick_old IS NOT INITIAL.
      li_diff->set_patch_old(
        iv_line_old   = iv_tick_old
        iv_patch_flag = abap_true ).
    ENDIF.

    CREATE OBJECT lo_patch
      EXPORTING
        it_diff = li_diff->get( )
        iv_new  = lv_new
        iv_old  = lv_old.

    rv_content = zcl_abapgit_convert=>xstring_to_string_utf8( lo_patch->get_patch_binary( ) ).

  ENDMETHOD.


  METHOD newline_added_not_ticked.

    " Only the first line is ticked, the missing newline of the remote stays missing
    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a\nb\nc|
                           iv_new      = |x\nb\nc\n|
                           iv_tick_new = 1 )
      exp = |x\nb\nc| ).

  ENDMETHOD.


  METHOD newline_added_ticked.

    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a\nb\nc|
                           iv_new      = |x\nb\nc\n|
                           iv_tick_new = 3 )
      exp = |a\nb\nc\n| ).

  ENDMETHOD.


  METHOD newline_removed_ticked.

    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a\nb\nc\n|
                           iv_new      = |x\nb\nc|
                           iv_tick_new = 3 )
      exp = |a\nb\nc| ).

  ENDMETHOD.


  METHOD both_without_final_newline.

    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a\nb\nc|
                           iv_new      = |x\ny\nc|
                           iv_tick_new = 1 )
      exp = |x\nb\nc| ).

  ENDMETHOD.


  METHOD last_lines_deleted.

    " b becomes the last line, as in the new file
    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a\nb\nc|
                           iv_new      = |x\nb|
                           iv_tick_old = 3 )
      exp = |a\nb| ).

  ENDMETHOD.


  METHOD last_lines_not_deleted.

    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a\nb\nc|
                           iv_new      = |x\nb|
                           iv_tick_new = 1 )
      exp = |x\nb\nc| ).

  ENDMETHOD.


  METHOD all_lines_deleted.

    cl_abap_unit_assert=>assert_initial( patch_content(
      iv_old      = |a\n|
      iv_new      = ||
      iv_tick_old = 1 ) ).

  ENDMETHOD.


  METHOD form_feed_in_file_is_kept.

    DATA lv_form_feed TYPE string.

    lv_form_feed = cl_abap_char_utilities=>form_feed.

    " Also in the last line, before the form feed the diff adds there
    cl_abap_unit_assert=>assert_equals(
      act = patch_content( iv_old      = |a{ lv_form_feed }\nb\nc{ lv_form_feed }|
                           iv_new      = |a{ lv_form_feed }\nx\nd{ lv_form_feed }\n|
                           iv_tick_new = 2 )
      exp = |a{ lv_form_feed }\nx\nc{ lv_form_feed }| ).

  ENDMETHOD.


  METHOD bom_is_kept.

    DATA li_diff TYPE REF TO zif_abapgit_diff.
    DATA lo_patch TYPE REF TO zcl_abapgit_git_add_patch.
    DATA lv_old TYPE xstring.
    DATA lv_new TYPE xstring.

    " In non-Unicode systems the diff has no byte order mark, only the files have
    lv_old = zcl_abapgit_convert=>string_to_xstring_utf8( |a\nb\nc\n| ).
    lv_new = zcl_abapgit_convert=>string_to_xstring_utf8( |x\nb\ny\n| ).
    li_diff = zcl_abapgit_diff_factory=>get( )->create(
      iv_new = lv_new
      iv_old = lv_old ).
    li_diff->set_patch_new(
      iv_line_new   = 3
      iv_patch_flag = abap_true ).

    CREATE OBJECT lo_patch
      EXPORTING
        it_diff = li_diff->get( )
        iv_new  = lv_new
        iv_old  = zcl_abapgit_convert=>string_to_xstring_utf8_bom( |a\nb\nc\n| ).

    cl_abap_unit_assert=>assert_equals(
      act = lo_patch->get_patch_binary( )
      exp = zcl_abapgit_convert=>string_to_xstring_utf8_bom( |a\nb\ny\n| ) ).

  ENDMETHOD.


  METHOD given_diff.

    DATA: ls_diff LIKE LINE OF mt_diff.

    ls_diff-patch_flag = iv_patch_flag.
    ls_diff-new_num    = iv_new_num.
    ls_diff-new        = iv_new.
    ls_diff-result     = iv_result.
    ls_diff-old_num    = iv_old_num.
    ls_diff-old        = iv_old.
    ls_diff-short      = iv_short.
    ls_diff-beacon     = iv_beacon.
    INSERT ls_diff INTO TABLE mt_diff.

  ENDMETHOD.


  METHOD when_patch_is_calculated.

    DATA: lo_git_add_patch TYPE REF TO zcl_abapgit_git_add_patch.

    CREATE OBJECT lo_git_add_patch
      EXPORTING
        it_diff = mt_diff
        iv_new  = zcl_abapgit_convert=>string_to_xstring_utf8( iv_new )
        iv_old  = zcl_abapgit_convert=>string_to_xstring_utf8( iv_old ).

    TRY.
        mt_patch = lo_git_add_patch->get_patch( ).
      CATCH zcx_abapgit_exception INTO mx_error ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.


  METHOD then_patch_should_be.

    DATA: lt_patch TYPE STANDARD TABLE OF string WITH DEFAULT KEY,
          lv_patch LIKE LINE OF lt_patch.

    FIELD-SYMBOLS: <lv_patch> LIKE LINE OF mt_patch.

    SPLIT iv_exp_patch AT |\n| INTO TABLE lt_patch IN CHARACTER MODE.

    LOOP AT lt_patch INTO lv_patch.
      READ TABLE mt_patch INDEX sy-tabix ASSIGNING <lv_patch>.
      cl_abap_unit_assert=>assert_subrc( ).

      cl_abap_unit_assert=>assert_equals(
        exp = lv_patch
        act = <lv_patch> ).
    ENDLOOP.

  ENDMETHOD.


  METHOD then_exception_is_raised.

    cl_abap_unit_assert=>assert_equals(
      exp = |Unknown result|
      act = mx_error->get_text( ) ).

  ENDMETHOD.

ENDCLASS.
