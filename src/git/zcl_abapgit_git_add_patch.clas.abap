CLASS zcl_abapgit_git_add_patch DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS:
      constructor
        IMPORTING
          it_diff TYPE zif_abapgit_definitions=>ty_diffs_tt
          iv_new  TYPE xstring OPTIONAL
          iv_old  TYPE xstring OPTIONAL,

      get_patch
        RETURNING
          VALUE(rt_patch) TYPE string_table
        RAISING
          zcx_abapgit_exception,

      get_patch_binary
        RETURNING
          VALUE(rv_patch_binary) TYPE xstring
        RAISING
          zcx_abapgit_exception.
  PROTECTED SECTION.
  PRIVATE SECTION.
    DATA:
      mt_diff              TYPE zif_abapgit_definitions=>ty_diffs_tt,
      mt_patch             TYPE string_table,
      mv_new               TYPE xstring,
      mv_old               TYPE xstring,
      mv_ends_with_newline TYPE abap_bool.

    METHODS:
      calculate_patch
        RETURNING
          VALUE(rt_patch) TYPE string_table
        RAISING
          zcx_abapgit_exception,

      calculate_final_newline
        IMPORTING
          iv_last_line TYPE i
          iv_from_new  TYPE abap_bool,

      ends_with_newline
        IMPORTING
          iv_data       TYPE xstring
        RETURNING
          VALUE(rv_yes) TYPE abap_bool,

      without_marker
        IMPORTING
          iv_line        TYPE string
        RETURNING
          VALUE(rv_line) TYPE string.
ENDCLASS.



CLASS ZCL_ABAPGIT_GIT_ADD_PATCH IMPLEMENTATION.


  METHOD calculate_final_newline.

    " The last line of the result keeps the ending it has in the file it comes from. It has a
    " newline there unless it is also the last line of that file
    DATA lv_last_new TYPE i.
    DATA lv_last_old TYPE i.

    FIELD-SYMBOLS <ls_diff> LIKE LINE OF mt_diff.

    LOOP AT mt_diff ASSIGNING <ls_diff>.
      IF <ls_diff>-new_num IS NOT INITIAL.
        lv_last_new = sy-tabix.
      ENDIF.
      IF <ls_diff>-old_num IS NOT INITIAL.
        lv_last_old = sy-tabix.
      ENDIF.
    ENDLOOP.

    mv_ends_with_newline = abap_true.

    IF iv_from_new = abap_false AND iv_last_line = lv_last_old.
      mv_ends_with_newline = ends_with_newline( mv_old ).
    ELSEIF iv_last_line = lv_last_new.
      " Also an unchanged line followed by deleted lines only
      READ TABLE mt_diff ASSIGNING <ls_diff> INDEX iv_last_line.
      IF iv_from_new = abap_true OR <ls_diff>-result = zif_abapgit_definitions=>c_diff-unchanged.
        mv_ends_with_newline = ends_with_newline( mv_new ).
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD calculate_patch.

    DATA lv_index TYPE i.
    DATA lv_last_line TYPE i.
    DATA lv_from_new TYPE abap_bool.
    DATA lv_last_from_new TYPE abap_bool.

    FIELD-SYMBOLS: <ls_diff> LIKE LINE OF mt_diff.

    LOOP AT mt_diff ASSIGNING <ls_diff>.

      lv_index = sy-tabix.

      CASE <ls_diff>-result.
        WHEN zif_abapgit_definitions=>c_diff-unchanged.

          lv_from_new = abap_false.

        WHEN zif_abapgit_definitions=>c_diff-insert.

          IF <ls_diff>-patch_flag = abap_false.
            CONTINUE.
          ENDIF.
          lv_from_new = abap_true.

        WHEN zif_abapgit_definitions=>c_diff-delete.

          IF <ls_diff>-patch_flag = abap_true.
            CONTINUE.
          ENDIF.
          lv_from_new = abap_false.

        WHEN zif_abapgit_definitions=>c_diff-update.

          lv_from_new = <ls_diff>-patch_flag.

        WHEN OTHERS.

          zcx_abapgit_exception=>raise( |Unknown result| ).

      ENDCASE.

      IF lv_from_new = abap_true.
        INSERT without_marker( <ls_diff>-new ) INTO TABLE rt_patch.
      ELSE.
        INSERT without_marker( <ls_diff>-old ) INTO TABLE rt_patch.
      ENDIF.
      lv_last_line = lv_index.
      lv_last_from_new = lv_from_new.

    ENDLOOP.

    calculate_final_newline(
      iv_last_line = lv_last_line
      iv_from_new  = lv_last_from_new ).

  ENDMETHOD.


  METHOD ends_with_newline.

    CONSTANTS lc_newline TYPE x LENGTH 1 VALUE '0A'.

    DATA lv_offset TYPE i.

    " Without the content of the file a final newline is assumed
    rv_yes = abap_true.
    lv_offset = xstrlen( iv_data ) - 1.
    IF lv_offset >= 0.
      rv_yes = boolc( iv_data+lv_offset(1) = lc_newline ).
    ENDIF.

  ENDMETHOD.


  METHOD without_marker.

    " zcl_abapgit_diff_std appends a form feed to a last line without newline
    " when only the other side has one. It marks the diff, not the file
    DATA lv_length TYPE i.

    rv_line = iv_line.
    lv_length = strlen( rv_line ) - 1.
    IF lv_length >= 0 AND rv_line+lv_length(1) = cl_abap_char_utilities=>form_feed.
      rv_line = rv_line(lv_length).
    ENDIF.

  ENDMETHOD.


  METHOD constructor.

    mt_diff = it_diff.
    mv_new  = iv_new.
    mv_old  = iv_old.

  ENDMETHOD.


  METHOD get_patch.

    IF mt_patch IS INITIAL.
      mt_patch = calculate_patch( ).
    ENDIF.

    rt_patch = mt_patch.

  ENDMETHOD.


  METHOD get_patch_binary.

    DATA: lv_string TYPE string.

    IF mt_patch IS INITIAL.
      mt_patch = calculate_patch( ).
    ENDIF.

    IF mt_patch IS INITIAL.
      RETURN. " all lines deleted
    ENDIF.

    CONCATENATE LINES OF mt_patch INTO lv_string SEPARATED BY cl_abap_char_utilities=>newline.
    IF mv_ends_with_newline = abap_true.
      lv_string = lv_string && cl_abap_char_utilities=>newline.
    ENDIF.

    rv_patch_binary = zcl_abapgit_convert=>string_to_xstring_utf8( lv_string ).

  ENDMETHOD.
ENDCLASS.
