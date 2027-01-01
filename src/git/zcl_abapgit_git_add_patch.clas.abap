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
      mv_last_new          TYPE i,
      mv_last_old          TYPE i,
      mv_starts_with_new   TYPE abap_bool,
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

      find_last_lines,

      has_marker
        IMPORTING
          iv_data              TYPE xstring
          iv_other             TYPE xstring
        RETURNING
          VALUE(rv_has_marker) TYPE abap_bool,

      without_marker
        IMPORTING
          iv_line        TYPE string
        RETURNING
          VALUE(rv_line) TYPE string,

      restore_bom
        IMPORTING
          iv_patch        TYPE xstring
        RETURNING
          VALUE(rv_patch) TYPE xstring.
ENDCLASS.



CLASS ZCL_ABAPGIT_GIT_ADD_PATCH IMPLEMENTATION.


  METHOD calculate_final_newline.

    " The last line of the result keeps the ending it has in the file it comes from. It has a
    " newline there unless it is also the last line of that file
    FIELD-SYMBOLS <ls_diff> LIKE LINE OF mt_diff.

    mv_ends_with_newline = abap_true.

    IF iv_last_line = 0.
      RETURN. " all lines deleted
    ENDIF.

    IF iv_from_new = abap_false AND iv_last_line = mv_last_old.
      mv_ends_with_newline = ends_with_newline( mv_old ).
    ELSEIF iv_last_line = mv_last_new.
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
    DATA lv_marker_new TYPE abap_bool.
    DATA lv_marker_old TYPE abap_bool.
    DATA lv_line TYPE string.

    FIELD-SYMBOLS: <ls_diff> LIKE LINE OF mt_diff.

    find_last_lines( ).

    lv_marker_new = has_marker( iv_data  = mv_new
                                iv_other = mv_old ).
    lv_marker_old = has_marker( iv_data  = mv_old
                                iv_other = mv_new ).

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
        lv_line = <ls_diff>-new.
        IF lv_marker_new = abap_true AND lv_index = mv_last_new.
          lv_line = without_marker( lv_line ).
        ENDIF.
      ELSE.
        lv_line = <ls_diff>-old.
        IF lv_marker_old = abap_true AND lv_index = mv_last_old.
          lv_line = without_marker( lv_line ).
        ENDIF.
      ENDIF.

      IF rt_patch IS INITIAL.
        mv_starts_with_new = lv_from_new.
      ENDIF.
      INSERT lv_line INTO TABLE rt_patch.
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


  METHOD find_last_lines.

    FIELD-SYMBOLS <ls_diff> LIKE LINE OF mt_diff.

    LOOP AT mt_diff ASSIGNING <ls_diff>.
      IF <ls_diff>-new_num IS NOT INITIAL.
        mv_last_new = sy-tabix.
      ENDIF.
      IF <ls_diff>-old_num IS NOT INITIAL.
        mv_last_old = sy-tabix.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD has_marker.

    " The diff appends a form feed to a last line without newline when only the other side
    " has a newline. It marks the diff and is not part of the file
    IF iv_data IS NOT INITIAL AND iv_other IS NOT INITIAL AND ends_with_newline( iv_data ) = abap_false.
      rv_has_marker = ends_with_newline( iv_other ).
    ENDIF.

  ENDMETHOD.


  METHOD restore_bom.

    " In non-Unicode systems the diff has no byte order mark. The first line keeps the one of
    " the file it comes from
    DATA lv_source TYPE xstring.

    rv_patch = iv_patch.

    IF mv_starts_with_new = abap_true.
      lv_source = mv_new.
    ELSE.
      lv_source = mv_old.
    ENDIF.

    IF xstrlen( lv_source ) < 3 OR lv_source(3) <> cl_abap_char_utilities=>byte_order_mark_utf8.
      RETURN.
    ENDIF.

    IF xstrlen( rv_patch ) < 3 OR rv_patch(3) <> cl_abap_char_utilities=>byte_order_mark_utf8.
      CONCATENATE cl_abap_char_utilities=>byte_order_mark_utf8 rv_patch INTO rv_patch IN BYTE MODE.
    ENDIF.

  ENDMETHOD.


  METHOD without_marker.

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

    rv_patch_binary = restore_bom( zcl_abapgit_convert=>string_to_xstring_utf8( lv_string ) ).

  ENDMETHOD.
ENDCLASS.
