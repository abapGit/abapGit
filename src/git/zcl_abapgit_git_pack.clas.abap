CLASS zcl_abapgit_git_pack DEFINITION
  PUBLIC
  CREATE PUBLIC .

  PUBLIC SECTION.
    TYPES:
      BEGIN OF ty_node,
        chmod TYPE zif_abapgit_git_definitions=>ty_chmod,
        name  TYPE string,
        sha1  TYPE zif_abapgit_git_definitions=>ty_sha1,
      END OF ty_node .
    TYPES:
      ty_nodes_tt TYPE STANDARD TABLE OF ty_node WITH DEFAULT KEY .
    TYPES:
      BEGIN OF ty_commit,
        tree      TYPE zif_abapgit_git_definitions=>ty_sha1,
        parent    TYPE zif_abapgit_git_definitions=>ty_sha1,
        parent2   TYPE zif_abapgit_git_definitions=>ty_sha1,
        author    TYPE string,
        committer TYPE string,
        gpgsig    TYPE string,
        body      TYPE string,
      END OF ty_commit .
    TYPES:
      BEGIN OF ty_tag,
        object       TYPE string,
        type         TYPE string,
        tag          TYPE string,
        tagger_name  TYPE string,
        tagger_email TYPE string,
        message      TYPE string,
        body         TYPE string,
      END OF ty_tag .

    CLASS-METHODS decode
      IMPORTING
        !iv_data          TYPE xstring
      RETURNING
        VALUE(rt_objects) TYPE zif_abapgit_definitions=>ty_objects_tt
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS decode_tree
      IMPORTING
        !iv_data        TYPE xstring
      RETURNING
        VALUE(rt_nodes) TYPE ty_nodes_tt
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS decode_commit
      IMPORTING
        !iv_data         TYPE xstring
      RETURNING
        VALUE(rs_commit) TYPE ty_commit
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS decode_tag
      IMPORTING
        !iv_data      TYPE xstring
      RETURNING
        VALUE(rs_tag) TYPE ty_tag
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS encode
      IMPORTING
        !it_objects    TYPE zif_abapgit_definitions=>ty_objects_tt
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS encode_tree
      IMPORTING
        !it_nodes      TYPE ty_nodes_tt
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS encode_commit
      IMPORTING
        !is_commit     TYPE ty_commit
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS encode_tag
      IMPORTING
        !is_tag        TYPE ty_tag
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception .
  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES ty_zlib TYPE x LENGTH 2 .

    CONSTANTS:
      c_pack_start TYPE x LENGTH 4 VALUE '5041434B' ##NO_TEXT.
    CONSTANTS:
      c_zlib       TYPE ty_zlib VALUE '789C' ##NO_TEXT.
    CONSTANTS:
      c_zlib_hmm   TYPE ty_zlib VALUE '7801' ##NO_TEXT.
    CONSTANTS:                                                    " PACK
      c_version    TYPE x LENGTH 4 VALUE '00000002' ##NO_TEXT.
    CONSTANTS:
      c_tail_zeros TYPE x LENGTH 16 VALUE '00000000000000000000000000000000' ##NO_TEXT.
    CONSTANTS:
      c_tail_ones  TYPE x LENGTH 16 VALUE 'FFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF' ##NO_TEXT.

    CLASS-METHODS sort_tree
      IMPORTING
        !it_nodes       TYPE ty_nodes_tt
      RETURNING
        VALUE(rt_nodes) TYPE ty_nodes_tt .
    CLASS-METHODS get_type
      IMPORTING
        !iv_x          TYPE x
      RETURNING
        VALUE(rv_type) TYPE zif_abapgit_git_definitions=>ty_type
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS get_length
      EXPORTING
        !ev_length TYPE i
      CHANGING
        !cv_data   TYPE xstring .
    CLASS-METHODS type_and_length
      IMPORTING
        !iv_type          TYPE zif_abapgit_git_definitions=>ty_type
        !iv_length        TYPE i
      RETURNING
        VALUE(rv_xstring) TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS zlib_decompress
      CHANGING
        !cv_data         TYPE xstring
        !cv_decompressed TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS decode_pack
      IMPORTING
        !iv_data          TYPE xstring
        !iv_fast          TYPE abap_bool
      RETURNING
        VALUE(rt_objects) TYPE zif_abapgit_definitions=>ty_objects_tt
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS read_object_header
      EXPORTING
        !ev_type      TYPE zif_abapgit_git_definitions=>ty_type
        !ev_expected  TYPE i
        !ev_ref_delta TYPE zif_abapgit_git_definitions=>ty_sha1
        !ev_zlib      TYPE ty_zlib
      CHANGING
        !cv_data      TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS decompress_object
      IMPORTING
        !iv_expected     TYPE i
      CHANGING
        !cv_data         TYPE xstring
        !cv_decompressed TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS decompress_by_header
      IMPORTING
        !iv_expected     TYPE i
        !iv_last         TYPE abap_bool
        !iv_zlib         TYPE ty_zlib DEFAULT c_zlib
        !iv_strict       TYPE abap_bool DEFAULT abap_false
      EXPORTING
        !ev_ok           TYPE abap_bool
      CHANGING
        !cv_data         TYPE xstring
        !cv_decompressed TYPE xstring .
    CLASS-METHODS try_header_at
      IMPORTING
        !iv_zpos         TYPE i
        !iv_expected     TYPE i
        !iv_min          TYPE i
        !iv_strict       TYPE abap_bool
      EXPORTING
        !ev_ok           TYPE abap_bool
        !ev_abort        TYPE abap_bool
      CHANGING
        !cv_data         TYPE xstring
        !cv_decompressed TYPE xstring
        !cv_prev_dec     TYPE i .
    CLASS-METHODS find_zlib_end
      IMPORTING
        !iv_data         TYPE xstring
        !iv_decompressed TYPE xstring
      RETURNING
        VALUE(rv_end)    TYPE i .
    CLASS-METHODS inflates_to
      IMPORTING
        !iv_data         TYPE xstring
        !iv_length       TYPE i
        !iv_tail         TYPE xsequence
        !iv_decompressed TYPE xstring
      RETURNING
        VALUE(rv_equal)  TYPE abap_bool .
    CLASS-METHODS stream_ended_by
      IMPORTING
        !iv_data         TYPE xstring
        !iv_length       TYPE i
        !iv_decompressed TYPE xstring
      RETURNING
        VALUE(rv_ended)  TYPE abap_bool .
ENDCLASS.



CLASS zcl_abapgit_git_pack IMPLEMENTATION.


  METHOD decode.

    rt_objects = decode_pack(
      iv_data = iv_data
      iv_fast = abap_true ).

  ENDMETHOD.


  METHOD decode_pack.

    DATA: lv_data         TYPE xstring,
          lv_pack_len     TYPE i,
          lv_obj_offset   TYPE i,
          lv_prev_offset  TYPE i,
          lv_type         TYPE zif_abapgit_git_definitions=>ty_type,
          lv_zlib         TYPE ty_zlib,
          lv_objects      TYPE i,
          lv_len          TYPE i,
          lv_sha1         TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_ref_delta    TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_decompressed TYPE xstring,
          lv_xstring      TYPE xstring,
          lv_expected     TYPE i,
          ls_object       LIKE LINE OF rt_objects,
          lv_uindex       TYPE i,
          lv_strict       TYPE abap_bool,
          lv_speculative  TYPE abap_bool,
          lv_ok           TYPE abap_bool,
          lx_error        TYPE REF TO zcx_abapgit_exception.


    lv_pack_len = xstrlen( iv_data ).
    lv_data = iv_data.

* header
    IF lv_pack_len < 12.
      zcx_abapgit_exception=>raise( |Unexpected pack header, short reply| ).
    ENDIF.

    IF lv_data(4) <> c_pack_start.
      zcx_abapgit_exception=>raise( |Unexpected pack header, { lv_data(4) }| ).
    ENDIF.
    lv_data = lv_data+4.

* version
    IF lv_data(4) <> c_version.
      zcx_abapgit_exception=>raise( |Version not supported, { lv_data(4) }| ).
    ENDIF.
    lv_data = lv_data+4.

* number of objects
    lv_xstring = lv_data(4).
    lv_objects = zcl_abapgit_convert=>xstring_to_int( lv_xstring ).
    lv_data = lv_data+4.

    lv_uindex = 1.
    lv_strict = abap_false.
    WHILE lv_uindex <= lv_objects.

      " Keep lv_data at refcount 1 so lv_data = lv_data+n stays O(1) in-place;
      " track only an integer offset into iv_data for rare 1-object backtracking.
      lv_obj_offset = lv_pack_len - xstrlen( lv_data ).
      lv_ok = abap_false.

      TRY.
          read_object_header(
            IMPORTING
              ev_type      = lv_type
              ev_expected  = lv_expected
              ev_ref_delta = lv_ref_delta
              ev_zlib      = lv_zlib
            CHANGING
              cv_data      = lv_data ).

          IF iv_fast = abap_true.
            decompress_by_header(
              EXPORTING
                iv_expected     = lv_expected
                iv_last         = boolc( lv_uindex = lv_objects )
                iv_zlib         = lv_zlib
                iv_strict       = lv_strict
              IMPORTING
                ev_ok           = lv_ok
              CHANGING
                cv_data         = lv_data
                cv_decompressed = lv_decompressed ).
          ENDIF.
        CATCH zcx_abapgit_exception INTO lx_error.
          IF lv_speculative = abap_false.
            RAISE EXCEPTION lx_error.
          ENDIF.
          lv_ok = abap_false.
      ENDTRY.

      IF lv_ok = abap_false.
        IF lv_speculative = abap_true.
          " Previous object's unverified fast-path end was wrong; retry it strictly
          DELETE rt_objects INDEX lines( rt_objects ).
          lv_data = iv_data+lv_prev_offset.
          lv_uindex = lv_uindex - 1.
          lv_strict = abap_true.
          lv_speculative = abap_false.
          CONTINUE.
        ENDIF.
        decompress_object(
          EXPORTING
            iv_expected     = lv_expected
          CHANGING
            cv_data         = lv_data
            cv_decompressed = lv_decompressed ).
      ENDIF.

      lv_speculative = boolc( lv_ok = abap_true AND lv_strict = abap_false ).
      lv_prev_offset = lv_obj_offset.
      lv_strict = abap_false.

      CLEAR ls_object.
      ls_object-adler32 = lv_data(4).
      lv_data = lv_data+4. " skip adler checksum

      IF lv_type = zif_abapgit_git_definitions=>c_type-ref_d.
        ls_object-sha1 = lv_ref_delta.
        ls_object-sha1 = to_lower( ls_object-sha1 ).
      ELSE.
        ls_object-sha1 = zcl_abapgit_hash=>sha1(
          iv_type = lv_type
          iv_data = lv_decompressed ).
      ENDIF.
      ls_object-type = lv_type.
      ls_object-data = lv_decompressed.
      ls_object-index = lv_uindex.
      APPEND ls_object TO rt_objects.

      lv_uindex = lv_uindex + 1.
    ENDWHILE.

* check SHA1 at end of pack
    lv_len = xstrlen( iv_data ) - 20.
    IF lv_len < 0.
      zcx_abapgit_exception=>raise( |SHA1 at end of pack doesn't match| ).
    ENDIF.
    lv_xstring = iv_data(lv_len).
    lv_sha1 = zcl_abapgit_hash=>sha1_raw( lv_xstring ).
    IF to_upper( lv_sha1 ) <> lv_data.
      lv_xstring = iv_data+lv_len(20).
      IF iv_fast = abap_true AND to_upper( lv_sha1 ) = lv_xstring.
        rt_objects = decode_pack(
          iv_data = iv_data
          iv_fast = abap_false ).
        RETURN.
      ENDIF.
      zcx_abapgit_exception=>raise( |SHA1 at end of pack doesn't match| ).
    ENDIF.

    zcl_abapgit_git_delta=>decode_deltas( CHANGING ct_objects = rt_objects ).

  ENDMETHOD.


  METHOD read_object_header.

    CONSTANTS: lc_msb  TYPE x LENGTH 1 VALUE '80',
               lc_zero TYPE x LENGTH 1 VALUE '00',
               lc_max4 TYPE x LENGTH 1 VALUE '3F'.

    DATA: lv_x   TYPE x LENGTH 1,
          lv_len TYPE i,
          lv_pos TYPE i.

    CLEAR: ev_type, ev_expected, ev_ref_delta, ev_zlib.

    lv_len = xstrlen( cv_data ).
    IF lv_len < 3.
      zcx_abapgit_exception=>raise( |Unexpected end of pack| ).
    ENDIF.

    lv_x = cv_data(1).
    ev_type = get_type( lv_x ).

    " Guard against varint overflow (> 31 bits) if speculative decode lands on garbage bytes
    WHILE lv_x BIT-AND lc_msb <> lc_zero.
      lv_pos = lv_pos + 1.
      IF lv_pos >= lv_len OR lv_pos > 4.
        zcx_abapgit_exception=>raise( |Invalid object length| ).
      ENDIF.
      lv_x = cv_data+lv_pos(1).
      IF lv_pos = 4 AND lv_x > lc_max4.
        zcx_abapgit_exception=>raise( |Invalid object length| ).
      ENDIF.
    ENDWHILE.

    get_length(
      IMPORTING
        ev_length = ev_expected
      CHANGING
        cv_data   = cv_data ).

    IF ev_type = zif_abapgit_git_definitions=>c_type-ref_d.
      IF xstrlen( cv_data ) < 22.
        zcx_abapgit_exception=>raise( |Unexpected end of pack| ).
      ENDIF.
      ev_ref_delta = cv_data(20).
      cv_data = cv_data+20.
    ENDIF.

    IF xstrlen( cv_data ) < 2.
      zcx_abapgit_exception=>raise( |Unexpected end of pack| ).
    ENDIF.

* strip header, '789C', CMF + FLG
    ev_zlib = cv_data(2).
    IF ev_zlib <> c_zlib AND ev_zlib <> c_zlib_hmm.
      zcx_abapgit_exception=>raise( |Unexpected zlib header| ).
    ENDIF.
    cv_data = cv_data+2.

  ENDMETHOD.


  METHOD decode_commit.

    DATA: lv_string        TYPE string,
          lv_word          TYPE string,
          lv_offset        TYPE i,
          lv_length        TYPE i,
          lv_length_gpgsig TYPE i,
          lv_trash         TYPE string ##NEEDED,
          lt_string        TYPE TABLE OF string.

    FIELD-SYMBOLS: <lv_string> LIKE LINE OF lt_string.


    lv_string = zcl_abapgit_convert=>xstring_to_string_utf8_raw( iv_data ).

    SPLIT lv_string AT cl_abap_char_utilities=>newline INTO TABLE lt_string.

    LOOP AT lt_string ASSIGNING <lv_string>.
      lv_length = strlen( <lv_string> ) + 1.
      lv_string = lv_string+lv_length.

      SPLIT <lv_string> AT space INTO lv_word lv_trash.
      CASE lv_word.
        WHEN 'tree'.
          rs_commit-tree = <lv_string>+5.
        WHEN 'parent'.
          IF rs_commit-parent IS INITIAL.
            rs_commit-parent = <lv_string>+7.
          ELSE.
            rs_commit-parent2 = <lv_string>+7.
          ENDIF.
        WHEN 'author'.
          rs_commit-author = <lv_string>+7.
        WHEN 'committer'.
          rs_commit-committer = <lv_string>+10.
          EXIT. " current loop
        WHEN OTHERS.
          ASSERT 1 = 0.
      ENDCASE.

    ENDLOOP.

    lv_length = strlen( lv_string ).
    IF lv_length >= 6 AND lv_string+0(6) = 'gpgsig'.
      FIND REGEX |-----END PGP SIGNATURE-----[[:space:]]+|
        IN lv_string
        MATCH OFFSET lv_offset
        MATCH LENGTH lv_length ##REGEX_POSIX.
      lv_length = lv_length - 1.
      lv_length_gpgsig = lv_offset + lv_length - 7.
      lv_length = lv_offset + lv_length.
      rs_commit-gpgsig = lv_string+7(lv_length_gpgsig).
      lv_string = lv_string+lv_length.
    ENDIF.

    rs_commit-body = lv_string+1.

    IF rs_commit-author IS INITIAL
        OR rs_commit-committer IS INITIAL
        OR rs_commit-tree IS INITIAL.
      zcx_abapgit_exception=>raise( |multiple parents? not supported| ).
    ENDIF.

  ENDMETHOD.


  METHOD decode_tag.

    DATA: lv_string TYPE string,
          lv_word   TYPE string,
          lv_trash  TYPE string ##NEEDED,
          lt_string TYPE TABLE OF string.

    FIELD-SYMBOLS: <lv_string> LIKE LINE OF lt_string.


    lv_string = zcl_abapgit_convert=>xstring_to_string_utf8_raw( iv_data ).

    SPLIT lv_string AT cl_abap_char_utilities=>newline INTO TABLE lt_string.

    LOOP AT lt_string ASSIGNING <lv_string>.

      SPLIT <lv_string> AT space INTO lv_word lv_trash.

      CASE lv_word.
        WHEN 'object'.
          rs_tag-object = lv_trash.
        WHEN 'type'.
          rs_tag-type = lv_trash.
        WHEN 'tag'.
          rs_tag-tag = lv_trash.
        WHEN 'tagger'.

          FIND FIRST OCCURRENCE OF REGEX `(.*)<(.*)>`
                     IN lv_trash
                     SUBMATCHES rs_tag-tagger_name
                                rs_tag-tagger_email ##REGEX_POSIX.

          rs_tag-tagger_name = condense( rs_tag-tagger_name ).

        WHEN ''.
          " ignore blank lines
          CONTINUE.
        WHEN OTHERS.

          " these are the non empty line which don't start with a key word
          " the first one is the message, the rest are cumulated to the body

          IF rs_tag-message IS INITIAL.
            rs_tag-message = <lv_string>.
          ELSE.

            IF rs_tag-body IS NOT INITIAL.
              rs_tag-body = rs_tag-body && cl_abap_char_utilities=>newline.
            ENDIF.

            rs_tag-body = rs_tag-body && <lv_string>.

          ENDIF.

      ENDCASE.

    ENDLOOP.

  ENDMETHOD.


  METHOD decode_tree.

    CONSTANTS: lc_sha_length TYPE i VALUE 20,
               lc_null       TYPE x VALUE '00'.

    DATA: lv_xstring TYPE xstring,
          lv_chmod   TYPE zif_abapgit_git_definitions=>ty_chmod,
          lv_name    TYPE string,
          lv_string  TYPE string,
          lv_len     TYPE i,
          lv_offset  TYPE i,
          lv_cursor  TYPE i,
          lv_match   TYPE i,
          ls_node    TYPE ty_node.


    DO.
      FIND FIRST OCCURRENCE OF lc_null IN SECTION OFFSET lv_cursor OF iv_data
        IN BYTE MODE MATCH OFFSET lv_match.
      IF sy-subrc <> 0.
        EXIT.
      ENDIF.

      lv_len = lv_match - lv_cursor.
      lv_xstring = iv_data+lv_cursor(lv_len).

      lv_string = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_xstring ).
      SPLIT lv_string AT space INTO lv_chmod lv_name.

      ls_node-chmod = lv_chmod.
      IF ls_node-chmod <> zif_abapgit_git_definitions=>c_chmod-dir
          AND ls_node-chmod <> zif_abapgit_git_definitions=>c_chmod-file
          AND ls_node-chmod <> zif_abapgit_git_definitions=>c_chmod-symbolic_link
          AND ls_node-chmod <> zif_abapgit_git_definitions=>c_chmod-executable
          AND ls_node-chmod <> zif_abapgit_git_definitions=>c_chmod-submodule.
        zcx_abapgit_exception=>raise( |Unknown chmod { ls_node-chmod }| ).
      ENDIF.

      lv_offset = lv_match + 1.
      ls_node-name = lv_name.
      ls_node-sha1 = iv_data+lv_offset(lc_sha_length).
      ls_node-sha1 = to_lower( ls_node-sha1 ).
      APPEND ls_node TO rt_nodes.

      lv_cursor = lv_match + 1 + lc_sha_length.
    ENDDO.

  ENDMETHOD.

  METHOD decompress_by_header.

* Fast path: locate the next object's zlib header (789C/7801) or the 20-byte pack trailer,
* derive candidate stream ends behind the 4-byte Adler-32 checksum, and inflate the
* candidate once with a 16-byte one-bit tail. If a speculative end is wrong (rare all-1s
* EOB or decoy header inside a REF_DELTA SHA-1), the next object fails and decode_pack
* rewinds one object and retries it strictly (falling back to decompress_object if needed).

    CONSTANTS: lc_btype_mask   TYPE x LENGTH 1 VALUE '06',
               lc_btype_stored TYPE x LENGTH 1 VALUE '00',
               lc_btype_res    TYPE x LENGTH 1 VALUE '06',
               lc_ffff         TYPE x LENGTH 2 VALUE 'FFFF'.

    DATA: lv_len      TYPE i,
          lv_limit    TYPE i,
          lv_min      TYPE i,
          lv_search   TYPE i,
          lv_zpos     TYPE i,
          lv_span     TYPE i,
          lv_hdr1     TYPE ty_zlib,
          lv_hdr2     TYPE ty_zlib,
          lv_btype    TYPE x LENGTH 1,
          lv_next     TYPE i,
          lv_len_x    TYPE x LENGTH 2,
          lv_nlen_x   TYPE x LENGTH 2,
          lv_prev_dec TYPE i VALUE -1,
          lv_abort    TYPE abap_bool,
          lv_prefix   TYPE xstring,
          lv_raw      TYPE xstring,
          lv_dec      TYPE i.

    ev_ok = abap_false.
    lv_len = xstrlen( cv_data ).

    IF iv_last = abap_true.
      " Last object: <deflate stream><4-byte Adler-32><20-byte pack SHA-1>
      lv_limit = lv_len - 24.
      IF lv_limit >= 2.
        CONCATENATE cv_data(lv_limit) c_tail_ones INTO lv_prefix IN BYTE MODE.
        TRY.
            cl_abap_gzip=>decompress_binary(
              EXPORTING
                gzip_in     = lv_prefix
              IMPORTING
                raw_out     = lv_raw
                raw_out_len = lv_dec ).
          CATCH cx_sy_compression_error cx_sy_buffer_overflow.
            RETURN.
        ENDTRY.
        IF lv_dec = iv_expected
            AND ( iv_strict = abap_false
                  OR ( inflates_to( iv_data         = cv_data
                                    iv_length       = lv_limit
                                    iv_tail         = c_tail_zeros
                                    iv_decompressed = lv_raw ) = abap_true
                       AND stream_ended_by( iv_data         = cv_data
                                            iv_length       = lv_limit - 1
                                            iv_decompressed = lv_raw ) = abap_false ) ).
          cv_decompressed = lv_raw.
          cv_data = cv_data+lv_limit.
          ev_ok = abap_true.
        ENDIF.
      ENDIF.
      RETURN.
    ENDIF.

    " Search for the current object's zlib header first (packs usually share one level)
    IF iv_zlib = c_zlib_hmm.
      lv_hdr1 = c_zlib_hmm.
      lv_hdr2 = c_zlib.
    ELSE.
      lv_hdr1 = c_zlib.
      lv_hdr2 = c_zlib_hmm.
    ENDIF.

    " RFC 1951 maximum DEFLATE compression ratio is 1032:1; use 1033 conservatively.
    " lv_min is the highest length known to be below the stream end (at least 1).
    lv_min = iv_expected DIV 1033 - 1.
    IF lv_min < 1.
      lv_min = 1.
    ENDIF.
    " Earliest next zlib header is (lv_min + 1) + 4 (Adler-32) + 1 (1-byte header).
    lv_search = lv_min + 6.
    lv_limit = lv_len - 24.

    WHILE lv_search + 2 <= lv_limit.
      lv_zpos = -1.
      lv_span = lv_limit - lv_search.
      FIND FIRST OCCURRENCE OF lv_hdr1 IN SECTION OFFSET lv_search LENGTH lv_span OF cv_data
        IN BYTE MODE MATCH OFFSET lv_zpos.
      IF sy-subrc = 0.
        lv_span = lv_zpos - lv_search.
        IF lv_span >= 2.
          FIND FIRST OCCURRENCE OF lv_hdr2 IN SECTION OFFSET lv_search LENGTH lv_span OF cv_data
            IN BYTE MODE MATCH OFFSET lv_zpos.
        ENDIF.
      ELSE.
        FIND FIRST OCCURRENCE OF lv_hdr2 IN SECTION OFFSET lv_search LENGTH lv_span OF cv_data
          IN BYTE MODE MATCH OFFSET lv_zpos.
      ENDIF.
      IF lv_zpos < 0.
        RETURN.
      ENDIF.

      " Quick RFC 1951 check on the first DEFLATE byte after the candidate zlib header
      " (lv_zpos + 2 <= lv_limit = lv_len - 24 guarantees at least 24 bytes remain)
      lv_next = lv_zpos + 2.
      lv_btype = cv_data+lv_next(1) BIT-AND lc_btype_mask.
      IF lv_btype = lc_btype_res.
        lv_search = lv_zpos + 1.
        CONTINUE.
      ENDIF.
      IF lv_btype = lc_btype_stored.
        lv_next = lv_next + 1.
        lv_len_x = cv_data+lv_next(2).
        lv_next = lv_next + 2.
        lv_nlen_x = cv_data+lv_next(2).
        IF lv_len_x BIT-XOR lv_nlen_x <> lc_ffff.
          lv_search = lv_zpos + 1.
          CONTINUE.
        ENDIF.
      ENDIF.

      try_header_at(
        EXPORTING
          iv_zpos         = lv_zpos
          iv_expected     = iv_expected
          iv_min          = lv_min
          iv_strict       = iv_strict
        IMPORTING
          ev_ok           = ev_ok
          ev_abort        = lv_abort
        CHANGING
          cv_data         = cv_data
          cv_decompressed = cv_decompressed
          cv_prev_dec     = lv_prev_dec ).
      IF ev_ok = abap_true OR lv_abort = abap_true.
        RETURN.
      ENDIF.

      lv_search = lv_zpos + 1.
    ENDWHILE.

  ENDMETHOD.

  METHOD try_header_at.

* Derive candidate stream ends preceding a zlib header at iv_zpos and test them in
* ascending order: first REF_DELTA (20-byte base SHA-1 before iv_zpos, type 112), then
* non-REF_DELTA (varint directly before iv_zpos, type 16..64).

    CONSTANTS: lc_msb       TYPE x LENGTH 1 VALUE '80',
               lc_type_mask TYPE x LENGTH 1 VALUE '70',
               lc_zero      TYPE x LENGTH 1 VALUE '00'.

    DATA: lv_ref     TYPE abap_bool,
          lv_end_pos TYPE i,
          lv_pos     TYPE i,
          lv_prev    TYPE i,
          lv_cand    TYPE i,
          lv_byte    TYPE x LENGTH 1,
          lv_type    TYPE x LENGTH 1,
          lv_prefix  TYPE xstring,
          lv_raw     TYPE xstring,
          lv_dec_len TYPE i.

    ev_ok = abap_false.
    ev_abort = abap_false.

    DO 2 TIMES.
      lv_ref = boolc( sy-index = 1 ).
      IF lv_ref = abap_true.
        lv_end_pos = iv_zpos - 21.
      ELSE.
        lv_end_pos = iv_zpos - 1.
      ENDIF.
      IF lv_end_pos <= iv_min + 4.
        CONTINUE.
      ENDIF.
      lv_byte = cv_data+lv_end_pos(1).
      IF lv_byte BIT-AND lc_msb <> lc_zero.
        CONTINUE.
      ENDIF.

      " Walk back over continuation bytes (MSB=1) so multi-byte headers are tested first
      lv_pos = lv_end_pos.
      WHILE lv_pos > iv_min + 5 AND lv_end_pos - lv_pos < 9.
        lv_prev = lv_pos - 1.
        lv_byte = cv_data+lv_prev(1).
        IF lv_byte BIT-AND lc_msb = lc_zero.
          EXIT.
        ENDIF.
        lv_pos = lv_prev.
      ENDWHILE.

      WHILE lv_pos <= lv_end_pos.
        lv_cand = lv_pos - 4.
        lv_byte = cv_data+lv_pos(1).
        lv_pos = lv_pos + 1.
        lv_type = lv_byte BIT-AND lc_type_mask.
        IF ( lv_ref = abap_true AND lv_type <> 112 )
            OR ( lv_ref = abap_false AND ( lv_type < 16 OR lv_type > 64 ) ).
          CONTINUE.
        ENDIF.

        CONCATENATE cv_data(lv_cand) c_tail_ones INTO lv_prefix IN BYTE MODE.
        TRY.
            cl_abap_gzip=>decompress_binary(
              EXPORTING
                gzip_in     = lv_prefix
              IMPORTING
                raw_out     = lv_raw
                raw_out_len = lv_dec_len ).
            IF lv_dec_len = iv_expected.
              IF iv_strict = abap_false
                  OR ( inflates_to( iv_data         = cv_data
                                    iv_length       = lv_cand
                                    iv_tail         = c_tail_zeros
                                    iv_decompressed = lv_raw ) = abap_true
                       AND stream_ended_by( iv_data         = cv_data
                                            iv_length       = lv_cand - 1
                                            iv_decompressed = lv_raw ) = abap_false ).
                cv_decompressed = lv_raw.
                cv_data = cv_data+lv_cand.
                ev_ok = abap_true.
                RETURN.
              ENDIF.
            ELSEIF lv_dec_len = cv_prev_dec
                AND inflates_to( iv_data         = cv_data
                                 iv_length       = lv_cand
                                 iv_tail         = c_tail_zeros
                                 iv_decompressed = lv_raw ) = abap_true.
              " Stream already ended with a different length; no larger candidate can match
              ev_abort = abap_true.
              RETURN.
            ELSE.
              cv_prev_dec = lv_dec_len.
            ENDIF.
          CATCH cx_sy_compression_error cx_sy_buffer_overflow ##NO_HANDLER.
        ENDTRY.
      ENDWHILE.
    ENDDO.

  ENDMETHOD.

  METHOD decompress_object.

    DATA: lv_decompress_len TYPE i,
          lv_compressed     TYPE xstring,
          lv_compressed_len TYPE i,
          lv_end            TYPE i.

    " Data the kernel cannot decompress takes the fallback below
    TRY.
        cl_abap_gzip=>decompress_binary(
          EXPORTING
            gzip_in     = cv_data
          IMPORTING
            raw_out     = cv_decompressed
            raw_out_len = lv_decompress_len ).
      CATCH cx_sy_compression_error cx_sy_buffer_overflow.
        lv_decompress_len = -1.
    ENDTRY.

    IF lv_decompress_len = iv_expected.
      " The kernel does not tell where the stream ends. If the git server compressed the
      " same way as the kernel, compressing again gives the length.
      cl_abap_gzip=>compress_binary(
        EXPORTING
          raw_in       = cv_decompressed
        IMPORTING
          gzip_out     = lv_compressed
          gzip_out_len = lv_compressed_len ).

      IF xstrlen( cv_data ) > lv_compressed_len AND lv_compressed(lv_compressed_len) = cv_data(lv_compressed_len).
        cv_data = cv_data+lv_compressed_len.
        RETURN.
      ENDIF.

      " Otherwise find the Adler-32 checksum that ends the stream
      lv_end = find_zlib_end(
        iv_data         = cv_data
        iv_decompressed = cv_decompressed ).
      IF lv_end > 0.
        cv_data = cv_data+lv_end.
        RETURN.
      ENDIF.
    ENDIF.

    " Last resort, slow: DEFLATE implemented in ABAP
    " This also fixes issues with TFS 2017 and visualstudio.com Git repos
    zlib_decompress( CHANGING cv_data         = cv_data
                              cv_decompressed = cv_decompressed ).

    IF xstrlen( cv_decompressed ) <> iv_expected.
      zcx_abapgit_exception=>raise( |Decompression failed| ).
    ENDIF.

  ENDMETHOD.


  METHOD encode.

    DATA: lv_sha1          TYPE x LENGTH 20,
          lv_adler32       TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_compressed    TYPE xstring,
          lv_xstring       TYPE xstring,
          li_progress      TYPE REF TO zif_abapgit_progress,
          lv_objects_total TYPE i.

    FIELD-SYMBOLS: <ls_object>  LIKE LINE OF it_objects.


    rv_data = c_pack_start.

    CONCATENATE rv_data c_version INTO rv_data IN BYTE MODE.

    lv_xstring = zcl_abapgit_convert=>int_to_xstring4( lines( it_objects ) ).
    CONCATENATE rv_data lv_xstring INTO rv_data IN BYTE MODE.

    lv_objects_total = lines( it_objects ).

    li_progress = zcl_abapgit_progress=>get_instance( lv_objects_total ).

    LOOP AT it_objects ASSIGNING <ls_object>.
      li_progress->show(
        iv_current = sy-tabix
        iv_text    = |Encoding objects ( { sy-tabix } of { lv_objects_total } )| ).

      lv_xstring = type_and_length(
        iv_type   = <ls_object>-type
        iv_length = xstrlen( <ls_object>-data ) ).
      CONCATENATE rv_data lv_xstring INTO rv_data IN BYTE MODE.

      cl_abap_gzip=>compress_binary(
        EXPORTING
          raw_in   = <ls_object>-data
        IMPORTING
          gzip_out = lv_compressed ).

      CONCATENATE rv_data c_zlib lv_compressed INTO rv_data IN BYTE MODE.

      IF NOT <ls_object>-adler32 IS INITIAL.
        lv_adler32 = <ls_object>-adler32.
      ELSE.
        lv_adler32 = zcl_abapgit_hash=>adler32( <ls_object>-data ).
      ENDIF.
      CONCATENATE rv_data lv_adler32 INTO rv_data IN BYTE MODE.

    ENDLOOP.

    lv_sha1 = to_upper( zcl_abapgit_hash=>sha1_raw( rv_data ) ).
    CONCATENATE rv_data lv_sha1 INTO rv_data IN BYTE MODE.

  ENDMETHOD.


  METHOD encode_commit.

    DATA: lv_string       TYPE string,
          lv_tmp          TYPE string,
          lv_tree_lower   TYPE string,
          lv_parent_lower TYPE string.


    lv_tree_lower = is_commit-tree.
    lv_tree_lower = to_lower( lv_tree_lower ).

    lv_string = ''.

    CONCATENATE 'tree' lv_tree_lower INTO lv_tmp SEPARATED BY space.
    CONCATENATE lv_string lv_tmp cl_abap_char_utilities=>newline INTO lv_string.

    IF NOT is_commit-parent IS INITIAL.
      lv_parent_lower = is_commit-parent.
      lv_parent_lower = to_lower( lv_parent_lower ).

      CONCATENATE 'parent' lv_parent_lower
        INTO lv_tmp SEPARATED BY space.
      CONCATENATE lv_string lv_tmp cl_abap_char_utilities=>newline INTO lv_string.
    ENDIF.

    IF NOT is_commit-parent2 IS INITIAL.
      lv_parent_lower = is_commit-parent2.
      lv_parent_lower = to_lower( lv_parent_lower ).

      CONCATENATE 'parent' lv_parent_lower
        INTO lv_tmp SEPARATED BY space.
      CONCATENATE lv_string lv_tmp cl_abap_char_utilities=>newline INTO lv_string.
    ENDIF.

    CONCATENATE 'author' is_commit-author
      INTO lv_tmp SEPARATED BY space.
    CONCATENATE lv_string lv_tmp cl_abap_char_utilities=>newline INTO lv_string.

    CONCATENATE 'committer' is_commit-committer
      INTO lv_tmp SEPARATED BY space.
    CONCATENATE lv_string lv_tmp cl_abap_char_utilities=>newline INTO lv_string.

    IF NOT is_commit-gpgsig IS INITIAL.
      CONCATENATE 'gpgsig' is_commit-gpgsig
        INTO lv_tmp SEPARATED BY space.
      CONCATENATE lv_string lv_tmp INTO lv_string.
    ENDIF.

    CONCATENATE lv_string cl_abap_char_utilities=>newline is_commit-body INTO lv_string.

    rv_data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_string ).

  ENDMETHOD.


  METHOD encode_tag.

    DATA: lv_string TYPE string,
          lv_time   TYPE zcl_abapgit_git_time=>ty_unixtime.

    lv_time = zcl_abapgit_git_time=>get_unix( ).

    lv_string = |object { is_tag-object }{ cl_abap_char_utilities=>newline }|
             && |type { is_tag-type }{ cl_abap_char_utilities=>newline }|
             && |tag { zcl_abapgit_git_tag=>remove_tag_prefix( is_tag-tag ) }{ cl_abap_char_utilities=>newline }|
             && |tagger { is_tag-tagger_name } <{ is_tag-tagger_email }> { lv_time }|
             && |{ cl_abap_char_utilities=>newline }|
             && |{ cl_abap_char_utilities=>newline }|
             && |{ is_tag-message }|.

    rv_data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_string ).

  ENDMETHOD.


  METHOD encode_tree.

    CONSTANTS: lc_null TYPE x VALUE '00'.

    DATA: lv_string  TYPE string,
          lt_nodes   LIKE it_nodes,
          lv_hex20   TYPE x LENGTH 20,
          lv_xstring TYPE xstring.

    FIELD-SYMBOLS: <ls_node> LIKE LINE OF it_nodes.


    lt_nodes = sort_tree( it_nodes ).

    LOOP AT lt_nodes ASSIGNING <ls_node>.
      ASSERT NOT <ls_node>-chmod IS INITIAL.
      ASSERT NOT <ls_node>-name IS INITIAL.
      ASSERT NOT <ls_node>-sha1 IS INITIAL.

      CONCATENATE <ls_node>-chmod <ls_node>-name INTO lv_string SEPARATED BY space.
      lv_xstring = zcl_abapgit_convert=>string_to_xstring_utf8( lv_string ).

      lv_hex20 = to_upper( <ls_node>-sha1 ).
      CONCATENATE rv_data lv_xstring lc_null lv_hex20 INTO rv_data IN BYTE MODE.
    ENDLOOP.

  ENDMETHOD.


  METHOD find_zlib_end.

* A zlib stream ends with the Adler-32 checksum of the uncompressed data (RFC 1950).
* The same four bytes can also occur inside the compressed data, and can overlap the
* end-of-block code at the real end. A position only counts if the DEFLATE stream ends
* exactly there: it has ended within the bytes in front of it, but not within one byte
* less (see stream_ended_by).
*
* The kernel ignores bytes after the end of the stream. If the checksum at the real end
* is corrupt, a later occurrence lies behind the end; that is detected by the same check
* and the position is rejected.

    DATA: lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_from    TYPE i,
          lv_offset  TYPE i.

    rv_end = -1.
    lv_adler32 = zcl_abapgit_hash=>adler32( iv_decompressed ).

    " The shortest DEFLATE stream has two bytes
    lv_from = 2.
    WHILE lv_from < xstrlen( iv_data ).
      FIND FIRST OCCURRENCE OF lv_adler32 IN SECTION OFFSET lv_from OF iv_data
        IN BYTE MODE MATCH OFFSET lv_offset.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.

      IF stream_ended_by( iv_data         = iv_data
                          iv_length       = lv_offset
                          iv_decompressed = iv_decompressed ) = abap_true.
        IF stream_ended_by( iv_data         = iv_data
                            iv_length       = lv_offset - 1
                            iv_decompressed = iv_decompressed ) = abap_true.
          " Behind the end of the stream, every later position is as well
          RETURN.
        ENDIF.
        rv_end = lv_offset.
        RETURN.
      ENDIF.

      lv_from = lv_offset + 1.
    ENDWHILE.

  ENDMETHOD.


  METHOD get_length.

* https://github.com/git/git/blob/master/Documentation/technical/pack-format.txt

* n-byte sizeN (as long as MSB is set, each 7-bit)
*    size0..sizeN form 4+7+7+..+7 bit integer, size0
*    is the least significant part, and sizeN is the
*    most significant part.

    CONSTANTS: lc_msb  TYPE x LENGTH 1 VALUE '80',  " 10000000 - MSB continuation flag
               lc_low4 TYPE x LENGTH 1 VALUE '0F',  " 00001111 - lower 4 bits mask
               lc_low7 TYPE x LENGTH 1 VALUE '7F',  " 01111111 - lower 7 bits mask
               lc_zero TYPE x LENGTH 1 VALUE '00'.

    DATA: lv_byte     TYPE x LENGTH 1,
          lv_bits     TYPE x LENGTH 1,
          lv_bits_int TYPE i,
          lv_factor   TYPE i.

    lv_byte = cv_data(1).
    cv_data = cv_data+1.

* First byte: lower 4 bits contain the initial length value
    lv_bits = lv_byte BIT-AND lc_low4.
    ev_length = lv_bits.
    lv_factor = 16. " 2^4, first continuation byte shifts by 4

* While MSB is set, continue reading bytes
    WHILE lv_byte BIT-AND lc_msb <> lc_zero.
      IF sy-index > 1.
        lv_factor = lv_factor * 128. " 2^7, each subsequent byte shifts by 7 more bits
      ENDIF.
      IF xstrlen( cv_data ) = 0.
        EXIT.
      ENDIF.
      lv_byte = cv_data(1).
      cv_data = cv_data+1.
* Add the lower 7 bits multiplied by the current factor
      lv_bits = lv_byte BIT-AND lc_low7.
      lv_bits_int = lv_bits.
      ev_length = ev_length + lv_bits_int * lv_factor.
    ENDWHILE.

  ENDMETHOD.


  METHOD get_type.

    CONSTANTS: lc_mask TYPE x VALUE 112.
    DATA: lv_xtype TYPE x.

    lv_xtype = iv_x BIT-AND lc_mask.

    CASE lv_xtype.
      WHEN 16.
        rv_type = zif_abapgit_git_definitions=>c_type-commit.
      WHEN 32.
        rv_type = zif_abapgit_git_definitions=>c_type-tree.
      WHEN 48.
        rv_type = zif_abapgit_git_definitions=>c_type-blob.
      WHEN 64.
        rv_type = zif_abapgit_git_definitions=>c_type-tag.
      WHEN 112.
        rv_type = zif_abapgit_git_definitions=>c_type-ref_d.
      WHEN OTHERS.
        zcx_abapgit_exception=>raise( |Todo, unknown git pack type| ).
    ENDCASE.

  ENDMETHOD.


  METHOD inflates_to.

    DATA: lv_prefix TYPE xstring,
          lv_raw    TYPE xstring.

    CONCATENATE iv_data(iv_length) iv_tail INTO lv_prefix IN BYTE MODE.
    TRY.
        cl_abap_gzip=>decompress_binary(
          EXPORTING
            gzip_in = lv_prefix
          IMPORTING
            raw_out = lv_raw ).
        rv_equal = boolc( lv_raw = iv_decompressed ).
      CATCH cx_sy_compression_error cx_sy_buffer_overflow.
        rv_equal = abap_false.
    ENDTRY.

  ENDMETHOD.


  METHOD stream_ended_by.

* The kernel does not report a truncated stream: a stream cut after its last data byte,
* but before the end-of-block code, still decompresses to all of the data. So the first
* iv_length bytes are decompressed twice, followed once by one bits and once by zero bits.
* If the stream ended within iv_length bytes, both tails are ignored. Otherwise the next
* bit differs between the tails, so at least one of them continues the stream and yields
* more data or an error (another block, invalid block type or code, stored block length).
* One bits go first because fixed Huffman uses all-zero bits for end-of-block.

    rv_ended = abap_false.

    IF inflates_to( iv_data         = iv_data
                    iv_length       = iv_length
                    iv_tail         = c_tail_ones
                    iv_decompressed = iv_decompressed ) = abap_false.
      RETURN.
    ENDIF.

    rv_ended = inflates_to( iv_data         = iv_data
                            iv_length       = iv_length
                            iv_tail         = c_tail_zeros
                            iv_decompressed = iv_decompressed ).

  ENDMETHOD.


  METHOD sort_tree.

    TYPES: BEGIN OF ty_sort,
             sort TYPE string,
             node TYPE ty_node,
           END OF ty_sort.

    DATA: lt_sort TYPE STANDARD TABLE OF ty_sort WITH DEFAULT KEY.

    FIELD-SYMBOLS: <ls_sort> LIKE LINE OF lt_sort,
                   <ls_node> LIKE LINE OF it_nodes.


    LOOP AT it_nodes ASSIGNING <ls_node>.
      APPEND INITIAL LINE TO lt_sort ASSIGNING <ls_sort>.
      IF <ls_node>-chmod = zif_abapgit_git_definitions=>c_chmod-dir.
        CONCATENATE <ls_node>-name '/' INTO <ls_sort>-sort.
      ELSE.
        <ls_sort>-sort = <ls_node>-name.
      ENDIF.
      <ls_sort>-node = <ls_node>.
    ENDLOOP.

* following has to be done, or unpack will fail on server side
    SORT lt_sort BY sort ASCENDING.

    LOOP AT lt_sort ASSIGNING <ls_sort>.
      APPEND <ls_sort>-node TO rt_nodes.
    ENDLOOP.

  ENDMETHOD.


  METHOD type_and_length.

* see http://stefan.saasen.me/articles/git-clone-in-haskell-from-the-bottom-up/#pack_file_objects

    DATA: lv_type   TYPE i,
          lv_length TYPE i,
          lv_hex    TYPE x LENGTH 1.


    CASE iv_type.
      WHEN zif_abapgit_git_definitions=>c_type-commit.
        lv_type = 16.
      WHEN zif_abapgit_git_definitions=>c_type-tree.
        lv_type = 32.
      WHEN zif_abapgit_git_definitions=>c_type-blob.
        lv_type = 48.
      WHEN zif_abapgit_git_definitions=>c_type-tag.
        lv_type = 64.
      WHEN zif_abapgit_git_definitions=>c_type-ref_d.
        lv_type = 112.
      WHEN OTHERS.
        zcx_abapgit_exception=>raise( |Unexpected object type while encoding pack| ).
    ENDCASE.

    lv_length = iv_length.

* first byte
    IF lv_length > 15.
      lv_hex = 128.
    ENDIF.
    lv_hex = lv_hex + lv_type + lv_length MOD 16.
    rv_xstring = lv_hex.
    lv_length = lv_length DIV 16.

* subsequent bytes
    WHILE lv_length >= 128.
      lv_hex = 128 + lv_length MOD 128.
      CONCATENATE rv_xstring lv_hex INTO rv_xstring IN BYTE MODE.
      lv_length = lv_length DIV 128.
    ENDWHILE.

* last byte
    IF lv_length > 0.
      lv_hex = lv_length.
      CONCATENATE rv_xstring lv_hex INTO rv_xstring IN BYTE MODE.
    ENDIF.

  ENDMETHOD.


  METHOD zlib_decompress.

    DATA: ls_data           TYPE zcl_abapgit_zlib=>ty_decompress,
          lv_compressed_len TYPE i,
          lv_adler32        TYPE zif_abapgit_git_definitions=>ty_adler32.


    ls_data = zcl_abapgit_zlib=>decompress( cv_data ).
    lv_compressed_len = ls_data-compressed_len.
    cv_decompressed = ls_data-raw.

    IF lv_compressed_len IS INITIAL.
      zcx_abapgit_exception=>raise( |Decompression failed :o/| ).
    ENDIF.

    cv_data = cv_data+lv_compressed_len.

    lv_adler32 = zcl_abapgit_hash=>adler32( cv_decompressed ).
    IF cv_data(4) <> lv_adler32.
      cv_data = cv_data+1.
    ENDIF.
    IF cv_data(4) <> lv_adler32.
      cv_data = cv_data+1.
    ENDIF.
    IF cv_data(4) <> lv_adler32.
      zcx_abapgit_exception=>raise( |Wrong Adler checksum| ).
    ENDIF.
  ENDMETHOD.
ENDCLASS.
