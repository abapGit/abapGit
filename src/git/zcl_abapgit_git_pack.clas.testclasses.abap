CLASS ltcl_progress_double DEFINITION CREATE PUBLIC FOR TESTING.

  PUBLIC SECTION.
    INTERFACES zif_abapgit_progress.
  PROTECTED SECTION.
  PRIVATE SECTION.

ENDCLASS.

CLASS ltcl_progress_double IMPLEMENTATION.

  METHOD zif_abapgit_progress~set_total.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_progress~show.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_progress~off.
    RETURN.
  ENDMETHOD.

ENDCLASS.

CLASS ltcl_tree DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      test01 FOR TESTING RAISING zcx_abapgit_exception,
      test02 FOR TESTING RAISING zcx_abapgit_exception,
      test03 FOR TESTING RAISING zcx_abapgit_exception.

ENDCLASS.

CLASS ltcl_tree IMPLEMENTATION.

  METHOD test01.

    DATA: lt_nodes  TYPE zcl_abapgit_git_pack=>ty_nodes_tt,
          ls_node   LIKE LINE OF lt_nodes,
          lv_data   TYPE xstring,
          lt_result TYPE zcl_abapgit_git_pack=>ty_nodes_tt.

    CLEAR ls_node.
    ls_node-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    ls_node-name = 'foobar.txt'.
    ls_node-sha1 = '5f46cb3c4b7f0b3600b64f744cde614a283a88dc'.
    APPEND ls_node TO lt_nodes.

    lv_data = zcl_abapgit_git_pack=>encode_tree( lt_nodes ).
    lt_result = zcl_abapgit_git_pack=>decode_tree( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = lt_nodes
        act = lt_result ).

  ENDMETHOD.

  METHOD test02.

    DATA: lt_nodes  TYPE zcl_abapgit_git_pack=>ty_nodes_tt,
          ls_node   LIKE LINE OF lt_nodes,
          lv_data   TYPE xstring,
          lt_result TYPE zcl_abapgit_git_pack=>ty_nodes_tt.

    CLEAR ls_node.
    ls_node-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    ls_node-name = 'foobar.txt'.
    ls_node-sha1 = '5f46cb3c4b7f0b3600b64f744cde614a283a88dc'.
    APPEND ls_node TO lt_nodes.

    CLEAR ls_node.
    ls_node-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    ls_node-name = 'something.md'.
    ls_node-sha1 = '1236cb3c4b7f0b3600b64f744cde614a283a88dc'.
    APPEND ls_node TO lt_nodes.

    lv_data = zcl_abapgit_git_pack=>encode_tree( lt_nodes ).
    lt_result = zcl_abapgit_git_pack=>decode_tree( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = lt_nodes
        act = lt_result ).

  ENDMETHOD.

  METHOD test03.

    DATA: lt_nodes  TYPE zcl_abapgit_git_pack=>ty_nodes_tt,
          ls_node   LIKE LINE OF lt_nodes,
          lv_data   TYPE xstring,
          lt_result TYPE zcl_abapgit_git_pack=>ty_nodes_tt.

    CLEAR ls_node.
    ls_node-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    ls_node-name = 'foobar.txt'.
    ls_node-sha1 = '0000003c4b7f0b3600b64f744cde614a28000000'.
    APPEND ls_node TO lt_nodes.

    lv_data = zcl_abapgit_git_pack=>encode_tree( lt_nodes ).
    lt_result = zcl_abapgit_git_pack=>decode_tree( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = lt_nodes
        act = lt_result ).

  ENDMETHOD.

ENDCLASS.


CLASS ltcl_type_and_length DEFINITION DEFERRED.
CLASS zcl_abapgit_git_pack DEFINITION LOCAL FRIENDS ltcl_type_and_length.

CLASS ltcl_type_and_length DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      test
        IMPORTING
          iv_length   TYPE i
          iv_type     TYPE zif_abapgit_git_definitions=>ty_type DEFAULT zif_abapgit_git_definitions=>c_type-commit
          iv_expected TYPE xstring
        RAISING
          zcx_abapgit_exception,
      type_and_length_0 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_1 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_10 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_15 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_16 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_17 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_100 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_128 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_2047 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_2048 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_90000 FOR TESTING RAISING zcx_abapgit_exception,
      type_and_length_1000000 FOR TESTING RAISING zcx_abapgit_exception.

ENDCLASS.

CLASS ltcl_type_and_length IMPLEMENTATION.

  METHOD test.

    DATA: lv_result TYPE xstring.

    lv_result = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = iv_type
      iv_length = iv_length ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_result
      exp = iv_expected ).

  ENDMETHOD.

  METHOD type_and_length_100.

    test( iv_length   = 100
          iv_expected = '9406' ).

  ENDMETHOD.

  METHOD type_and_length_2047.

    test( iv_length   = 2047
          iv_expected = '9F7F' ).

  ENDMETHOD.

  METHOD type_and_length_2048.

    test( iv_length   = 2048
          iv_expected = '908001' ).

  ENDMETHOD.

  METHOD type_and_length_90000.

    test( iv_length   = 90000
          iv_type     = zif_abapgit_git_definitions=>c_type-blob
          iv_expected = 'B0F92B' ).

  ENDMETHOD.

  METHOD type_and_length_10.

    test( iv_length   = 10
          iv_expected = '1A' ).

  ENDMETHOD.

  METHOD type_and_length_1000000.

    test( iv_length   = 1000000
          iv_expected = '90A4E803' ).

  ENDMETHOD.

  METHOD type_and_length_0.

    test( iv_length   = 0
          iv_expected = '10' ).

  ENDMETHOD.

  METHOD type_and_length_128.

    test( iv_length   = 128
          iv_expected = '9008' ).

  ENDMETHOD.

  METHOD type_and_length_1.

    test( iv_length   = 1
          iv_expected = '11' ).

  ENDMETHOD.

  METHOD type_and_length_15.

    test( iv_length   = 15
          iv_expected = '1F' ).

  ENDMETHOD.

  METHOD type_and_length_16.

    test( iv_length   = 16
          iv_expected = '9001' ).

  ENDMETHOD.

  METHOD type_and_length_17.

    test( iv_length   = 17
          iv_expected = '9101' ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_pack DEFINITION DEFERRED.
CLASS zcl_abapgit_git_pack DEFINITION LOCAL FRIENDS ltcl_pack.

CLASS ltcl_pack DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.

    CONSTANTS: c_sha TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE '5f46cb3c4b7f0b3600b64f744cde614a283a88dc'.

    METHODS setup.

    METHODS:
      commit FOR TESTING
        RAISING zcx_abapgit_exception,
      commit_newline FOR TESTING
        RAISING zcx_abapgit_exception,
      signed_commit FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_short FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_long FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_multiple FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_foreign_zlib FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_wrong_length FOR TESTING
        RAISING zcx_abapgit_exception,
      zlib_end_false_hit FOR TESTING
        RAISING zcx_abapgit_exception,
      zlib_end_corrupt_checksum FOR TESTING
        RAISING zcx_abapgit_exception,
      zlib_end_corrupt_adjacent FOR TESTING
        RAISING zcx_abapgit_exception,
      zlib_end_corrupt_short FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_checksum_overlaps_eob FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_two_tails_same_data FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_two_tails_wrong_data FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_foreign_zlib_two FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_embedded_zlib_header FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_stored_blocks FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_mixed_zlib_headers FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_ref_delta_zlib_in_sha FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_embedded_stream FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_multi_eob FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_multi_two_tails FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_multi_adler_msb FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_large_embedded_789c FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_large_next_object FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_zlib_in_base_sha FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_zlib_in_trailer FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_mixed_zlib_in_data FOR TESTING
        RAISING zcx_abapgit_exception,
      pack_eob_before_ref_delta FOR TESTING
        RAISING zcx_abapgit_exception,
      next_object_corrupt_empty FOR TESTING
        RAISING zcx_abapgit_exception,
      next_object_behind_end FOR TESTING
        RAISING zcx_abapgit_exception,
      sort_tree1 FOR TESTING,
      sort_tree2 FOR TESTING.

    METHODS:
      object_blob
        IMPORTING iv_data          TYPE xstring
        RETURNING VALUE(rs_object) TYPE zif_abapgit_definitions=>ty_object
        RAISING   zcx_abapgit_exception,
      stored_deflate
        IMPORTING iv_data          TYPE xstring
        RETURNING VALUE(rv_stream) TYPE xstring,
      append_stored_blob
        IMPORTING iv_data         TYPE xstring
                  iv_zlib         TYPE xsequence DEFAULT '789C'
                  iv_prefix_fixed TYPE abap_bool DEFAULT abap_false
        CHANGING  cv_pack         TYPE xstring
                  ct_objects      TYPE zif_abapgit_definitions=>ty_objects_tt
        RAISING   zcx_abapgit_exception,
      append_ref_delta
        IMPORTING iv_base   TYPE xstring
                  iv_zlib   TYPE xsequence DEFAULT '789C'
                  iv_target TYPE xstring
        CHANGING  cv_pack   TYPE xstring
        RAISING   zcx_abapgit_exception,
      finalize_pack
        CHANGING cv_pack TYPE xstring
        RAISING  zcx_abapgit_exception.

ENDCLASS.


CLASS ltcl_pack IMPLEMENTATION.

  METHOD setup.
    DATA lo_progress_double TYPE REF TO ltcl_progress_double.
    CREATE OBJECT lo_progress_double TYPE ltcl_progress_double.

    zcl_abapgit_progress=>set_instance( lo_progress_double ).
  ENDMETHOD.

  METHOD pack_two_tails_same_data.

    " Crafted dynamic-Huffman stream: literal a has the code 0, length 4 the code 111 and
    " distance 2 the code 1. The data ends with 64 literals a (eight 00 bytes) before the
    " end-of-block code. Cut in front of those bytes, the zero tail gives 64 literals a and
    " the one tail 16 copies of length 4: both give all 131 bytes. The end is at 48.
    CONSTANTS: lc_pack1 TYPE x LENGTH 44
                 VALUE '5041434B0000000200000001B308789C15C10109000000C3A0ACBE7F8871DDB66DDBB66DDBB66DDBB66DDBB6',
               lc_pack2 TYPE x LENGTH 44
                 VALUE '6DDBB66DDBB66DDBB66D1B000000000000000001E66031E53BED7DF7E955067AB0355CBBF10E5EE7644361A7'.

    DATA: lv_pack   TYPE xstring,
          lt_result TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result LIKE LINE OF lt_result.

    CONCATENATE lc_pack1 lc_pack2 INTO lv_pack IN BYTE MODE.
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = 1
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = '18608636db760a3ee9a39ecb2138558f7879110c'
      act = ls_result-sha1 ).

  ENDMETHOD.

  METHOD pack_two_tails_wrong_data.

    " Two blobs. If the first DEFLATE stream is cut at byte 39, zero bits and one bits behind
    " the cut both supply the missing a's: right size, wrong contents. The byte 77 behind this
    " cut looks like the REF_DELTA header of the second blob, but the cut must not be accepted.
    CONSTANTS: lc_pack1 TYPE x LENGTH 40
                 VALUE '5041434B0000000200000002B30C789C15C10109000000C3A0ACBE7F8871DDB66DDBB66DDBB66DDB',
               lc_pack2 TYPE x LENGTH 40
                 VALUE 'B66DDBB66DDBB66DDBB66DDBB66D1B0000000077DBB66DDB0600000000000000000001788E4A3137',
               lc_pack3 TYPE x LENGTH 35
                 VALUE '789C4B4C4A4E494D4B07000ADB02BD34A0E5A22CE690053CB2816E8DCCB72866D661E7'.

    DATA: lv_pack   TYPE xstring,
          lt_result TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result LIKE LINE OF lt_result.

    CONCATENATE lc_pack1 lc_pack2 lc_pack3 INTO lv_pack IN BYTE MODE.
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = '2796bcbb0db93519820ff42c37feb3ba7d2b95bb'
      act = ls_result-sha1 ).
    READ TABLE lt_result INTO ls_result INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      exp = 'dda6eb4b7b86af8aea969498003937b7c8aa46be'
      act = ls_result-sha1 ).

  ENDMETHOD.

  METHOD append_stored_blob.

    CONSTANTS lc_mixed TYPE x LENGTH 2 VALUE '0204'.

    DATA: ls_object  LIKE LINE OF ct_objects,
          lv_header  TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_stream  TYPE xstring.

    ls_object = object_blob( iv_data ).
    ls_object-index = lines( ct_objects ) + 1.
    APPEND ls_object TO ct_objects.

    lv_header = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = zif_abapgit_git_definitions=>c_type-blob
      iv_length = xstrlen( iv_data ) ).
    lv_adler32 = zcl_abapgit_hash=>adler32( iv_data ).
    lv_stream = stored_deflate( iv_data ).
    IF iv_prefix_fixed = abap_true.
      " Prefix a single stored block with an empty fixed-Huffman block
      ASSERT xstrlen( iv_data ) <= 65535.
      CONCATENATE lc_mixed lv_stream+1 INTO lv_stream IN BYTE MODE.
    ENDIF.
    CONCATENATE cv_pack lv_header iv_zlib lv_stream lv_adler32 INTO cv_pack IN BYTE MODE.

  ENDMETHOD.

  METHOD finalize_pack.

    DATA: lv_sha1    TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_trailer TYPE xstring.

    lv_sha1 = to_upper( zcl_abapgit_hash=>sha1_raw( cv_pack ) ).
    lv_trailer = lv_sha1.
    CONCATENATE cv_pack lv_trailer INTO cv_pack IN BYTE MODE.

  ENDMETHOD.

  METHOD pack_foreign_zlib_two.

    " Two objects in foreign zlib: the end of the first one is checked against the next object
    CONSTANTS lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring.

    lv_pack = lc_pack_header.

    DO 2 TIMES.
      lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( |Object { sy-index } in another zlib, abapGit| ).
      append_stored_blob(
        EXPORTING
          iv_data    = lv_data
        CHANGING
          cv_pack    = lv_pack
          ct_objects = lt_objects ).
    ENDDO.

    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_embedded_zlib_header.

    " Stored DEFLATE blob whose raw bytes literally contain valid-looking object headers
    " followed by 789C and 7801. The header scan must skip these false hits inside the stream.
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_decoy       TYPE x LENGTH 16 VALUE '0102030435789C0001020304B5017801'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring.

    lv_pack = lc_pack_header.

    CONCATENATE lc_decoy lc_decoy INTO lv_data IN BYTE MODE.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Second object after decoy headers' ).
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).

    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_stored_blocks.

    " Force stored_deflate to split the payload at the 65535-byte block limit.
    CONSTANTS: lc_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_chunk  TYPE x LENGTH 16384 VALUE '31789C'.

    DATA: lv_pack    TYPE xstring,
          lv_data    TYPE xstring,
          lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  LIKE lt_objects.

    lv_pack = lc_header.
    CONCATENATE lc_chunk lc_chunk lc_chunk lc_chunk INTO lv_data IN BYTE MODE.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    CLEAR lv_data.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_mixed_zlib_headers.

    " Three objects alternating 7801 and 789C zlib headers: the header scan must find
    " 7801 before a later 789C and vice versa.
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000003',
               lc_zlib_9c     TYPE x LENGTH 2  VALUE '789C',
               lc_zlib_01     TYPE x LENGTH 2  VALUE '7801'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring,
          lv_zlib    TYPE x LENGTH 2.

    lv_pack = lc_pack_header.

    DO 3 TIMES.
      lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( |Mixed zlib header object { sy-index }| ).
      IF sy-index = 2.
        lv_zlib = lc_zlib_01.
      ELSE.
        lv_zlib = lc_zlib_9c.
      ENDIF.
      append_stored_blob(
        EXPORTING
          iv_data         = lv_data
          iv_zlib         = lv_zlib
          iv_prefix_fixed = abap_true
        CHANGING
          cv_pack         = lv_pack
          ct_objects      = lt_objects ).
    ENDDO.

    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_ref_delta_zlib_in_sha.

    " Object 1 ('decoy-17714') has SHA-1 06bd4295785a1779025926789c2587e4f32ef864, which
    " contains a decoy non-REF_DELTA header + zlib header + valid BTYPE (26 789C 25).
    " The DEFLATE stream already ended before this candidate.
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_zlib        TYPE x LENGTH 2  VALUE '789C',
               lc_delta_ins   TYPE x LENGTH 3  VALUE '0B0505'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result  LIKE LINE OF lt_result,
          lv_base    TYPE xstring,
          lv_base_x  TYPE x LENGTH 20,
          lv_delta   TYPE xstring,
          lv_target  TYPE xstring,
          lv_pack    TYPE xstring,
          lv_header  TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_sha1    TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_stream  TYPE xstring.

    lv_base = zcl_abapgit_convert=>string_to_xstring_utf8( 'decoy-17714' ).
    lv_target = zcl_abapgit_convert=>string_to_xstring_utf8( 'world' ).
    lv_sha1 = zcl_abapgit_hash=>sha1_blob( lv_base ).
    cl_abap_unit_assert=>assert_equals(
      exp = '06bd4295785a1779025926789c2587e4f32ef864'
      act = lv_sha1 ).
    lv_base_x = to_upper( lv_sha1 ).

    CONCATENATE lc_delta_ins lv_target INTO lv_delta IN BYTE MODE.
    lv_pack = lc_pack_header.
    append_stored_blob(
      EXPORTING
        iv_data         = lv_base
        iv_prefix_fixed = abap_true
      CHANGING
        cv_pack         = lv_pack
        ct_objects      = lt_objects ).

    lv_header = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = zif_abapgit_git_definitions=>c_type-ref_d
      iv_length = xstrlen( lv_delta ) ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_delta ).
    lv_stream = stored_deflate( lv_delta ).
    CONCATENATE lv_pack lv_header lv_base_x lc_zlib lv_stream lv_adler32 INTO lv_pack IN BYTE MODE.

    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = lv_base
      act = ls_result-data ).
    READ TABLE lt_result INTO ls_result INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      exp = lv_target
      act = ls_result-data ).

  ENDMETHOD.

  METHOD pack_embedded_stream.

    " The stored payload contains a complete fake blob header and DEFLATE stream for X.
    " Padding a short prefix with FF also produces the declared length of the first blob.
    CONSTANTS: lc_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_first  TYPE x LENGTH 13 VALUE '6162630000000031789C8B0000',
               lc_second TYPE x LENGTH 1 VALUE '59'.

    DATA: lv_pack    TYPE xstring,
          lv_data    TYPE xstring,
          lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  LIKE lt_objects.

    lv_pack = lc_header.
    lv_data = lc_first.
    append_stored_blob(
      EXPORTING
        iv_data         = lv_data
        iv_prefix_fixed = abap_true
      CHANGING
        cv_pack         = lv_pack
        ct_objects      = lt_objects ).
    lv_data = lc_second.
    append_stored_blob(
      EXPORTING iv_data    = lv_data
      CHANGING  cv_pack    = lv_pack
                ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_multi_eob.

    CONSTANTS: lc_pack_two TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_zlib_01  TYPE x LENGTH 2  VALUE '7801',
               lc_eob_obj  TYPE x LENGTH 48
                 VALUE 'B82578010B63A00310543276094D2BE790D4B2F689CDAB17503472A683AD082B18114C3AB2FCFE8F5CB0020000000000'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result  LIKE LINE OF lt_result,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring.

    " 7801-only pack with EOB-only last byte on Object 1
    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Second 7801 object' ).
    CONCATENATE lc_pack_two lc_eob_obj INTO lv_pack IN BYTE MODE.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
        iv_zlib    = lc_zlib_01
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = 600
      act = xstrlen( ls_result-data ) ).
    READ TABLE lt_result INTO ls_result INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      exp = lv_data
      act = ls_result-data ).

  ENDMETHOD.

  METHOD pack_multi_two_tails.

    CONSTANTS: lc_pack_two TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_two_obj1 TYPE x LENGTH 32
                 VALUE 'B308789C15C10109000000C3A0ACBE7F8871DDB66DDBB66DDBB66DDBB66DDBB6',
               lc_two_obj2 TYPE x LENGTH 24
                 VALUE '6DDBB66DDBB66DDBB66D1B000000000000000001E66031E5'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result  LIKE LINE OF lt_result,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring.

    " pack_two_tails_same_data stream as Object 1 of a 2-object pack
    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Second object after two-tails' ).
    CONCATENATE lc_pack_two lc_two_obj1 lc_two_obj2 INTO lv_pack IN BYTE MODE.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = '18608636db760a3ee9a39ecb2138558f7879110c'
      act = ls_result-sha1 ).
    READ TABLE lt_result INTO ls_result INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      exp = lv_data
      act = ls_result-data ).

  ENDMETHOD.

  METHOD pack_large_embedded_789c.

    CONSTANTS: lc_header     TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_zlib       TYPE x LENGTH 2  VALUE '789C',
               lc_mixed_cont TYPE x LENGTH 2  VALUE '0200',
               lc_decoy      TYPE x LENGTH 3  VALUE '20789C',
               lc_second     TYPE x LENGTH 6  VALUE '414243444546'.

    DATA: lv_pack    TYPE xstring,
          lv_chunk   TYPE xstring,
          lv_data    TYPE xstring,
          lv_header  TYPE xstring,
          lv_stream  TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lt_chunks  TYPE STANDARD TABLE OF xstring WITH DEFAULT KEY,
          lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_object  LIKE LINE OF lt_objects,
          lt_result  LIKE lt_objects.

    lv_chunk = lc_decoy.
    DO 24000 TIMES. " 72000 bytes (> 65536) containing repeated 20 78 9C
      APPEND lv_chunk TO lt_chunks.
    ENDDO.
    CONCATENATE LINES OF lt_chunks INTO lv_data IN BYTE MODE.

    lv_pack = lc_header.
    ls_object = object_blob( lv_data ).
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.
    lv_header = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = zif_abapgit_git_definitions=>c_type-blob
      iv_length = xstrlen( lv_data ) ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    lv_stream = stored_deflate( lv_data ).
    CONCATENATE lc_mixed_cont lv_stream+1 INTO lv_stream IN BYTE MODE.
    CONCATENATE lv_pack lv_header lc_zlib lv_stream lv_adler32 INTO lv_pack IN BYTE MODE.

    lv_data = lc_second.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_large_next_object.

    " The second object is larger than the part used to decompress the next object
    CONSTANTS: lc_header TYPE x LENGTH 12 VALUE '5041434B0000000200000003',
               lc_small  TYPE x LENGTH 3 VALUE '616263',
               lc_chunk  TYPE x LENGTH 30000 VALUE '31'.

    DATA: lv_pack    TYPE xstring,
          lv_small   TYPE xstring,
          lv_large   TYPE xstring,
          lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  LIKE lt_objects.

    lv_pack = lc_header.
    lv_small = lc_small.
    DO 10 TIMES.
      CONCATENATE lv_large lc_chunk INTO lv_large IN BYTE MODE.
    ENDDO.

    append_stored_blob(
      EXPORTING
        iv_data    = lv_small
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    append_stored_blob(
      EXPORTING
        iv_data    = lv_large
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    append_stored_blob(
      EXPORTING
        iv_data    = lv_small
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD append_ref_delta.

    " The delta copies nothing from the base object and inserts iv_target
    DATA: lv_base_len   TYPE x LENGTH 1,
          lv_target_len TYPE x LENGTH 1,
          lv_base_sha1  TYPE x LENGTH 20,
          lv_delta      TYPE xstring,
          lv_header     TYPE xstring,
          lv_stream     TYPE xstring,
          lv_adler32    TYPE zif_abapgit_git_definitions=>ty_adler32.

    ASSERT xstrlen( iv_base ) < 128 AND xstrlen( iv_target ) < 128.
    lv_base_len = xstrlen( iv_base ).
    lv_target_len = xstrlen( iv_target ).
    CONCATENATE lv_base_len lv_target_len lv_target_len iv_target INTO lv_delta IN BYTE MODE.

    lv_header = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = zif_abapgit_git_definitions=>c_type-ref_d
      iv_length = xstrlen( lv_delta ) ).
    lv_base_sha1 = to_upper( zcl_abapgit_hash=>sha1_blob( iv_base ) ).
    lv_stream = stored_deflate( lv_delta ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_delta ).
    CONCATENATE cv_pack lv_header lv_base_sha1 iv_zlib lv_stream lv_adler32 INTO cv_pack IN BYTE MODE.

  ENDMETHOD.

  METHOD pack_zlib_in_base_sha.

    " The SHA-1 of the base object is 8830789C82CE..., so the bytes 30789C right behind the end
    " of the first object look like the header of an empty blob. The data behind them is not a
    " DEFLATE stream.
    CONSTANTS lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result  LIKE LINE OF lt_result,
          lv_base    TYPE xstring,
          lv_target  TYPE xstring,
          lv_pack    TYPE xstring.

    lv_base = zcl_abapgit_convert=>string_to_xstring_utf8( 'poc1-17521' ).
    lv_target = zcl_abapgit_convert=>string_to_xstring_utf8( 'world' ).
    cl_abap_unit_assert=>assert_equals(
      exp = '8830789c82ce4fea8d9839b2b98ceb5865f960a9'
      act = zcl_abapgit_hash=>sha1_blob( lv_base ) ).

    lv_pack = lc_pack_header.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_base
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    append_ref_delta(
      EXPORTING
        iv_base   = lv_base
        iv_target = lv_target
      CHANGING
        cv_pack   = lv_pack ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = lv_base
      act = ls_result-data ).
    READ TABLE lt_result INTO ls_result INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      exp = lv_target
      act = ls_result-data ).

  ENDMETHOD.

  METHOD pack_zlib_in_trailer.

    " The SHA-1 at the end of the pack contains 30789C, which looks like the header of an empty
    " blob: close to its start for the first pack, in its last three bytes for the second one
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000001',
               lc_decoy       TYPE x LENGTH 3 VALUE '30789C'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_blobs   TYPE string_table,
          lv_blob    TYPE string,
          lv_offset  TYPE i,
          lv_trailer TYPE xstring,
          lv_pack    TYPE xstring.

    APPEND 'trailer-266032' TO lt_blobs.
    APPEND 'trailer-131368' TO lt_blobs.

    LOOP AT lt_blobs INTO lv_blob.
      CLEAR lt_objects.
      lv_pack = lc_pack_header.
      append_stored_blob(
        EXPORTING
          iv_data    = zcl_abapgit_convert=>string_to_xstring_utf8( lv_blob )
        CHANGING
          cv_pack    = lv_pack
          ct_objects = lt_objects ).
      finalize_pack( CHANGING cv_pack = lv_pack ).

      lv_offset = xstrlen( lv_pack ) - 20.
      lv_trailer = lv_pack+lv_offset(20).
      FIND FIRST OCCURRENCE OF lc_decoy IN lv_trailer IN BYTE MODE.
      cl_abap_unit_assert=>assert_subrc( ).

      lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
      cl_abap_unit_assert=>assert_equals(
        exp = lt_objects
        act = lt_result ).
    ENDLOOP.

  ENDMETHOD.

  METHOD pack_mixed_zlib_in_data.

    " The second object has another zlib header, so it is missed. Its data starts with bytes
    " that look like the header of an empty tree and an invalid DEFLATE stream.
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_zlib_01     TYPE x LENGTH 2 VALUE '7801',
               lc_first       TYPE x LENGTH 3 VALUE '616263',
               lc_second      TYPE x LENGTH 7 VALUE '20789CFFFFFFFF'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring.

    lv_pack = lc_pack_header.
    lv_data = lc_first.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    lv_data = lc_second.
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
        iv_zlib    = lc_zlib_01
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_eob_before_ref_delta.

    " The first DEFLATE stream ends with a byte 00 that only holds the end-of-block code, and
    " its Adler-32 is 00000000. The pack header of the REF_DELTA (78) and the SHA-1 of its base
    " object (016A17...) form a zlib header. The 00 in front of it looks like a pack header, but
    " then the first stream would end one byte early.
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000003',
               lc_zlib_01     TYPE x LENGTH 2 VALUE '7801',
               lc_eob_obj     TYPE x LENGTH 48
                 VALUE 'B82578010B63A00310543276094D2BE790D4B2F689CDAB17503472A683AD082B18114C3AB2FCFE8F5CB0020000000000'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result  LIKE LINE OF lt_result,
          lv_base    TYPE xstring,
          lv_target  TYPE xstring,
          lv_pack    TYPE xstring.

    lv_base = zcl_abapgit_convert=>string_to_xstring_utf8( 'poc4-38' ).
    lv_target = zcl_abapgit_convert=>string_to_xstring_utf8( 'world' ).
    cl_abap_unit_assert=>assert_equals(
      exp = '016a17f286a634f9794c944122f83416aaf51987'
      act = zcl_abapgit_hash=>sha1_blob( lv_base ) ).

    CONCATENATE lc_pack_header lc_eob_obj INTO lv_pack IN BYTE MODE.
    append_ref_delta(
      EXPORTING
        iv_base   = lv_base
        iv_zlib   = lc_zlib_01
        iv_target = lv_target
      CHANGING
        cv_pack   = lv_pack ).
    append_stored_blob(
      EXPORTING
        iv_data    = lv_base
        iv_zlib    = lc_zlib_01
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = 3
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = 600
      act = xstrlen( ls_result-data ) ).
    READ TABLE lt_result TRANSPORTING NO FIELDS WITH KEY data = lv_target.
    cl_abap_unit_assert=>assert_subrc( ).

  ENDMETHOD.

  METHOD next_object_corrupt_empty.

    " Object of size 0 with an invalid DEFLATE stream (FFFF), followed by the blob abc.
    " The failed decompression must not count as an empty result.
    CONSTANTS: lc_zlib TYPE x LENGTH 2 VALUE '789C',
               lc_data TYPE x LENGTH 21 VALUE 'FFFF0000000133789C010300FCFF616263024D0127'.

    DATA: lv_data TYPE xstring,
          lv_end  TYPE i.

    lv_data = lc_data.
    zcl_abapgit_git_pack=>find_end_by_next_object(
      EXPORTING
        iv_data     = lv_data
        iv_zlib     = lc_zlib
        iv_expected = 0
      IMPORTING
        ev_end      = lv_end ).

    cl_abap_unit_assert=>assert_equals(
      exp = -1
      act = lv_end ).

  ENDMETHOD.

  METHOD next_object_behind_end.

    " DEFLATE stream of abc (5 bytes) and its Adler-32, then a REF_DELTA. The SHA-1 of its base
    " object starts with AA30789C0300, which contains a complete empty blob. The bytes in front
    " of it still decompress to abc, but the stream ended before.
    CONSTANTS: lc_zlib  TYPE x LENGTH 2 VALUE '789C',
               lc_data1 TYPE x LENGTH 16 VALUE '4B4C4A0600024D012775AA30789C0300',
               lc_data2 TYPE x LENGTH 28 VALUE '0102030405060708090A0B0C0D0E789C010500FAFF03020261620000'.

    DATA: lv_data TYPE xstring,
          lv_end  TYPE i.

    CONCATENATE lc_data1 lc_data2 INTO lv_data IN BYTE MODE.
    zcl_abapgit_git_pack=>find_end_by_next_object(
      EXPORTING
        iv_data     = lv_data
        iv_zlib     = lc_zlib
        iv_expected = 3
      IMPORTING
        ev_end      = lv_end ).

    " The caller searches for the end
    cl_abap_unit_assert=>assert_equals(
      exp = -1
      act = lv_end ).

  ENDMETHOD.

  METHOD pack_multi_adler_msb.

    CONSTANTS: lc_pack_two TYPE x LENGTH 12 VALUE '5041434B0000000200000002',
               lc_af       TYPE x LENGTH 1  VALUE 'AF'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring.

    " Adler-32 of 0xAF is 00B000B0 (last byte B0 has MSB=1 and blob type 48)
    lv_pack = lc_pack_two.
    lv_data = lc_af.
    append_stored_blob(
      EXPORTING
        iv_data         = lv_data
        iv_prefix_fixed = abap_true
      CHANGING
        cv_pack         = lv_pack
        ct_objects      = lt_objects ).
    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Object after MSB=1 adler32 byte' ).
    append_stored_blob(
      EXPORTING
        iv_data    = lv_data
      CHANGING
        cv_pack    = lv_pack
        ct_objects = lt_objects ).
    finalize_pack( CHANGING cv_pack = lv_pack ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).
    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD sort_tree1.

    DATA: lt_tree TYPE zcl_abapgit_git_pack=>ty_nodes_tt.

    FIELD-SYMBOLS: <ls_tree> LIKE LINE OF lt_tree.


    APPEND INITIAL LINE TO lt_tree ASSIGNING <ls_tree>.
    <ls_tree>-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    <ls_tree>-name  = 'b.txt'.
    <ls_tree>-sha1  = '0123'.

    APPEND INITIAL LINE TO lt_tree ASSIGNING <ls_tree>.
    <ls_tree>-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    <ls_tree>-name  = 'a.txt'.
    <ls_tree>-sha1  = '0123'.

    lt_tree = zcl_abapgit_git_pack=>sort_tree( lt_tree ).

    READ TABLE lt_tree INDEX 1 ASSIGNING <ls_tree>.
    cl_abap_unit_assert=>assert_subrc( ).

    cl_abap_unit_assert=>assert_equals(
      act = <ls_tree>-name
      exp = 'a.txt' ).

  ENDMETHOD.

  METHOD sort_tree2.

    DATA: lt_tree TYPE zcl_abapgit_git_pack=>ty_nodes_tt.

    FIELD-SYMBOLS: <ls_tree> LIKE LINE OF lt_tree.


    APPEND INITIAL LINE TO lt_tree ASSIGNING <ls_tree>.
    <ls_tree>-chmod = zif_abapgit_git_definitions=>c_chmod-file.
    <ls_tree>-name  = 'foo.txt'.
    <ls_tree>-sha1  = '0123'.

    APPEND INITIAL LINE TO lt_tree ASSIGNING <ls_tree>.
    <ls_tree>-chmod = zif_abapgit_git_definitions=>c_chmod-dir.
    <ls_tree>-name  = 'foo'.
    <ls_tree>-sha1  = '0123'.

    lt_tree = zcl_abapgit_git_pack=>sort_tree( lt_tree ).

    READ TABLE lt_tree INDEX 1 ASSIGNING <ls_tree>.
    cl_abap_unit_assert=>assert_subrc( ).

    cl_abap_unit_assert=>assert_equals(
      act = <ls_tree>-name
      exp = 'foo.txt' ).

  ENDMETHOD.

  METHOD pack_multiple.

    CONSTANTS: lc_data TYPE x LENGTH 15 VALUE '123456789ABCDEF545794254754554',
               lc_sha  TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE '5f46cb3c4b7f0b3600b64f744cde614a283a88dc'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_object  LIKE LINE OF lt_objects,
          lt_nodes   TYPE zcl_abapgit_git_pack=>ty_nodes_tt,
          ls_node    LIKE LINE OF lt_nodes,
          ls_commit  TYPE zcl_abapgit_git_pack=>ty_commit,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring.


* blob
    lv_data = lc_data.
    CLEAR ls_object.
    ls_object-sha1 = zcl_abapgit_hash=>sha1_blob( lv_data ).
    ls_object-type = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data = lv_data.
    ls_object-index = 1.
    ls_object-adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    APPEND ls_object TO lt_objects.

* commit
    CLEAR ls_commit.
    ls_commit-tree      = lc_sha.
    ls_commit-parent    = lc_sha.
    ls_commit-author    = 'John Foobar'.
    ls_commit-committer = 'John Foobar'.
    ls_commit-body      = 'body'.
    lv_data = zcl_abapgit_git_pack=>encode_commit( ls_commit ).
    CLEAR ls_object.
    ls_object-sha1 = zcl_abapgit_hash=>sha1_commit( lv_data ).
    ls_object-type = zif_abapgit_git_definitions=>c_type-commit.
    ls_object-data = lv_data.
    ls_object-index = 2.
    ls_object-adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    APPEND ls_object TO lt_objects.

* tree
    CLEAR ls_node.
    ls_node-chmod     = '12456'.
    ls_node-name      = 'foobar.abap'.
    ls_node-sha1      = lc_sha.
    APPEND ls_node TO lt_nodes.
    lv_data = zcl_abapgit_git_pack=>encode_tree( lt_nodes ).
    CLEAR ls_object.
    ls_object-sha1 = zcl_abapgit_hash=>sha1_tree( lv_data ).
    ls_object-type = zif_abapgit_git_definitions=>c_type-tree.
    ls_object-data = lv_data.
    ls_object-index = 3.
    ls_object-adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    APPEND ls_object TO lt_objects.


    CLEAR lv_data.
    lv_data = zcl_abapgit_git_pack=>encode( lt_objects ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = lt_objects
        act = lt_result ).

  ENDMETHOD.

  METHOD object_blob.

    rs_object-sha1 = zcl_abapgit_hash=>sha1_blob( iv_data ).
    rs_object-type = zif_abapgit_git_definitions=>c_type-blob.
    rs_object-data = iv_data.
    rs_object-index = 1.
    rs_object-adler32 = zcl_abapgit_hash=>adler32( iv_data ).

  ENDMETHOD.

  METHOD stored_deflate.

    " DEFLATE stream of uncompressed blocks (RFC 1951, BTYPE 00). Valid for every
    " inflater, but never what the kernel produces when compressing.
    DATA: lv_offset TYPE i,
          lv_chunk  TYPE i,
          lv_final  TYPE x LENGTH 1,
          lv_len    TYPE x LENGTH 2,
          lv_nlen   TYPE x LENGTH 2.

    DO.
      lv_chunk = xstrlen( iv_data ) - lv_offset.
      IF lv_chunk > 65535.
        lv_chunk = 65535.
        lv_final = '00'.
      ELSE.
        lv_final = '01'.
      ENDIF.
      lv_len  = lv_chunk.
      lv_nlen = 65535 - lv_chunk.
      CONCATENATE rv_stream lv_final lv_len+1(1) lv_len(1) lv_nlen+1(1) lv_nlen(1)
        iv_data+lv_offset(lv_chunk) INTO rv_stream IN BYTE MODE.
      lv_offset = lv_offset + lv_chunk.
      IF lv_final = '01'.
        EXIT.
      ENDIF.
    ENDDO.

  ENDMETHOD.

  METHOD pack_foreign_zlib.

    " Zlib output that differs from the kernel's: the stream end is found via its Adler-32 checksum
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000001',
               lc_zlib        TYPE x LENGTH 2 VALUE '789C'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_object  LIKE LINE OF lt_objects,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring,
          lv_pack    TYPE xstring,
          lv_header  TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_sha1    TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_stream  TYPE xstring,
          lv_zlib    TYPE xstring,
          lv_trailer TYPE xstring.

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Compressed by another zlib, abapGit' ).
    ls_object = object_blob( lv_data ).
    APPEND ls_object TO lt_objects.

    lv_header = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = zif_abapgit_git_definitions=>c_type-blob
      iv_length = xstrlen( lv_data ) ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    lv_stream = stored_deflate( lv_data ).
    CONCATENATE lc_pack_header lv_header lc_zlib lv_stream lv_adler32
      INTO lv_pack IN BYTE MODE.
    lv_sha1 = to_upper( zcl_abapgit_hash=>sha1_raw( lv_pack ) ).
    lv_trailer = lv_sha1.
    CONCATENATE lv_pack lv_trailer INTO lv_pack IN BYTE MODE.

    CONCATENATE lv_stream lv_adler32 INTO lv_zlib IN BYTE MODE.
    cl_abap_unit_assert=>assert_equals(
      exp = xstrlen( lv_stream )
      act = zcl_abapgit_git_pack=>find_zlib_end(
              iv_data         = lv_zlib
              iv_decompressed = lv_data ) ).

    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = lt_objects
      act = lt_result ).

  ENDMETHOD.

  METHOD pack_wrong_length.

    " The object header announces one byte more than the stream contains
    CONSTANTS: lc_pack_header TYPE x LENGTH 12 VALUE '5041434B0000000200000001',
               lc_zlib        TYPE x LENGTH 2 VALUE '789C'.

    DATA: lv_data    TYPE xstring,
          lv_pack    TYPE xstring,
          lv_header  TYPE xstring,
          lv_stream  TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_sha1    TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_trailer TYPE xstring.

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Length does not match the header' ).

    lv_header = zcl_abapgit_git_pack=>type_and_length(
      iv_type   = zif_abapgit_git_definitions=>c_type-blob
      iv_length = xstrlen( lv_data ) + 1 ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    lv_stream = stored_deflate( lv_data ).
    CONCATENATE lc_pack_header lv_header lc_zlib lv_stream lv_adler32
      INTO lv_pack IN BYTE MODE.
    lv_sha1 = to_upper( zcl_abapgit_hash=>sha1_raw( lv_pack ) ).
    lv_trailer = lv_sha1.
    CONCATENATE lv_pack lv_trailer INTO lv_pack IN BYTE MODE.

    TRY.
        zcl_abapgit_git_pack=>decode( lv_pack ).
        cl_abap_unit_assert=>fail( 'Length mismatch not detected' ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.

  METHOD zlib_end_corrupt_checksum.

    " The checksum at the real end is corrupt, the right one follows later.
    " The kernel would decompress up to the later one, the end must not be found there.
    CONSTANTS: lc_corrupt TYPE x LENGTH 4 VALUE '00000000',
               lc_filler  TYPE x LENGTH 12 VALUE 'FFFFFFFFFFFFFFFFFFFFFFFF'.

    DATA: lv_data    TYPE xstring,
          lv_stream  TYPE xstring,
          lv_input   TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32.

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Corrupt checksum at the end of the stream' ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    lv_stream = stored_deflate( lv_data ).

    CONCATENATE lv_stream lc_corrupt lc_filler lv_adler32
      INTO lv_input IN BYTE MODE.

    cl_abap_unit_assert=>assert_equals(
      exp = -1
      act = zcl_abapgit_git_pack=>find_zlib_end(
              iv_data         = lv_input
              iv_decompressed = lv_data ) ).

  ENDMETHOD.

  METHOD zlib_end_corrupt_adjacent.

    " The right checksum follows directly after the corrupt one at the real end
    CONSTANTS lc_corrupt TYPE x LENGTH 4 VALUE '00000000'.

    DATA: lv_data    TYPE xstring,
          lv_stream  TYPE xstring,
          lv_input   TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32.

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( 'Corrupt checksum, right one directly behind' ).
    lv_adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    lv_stream = stored_deflate( lv_data ).

    CONCATENATE lv_stream lc_corrupt lv_adler32 INTO lv_input IN BYTE MODE.

    cl_abap_unit_assert=>assert_equals(
      exp = -1
      act = zcl_abapgit_git_pack=>find_zlib_end(
              iv_data         = lv_input
              iv_decompressed = lv_data ) ).

  ENDMETHOD.

  METHOD zlib_end_corrupt_short.

    " Empty blob: fixed-Huffman final block with only the end-of-block code, two bytes.
    " Its checksum is 00000001; a corrupt one is followed by the right one.
    CONSTANTS lc_input TYPE x LENGTH 10 VALUE '0300FFFFFFFF00000001'.

    DATA: lv_input TYPE xstring,
          lv_empty TYPE xstring.

    lv_input = lc_input.

    cl_abap_unit_assert=>assert_equals(
      exp = -1
      act = zcl_abapgit_git_pack=>find_zlib_end(
              iv_data         = lv_input
              iv_decompressed = lv_empty ) ).

  ENDMETHOD.

  METHOD pack_checksum_overlaps_eob.

    " 600-byte blob compressed by zlib level 1. Its Adler-32 is 00000000, and the stream
    " ends with the byte 00 (end-of-block code and padding only). Without that last byte the
    " kernel already returns all 600 bytes, so a checksum hit one byte early must be rejected.
    CONSTANTS: lc_pack1 TYPE x LENGTH 46
                 VALUE '5041434B0000000200000001B82578010B63A00310543276094D2BE790D4B2F689CDAB17503472A683AD082B1811',
               lc_pack2 TYPE x LENGTH 34
                 VALUE '4C3AB2FCFE8F5CB0020000000000BA069217AC353F145F416109445EAF542A863D6A'.

    DATA: lv_pack   TYPE xstring,
          lt_result TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_result LIKE LINE OF lt_result.

    CONCATENATE lc_pack1 lc_pack2 INTO lv_pack IN BYTE MODE.
    lt_result = zcl_abapgit_git_pack=>decode( lv_pack ).

    cl_abap_unit_assert=>assert_equals(
      exp = 1
      act = lines( lt_result ) ).
    READ TABLE lt_result INTO ls_result INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      exp = 600
      act = xstrlen( ls_result-data ) ).

  ENDMETHOD.

  METHOD zlib_end_false_hit.

    " 31744 zero bytes followed by 7F7F0100 have the Adler-32 checksum 7F7F0100,
    " so the checksum also occurs inside the stream, before its end
    CONSTANTS: lc_tail TYPE x LENGTH 4 VALUE '7F7F0100',
               lc_next TYPE x LENGTH 2 VALUE 'FFFF'.

    DATA: lv_zeros   TYPE xstring,
          lv_data    TYPE xstring,
          lv_stream  TYPE xstring,
          lv_input   TYPE xstring,
          lv_adler32 TYPE zif_abapgit_git_definitions=>ty_adler32,
          lv_offset  TYPE i,
          lv_end     TYPE i.

    lv_zeros = '00'.
    DO 15 TIMES. " 2^15 = 32768 bytes
      CONCATENATE lv_zeros lv_zeros INTO lv_zeros IN BYTE MODE.
    ENDDO.
    lv_zeros = lv_zeros(31744).
    CONCATENATE lv_zeros lc_tail INTO lv_data IN BYTE MODE.

    lv_adler32 = zcl_abapgit_hash=>adler32( lv_data ).
    cl_abap_unit_assert=>assert_equals(
      exp = lc_tail
      act = lv_adler32 ).

    lv_stream = stored_deflate( lv_data ).
    CONCATENATE lv_stream lv_adler32 lc_next INTO lv_input IN BYTE MODE.

    FIND FIRST OCCURRENCE OF lv_adler32 IN lv_input IN BYTE MODE MATCH OFFSET lv_offset.
    cl_abap_unit_assert=>assert_equals(
      exp = xstrlen( lv_stream ) - 4
      act = lv_offset ).

    lv_end = zcl_abapgit_git_pack=>find_zlib_end(
      iv_data         = lv_input
      iv_decompressed = lv_data ).

    cl_abap_unit_assert=>assert_equals(
      exp = xstrlen( lv_stream )
      act = lv_end ).

  ENDMETHOD.

  METHOD pack_short.

    CONSTANTS: lc_data TYPE x LENGTH 8 VALUE '0123456789ABCDEF'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_object  LIKE LINE OF lt_objects,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring.


    lv_data = lc_data.

    ls_object = object_blob( lv_data ).
    APPEND ls_object TO lt_objects.

    CLEAR lv_data.
    lv_data = zcl_abapgit_git_pack=>encode( lt_objects ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = lt_objects
        act = lt_result ).

  ENDMETHOD.

  METHOD pack_long.

    CONSTANTS: lc_data TYPE x LENGTH 8 VALUE '0123456789ABCDEF'.

    DATA: lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt,
          ls_object  LIKE LINE OF lt_objects,
          lv_xstring TYPE xstring,
          lt_result  TYPE zif_abapgit_definitions=>ty_objects_tt,
          lv_data    TYPE xstring.


    lv_xstring = lc_data.
    DO 20 TIMES.
      CONCATENATE lv_xstring lv_data INTO lv_data IN BYTE MODE.
    ENDDO.

    ls_object = object_blob( lv_data ).
    APPEND ls_object TO lt_objects.

    CLEAR lv_data.
    lv_data = zcl_abapgit_git_pack=>encode( lt_objects ).
    lt_result = zcl_abapgit_git_pack=>decode( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = lt_objects
        act = lt_result ).

  ENDMETHOD.

  METHOD commit.

    DATA: ls_commit TYPE zcl_abapgit_git_pack=>ty_commit,
          ls_result TYPE zcl_abapgit_git_pack=>ty_commit,
          lv_data   TYPE xstring.


    ls_commit-tree      = c_sha.
    ls_commit-parent    = c_sha.
    ls_commit-author    = 'larshp <larshp@hotmail.com> 1387823471 +0100'.
    ls_commit-committer = 'larshp <larshp@hotmail.com> 1387823471 +0100'.
    ls_commit-body      = 'very informative'.

    lv_data = zcl_abapgit_git_pack=>encode_commit( ls_commit ).
    ls_result = zcl_abapgit_git_pack=>decode_commit( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = ls_commit
        act = ls_result ).

  ENDMETHOD.

  METHOD commit_newline.

    DATA: ls_commit TYPE zcl_abapgit_git_pack=>ty_commit,
          ls_result TYPE zcl_abapgit_git_pack=>ty_commit,
          lv_data   TYPE xstring.


    ls_commit-tree      = c_sha.
    ls_commit-parent    = c_sha.
    ls_commit-author    = 'larshp <larshp@hotmail.com> 1387823471 +0100'.
    ls_commit-committer = 'larshp <larshp@hotmail.com> 1387823471 +0100'.
    ls_commit-body      = 'very informative'
                        && cl_abap_char_utilities=>newline
                        && cl_abap_char_utilities=>newline.

    lv_data = zcl_abapgit_git_pack=>encode_commit( ls_commit ).
    ls_result = zcl_abapgit_git_pack=>decode_commit( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = ls_commit
        act = ls_result ).

  ENDMETHOD.

  METHOD signed_commit.

    DATA: ls_commit TYPE zcl_abapgit_git_pack=>ty_commit,
          ls_result TYPE zcl_abapgit_git_pack=>ty_commit,
          lv_data   TYPE xstring.

    ls_commit-tree      = c_sha.
    ls_commit-parent    = c_sha.
    ls_commit-author    = 'larshp <larshp@hotmail.com> 1387823471 +0100'.
    ls_commit-committer = 'larshp <larshp@hotmail.com> 1387823471 +0100'.
    ls_commit-body      = 'very informative'.
    ls_commit-gpgsig    = '-----END PGP SIGNATURE-----'
                          && |{ cl_abap_char_utilities=>newline } { cl_abap_char_utilities=>newline }|.

    lv_data = zcl_abapgit_git_pack=>encode_commit( ls_commit ).
    ls_result = zcl_abapgit_git_pack=>decode_commit( lv_data ).

    cl_abap_unit_assert=>assert_equals(
        exp = ls_commit
        act = ls_result ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_git_pack_decode_commit DEFINITION FOR TESTING
    RISK LEVEL HARMLESS DURATION SHORT FINAL.

  PUBLIC SECTION.
    METHODS:
      decode1 FOR TESTING
        RAISING zcx_abapgit_exception,
      decode2 FOR TESTING
        RAISING zcx_abapgit_exception,
      decode3 FOR TESTING
        RAISING zcx_abapgit_exception.

  PRIVATE SECTION.
    DATA: ms_raw TYPE zcl_abapgit_git_pack=>ty_commit,
          mv_str TYPE string.

    METHODS:
      setup,
      decode
        RAISING zcx_abapgit_exception,
      add
        IMPORTING iv_string TYPE string.

ENDCLASS.

CLASS ltcl_git_pack_decode_commit IMPLEMENTATION.

  METHOD setup.
    CLEAR ms_raw.
    CLEAR mv_str.
  ENDMETHOD.

  METHOD add.

    CONCATENATE mv_str iv_string cl_abap_char_utilities=>newline INTO mv_str.

  ENDMETHOD.

  METHOD decode.

    DATA: lv_xstr TYPE xstring.


    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( mv_str ).

    ms_raw = zcl_abapgit_git_pack=>decode_commit( lv_xstr ).

  ENDMETHOD.

  METHOD decode1.

    add( 'tree tree' ).
    add( 'parent parent1' ).
    add( 'parent parent2' ).
    add( 'author author' ).
    add( 'committer committer' ).
    add( '' ).
    add( 'comment' ).

    decode( ).

    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-tree
      exp = 'tree' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-author
      exp = 'author' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-committer
      exp = 'committer' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-parent
      exp = 'parent1' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-parent2
      exp = 'parent2' ).

    cl_abap_unit_assert=>assert_char_cp(
      act = ms_raw-body
      exp = 'comment+' ).

  ENDMETHOD.

  METHOD decode2.

    add( 'tree tree' ).
    add( 'author author' ).
    add( 'committer committer' ).
    add( '' ).
    add( 'comment' ).

    decode( ).

    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-tree
      exp = 'tree' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-author
      exp = 'author' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-committer
      exp = 'committer' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-parent
      exp = '' ).

    cl_abap_unit_assert=>assert_char_cp(
      act = ms_raw-body
      exp = 'comment+' ).

  ENDMETHOD.

  METHOD decode3.

    add( 'tree tree' ).
    add( 'parent parent1' ).
    add( 'author author' ).
    add( 'committer committer' ).
    add( '' ).
    add( 'comment' ).

    decode( ).

    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-tree
      exp = 'tree' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-author
      exp = 'author' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-committer
      exp = 'committer' ).
    cl_abap_unit_assert=>assert_equals(
      act = ms_raw-parent
      exp = 'parent1' ).

    cl_abap_unit_assert=>assert_char_cp(
      act = ms_raw-body
      exp = 'comment+' ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_tag DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      decode_tag FOR TESTING RAISING cx_static_check.
ENDCLASS.


CLASS ltcl_tag IMPLEMENTATION.

  METHOD decode_tag.

    DATA: lv_test_data TYPE string,
          lv_xstring   TYPE xstring,
          ls_tag       TYPE zcl_abapgit_git_pack=>ty_tag.

    lv_test_data = |object 175f9a21b15a9012c97a3dd15aea6d74d4204b6b\n|
                && |type commit\n|
                && |tag tag_1\n|
                && |tagger Christian Guenter <christianguenter@googlemail.com> 1526718052 +0000\n|
                && |\n|
                && |This is an annotated tag\n|.

    lv_xstring = zcl_abapgit_convert=>string_to_xstring_utf8( lv_test_data ).

    ls_tag = zcl_abapgit_git_pack=>decode_tag( lv_xstring ).

    cl_abap_unit_assert=>assert_equals(
      exp = |175f9a21b15a9012c97a3dd15aea6d74d4204b6b|
      act = ls_tag-object ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'commit'
      act = ls_tag-type ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'tag_1'
      act = ls_tag-tag ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'Christian Guenter'
      act = ls_tag-tagger_name ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'christianguenter@googlemail.com'
      act = ls_tag-tagger_email ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'This is an annotated tag'
      act = ls_tag-message ).

  ENDMETHOD.

ENDCLASS.

CLASS ltcl_get_length DEFINITION DEFERRED.
CLASS zcl_abapgit_git_pack DEFINITION LOCAL FRIENDS ltcl_get_length.

CLASS ltcl_get_length DEFINITION FOR TESTING DURATION SHORT RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      test
        IMPORTING
          iv_data     TYPE xstring
          iv_expected TYPE i,
      test_data_advances
        IMPORTING
          iv_data              TYPE xstring
          iv_expected_length   TYPE i
          iv_expected_data_len TYPE i,
      length_0 FOR TESTING RAISING zcx_abapgit_exception,
      length_1 FOR TESTING RAISING zcx_abapgit_exception,
      length_10 FOR TESTING RAISING zcx_abapgit_exception,
      length_15 FOR TESTING RAISING zcx_abapgit_exception,
      length_16 FOR TESTING RAISING zcx_abapgit_exception,
      length_17 FOR TESTING RAISING zcx_abapgit_exception,
      length_31 FOR TESTING RAISING zcx_abapgit_exception,
      length_100 FOR TESTING RAISING zcx_abapgit_exception,
      length_127 FOR TESTING RAISING zcx_abapgit_exception,
      length_128 FOR TESTING RAISING zcx_abapgit_exception,
      length_255 FOR TESTING RAISING zcx_abapgit_exception,
      length_2047 FOR TESTING RAISING zcx_abapgit_exception,
      length_2048 FOR TESTING RAISING zcx_abapgit_exception,
      length_22783 FOR TESTING RAISING zcx_abapgit_exception,
      length_90000 FOR TESTING RAISING zcx_abapgit_exception,
      length_1000000 FOR TESTING RAISING zcx_abapgit_exception,
      length_200000000 FOR TESTING RAISING zcx_abapgit_exception,
      data_advances_1_byte FOR TESTING RAISING zcx_abapgit_exception,
      data_advances_2_bytes FOR TESTING RAISING zcx_abapgit_exception,
      data_advances_3_bytes FOR TESTING RAISING zcx_abapgit_exception.

ENDCLASS.

CLASS ltcl_get_length IMPLEMENTATION.

  METHOD test.

    DATA lv_length TYPE i.
    DATA lv_data TYPE xstring.

    lv_data = iv_data.

    zcl_abapgit_git_pack=>get_length(
      IMPORTING
        ev_length = lv_length
      CHANGING
        cv_data   = lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_length
      exp = iv_expected ).

  ENDMETHOD.

  METHOD test_data_advances.

    DATA lv_length TYPE i.
    DATA lv_data TYPE xstring.

    lv_data = iv_data.

    zcl_abapgit_git_pack=>get_length(
      IMPORTING
        ev_length = lv_length
      CHANGING
        cv_data   = lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = lv_length
      exp = iv_expected_length
      msg = |Length mismatch| ).

    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( lv_data )
      exp = iv_expected_data_len
      msg = |Data pointer did not advance correctly| ).

  ENDMETHOD.

  METHOD length_0.

    test(
      iv_data     = '00'
      iv_expected = 0 ).

  ENDMETHOD.

  METHOD length_1.

    test(
      iv_data     = '01'
      iv_expected = 1 ).

  ENDMETHOD.

  METHOD length_10.

    test(
      iv_data     = '0A'
      iv_expected = 10 ).

  ENDMETHOD.

  METHOD length_15.
* four least significant bits set
    test(
      iv_data     = '0F'
      iv_expected = 15 ).

  ENDMETHOD.

  METHOD length_16.
* first value requiring two bytes (MSB set + continuation)
    test(
      iv_data     = '8001'
      iv_expected = 16 ).

  ENDMETHOD.

  METHOD length_17.

    test(
      iv_data     = '8101'
      iv_expected = 17 ).

  ENDMETHOD.

  METHOD length_31.

    test(
      iv_data     = '8F01'
      iv_expected = 31 ).

  ENDMETHOD.

  METHOD length_100.
* 100 = 4 (from first byte bits 0-3) + 6*16 (from second byte bits 0-6)
* first byte: 1000 0100 = 84, second byte: 0000 0110 = 06
    test(
      iv_data     = '8406'
      iv_expected = 100 ).

  ENDMETHOD.

  METHOD length_127.
* 127 = 15 + 7*16 = 15 + 112
* first byte: 1000 1111 = 8F, second byte: 0000 0111 = 07
    test(
      iv_data     = '8F07'
      iv_expected = 127 ).

  ENDMETHOD.

  METHOD length_128.
* 128 = 0 + 8*16
* first byte: 1000 0000 = 80, second byte: 0000 1000 = 08
    test(
      iv_data     = '8008'
      iv_expected = 128 ).

  ENDMETHOD.

  METHOD length_255.
* 255 = 15 + 15*16
* first byte: 1000 1111 = 8F, second byte: 0000 1111 = 0F
    test(
      iv_data     = '8F0F'
      iv_expected = 255 ).

  ENDMETHOD.

  METHOD length_2047.
* 2047 = 15 + 127*16
* first byte: 1000 1111 = 8F, second byte: 0111 1111 = 7F
    test(
      iv_data     = '8F7F'
      iv_expected = 2047 ).

  ENDMETHOD.

  METHOD length_2048.
* 2048 requires three bytes
* first byte: 1000 0000 = 80, second byte: 1000 0000 = 80, third byte: 0000 0001 = 01
    test(
      iv_data     = '808001'
      iv_expected = 2048 ).

  ENDMETHOD.

  METHOD length_22783.

    test(
      iv_data     = '8F8F0B'
      iv_expected = 22783 ).

  ENDMETHOD.

  METHOD length_90000.
* Large value test - 90000 requires three bytes
* Encoded as: B0F92B (from type_and_length tests, but stripping the type bits)
* For get_length, the type bits are in the same byte, so we need the raw encoding
* 90000 = 0 (bits 0-3) + ... complex calculation
* Using reverse of type_and_length: 90000 in binary
* 90000 = 0x15F90 = 0001 0101 1111 1001 0000
* Encoding: first 4 bits = 0, then 7 bits each
* first byte: MSB=1, bits 0-3 of length = 0 -> 80
* second byte: MSB=1, bits 4-10 -> F9 (with MSB) -> F9
* third byte: MSB=0, bits 11-17 -> 2B
    test(
      iv_data     = '80F92B'
      iv_expected = 90000 ).

  ENDMETHOD.

  METHOD length_1000000.
* Very large value test - 1000000 requires four bytes
* 1000000 = 0xF4240
* Encoding similar to above
    test(
      iv_data     = '80A4E803'
      iv_expected = 1000000 ).

  ENDMETHOD.

  METHOD data_advances_1_byte.
* Test that cv_data advances by 1 byte for single-byte length
    test_data_advances(
      iv_data              = '0FDEADBEEF'
      iv_expected_length   = 15
      iv_expected_data_len = 4 ).

  ENDMETHOD.

  METHOD data_advances_2_bytes.
* Test that cv_data advances by 2 bytes for two-byte length
    test_data_advances(
      iv_data              = '8F01DEADBEEF'
      iv_expected_length   = 31
      iv_expected_data_len = 4 ).

  ENDMETHOD.

  METHOD data_advances_3_bytes.
* Test that cv_data advances by 3 bytes for three-byte length
    test_data_advances(
      iv_data              = '8F8F0BDEADBEEF'
      iv_expected_length   = 22783
      iv_expected_data_len = 4 ).

  ENDMETHOD.

  METHOD length_200000000.
* Large value requiring 5 bytes - tests arithmetic with large factor values
* 200000000 = 0 + 32*16 + 120*2048 + 122*262144 + 5*33554432
* Encoding: 80 A0 F8 FA 05
    test(
      iv_data     = '80A0F8FA05'
      iv_expected = 200000000 ).

  ENDMETHOD.

ENDCLASS.
