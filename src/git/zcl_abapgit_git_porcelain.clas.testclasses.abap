CLASS ltcl_git_porcelain DEFINITION DEFERRED.
CLASS zcl_abapgit_git_porcelain DEFINITION LOCAL FRIENDS ltcl_git_porcelain.

CLASS ltcl_git_porcelain DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.

  PRIVATE SECTION.
    METHODS:
      setup,
      append
        IMPORTING iv_path TYPE string
                  iv_name TYPE string,
      single_file FOR TESTING
        RAISING zcx_abapgit_exception,
      two_files_same_path FOR TESTING
        RAISING zcx_abapgit_exception,
      root_empty FOR TESTING
        RAISING zcx_abapgit_exception,
      namespaces FOR TESTING
        RAISING zcx_abapgit_exception,
      more_sub FOR TESTING
        RAISING zcx_abapgit_exception,
      sub FOR TESTING
        RAISING zcx_abapgit_exception,
      initial_commit_objects FOR TESTING
        RAISING zcx_abapgit_exception.

    DATA: mt_expanded TYPE zif_abapgit_git_definitions=>ty_expanded_tt,
          mt_trees    TYPE zcl_abapgit_git_porcelain=>ty_trees_tt.

ENDCLASS.

CLASS ltcl_git_porcelain IMPLEMENTATION.

  METHOD setup.
    CLEAR mt_expanded.
    CLEAR mt_trees.
  ENDMETHOD.

  METHOD append.

    FIELD-SYMBOLS: <ls_expanded> LIKE LINE OF mt_expanded.


    APPEND INITIAL LINE TO mt_expanded ASSIGNING <ls_expanded>.
    <ls_expanded>-path  = iv_path.
    <ls_expanded>-name  = iv_name.
    <ls_expanded>-sha1  = 'a'.
    <ls_expanded>-chmod = zif_abapgit_git_definitions=>c_chmod-file.

  ENDMETHOD.

  METHOD single_file.

    append( iv_path = '/'
            iv_name = 'foobar.txt' ).

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_trees )
      exp = 1 ).

  ENDMETHOD.

  METHOD two_files_same_path.

    append( iv_path = '/'
            iv_name = 'foo.txt' ).

    append( iv_path = '/'
            iv_name = 'bar.txt' ).

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_trees )
      exp = 1 ).

  ENDMETHOD.

  METHOD sub.

    append( iv_path = '/'
            iv_name = 'foo.txt' ).

    append( iv_path = '/sub/'
            iv_name = 'bar.txt' ).

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_trees )
      exp = 2 ).

  ENDMETHOD.

  METHOD more_sub.

    FIELD-SYMBOLS: <ls_tree> LIKE LINE OF mt_trees.

    append( iv_path = '/src/foo_a/foo_a1/'
            iv_name = 'a1.txt' ).

    append( iv_path = '/src/foo_a/foo_a2/'
            iv_name = 'a2.txt' ).

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_trees )
      exp = 5 ).

    LOOP AT mt_trees ASSIGNING <ls_tree>.
      cl_abap_unit_assert=>assert_not_initial( <ls_tree>-data ).
    ENDLOOP.

  ENDMETHOD.

  METHOD namespaces.

    FIELD-SYMBOLS: <ls_tree> LIKE LINE OF mt_trees.

    append( iv_path = '/src/#foo#a/#foo#a1/'
            iv_name = 'a1.txt' ).

    append( iv_path = '/src/#foo#a/#foo#a2/'
            iv_name = 'a2.txt' ).

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_trees )
      exp = 5 ).

    LOOP AT mt_trees ASSIGNING <ls_tree>.
      cl_abap_unit_assert=>assert_not_initial( <ls_tree>-data ).
    ENDLOOP.

  ENDMETHOD.

  METHOD root_empty.

    append( iv_path = '/sub/'
            iv_name = 'bar.txt' ).

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).

* so 2 total trees are expected: '/' and '/sub/'
    cl_abap_unit_assert=>assert_equals(
      act = lines( mt_trees )
      exp = 2 ).

  ENDMETHOD.

  METHOD initial_commit_objects.

    DATA ls_comment     TYPE zif_abapgit_git_definitions=>ty_comment.
    DATA lt_blobs       TYPE zif_abapgit_git_definitions=>ty_files_tt.
    DATA lv_new_commit  TYPE zif_abapgit_git_definitions=>ty_sha1.
    DATA lt_new_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_commit      TYPE zcl_abapgit_git_pack=>ty_commit.
    DATA ls_root        LIKE LINE OF mt_trees.
    DATA ls_object      LIKE LINE OF lt_new_objects.

    FIELD-SYMBOLS <ls_blob>     LIKE LINE OF lt_blobs.
    FIELD-SYMBOLS <ls_expanded> LIKE LINE OF mt_expanded.

    APPEND INITIAL LINE TO lt_blobs ASSIGNING <ls_blob>.
    <ls_blob>-path     = '/'.
    <ls_blob>-filename = 'README.md'.
    <ls_blob>-data     = zcl_abapgit_convert=>string_to_xstring_utf8( |# TEST\n| ).

    APPEND INITIAL LINE TO mt_expanded ASSIGNING <ls_expanded>.
    <ls_expanded>-path  = <ls_blob>-path.
    <ls_expanded>-name  = <ls_blob>-filename.
    <ls_expanded>-sha1  = zcl_abapgit_hash=>sha1_blob( <ls_blob>-data ).
    <ls_expanded>-chmod = zif_abapgit_git_definitions=>c_chmod-file.

    mt_trees = zcl_abapgit_git_porcelain=>build_trees( mt_expanded ).
    READ TABLE mt_trees INTO ls_root WITH KEY path = '/'.

    ls_comment-committer-name  = 'Tester'.
    ls_comment-committer-email = 'tester@example.com'.
    ls_comment-comment         = 'Initial commit'.
    ls_comment-time            = '1700000000 +0000'.

    zcl_abapgit_git_porcelain=>build_push_objects(
      EXPORTING
        is_comment     = ls_comment
        it_trees       = mt_trees
        it_blobs       = lt_blobs
        iv_parent      = ''
      IMPORTING
        ev_new_commit  = lv_new_commit
        et_new_objects = lt_new_objects ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_new_objects )
      exp = 3 ).

    READ TABLE lt_new_objects INTO ls_object
      WITH KEY type COMPONENTS type = zif_abapgit_git_definitions=>c_type-commit.
    cl_abap_unit_assert=>assert_subrc( ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_object-sha1
      exp = lv_new_commit ).

    ls_commit = zcl_abapgit_git_pack=>decode_commit( ls_object-data ).

    cl_abap_unit_assert=>assert_initial( ls_commit-parent ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_commit-tree
      exp = ls_root-sha1 ).

  ENDMETHOD.

ENDCLASS.
