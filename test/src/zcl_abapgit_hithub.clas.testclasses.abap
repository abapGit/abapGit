CLASS lcl_memory_settings DEFINITION.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_persist_settings.
ENDCLASS.

CLASS lcl_memory_settings IMPLEMENTATION.
  METHOD zif_abapgit_persist_settings~modify.
    RETURN.
  ENDMETHOD.

  METHOD zif_abapgit_persist_settings~read.
    CREATE OBJECT ro_settings.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_test DEFINITION FOR TESTING DURATION MEDIUM RISK LEVEL CRITICAL FINAL.
  PUBLIC SECTION.
    INTERFACES if_ftd_invocation_answer.

  PRIVATE SECTION.
    CONSTANTS c_main TYPE string VALUE 'refs/heads/main'.
    CONSTANTS c_feature TYPE string VALUE 'refs/heads/feature'.
    CONSTANTS c_tag TYPE string VALUE 'refs/tags/v1'.

    DATA mi_env TYPE REF TO if_function_test_environment.
    DATA mv_url TYPE string.

    METHODS setup RAISING cx_static_check.
    METHODS teardown.

    METHODS head_symref FOR TESTING RAISING cx_static_check.
    METHODS pull_by_branch FOR TESTING RAISING cx_static_check.
    METHODS pull_by_commit FOR TESTING RAISING cx_static_check.
    METHODS push_twice FOR TESTING RAISING cx_static_check.
    METHODS create_delete_branch FOR TESTING RAISING cx_static_check.
    METHODS lightweight_tag FOR TESTING RAISING cx_static_check.
    METHODS annotated_tag FOR TESTING RAISING cx_static_check.
    METHODS v2_list_branches FOR TESTING RAISING cx_static_check.
    METHODS v2_list_no_blobs FOR TESTING RAISING cx_static_check.
    METHODS v2_commits_last_days FOR TESTING RAISING cx_static_check.
    METHODS v2_fetch_blob FOR TESTING RAISING cx_static_check.

    METHODS pull
      RETURNING
        VALUE(rs_pull) TYPE zcl_abapgit_git_porcelain=>ty_pull_result
      RAISING
        zcx_abapgit_exception.
    METHODS push_file
      IMPORTING
        iv_filename      TYPE string
      RETURNING
        VALUE(rv_commit) TYPE zif_abapgit_git_definitions=>ty_sha1
      RAISING
        zcx_abapgit_exception.
    METHODS create_delete_tag
      IMPORTING
        iv_type TYPE zif_abapgit_git_definitions=>ty_git_branch_type
      RAISING
        zcx_abapgit_exception.
    METHODS count_type
      IMPORTING
        it_objects      TYPE zif_abapgit_definitions=>ty_objects_tt
        iv_type         TYPE zif_abapgit_git_definitions=>ty_type
      RETURNING
        VALUE(rv_count) TYPE i.
ENDCLASS.


CLASS ltcl_test IMPLEMENTATION.

  METHOD setup.
    DATA lt_deps   TYPE if_function_test_environment=>tt_function_dependencies.
    DATA li_memory TYPE REF TO lcl_memory_settings.

    CREATE OBJECT li_memory.
    zcl_abapgit_persist_injector=>set_settings( li_memory ).

    APPEND 'SAPGUI_PROGRESS_INDICATOR' TO lt_deps.
    mi_env = cl_function_test_environment=>create( lt_deps ).
    mi_env->get_double( 'SAPGUI_PROGRESS_INDICATOR' )->configure_call( )->ignore_all_parameters( )->then_answer( me ).

    mv_url = zcl_abapgit_hithub=>create_repo(
      'Repo-' && cl_system_uuid=>if_system_uuid_static~create_uuid_x16( ) ).
  ENDMETHOD.

  METHOD teardown.
    mi_env->clear_doubles( ).
  ENDMETHOD.

  METHOD if_ftd_invocation_answer~answer.
    RETURN.
  ENDMETHOD.

  METHOD pull.
    rs_pull = zcl_abapgit_git_porcelain=>pull_by_branch(
      iv_url         = mv_url
      iv_branch_name = c_main ).
  ENDMETHOD.

  METHOD push_file.

    DATA lo_stage   TYPE REF TO zcl_abapgit_stage.
    DATA ls_comment TYPE zif_abapgit_git_definitions=>ty_comment.
    DATA ls_pull    TYPE zcl_abapgit_git_porcelain=>ty_pull_result.

    ls_pull = pull( ).

* the filename is also used as the file contents
    CREATE OBJECT lo_stage.
    lo_stage->add(
      iv_path     = '/src/'
      iv_filename = iv_filename
      iv_data     = zcl_abapgit_convert=>string_to_xstring_utf8( iv_filename ) ).

    ls_comment-committer-name  = 'Tester'.
    ls_comment-committer-email = 'tester@example.com'.
    ls_comment-comment         = iv_filename.

    rv_commit = zcl_abapgit_git_porcelain=>push(
      is_comment     = ls_comment
      io_stage       = lo_stage
      it_old_objects = ls_pull-objects
      iv_parent      = ls_pull-commit
      iv_url         = mv_url
      iv_branch_name = c_main )-branch.

  ENDMETHOD.

  METHOD count_type.
    DATA ls_object LIKE LINE OF it_objects.

    LOOP AT it_objects INTO ls_object WHERE type = iv_type.
      rv_count = rv_count + 1.
    ENDLOOP.
  ENDMETHOD.

  METHOD create_delete_tag.

    DATA ls_tag  TYPE zif_abapgit_git_definitions=>ty_git_tag.
    DATA lt_tags TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt.
    DATA ls_read LIKE LINE OF lt_tags.

    ls_tag-name         = c_tag.
    ls_tag-type         = iv_type.
    ls_tag-object       = pull( )-commit.
    ls_tag-sha1         = ls_tag-object.
    ls_tag-tagger_name  = 'Tester'.
    ls_tag-tagger_email = 'tester@example.com'.
    ls_tag-message      = 'message'.

    zcl_abapgit_git_porcelain=>create_tag(
      iv_url = mv_url
      is_tag = ls_tag ).

    lt_tags = zcl_abapgit_git_factory=>get_git_transport( )->branches( mv_url )->get_tags_only( ).
    READ TABLE lt_tags INTO ls_read WITH KEY name = c_tag.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_read-type
      exp = iv_type ).

    ls_tag-sha1 = ls_read-sha1.
    zcl_abapgit_git_porcelain=>delete_tag(
      iv_url = mv_url
      is_tag = ls_tag ).

    lt_tags = zcl_abapgit_git_factory=>get_git_transport( )->branches( mv_url )->get_tags_only( ).
    cl_abap_unit_assert=>assert_initial( lt_tags ).

  ENDMETHOD.

  METHOD head_symref.
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_git_factory=>get_git_transport( )->branches( mv_url )->get_head_symref( )
      exp = c_main ).
  ENDMETHOD.

  METHOD pull_by_branch.

    DATA ls_pull TYPE zcl_abapgit_git_porcelain=>ty_pull_result.

    ls_pull = pull( ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( ls_pull-files )
      exp = 1 ).
    READ TABLE ls_pull-files TRANSPORTING NO FIELDS WITH KEY path = '/' filename = 'README.md'.
    cl_abap_unit_assert=>assert_subrc( ).

  ENDMETHOD.

  METHOD pull_by_commit.

    DATA lv_first TYPE zif_abapgit_git_definitions=>ty_sha1.
    DATA ls_pull  TYPE zcl_abapgit_git_porcelain=>ty_pull_result.

    lv_first = push_file( 'one.txt' ).
    push_file( 'two.txt' ).

    ls_pull = zcl_abapgit_git_porcelain=>pull_by_commit(
      iv_url         = mv_url
      iv_commit_hash = lv_first ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_pull-commit
      exp = lv_first ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( ls_pull-files )
      exp = 2 ).

  ENDMETHOD.

  METHOD push_twice.

    DATA lv_commit TYPE zif_abapgit_git_definitions=>ty_sha1.
    DATA ls_pull   TYPE zcl_abapgit_git_porcelain=>ty_pull_result.
    DATA ls_file   LIKE LINE OF ls_pull-files.

    push_file( 'one.txt' ).
    lv_commit = push_file( 'two.txt' ).

    ls_pull = pull( ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_pull-commit
      exp = lv_commit ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( ls_pull-files )
      exp = 3 ).

    READ TABLE ls_pull-files INTO ls_file WITH KEY path = '/src/' filename = 'one.txt'.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_convert=>xstring_to_string_utf8( ls_file-data )
      exp = 'one.txt' ).

  ENDMETHOD.

  METHOD create_delete_branch.

    DATA lv_commit   TYPE zif_abapgit_git_definitions=>ty_sha1.
    DATA ls_branch   TYPE zif_abapgit_git_definitions=>ty_git_branch.
    DATA lt_branches TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt.

    lv_commit = pull( )-commit.

    zcl_abapgit_git_porcelain=>create_branch(
      iv_url  = mv_url
      iv_name = c_feature
      iv_from = lv_commit ).

    ls_branch = zcl_abapgit_git_factory=>get_git_transport( )->branches( mv_url )->find_by_name( c_feature ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-sha1
      exp = lv_commit ).

    zcl_abapgit_git_porcelain=>delete_branch(
      iv_url    = mv_url
      is_branch = ls_branch ).

    lt_branches = zcl_abapgit_git_factory=>get_git_transport( )->branches( mv_url )->get_all( ).
    READ TABLE lt_branches TRANSPORTING NO FIELDS WITH KEY name = c_feature.
    cl_abap_unit_assert=>assert_subrc( exp = 4 ).

  ENDMETHOD.

  METHOD lightweight_tag.
    create_delete_tag( zif_abapgit_git_definitions=>c_git_branch_type-lightweight_tag ).
  ENDMETHOD.

  METHOD annotated_tag.
    create_delete_tag( zif_abapgit_git_definitions=>c_git_branch_type-annotated_tag ).
  ENDMETHOD.

  METHOD v2_list_branches.

    DATA lt_branches TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt.

    lt_branches = zcl_abapgit_git_factory=>get_v2_porcelain( )->list_branches(
      iv_url    = mv_url
      iv_prefix = 'refs/heads' )->get_all( ).

    READ TABLE lt_branches TRANSPORTING NO FIELDS WITH KEY name = c_main.
    cl_abap_unit_assert=>assert_subrc( ).

  ENDMETHOD.

  METHOD v2_list_no_blobs.

    DATA lv_commit   TYPE zif_abapgit_git_definitions=>ty_sha1.
    DATA lt_sha1     TYPE zif_abapgit_git_definitions=>ty_sha1_tt.
    DATA lt_expanded TYPE zif_abapgit_git_definitions=>ty_expanded_tt.
    DATA lt_objects  TYPE zif_abapgit_definitions=>ty_objects_tt.

    lv_commit = push_file( 'one.txt' ).

    lt_expanded = zcl_abapgit_git_factory=>get_v2_porcelain( )->list_no_blobs(
      iv_url  = mv_url
      iv_sha1 = lv_commit ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_expanded )
      exp = 2 ).

    APPEND lv_commit TO lt_sha1.
    lt_objects = zcl_abapgit_git_factory=>get_v2_porcelain( )->list_no_blobs_multi(
      iv_url  = mv_url
      it_sha1 = lt_sha1 ).
    cl_abap_unit_assert=>assert_equals(
      act = count_type( it_objects = lt_objects
                        iv_type    = zif_abapgit_git_definitions=>c_type-commit )
      exp = 1 ).
    cl_abap_unit_assert=>assert_equals(
      act = count_type( it_objects = lt_objects
                        iv_type    = zif_abapgit_git_definitions=>c_type-blob )
      exp = 0 ).

  ENDMETHOD.

  METHOD v2_commits_last_days.

    DATA lt_sha1    TYPE zif_abapgit_git_definitions=>ty_sha1_tt.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA lv_commit  TYPE zif_abapgit_git_definitions=>ty_sha1.

    lv_commit = push_file( 'one.txt' ).
    APPEND lv_commit TO lt_sha1.

    lt_objects = zcl_abapgit_git_factory=>get_v2_porcelain( )->commits_last_days(
      iv_url  = mv_url
      iv_days = 30
      it_sha1 = lt_sha1 ).

    cl_abap_unit_assert=>assert_equals(
      act = count_type( it_objects = lt_objects
                        iv_type    = zif_abapgit_git_definitions=>c_type-commit )
      exp = 2 ).
    cl_abap_unit_assert=>assert_equals(
      act = count_type( it_objects = lt_objects
                        iv_type    = zif_abapgit_git_definitions=>c_type-blob )
      exp = 0 ).

  ENDMETHOD.

  METHOD v2_fetch_blob.

    DATA ls_pull TYPE zcl_abapgit_git_porcelain=>ty_pull_result.
    DATA ls_file LIKE LINE OF ls_pull-files.

    ls_pull = pull( ).
    READ TABLE ls_pull-files INTO ls_file INDEX 1.
    cl_abap_unit_assert=>assert_subrc( ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_git_factory=>get_v2_porcelain( )->fetch_blob(
              iv_url  = mv_url
              iv_sha1 = ls_file-sha1 )
      exp = ls_file-data ).

  ENDMETHOD.

ENDCLASS.
