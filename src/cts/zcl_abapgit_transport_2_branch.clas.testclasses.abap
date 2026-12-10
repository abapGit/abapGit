CLASS ltcl_transport_2_branch DEFINITION DEFERRED.
CLASS zcl_abapgit_transport_2_branch DEFINITION LOCAL FRIENDS ltcl_transport_2_branch.

CLASS ltd_persist_user DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_persist_user.
    DATA mv_repo_name TYPE string.
    DATA mv_repo_email TYPE string.
    DATA mv_default_name TYPE string.
    DATA mv_default_email TYPE string.
ENDCLASS.

CLASS ltd_persist_user IMPLEMENTATION.
  METHOD zif_abapgit_persist_user~get_repo_git_user_name.
    rv_username = mv_repo_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_git_user_email.
    rv_email = mv_repo_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_default_git_user_name.
    rv_username = mv_default_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_default_git_user_email.
    rv_email = mv_default_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_changes_only.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_diff_first.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_diff_unified.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_favorites.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_flow_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_hide_files.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_list_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_order_by.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_order_descending.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_last_change_seen.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_login.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_show.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_show_folders.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~is_favorite_repo.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_default_git_user_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_default_git_user_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_diff_first.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_flow_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_list_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_order_by.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_order_descending.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_git_user_email.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_git_user_name.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_last_change_seen.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_login.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_repo_show.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~set_settings.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_changes_only.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_diff_unified.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_favorite.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_hide_files.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~toggle_show_folders.
  ENDMETHOD.
ENDCLASS.

CLASS ltd_user_record DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_user_record.
    DATA mv_name TYPE string.
    DATA mv_email TYPE string.
ENDCLASS.

CLASS ltd_user_record IMPLEMENTATION.
  METHOD zif_abapgit_user_record~get_name.
    rv_name = mv_name.
  ENDMETHOD.
  METHOD zif_abapgit_user_record~get_email.
    rv_email = mv_email.
  ENDMETHOD.
  METHOD zif_abapgit_user_record~get_title.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_transport_2_branch DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zcl_abapgit_transport_2_branch.
    DATA mo_user TYPE REF TO ltd_persist_user.
    DATA mo_record TYPE REF TO ltd_user_record.
    DATA mi_prev_user TYPE REF TO zif_abapgit_persist_user.

    METHODS setup.
    METHODS teardown.
    METHODS uses_repo_git_user FOR TESTING RAISING zcx_abapgit_exception.
    METHODS uses_default_git_user FOR TESTING RAISING zcx_abapgit_exception.
    METHODS uses_user_record_and_fallback FOR TESTING RAISING zcx_abapgit_exception.

ENDCLASS.

CLASS ltcl_transport_2_branch IMPLEMENTATION.

  METHOD setup.
    mi_prev_user = zcl_abapgit_persist_factory=>get_user( ).
    CREATE OBJECT mo_user.
    zcl_abapgit_persist_injector=>set_current_user( mo_user ).
    CREATE OBJECT mo_record.
    zcl_abapgit_env_injector=>set_user_record( mo_record ).
    CREATE OBJECT mo_cut.
  ENDMETHOD.

  METHOD teardown.
    DATA li_empty_record TYPE REF TO zif_abapgit_user_record.

    zcl_abapgit_persist_injector=>set_current_user( mi_prev_user ).
    zcl_abapgit_env_injector=>set_user_record( li_empty_record ).
  ENDMETHOD.

  METHOD uses_repo_git_user.

    DATA: ls_tr      TYPE zif_abapgit_definitions=>ty_transport_to_branch,
          ls_comment TYPE zif_abapgit_git_definitions=>ty_comment.

    ls_tr-commit_text      = 'DEVK900100'.
    mo_user->mv_repo_name  = 'Repo Dev'.
    mo_user->mv_repo_email = 'repo.dev@example.org'.
    mo_user->mv_default_name  = 'Default Dev'.
    mo_user->mv_default_email = 'default@example.org'.

    ls_comment = mo_cut->generate_commit_message(
      is_transport_to_branch = ls_tr
      iv_repo_url            = 'https://github.com/org/repo.git' ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'Repo Dev'
      act = ls_comment-committer-name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'repo.dev@example.org'
      act = ls_comment-committer-email ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'DEVK900100'
      act = ls_comment-comment ).

  ENDMETHOD.

  METHOD uses_default_git_user.

    DATA: ls_tr      TYPE zif_abapgit_definitions=>ty_transport_to_branch,
          ls_comment TYPE zif_abapgit_git_definitions=>ty_comment.

    ls_tr-commit_text         = 'DEVK900101'.
    mo_user->mv_default_name  = 'Default Dev'.
    mo_user->mv_default_email = 'default@example.org'.

    ls_comment = mo_cut->generate_commit_message(
      is_transport_to_branch = ls_tr
      iv_repo_url            = 'https://github.com/org/repo.git' ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'Default Dev'
      act = ls_comment-committer-name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'default@example.org'
      act = ls_comment-committer-email ).

  ENDMETHOD.

  METHOD uses_user_record_and_fallback.

    DATA: ls_tr      TYPE zif_abapgit_definitions=>ty_transport_to_branch,
          ls_comment TYPE zif_abapgit_git_definitions=>ty_comment.

    ls_tr-commit_text   = 'DEVK900102'.
    mo_record->mv_name  = 'SAP Master Name'.
    mo_record->mv_email = 'sap.master@example.org'.

    ls_comment = mo_cut->generate_commit_message( ls_tr ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'SAP Master Name'
      act = ls_comment-committer-name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'sap.master@example.org'
      act = ls_comment-committer-email ).

    CLEAR mo_record->mv_name.
    CLEAR mo_record->mv_email.
    ls_comment = mo_cut->generate_commit_message( ls_tr ).

    cl_abap_unit_assert=>assert_equals(
      exp = |{ sy-uname }|
      act = ls_comment-committer-name ).
    cl_abap_unit_assert=>assert_equals(
      exp = |{ sy-uname }@localhost|
      act = ls_comment-committer-email ).

  ENDMETHOD.

ENDCLASS.
