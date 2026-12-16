CLASS ltcl_services_git DEFINITION DEFERRED.
CLASS zcl_abapgit_services_git DEFINITION LOCAL FRIENDS ltcl_services_git.

CLASS ltd_persist_user DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_persist_user.
    CONSTANTS c_repo_url TYPE string VALUE 'https://github.com/test/repo-user'.
    DATA mv_repo_name TYPE string.
    DATA mv_repo_email TYPE string.
    DATA mv_default_name TYPE string.
    DATA mv_default_email TYPE string.
ENDCLASS.

CLASS ltd_persist_user IMPLEMENTATION.
  METHOD zif_abapgit_persist_user~get_repo_git_user_name.
    IF iv_url = c_repo_url.
      rv_username = mv_repo_name.
    ENDIF.
  ENDMETHOD.
  METHOD zif_abapgit_persist_user~get_repo_git_user_email.
    IF iv_url = c_repo_url.
      rv_email = mv_repo_email.
    ENDIF.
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

CLASS ltd_repo DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_repo_online.
    DATA ms_data TYPE zif_abapgit_persistence=>ty_repo.
ENDCLASS.

CLASS ltd_repo IMPLEMENTATION.
  METHOD zif_abapgit_repo~get_name.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local_filtered.
  ENDMETHOD.
  METHOD zif_abapgit_repo~checksums.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize.
  ENDMETHOD.
  METHOD zif_abapgit_repo~deserialize_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_local.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_key.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_tadir_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_package.
  ENDMETHOD.
  METHOD zif_abapgit_repo~has_remote_source.
  ENDMETHOD.
  METHOD zif_abapgit_repo~is_offline.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~find_remote_dot_abapgit.
  ENDMETHOD.
  METHOD zif_abapgit_repo~create_new_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~delete_checks.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_dot_apack.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_log.
  ENDMETHOD.
  METHOD zif_abapgit_repo~get_data_config.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_object.
  ENDMETHOD.
  METHOD zif_abapgit_repo~refresh_local_objects.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_files_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo~set_local_settings.
  ENDMETHOD.
  METHOD zif_abapgit_repo~switch_repo_type.
  ENDMETHOD.
  METHOD zif_abapgit_repo~bind_listener.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_url.
    rv_url = ms_data-url.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_selected_branch.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~set_url.
    ms_data-url = iv_url.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~select_branch.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_selected_commit.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_current_remote.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~select_commit.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~switch_origin.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_switched_origin.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~push.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~create_branch.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~check_for_valid_branch.
  ENDMETHOD.
  METHOD zif_abapgit_repo_online~get_remote_settings.
  ENDMETHOD.
ENDCLASS.

CLASS ltd_exit DEFINITION FINAL FOR TESTING.
  PUBLIC SECTION.
    INTERFACES zif_abapgit_exit.
    CONSTANTS c_repo_url TYPE string VALUE 'https://github.com/test/exit'.
    DATA mv_name TYPE string.
    DATA mv_email TYPE string.
ENDCLASS.

CLASS ltd_exit IMPLEMENTATION.
  METHOD zif_abapgit_exit~adjust_pull_decisions.
  ENDMETHOD.
  METHOD zif_abapgit_exit~adjust_commit_message.
  ENDMETHOD.
  METHOD zif_abapgit_exit~adjust_display_commit_url.
  ENDMETHOD.
  METHOD zif_abapgit_exit~adjust_display_filename.
  ENDMETHOD.
  METHOD zif_abapgit_exit~allow_sap_objects.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_committer_info.
    IF iv_repo_url = c_repo_url.
      cv_name  = mv_name.
      cv_email = mv_email.
    ENDIF.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_password_popup_username.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_local_host.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_max_parallel_processes.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_proxy_authentication.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_proxy_port.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_proxy_url.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_rfc_server_group.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_supported_data_objects.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_supported_object_types.
  ENDMETHOD.
  METHOD zif_abapgit_exit~change_tadir.
  ENDMETHOD.
  METHOD zif_abapgit_exit~create_http_client.
  ENDMETHOD.
  METHOD zif_abapgit_exit~custom_serialize_abap_clif.
  ENDMETHOD.
  METHOD zif_abapgit_exit~deserialize_postprocess.
  ENDMETHOD.
  METHOD zif_abapgit_exit~post_pull.
  ENDMETHOD.
  METHOD zif_abapgit_exit~determine_transport_request.
  ENDMETHOD.
  METHOD zif_abapgit_exit~enable_adjust_commit_message.
  ENDMETHOD.
  METHOD zif_abapgit_exit~enhance_any_toolbar.
  ENDMETHOD.
  METHOD zif_abapgit_exit~enhance_repo_toolbar.
  ENDMETHOD.
  METHOD zif_abapgit_exit~get_ci_tests.
  ENDMETHOD.
  METHOD zif_abapgit_exit~get_ssl_id.
  ENDMETHOD.
  METHOD zif_abapgit_exit~http_client.
  ENDMETHOD.
  METHOD zif_abapgit_exit~on_event.
  ENDMETHOD.
  METHOD zif_abapgit_exit~pre_calculate_repo_status.
  ENDMETHOD.
  METHOD zif_abapgit_exit~serialize_postprocess.
  ENDMETHOD.
  METHOD zif_abapgit_exit~validate_after_push.
  ENDMETHOD.
  METHOD zif_abapgit_exit~validate_before_pull.
  ENDMETHOD.
  METHOD zif_abapgit_exit~validate_before_push.
  ENDMETHOD.
  METHOD zif_abapgit_exit~wall_message_list.
  ENDMETHOD.
  METHOD zif_abapgit_exit~wall_message_repo.
  ENDMETHOD.
ENDCLASS.

CLASS ltcl_services_git DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA mo_cut TYPE REF TO zcl_abapgit_services_git.
    DATA mo_user TYPE REF TO ltd_persist_user.
    DATA mo_record TYPE REF TO ltd_user_record.
    DATA mo_repo_online TYPE REF TO ltd_repo.
    DATA mo_exit TYPE REF TO ltd_exit.

    METHODS setup.
    METHODS uses_repo_git_user FOR TESTING RAISING zcx_abapgit_exception.
    METHODS uses_default_git_user FOR TESTING RAISING zcx_abapgit_exception.
    METHODS uses_user_record_and_fallback FOR TESTING RAISING zcx_abapgit_exception.
    METHODS uses_exit_git_user FOR TESTING RAISING zcx_abapgit_exception.

ENDCLASS.

CLASS ltcl_services_git IMPLEMENTATION.

  METHOD setup.
    CREATE OBJECT mo_user.
    zcl_abapgit_persist_injector=>set_current_user( mo_user ).
    CREATE OBJECT mo_record.
    zcl_abapgit_env_injector=>set_user_record( mo_record ).
    CREATE OBJECT mo_exit.
    zcl_abapgit_injector=>set_exit( mo_exit ).
    CREATE OBJECT mo_repo_online.
    CREATE OBJECT mo_cut.
  ENDMETHOD.

  METHOD uses_repo_git_user.

    DATA ls_commit TYPE zif_abapgit_services_git=>ty_commit_fields.

    mo_user->mv_repo_name     = 'Repo Dev'.
    mo_user->mv_repo_email    = 'repo.dev@example.org'.
    mo_user->mv_default_name  = 'Default Dev'.
    mo_user->mv_default_email = 'default@example.org'.
    mo_repo_online->zif_abapgit_repo_online~set_url( ltd_persist_user=>c_repo_url ).

    mo_cut->get_commit_defaults(
      EXPORTING
        ii_repo_online = mo_repo_online
      CHANGING
        cs_commit      = ls_commit ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'Repo Dev'
      act = ls_commit-committer_name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'repo.dev@example.org'
      act = ls_commit-committer_email ).

  ENDMETHOD.

  METHOD uses_default_git_user.

    DATA ls_commit TYPE zif_abapgit_services_git=>ty_commit_fields.

    mo_user->mv_default_name  = 'Default Dev'.
    mo_user->mv_default_email = 'default@example.org'.

    mo_cut->get_commit_defaults(
      EXPORTING
        ii_repo_online = mo_repo_online
      CHANGING
        cs_commit      = ls_commit ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'Default Dev'
      act = ls_commit-committer_name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'default@example.org'
      act = ls_commit-committer_email ).

  ENDMETHOD.

  METHOD uses_user_record_and_fallback.

    DATA ls_commit TYPE zif_abapgit_services_git=>ty_commit_fields.

    mo_record->mv_name  = 'SAP Master Name'.
    mo_record->mv_email = 'sap.master@example.org'.

    mo_cut->get_commit_defaults(
      EXPORTING
        ii_repo_online = mo_repo_online
      CHANGING
        cs_commit      = ls_commit ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'SAP Master Name'
      act = ls_commit-committer_name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'sap.master@example.org'
      act = ls_commit-committer_email ).

  ENDMETHOD.

  METHOD uses_exit_git_user.

    DATA ls_commit TYPE zif_abapgit_services_git=>ty_commit_fields.

    mo_exit->mv_name  = 'Theo Tester'.
    mo_exit->mv_email = 'theo@test.com'.
    mo_repo_online->zif_abapgit_repo_online~set_url( ltd_exit=>c_repo_url ).

    mo_cut->get_commit_defaults(
      EXPORTING
        ii_repo_online = mo_repo_online
      CHANGING
        cs_commit      = ls_commit ).

    cl_abap_unit_assert=>assert_equals(
      exp = 'Theo Tester'
      act = ls_commit-committer_name ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'theo@test.com'
      act = ls_commit-committer_email ).

  ENDMETHOD.

ENDCLASS.
