CLASS zcl_abapgit_services_git DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.

    CLASS-METHODS pull
      IMPORTING
        !iv_key TYPE zif_abapgit_persistence=>ty_repo-key
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS create_branch
      IMPORTING
        !iv_key TYPE zif_abapgit_persistence=>ty_repo-key
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS create_branch_from
      IMPORTING
        !iv_key TYPE zif_abapgit_persistence=>ty_repo-key
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS switch_branch
      IMPORTING
        !iv_key    TYPE zif_abapgit_persistence=>ty_repo-key
        !is_branch TYPE zif_abapgit_git_definitions=>ty_git_branch
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS delete_branch
      IMPORTING
        !iv_key    TYPE zif_abapgit_persistence=>ty_repo-key
        !is_branch TYPE zif_abapgit_git_definitions=>ty_git_branch
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS delete_tag
      IMPORTING
        !iv_key TYPE zif_abapgit_persistence=>ty_repo-key
        !is_tag TYPE zif_abapgit_git_definitions=>ty_git_tag
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS switch_tag
      IMPORTING
        !iv_key TYPE zif_abapgit_persistence=>ty_repo-key
        !is_tag TYPE zif_abapgit_git_definitions=>ty_git_tag
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS commit
      IMPORTING
        !ii_repo_online    TYPE REF TO zif_abapgit_repo_online
        !is_commit         TYPE zif_abapgit_services_git=>ty_commit_fields
        !io_stage          TYPE REF TO zcl_abapgit_stage
        !iv_save_committer TYPE abap_bool DEFAULT abap_false
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS get_commit_defaults
      IMPORTING
        !ii_repo_online TYPE REF TO zif_abapgit_repo_online
      CHANGING
        !cs_commit      TYPE zif_abapgit_services_git=>ty_commit_fields
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS validate_commit
      IMPORTING
        !is_commit TYPE zif_abapgit_services_git=>ty_commit_fields
      RAISING
        zcx_abapgit_exception.

  PROTECTED SECTION.
  PRIVATE SECTION.

    CLASS-METHODS create_branch_common
      IMPORTING
        !iv_key                TYPE zif_abapgit_persistence=>ty_repo-key
        !iv_source_branch_name TYPE string
        !iv_source_commit      TYPE zif_abapgit_git_definitions=>ty_sha1
      RAISING
        zcx_abapgit_exception.

ENDCLASS.



CLASS zcl_abapgit_services_git IMPLEMENTATION.


  METHOD commit.

    DATA: ls_comment TYPE zif_abapgit_git_definitions=>ty_comment,
          li_user    TYPE REF TO zif_abapgit_persist_user.

    IF iv_save_committer = abap_true.
      li_user = zcl_abapgit_persist_factory=>get_user( ).
      li_user->set_repo_git_user_name( iv_url      = ii_repo_online->get_url( )
                                       iv_username = is_commit-committer_name ).
      li_user->set_repo_git_user_email( iv_url   = ii_repo_online->get_url( )
                                        iv_email = is_commit-committer_email ).
    ENDIF.

    validate_commit( is_commit ).

    ls_comment-committer-name  = is_commit-committer_name.
    ls_comment-committer-email = is_commit-committer_email.
    ls_comment-author-name     = is_commit-author_name.
    ls_comment-author-email    = is_commit-author_email.
    ls_comment-comment         = is_commit-comment.

    IF NOT is_commit-body IS INITIAL.
      CONCATENATE ls_comment-comment '' is_commit-body
        INTO ls_comment-comment SEPARATED BY cl_abap_char_utilities=>newline.
    ENDIF.

    zcl_abapgit_repo_factory=>get_repo_push( ii_repo_online )->push(
      is_comment = ls_comment
      io_stage   = io_stage ).

  ENDMETHOD.


  METHOD create_branch.

    DATA: lv_name               TYPE string,
          lv_cancel             TYPE abap_bool,
          li_repo_online        TYPE REF TO zif_abapgit_repo_online,
          lv_msg                TYPE string,
          li_popups             TYPE REF TO zif_abapgit_popups,
          lv_source_branch_name TYPE string.


    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).
    lv_source_branch_name = li_repo_online->get_selected_branch( ).

    li_popups = zcl_abapgit_ui_factory=>get_popups( ).
    li_popups->create_branch_popup(
      EXPORTING
        iv_source_branch_name = lv_source_branch_name
      IMPORTING
        ev_name               = lv_name
        ev_cancel             = lv_cancel ).

    IF lv_cancel = abap_true.
      RAISE EXCEPTION TYPE zcx_abapgit_cancel.
    ENDIF.

    li_repo_online->create_branch( lv_name ).

    lv_msg = |Branch switched from { zcl_abapgit_git_branch_utils=>get_display_name( lv_source_branch_name )
      } to new branch { zcl_abapgit_git_branch_utils=>get_display_name( lv_name ) }|.
    MESSAGE lv_msg TYPE 'S'.

  ENDMETHOD.


  METHOD create_branch_common.

    DATA: lv_name        TYPE string,
          lv_cancel      TYPE abap_bool,
          li_repo_online TYPE REF TO zif_abapgit_repo_online,
          lv_msg         TYPE string,
          li_popups      TYPE REF TO zif_abapgit_popups.


    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    li_popups = zcl_abapgit_ui_factory=>get_popups( ).
    li_popups->create_branch_popup(
      EXPORTING
        iv_source_branch_name = iv_source_branch_name
      IMPORTING
        ev_name               = lv_name
        ev_cancel             = lv_cancel ).

    IF lv_cancel = abap_true.
      RAISE EXCEPTION TYPE zcx_abapgit_cancel.
    ENDIF.

    li_repo_online->create_branch(
      iv_name = lv_name
      iv_from = iv_source_commit ).

    lv_msg = |Branch created from { zcl_abapgit_git_branch_utils=>get_display_name( iv_source_branch_name )
      } as new branch { zcl_abapgit_git_branch_utils=>get_display_name( lv_name ) }|.
    MESSAGE lv_msg TYPE 'S'.

  ENDMETHOD.


  METHOD create_branch_from.

    DATA: li_repo_online   TYPE REF TO zif_abapgit_repo_online,
          li_popups        TYPE REF TO zif_abapgit_popups,
          ls_source_branch TYPE zif_abapgit_git_definitions=>ty_git_branch.


    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    " Choose the source branch that the new branch will be created from
    li_popups = zcl_abapgit_ui_factory=>get_popups( ).
    ls_source_branch = li_popups->branch_list_popup(
      iv_url                 = li_repo_online->get_url( )
      iv_default_branch      = li_repo_online->get_selected_branch( )
      iv_title               = 'Create Branch From'
      iv_text                = 'Select the source branch for the new branch'
      iv_show_switch_message = abap_false ).
    IF ls_source_branch-name IS INITIAL.
      RAISE EXCEPTION TYPE zcx_abapgit_cancel.
    ENDIF.

    create_branch_common(
      iv_key                = iv_key
      iv_source_branch_name = ls_source_branch-name
      iv_source_commit      = ls_source_branch-sha1 ).

  ENDMETHOD.


  METHOD delete_branch.

    DATA: li_repo_online TYPE REF TO zif_abapgit_repo_online,
          lv_msg         TYPE string.


    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    zcl_abapgit_git_porcelain=>delete_branch(
      iv_url    = li_repo_online->get_url( )
      is_branch = is_branch ).

    lv_msg = |Branch { is_branch-display_name } deleted|.
    MESSAGE lv_msg TYPE 'S'.

  ENDMETHOD.


  METHOD delete_tag.

    DATA: li_repo_online TYPE REF TO zif_abapgit_repo_online,
          lv_text        TYPE string.

    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    zcl_abapgit_git_porcelain=>delete_tag(
      iv_url = li_repo_online->get_url( )
      is_tag = is_tag ).

    lv_text = |Tag { is_tag-display_name } deleted|.

    MESSAGE lv_text TYPE 'S'.

  ENDMETHOD.


  METHOD get_commit_defaults.

    DATA:
      lv_repo_url      TYPE string,
      li_user_settings TYPE REF TO zif_abapgit_persist_user,
      li_user_record   TYPE REF TO zif_abapgit_user_record,
      li_exit          TYPE REF TO zif_abapgit_exit.

    li_user_settings = zcl_abapgit_persist_factory=>get_user( ).
    li_user_record   = zcl_abapgit_env_factory=>get_user_record( ).
    lv_repo_url      = ii_repo_online->get_url( ).

    IF cs_commit-committer_name IS INITIAL AND lv_repo_url IS NOT INITIAL.
      cs_commit-committer_name = li_user_settings->get_repo_git_user_name( lv_repo_url ).
    ENDIF.
    IF cs_commit-committer_name IS INITIAL.
      cs_commit-committer_name = li_user_settings->get_default_git_user_name( ).
    ENDIF.
    IF cs_commit-committer_name IS INITIAL.
      cs_commit-committer_name = li_user_record->get_name( sy-uname ).
    ENDIF.

    IF cs_commit-committer_email IS INITIAL AND lv_repo_url IS NOT INITIAL.
      cs_commit-committer_email = li_user_settings->get_repo_git_user_email( lv_repo_url ).
    ENDIF.
    IF cs_commit-committer_email IS INITIAL.
      cs_commit-committer_email = li_user_settings->get_default_git_user_email( ).
    ENDIF.
    IF cs_commit-committer_email IS INITIAL.
      cs_commit-committer_email = li_user_record->get_email( sy-uname ).
    ENDIF.

    li_exit = zcl_abapgit_exit=>get_instance( ).
    li_exit->change_committer_info(
      EXPORTING
        iv_repo_url = lv_repo_url
      CHANGING
        cv_name     = cs_commit-committer_name
        cv_email    = cs_commit-committer_email ).

  ENDMETHOD.


  METHOD pull.

    DATA: li_repo TYPE REF TO zif_abapgit_repo.

    li_repo = zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    li_repo->refresh( ).

    zcl_abapgit_services_repo=>gui_deserialize( li_repo ).

  ENDMETHOD.


  METHOD switch_branch.

    DATA li_repo_online TYPE REF TO zif_abapgit_repo_online.


    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    IF is_branch-name = zif_abapgit_popups=>c_new_branch_label.
      create_branch( iv_key ).
      RETURN.
    ENDIF.

    IF is_branch-name = zif_abapgit_popups=>c_new_branch_from_label.
      create_branch_from( iv_key ).
      RETURN.
    ENDIF.

    " Reset commit and pull request
    li_repo_online->select_commit( '' ).
    li_repo_online->switch_origin( '' ).

    li_repo_online->select_branch( is_branch-name ).
    COMMIT WORK AND WAIT.

  ENDMETHOD.


  METHOD switch_tag.

    DATA: li_repo_online TYPE REF TO zif_abapgit_repo_online,
          lv_text        TYPE string.

    li_repo_online ?= zcl_abapgit_repo_srv=>get_instance( )->get( iv_key ).

    " Reset commit and pull request
    li_repo_online->select_commit( '' ).
    li_repo_online->switch_origin( '' ).

    li_repo_online->select_branch( zcl_abapgit_git_tag=>remove_peel( is_tag-name ) ).

    COMMIT WORK AND WAIT.

    lv_text = |Tag switched to { is_tag-display_name } |.

    MESSAGE lv_text TYPE 'S'.

  ENDMETHOD.


  METHOD validate_commit.

    IF is_commit-committer_name IS INITIAL.
      zcx_abapgit_exception=>raise( 'Commit: Committer name empty' ).
    ELSEIF is_commit-committer_email IS INITIAL.
      zcx_abapgit_exception=>raise( 'Commit: Committer email empty' ).
    ELSEIF is_commit-author_email IS NOT INITIAL AND is_commit-author_name IS INITIAL.
      zcx_abapgit_exception=>raise( 'Commit: Author name empty' ). " Opposite should be OK ?
    ELSEIF is_commit-comment IS INITIAL.
      zcx_abapgit_exception=>raise( 'Commit: empty comment' ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
