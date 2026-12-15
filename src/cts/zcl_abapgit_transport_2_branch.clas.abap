CLASS zcl_abapgit_transport_2_branch DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    METHODS create
      IMPORTING
        !ii_repo_online         TYPE REF TO zif_abapgit_repo_online
        !is_transport_to_branch TYPE zif_abapgit_definitions=>ty_transport_to_branch
        !it_transport_objects   TYPE zif_abapgit_definitions=>ty_tadir_tt
      RAISING
        zcx_abapgit_exception .
  PROTECTED SECTION.

    METHODS generate_commit_message
      IMPORTING
        !is_transport_to_branch TYPE zif_abapgit_definitions=>ty_transport_to_branch
        !iv_repo_url            TYPE string OPTIONAL
      RETURNING
        VALUE(rs_comment)       TYPE zif_abapgit_git_definitions=>ty_comment
      RAISING
        zcx_abapgit_exception .
    METHODS stage_transport_objects
      IMPORTING
        !it_transport_objects TYPE zif_abapgit_definitions=>ty_tadir_tt
        !io_stage             TYPE REF TO zcl_abapgit_stage
        !is_stage_objects     TYPE zif_abapgit_definitions=>ty_stage_files
        !it_object_statuses   TYPE zif_abapgit_definitions=>ty_results_tt
      RAISING
        zcx_abapgit_exception .
  PRIVATE SECTION.
ENDCLASS.



CLASS zcl_abapgit_transport_2_branch IMPLEMENTATION.


  METHOD create.
    DATA:
      lv_branch_name     TYPE string,
      ls_comment         TYPE zif_abapgit_git_definitions=>ty_comment,
      lo_stage           TYPE REF TO zcl_abapgit_stage,
      ls_stage_objects   TYPE zif_abapgit_definitions=>ty_stage_files,
      lt_object_statuses TYPE zif_abapgit_definitions=>ty_results_tt.

    lv_branch_name = zcl_abapgit_git_branch_utils=>complete_heads_branch_name(
        zcl_abapgit_git_branch_utils=>normalize_branch_name( is_transport_to_branch-branch_name ) ).

    ii_repo_online->create_branch( lv_branch_name ).

    CREATE OBJECT lo_stage.

    ls_stage_objects = zcl_abapgit_stage_logic=>get_stage_logic( )->get( ii_repo_online ).

    lt_object_statuses = zcl_abapgit_repo_status=>calculate( ii_repo_online ).

    stage_transport_objects(
       it_transport_objects = it_transport_objects
       io_stage             = lo_stage
       is_stage_objects     = ls_stage_objects
       it_object_statuses   = lt_object_statuses ).

    ls_comment = generate_commit_message(
      is_transport_to_branch = is_transport_to_branch
      iv_repo_url            = ii_repo_online->get_url( ) ).

    zcl_abapgit_repo_factory=>get_repo_push( ii_repo_online )->push(
      is_comment = ls_comment
      io_stage   = lo_stage ).
  ENDMETHOD.


  METHOD generate_commit_message.

    DATA: li_user TYPE REF TO zif_abapgit_persist_user,
          li_exit TYPE REF TO zif_abapgit_exit.

    li_user = zcl_abapgit_persist_factory=>get_user( ).

    IF iv_repo_url IS NOT INITIAL.
      rs_comment-committer-name  = li_user->get_repo_git_user_name( iv_repo_url ).
      rs_comment-committer-email = li_user->get_repo_git_user_email( iv_repo_url ).
    ENDIF.

    IF rs_comment-committer-name IS INITIAL.
      rs_comment-committer-name = li_user->get_default_git_user_name( ).
    ENDIF.
    IF rs_comment-committer-name IS INITIAL.
      rs_comment-committer-name = zcl_abapgit_env_factory=>get_user_record( )->get_name( sy-uname ).
    ENDIF.

    IF rs_comment-committer-email IS INITIAL.
      rs_comment-committer-email = li_user->get_default_git_user_email( ).
    ENDIF.
    IF rs_comment-committer-email IS INITIAL.
      rs_comment-committer-email = zcl_abapgit_env_factory=>get_user_record( )->get_email( sy-uname ).
    ENDIF.

    li_exit = zcl_abapgit_exit=>get_instance( ).
    li_exit->change_committer_info(
      EXPORTING
        iv_repo_url = iv_repo_url
      CHANGING
        cv_name     = rs_comment-committer-name
        cv_email    = rs_comment-committer-email ).

    IF rs_comment-committer-name IS INITIAL.
      rs_comment-committer-name = sy-uname.
    ENDIF.
    IF rs_comment-committer-email IS INITIAL.
      rs_comment-committer-email = |{ rs_comment-committer-name }@localhost|.
    ENDIF.

    rs_comment-comment = is_transport_to_branch-commit_text.

  ENDMETHOD.


  METHOD stage_transport_objects.
    DATA lo_transport_objects TYPE REF TO zcl_abapgit_transport_objects.
    CREATE OBJECT lo_transport_objects
      EXPORTING
        it_transport_objects = it_transport_objects.

    lo_transport_objects->to_stage(
      io_stage           = io_stage
      is_stage_objects   = is_stage_objects
      it_object_statuses = it_object_statuses ).
  ENDMETHOD.
ENDCLASS.
