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
        !ii_repo_online  TYPE REF TO zif_abapgit_repo_online
        !iv_commit_text  TYPE string
      RETURNING
        VALUE(rs_commit) TYPE zif_abapgit_services_git=>ty_commit_fields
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
      ls_commit          TYPE zif_abapgit_services_git=>ty_commit_fields,
      lo_stage           TYPE REF TO zcl_abapgit_stage,
      ls_stage_objects   TYPE zif_abapgit_definitions=>ty_stage_files,
      lt_object_statuses TYPE zif_abapgit_definitions=>ty_results_tt.

    ls_commit = generate_commit_message(
      iv_commit_text = is_transport_to_branch-commit_text
      ii_repo_online = ii_repo_online ).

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

    zcl_abapgit_services_git=>commit(
      is_commit      = ls_commit
      ii_repo_online = ii_repo_online
      io_stage       = lo_stage ).

  ENDMETHOD.


  METHOD generate_commit_message.

    zcl_abapgit_services_git=>get_commit_defaults(
      EXPORTING
        iv_url    = ii_repo_online->get_url( )
      CHANGING
        cs_commit = rs_commit ).

    IF rs_commit-committer_name IS INITIAL.
      rs_commit-committer_name = sy-uname.
    ENDIF.
    IF rs_commit-committer_email IS INITIAL.
      rs_commit-committer_email = |{ rs_commit-committer_name }@localhost|.
    ENDIF.

    rs_commit-comment = iv_commit_text.

    zcl_abapgit_services_git=>validate_commit( rs_commit ).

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
