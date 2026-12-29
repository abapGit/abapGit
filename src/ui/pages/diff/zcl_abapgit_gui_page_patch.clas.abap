CLASS zcl_abapgit_gui_page_patch DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_gui_page_diff_base
  CREATE PUBLIC.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_gui_diff_extra.

    CLASS-METHODS create
      IMPORTING
        !iv_key        TYPE zif_abapgit_persistence=>ty_repo-key
        !is_file       TYPE zif_abapgit_git_definitions=>ty_file OPTIONAL
        !is_object     TYPE zif_abapgit_definitions=>ty_item OPTIONAL
        !it_files      TYPE zif_abapgit_definitions=>ty_stage_tt OPTIONAL
        !iv_changed_by TYPE syuname OPTIONAL
        !iv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result DEFAULT zif_abapgit_definitions=>c_sci_result-no_run
      RETURNING
        VALUE(ri_page) TYPE REF TO zif_abapgit_gui_renderable
      RAISING
        zcx_abapgit_exception.

    METHODS constructor
      IMPORTING
        !iv_key        TYPE zif_abapgit_persistence=>ty_repo-key
        !is_file       TYPE zif_abapgit_git_definitions=>ty_file OPTIONAL
        !is_object     TYPE zif_abapgit_definitions=>ty_item OPTIONAL
        !it_files      TYPE zif_abapgit_definitions=>ty_stage_tt OPTIONAL
        !iv_changed_by TYPE syuname OPTIONAL
        !iv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result DEFAULT zif_abapgit_definitions=>c_sci_result-no_run
      RAISING
        zcx_abapgit_exception.

    METHODS continue_patching
      IMPORTING
        !is_commit            TYPE zif_abapgit_services_git=>ty_commit_fields
      RETURNING
        VALUE(rv_has_changes) TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS get_patch_data
      IMPORTING
        !iv_patch      TYPE string
      EXPORTING
        !ev_file_id    TYPE string
        !ev_line_index TYPE string
      RAISING
        zcx_abapgit_exception.

    METHODS:
      zif_abapgit_gui_event_handler~on_event REDEFINITION,
      zif_abapgit_gui_hotkeys~get_hotkey_actions REDEFINITION,
      zif_abapgit_gui_renderable~render REDEFINITION.

  PROTECTED SECTION.

    METHODS:
      add_menu_begin REDEFINITION,
      add_menu_end REDEFINITION,
      get_sci_result REDEFINITION,
      refresh REDEFINITION.

  PRIVATE SECTION.

    CONSTANTS:
      BEGIN OF c_patch_actions,
        stage TYPE string VALUE 'patch_stage',
      END OF c_patch_actions .
    " Form field with the ids of all ticked lines
    CONSTANTS c_field_selected TYPE string VALUE 'selected' .
    " The files with the selection while the page is for review only
    DATA mt_kept_selection TYPE zif_abapgit_gui_diff=>ty_file_diffs .
    DATA mv_section_count TYPE i .
    DATA ms_object TYPE zif_abapgit_definitions=>ty_item.
    DATA mt_files TYPE zif_abapgit_definitions=>ty_stage_tt.
    DATA ms_commit TYPE zif_abapgit_services_git=>ty_commit_fields.
    DATA mi_repo_online TYPE REF TO zif_abapgit_repo_online .
    DATA mv_sci_result TYPE zif_abapgit_definitions=>ty_sci_result .

    METHODS render_patch
      IMPORTING
        !ii_html      TYPE REF TO zif_abapgit_html
        !iv_file_id   TYPE string
        !iv_fstate    TYPE c
        !is_diff_line TYPE zif_abapgit_definitions=>ty_diff
        !iv_index     TYPE sy-tabix
      RAISING
        zcx_abapgit_exception .
    METHODS render_patch_head
      IMPORTING
        !ii_html TYPE REF TO zif_abapgit_html
        !is_diff TYPE zif_abapgit_gui_diff=>ty_file_diff .
    METHODS apply_selection
      IMPORTING
        !ii_event TYPE REF TO zif_abapgit_gui_event
      RAISING
        zcx_abapgit_exception .
    METHODS clear_selection
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS count_selected_lines
      IMPORTING
        !it_diff_files  TYPE zif_abapgit_gui_diff=>ty_file_diffs
      RETURNING
        VALUE(rv_count) TYPE i .
    METHODS restore_patch_flags
      IMPORTING
        !it_diff_files_old TYPE zif_abapgit_gui_diff=>ty_file_diffs
      RAISING
        zcx_abapgit_exception .
    METHODS build_stage
      RETURNING
        VALUE(ro_stage) TYPE REF TO zcl_abapgit_stage
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS are_all_changes_selected
      IMPORTING
        !it_diff               TYPE zif_abapgit_definitions=>ty_diffs_tt
      RETURNING
        VALUE(rv_all_selected) TYPE abap_bool .
    CLASS-METHODS is_file_selectable
      IMPORTING
        !is_diff             TYPE zif_abapgit_gui_diff=>ty_file_diff
      RETURNING
        VALUE(rv_selectable) TYPE abap_bool .
    METHODS set_line_selected
      IMPORTING
        !ii_diff      TYPE REF TO zif_abapgit_diff
        !is_diff_line TYPE zif_abapgit_definitions=>ty_diff
        !iv_selected  TYPE abap_bool
      RAISING
        zcx_abapgit_exception .
    METHODS get_diff_object
      IMPORTING
        !iv_file_id    TYPE string
      RETURNING
        VALUE(ri_diff) TYPE REF TO zif_abapgit_diff
      RAISING
        zcx_abapgit_exception .
    METHODS get_diff_line
      IMPORTING
        !ii_diff       TYPE REF TO zif_abapgit_diff
        !iv_line_index TYPE string
      RETURNING
        VALUE(rs_diff) TYPE zif_abapgit_definitions=>ty_diff
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS is_patch_line_possible
      IMPORTING
        !is_diff_line                    TYPE zif_abapgit_definitions=>ty_diff
      RETURNING
        VALUE(rv_is_patch_line_possible) TYPE abap_bool .
    METHODS render_scripts
      RETURNING
        VALUE(ri_html) TYPE REF TO zif_abapgit_html
      RAISING
        zcx_abapgit_exception .
ENDCLASS.



CLASS zcl_abapgit_gui_page_patch IMPLEMENTATION.


  METHOD add_menu_begin.

    io_menu->add(
        iv_txt   = c_action_texts-refresh_local
        iv_typ   = zif_abapgit_html=>c_action_type-dummy
        iv_act   = c_actions-refresh_local
        iv_id    = c_actions-refresh_local
        iv_title = c_action_titles-refresh_local ).

    io_menu->add(
        iv_txt   = c_action_texts-refresh_all
        iv_typ   = zif_abapgit_html=>c_action_type-dummy
        iv_act   = c_actions-refresh_all
        iv_id    = c_actions-refresh_all
        iv_title = c_action_titles-refresh_all ).

  ENDMETHOD.


  METHOD add_menu_end.

    io_menu->add( iv_txt = 'Stage'
                  iv_act = c_patch_actions-stage
                  iv_id  = 'stage'
                  iv_typ = zif_abapgit_html=>c_action_type-dummy ).

    " Dummy links, the actions are sent with the selection in JS (based on ID)
    add_view_sub_menu(
      io_menu = io_menu
      iv_typ  = zif_abapgit_html=>c_action_type-dummy ).

    io_menu->add( iv_txt = 'Back'
                  iv_act = zif_abapgit_definitions=>c_action-go_back ).

  ENDMETHOD.


  METHOD apply_selection.

    DATA:
      lt_selected   TYPE string_table,
      lv_selected   LIKE LINE OF lt_selected,
      lv_file_id    TYPE string,
      lv_line_index TYPE string,
      li_diff       TYPE REF TO zif_abapgit_diff.

    IF is_review_only( ) = abap_true.
      RETURN. " The page has no checkboxes, the selection is kept
    ENDIF.

    " The page always sends all ticked lines, they replace the earlier selection
    clear_selection( ).

    SPLIT ii_event->form_data( )->get( c_field_selected ) AT ',' INTO TABLE lt_selected.

    LOOP AT lt_selected INTO lv_selected.

      get_patch_data(
        EXPORTING
          iv_patch      = lv_selected
        IMPORTING
          ev_file_id    = lv_file_id
          ev_line_index = lv_line_index ).

      li_diff = get_diff_object( lv_file_id ).

      set_line_selected(
        ii_diff      = li_diff
        is_diff_line = get_diff_line( ii_diff       = li_diff
                                      iv_line_index = lv_line_index )
        iv_selected  = abap_true ).

    ENDLOOP.

  ENDMETHOD.


  METHOD are_all_changes_selected.

    FIELD-SYMBOLS <ls_diff> LIKE LINE OF it_diff.

    rv_all_selected = abap_true.

    LOOP AT it_diff ASSIGNING <ls_diff> WHERE patch_flag = abap_false.
      IF is_patch_line_possible( <ls_diff> ) = abap_true.
        rv_all_selected = abap_false.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD build_stage.

    " Always a new stage: files deselected since the last one must not stay in it
    DATA: lt_diff          TYPE zif_abapgit_definitions=>ty_diffs_tt,
          ls_status        TYPE zif_abapgit_definitions=>ty_result,
          lv_data          TYPE xstring,
          lv_all_selected  TYPE abap_bool,
          lo_git_add_patch TYPE REF TO zcl_abapgit_git_add_patch.

    FIELD-SYMBOLS: <ls_diff_file> LIKE LINE OF mt_diff_files.

    IF is_review_only( ) = abap_true.
      zcx_abapgit_exception=>raise( |Switch off the "Ignore" options in the View menu to stage changes| ).
    ENDIF.

    CREATE OBJECT ro_stage.

    LOOP AT mt_diff_files ASSIGNING <ls_diff_file>.

      IF <ls_diff_file>-o_diff IS NOT BOUND.
        " When we deal with binary files we don't have a diff object.
        " There's nothing to do because they cannot be patched
        CONTINUE.
      ENDIF.

      lt_diff = <ls_diff_file>-o_diff->get( ).

      READ TABLE lt_diff TRANSPORTING NO FIELDS
                         WITH KEY patch_flag = abap_true.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.

      lv_all_selected = are_all_changes_selected( lt_diff ).

      IF <ls_diff_file>-lstate = zif_abapgit_definitions=>c_state-deleted AND lv_all_selected = abap_true.

        ls_status-lstate = zif_abapgit_definitions=>c_state-deleted.
        ro_stage->rm(
          iv_path     = <ls_diff_file>-path
          is_status   = ls_status
          iv_filename = <ls_diff_file>-filename ).

      ELSE.

        IF <ls_diff_file>-lstate = zif_abapgit_definitions=>c_state-added AND lv_all_selected = abap_true.
          ls_status-lstate = zif_abapgit_definitions=>c_state-added.
        ELSE.
          ls_status-lstate = zif_abapgit_definitions=>c_state-modified.
        ENDIF.

        IF lv_all_selected = abap_true.
          lv_data = <ls_diff_file>-local_data.
        ELSE.
          CREATE OBJECT lo_git_add_patch
            EXPORTING
              it_diff = lt_diff
              iv_new  = <ls_diff_file>-local_data
              iv_old  = <ls_diff_file>-remote_data.
          lv_data = lo_git_add_patch->get_patch_binary( ).
        ENDIF.

        ro_stage->add(
          iv_path     = <ls_diff_file>-path
          iv_filename = <ls_diff_file>-filename
          is_status   = ls_status
          iv_data     = lv_data ).

      ENDIF.

    ENDLOOP.

    IF ro_stage->count( ) = 0.
      zcx_abapgit_exception=>raise( |Nothing selected| ).
    ENDIF.

  ENDMETHOD.


  METHOD clear_selection.

    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.

    FIELD-SYMBOLS <ls_diff_file> LIKE LINE OF mt_diff_files.
    FIELD-SYMBOLS <ls_diff> LIKE LINE OF lt_diff.

    LOOP AT mt_diff_files ASSIGNING <ls_diff_file> WHERE o_diff IS BOUND.
      lt_diff = <ls_diff_file>-o_diff->get( ).
      LOOP AT lt_diff ASSIGNING <ls_diff> WHERE patch_flag = abap_true.
        set_line_selected(
          ii_diff      = <ls_diff_file>-o_diff
          is_diff_line = <ls_diff>
          iv_selected  = abap_false ).
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD constructor.

    DATA ls_file LIKE LINE OF mt_files.

    super->constructor(
      iv_key        = iv_key
      is_file       = is_file
      is_object     = is_object
      it_files      = it_files
      iv_changed_by = iv_changed_by ).

    IF mi_repo->is_offline( ) = abap_true.
      zcx_abapgit_exception=>raise( |Patching is only possible for online repositories.| ).
    ENDIF.

* access "me" after the super constructor has been called
    mi_extra = me.

    mi_repo_online ?= mi_repo.
    mv_sci_result = iv_sci_result.
    ms_object = is_object.
    mt_files = it_files.
    IF is_file IS NOT INITIAL.
      " Use the file filter so a fully committed or deleted file disappears from the diff
      ls_file-file = is_file.
      INSERT ls_file INTO TABLE mt_files.
    ENDIF.

    " While patching we always want to be in split mode
    CLEAR mv_unified.

  ENDMETHOD.


  METHOD continue_patching.

    DATA ls_settings TYPE zif_abapgit_persistence=>ty_repo-local_settings.
    DATA li_inspector TYPE REF TO zif_abapgit_code_inspector.
    DATA lt_results TYPE zif_abapgit_code_inspector=>ty_results.

    " Rebuild against the pushed HEAD; old line numbers and selections are no longer valid
    CLEAR mt_kept_selection.
    ms_commit = is_commit.
    CLEAR: ms_commit-comment, ms_commit-body.
    refresh_full( ).
    calculate_diff(
      is_object = ms_object
      it_files  = mt_files ).
    rv_has_changes = boolc( mt_diff_files IS NOT INITIAL ).

    " The refreshed SAP objects need a fresh inspection before the next commit
    mv_sci_result = zif_abapgit_definitions=>c_sci_result-no_run.
    ls_settings = mi_repo->get_local_settings( ).
    IF rv_has_changes = abap_true AND ls_settings-code_inspector_check_variant IS NOT INITIAL.
      li_inspector = zcl_abapgit_code_inspector=>get_code_inspector( mi_repo->get_package( ) ).
      lt_results = li_inspector->run(
        iv_variant = ls_settings-code_inspector_check_variant
        iv_save    = abap_true ).
      mv_sci_result = zif_abapgit_definitions=>c_sci_result-passed.
      READ TABLE lt_results WITH KEY kind = 'W' TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        mv_sci_result = zif_abapgit_definitions=>c_sci_result-warning.
      ENDIF.
      READ TABLE lt_results WITH KEY kind = 'E' TRANSPORTING NO FIELDS.
      IF sy-subrc = 0.
        mv_sci_result = zif_abapgit_definitions=>c_sci_result-failed.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD count_selected_lines.

    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.

    FIELD-SYMBOLS <ls_diff_file> LIKE LINE OF it_diff_files.

    LOOP AT it_diff_files ASSIGNING <ls_diff_file> WHERE o_diff IS BOUND.
      lt_diff = <ls_diff_file>-o_diff->get( ).
      LOOP AT lt_diff TRANSPORTING NO FIELDS WHERE patch_flag = abap_true.
        rv_count = rv_count + 1.
      ENDLOOP.
    ENDLOOP.

  ENDMETHOD.


  METHOD create.

    DATA lo_component TYPE REF TO zcl_abapgit_gui_page_patch.

    CREATE OBJECT lo_component
      EXPORTING
        iv_key        = iv_key
        is_file       = is_file
        is_object     = is_object
        it_files      = it_files
        iv_changed_by = iv_changed_by
        iv_sci_result = iv_sci_result.

    ri_page = zcl_abapgit_gui_page_hoc=>create(
      iv_page_title         = 'Patch'
      iv_page_layout        = zcl_abapgit_gui_page=>c_page_layout-full_width
      ii_page_menu_provider = lo_component
      ii_child_component    = lo_component ).

  ENDMETHOD.


  METHOD get_sci_result.

    rv_sci_result = mv_sci_result.

  ENDMETHOD.


  METHOD get_diff_line.

    DATA: lt_diff       TYPE zif_abapgit_definitions=>ty_diffs_tt,
          lv_line_index TYPE sy-tabix.


    lv_line_index = iv_line_index.
    lt_diff = ii_diff->get( ).

    READ TABLE lt_diff INTO rs_diff
                       INDEX lv_line_index.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid line index { lv_line_index }| ).
    ENDIF.

  ENDMETHOD.


  METHOD get_diff_object.

    FIELD-SYMBOLS: <ls_diff_file> LIKE LINE OF mt_diff_files.

    READ TABLE mt_diff_files ASSIGNING <ls_diff_file> WITH KEY id = iv_file_id.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid file { iv_file_id }| ).
    ENDIF.

    " Checked here too, the page does not offer them
    IF is_file_selectable( <ls_diff_file> ) = abap_false.
      zcx_abapgit_exception=>raise( |Changes in { <ls_diff_file>-filename } cannot be selected| ).
    ENDIF.

    ri_diff = <ls_diff_file>-o_diff.

  ENDMETHOD.


  METHOD get_patch_data.

    DATA: lv_section TYPE string.

    CLEAR: ev_file_id, ev_line_index.

    FIND FIRST OCCURRENCE OF REGEX `patch_line` && `_(.*)_(\d)+_(\d+)`
         IN iv_patch
         SUBMATCHES ev_file_id lv_section ev_line_index ##REGEX_POSIX.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Invalid patch| ).
    ENDIF.

  ENDMETHOD.


  METHOD is_file_selectable.

    DATA lt_diff TYPE zif_abapgit_definitions=>ty_diffs_tt.

    FIELD-SYMBOLS <ls_diff> LIKE LINE OF lt_diff.

    " Files changed only in the remote are someone else's changes, committing them would undo these
    IF is_diff-fstate = c_fstate-remote OR is_diff-o_diff IS NOT BOUND.
      RETURN.
    ENDIF.

    " An empty file has no line to select
    lt_diff = is_diff-o_diff->get( ).
    LOOP AT lt_diff ASSIGNING <ls_diff>.
      IF is_patch_line_possible( <ls_diff> ) = abap_true.
        rv_selectable = abap_true.
        RETURN.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD is_patch_line_possible.

    IF is_diff_line-result = zif_abapgit_definitions=>c_diff-update
    OR is_diff_line-result = zif_abapgit_definitions=>c_diff-insert
    OR is_diff_line-result = zif_abapgit_definitions=>c_diff-delete.
      rv_is_patch_line_possible = abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD refresh.

    DATA lt_diff_files_old LIKE mt_diff_files.

    IF mt_kept_selection IS INITIAL.
      lt_diff_files_old = mt_diff_files.
    ELSE.
      lt_diff_files_old = mt_kept_selection.
    ENDIF.

    super->refresh( iv_action ).

    IF is_review_only( ) = abap_true.
      mt_kept_selection = lt_diff_files_old.
    ELSE.
      CLEAR mt_kept_selection.
      restore_patch_flags( lt_diff_files_old ).
    ENDIF.

  ENDMETHOD.


  METHOD render_patch.

    ii_html->add( |<td class="patch">| ).

    IF iv_fstate <> c_fstate-remote
        AND is_review_only( ) = abap_false
        AND is_patch_line_possible( is_diff_line ) = abap_true.
      ii_html->add_checkbox(
        iv_id      = |patch_line_{ iv_file_id }_{ mv_section_count }_{ iv_index }|
        iv_checked = is_diff_line-patch_flag ).
    ENDIF.

    ii_html->add( |</td>| ).

  ENDMETHOD.


  METHOD render_patch_head.

    ii_html->add( |<th class="patch">| ).
    IF is_file_selectable( is_diff ) = abap_true AND is_review_only( ) = abap_false.
      ii_html->add_checkbox( |patch_file_{ is_diff-id }| ).
    ENDIF.
    ii_html->add( '</th>' ).

  ENDMETHOD.


  METHOD render_scripts.

    CREATE OBJECT ri_html TYPE zcl_abapgit_html.

    ri_html->set_title( cl_abap_typedescr=>describe_by_object_ref( me )->get_relative_name( ) ).
    ri_html->add( 'preparePatch();' ).
    ri_html->add( 'registerStagePatch();' ).

  ENDMETHOD.


  METHOD restore_patch_flags.

    DATA:
      lt_diff_old TYPE zif_abapgit_definitions=>ty_diffs_tt,
      lv_dropped  TYPE i,
      lv_message  TYPE string.

    FIELD-SYMBOLS:
      <ls_diff_file>     LIKE LINE OF mt_diff_files,
      <ls_diff_file_old> LIKE LINE OF it_diff_files_old,
      <ls_diff_old>      TYPE zif_abapgit_definitions=>ty_diff.

    LOOP AT mt_diff_files ASSIGNING <ls_diff_file>.

      READ TABLE it_diff_files_old ASSIGNING <ls_diff_file_old>
                                   WITH KEY secondary
                                   COMPONENTS path     = <ls_diff_file>-path
                                              filename = <ls_diff_file>-filename.
      IF sy-subrc <> 0.
        CONTINUE. " e.g. new objects
      ENDIF.

      IF <ls_diff_file_old>-o_diff IS NOT BOUND OR is_file_selectable( <ls_diff_file> ) = abap_false.
        CONTINUE. " e.g. binary files, or now changed only in the remote
      ENDIF.

      lt_diff_old = <ls_diff_file_old>-o_diff->get( ).

      LOOP AT lt_diff_old ASSIGNING <ls_diff_old>
                          WHERE patch_flag = abap_true.

        <ls_diff_file>-o_diff->set_patch_by_old_diff(
            is_diff_old   = <ls_diff_old>
            iv_patch_flag = abap_true ).

      ENDLOOP.

    ENDLOOP.

    lv_dropped = count_selected_lines( it_diff_files_old ) - count_selected_lines( mt_diff_files ).
    IF lv_dropped > 0.
      lv_message = |{ lv_dropped } selected line(s) changed and are no longer selected|.
      MESSAGE lv_message TYPE 'S' DISPLAY LIKE 'W'.
    ENDIF.

  ENDMETHOD.


  METHOD set_line_selected.

    DATA lv_line TYPE i.

    CASE is_diff_line-result.
      WHEN zif_abapgit_definitions=>c_diff-update
        OR zif_abapgit_definitions=>c_diff-insert.

        lv_line = is_diff_line-new_num.
        ii_diff->set_patch_new( iv_line_new   = lv_line
                                iv_patch_flag = iv_selected ).

      WHEN zif_abapgit_definitions=>c_diff-delete.

        lv_line = is_diff_line-old_num.
        ii_diff->set_patch_old( iv_line_old   = lv_line
                                iv_patch_flag = iv_selected ).

    ENDCASE.

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~insert_nav.

    " add beacon at beginning of file
    rv_insert_nav = abap_true.

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_beacon_begin_of_row.

    mv_section_count = mv_section_count + 1.

    ii_html->add( |<th class="patch">| ).
    IF is_file_selectable( is_diff ) = abap_true AND is_review_only( ) = abap_false.
      ii_html->add_checkbox( |patch_section_{ is_diff-id }_{ mv_section_count }| ).
    ENDIF.
    ii_html->add( '</th>' ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_diff_head_after_state.

    DATA: lv_act_id TYPE string.

    lv_act_id = |{ c_actions-refresh_local_object }_{ is_diff-obj_type }_{ is_diff-obj_name }|.

    IF is_diff-obj_type IS NOT INITIAL AND is_diff-obj_name IS NOT INITIAL.
      " Dummy link is handled in JS (based on ID)
      ii_html->add( '<span class="repo_name">' ).
      ii_html->add_a( iv_txt   = ii_html->icon( iv_name  = 'redo-alt-solid'
                                                iv_class = 'pad-sides'
                                                iv_hint  = 'Local refresh of this object' )
                      iv_id    = lv_act_id
                      iv_act   = lv_act_id
                      iv_typ   = zif_abapgit_html=>c_action_type-dummy
                      iv_class = |url| ).
      ii_html->add( '</span>' ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_line_split_row.

    render_patch( ii_html      = ii_html
                  iv_file_id   = iv_file_id
                  iv_fstate    = iv_fstate
                  is_diff_line = is_diff_line
                  iv_index     = iv_index ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_diff_extra~render_table_head_non_unified.

    render_patch_head( ii_html = ii_html
                       is_diff = is_diff ).

  ENDMETHOD.


  METHOD zif_abapgit_gui_event_handler~on_event.

    CASE ii_event->mv_action.
      WHEN c_patch_actions-stage.

        apply_selection( ii_event ).

        rs_handled-page = zcl_abapgit_gui_page_commit=>create(
          ii_repo_online = mi_repo_online
          io_stage       = build_stage( )
          io_patch       = me
          is_commit      = ms_commit
          iv_sci_result  = mv_sci_result ).

        rs_handled-state = zcl_abapgit_gui=>c_event_state-new_page.

      WHEN OTHERS.

        IF is_refresh( ii_event->mv_action ) = abap_true.

          apply_selection( ii_event ).
          refresh( ii_event->mv_action ).
          rs_handled-state = zcl_abapgit_gui=>c_event_state-re_render.

        ELSE.

          IF ii_event->mv_action CP 'toggle_*'. " View options, they render the page again
            apply_selection( ii_event ).
          ENDIF.

          rs_handled = super->zif_abapgit_gui_event_handler~on_event( ii_event ).

        ENDIF.

    ENDCASE.

  ENDMETHOD.


  METHOD zif_abapgit_gui_hotkeys~get_hotkey_actions.

    DATA ls_hotkey_action LIKE LINE OF rt_hotkey_actions.

    ls_hotkey_action-ui_component = 'Patch'.

    ls_hotkey_action-description = |Stage Changes|.
    ls_hotkey_action-action      = |stagePatch|.
    ls_hotkey_action-hotkey      = |s|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

    ls_hotkey_action-description = |Refresh Local|.
    ls_hotkey_action-action      = |refreshLocal|.
    ls_hotkey_action-hotkey      = |r|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

    ls_hotkey_action-description = |Refresh All|.
    ls_hotkey_action-action      = |refreshAll|.
    ls_hotkey_action-hotkey      = |a|.
    INSERT ls_hotkey_action INTO TABLE rt_hotkey_actions.

  ENDMETHOD.


  METHOD zif_abapgit_gui_renderable~render.

    register_handlers( ).

    CLEAR mv_section_count.

    ri_html = super->zif_abapgit_gui_renderable~render( ).

    register_deferred_script( render_scripts( ) ).

  ENDMETHOD.
ENDCLASS.
