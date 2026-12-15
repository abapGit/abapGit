CLASS zcl_abapgit_object_ttyp DEFINITION PUBLIC INHERITING FROM zcl_abapgit_objects_super FINAL.

  PUBLIC SECTION.
    INTERFACES zif_abapgit_object.
  PROTECTED SECTION.
  PRIVATE SECTION.

    " Fields that are not part of dd40v
    TYPES:
      BEGIN OF ty_extra,
        abap_language_version TYPE uccheck,
      END OF ty_extra.

    CONSTANTS c_longtext_id_ttyp TYPE dokil-id VALUE 'TT'.

    METHODS needs_accumulate
      IMPORTING
        is_dd40v        TYPE dd40v
      RETURNING
        VALUE(rv_needs) TYPE abap_bool.
ENDCLASS.



CLASS zcl_abapgit_object_ttyp IMPLEMENTATION.


  METHOD needs_accumulate.

    " Active DD40L already persists rowkind/datatype/leng/decimals for standard
    " structure, table type, reference, and direct built-in rowtypes.
    " Only ranges, elementary data-element rowtypes, or legacy entries with
    " initial datatype need DD_INT_TTYP_ACCUMULATE.
    IF is_dd40v-ttypkind IS NOT INITIAL.
      rv_needs = abap_true.
      RETURN.
    ENDIF.

    CASE is_dd40v-rowkind.
      WHEN 'S'.
        rv_needs = boolc( is_dd40v-datatype <> 'STRU'
          OR is_dd40v-leng IS NOT INITIAL
          OR is_dd40v-decimals IS NOT INITIAL ).
      WHEN 'L'.
        rv_needs = boolc( is_dd40v-datatype <> 'TTYP'
          OR is_dd40v-leng IS NOT INITIAL
          OR is_dd40v-decimals IS NOT INITIAL ).
      WHEN 'R'.
        " Some active entries have an initial reftype, which only the accumulate fills
        rv_needs = boolc( is_dd40v-datatype <> 'REF'
          OR is_dd40v-reftype IS INITIAL
          OR ( is_dd40v-reftype <> 'B'
            AND ( is_dd40v-leng IS NOT INITIAL OR is_dd40v-decimals IS NOT INITIAL ) ) ).
      WHEN space.
        rv_needs = boolc( is_dd40v-rowtype IS NOT INITIAL ).
      WHEN OTHERS.
        rv_needs = abap_true.
    ENDCASE.

  ENDMETHOD.


  METHOD zif_abapgit_object~changed_by.

    SELECT SINGLE as4user FROM dd40l INTO rv_user
      WHERE typename = ms_item-obj_name
      AND as4local = 'A'.
    IF sy-subrc <> 0.
      rv_user = c_user_unknown.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    IF zif_abapgit_object~exists( ) = abap_false.
      RETURN.
    ENDIF.

    delete_ddic( 'A' ).

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.

    DATA: lv_name  TYPE ddobjname,
          lt_dd42v TYPE dd42v_tab,
          lt_dd43v TYPE dd43v_tab,
          ls_dd40v TYPE dd40v,
          ls_extra TYPE ty_extra,
          lv_msg   TYPE string.

    io_xml->read( EXPORTING iv_name = 'DD40V'
                  CHANGING cg_data = ls_dd40v ).

    io_xml->read( EXPORTING iv_name = 'DD42V'
                  CHANGING cg_data = lt_dd42v ).
    io_xml->read( EXPORTING iv_name = 'DD43V'
                  CHANGING cg_data = lt_dd43v ).

    corr_insert( iv_package = iv_package
                 ig_object_class = 'DICT' ).

    lv_name = ms_item-obj_name. " type conversion

    CALL FUNCTION 'DDIF_TTYP_PUT'
      EXPORTING
        name              = lv_name
        dd40v_wa          = ls_dd40v
      TABLES
        dd42v_tab         = lt_dd42v
        dd43v_tab         = lt_dd43v
      EXCEPTIONS
        ttyp_not_found    = 1
        name_inconsistent = 2
        ttyp_inconsistent = 3
        put_failure       = 4
        put_refused       = 5
        OTHERS            = 6.

    IF sy-subrc <> 0.
      lv_msg = |Error in DDIF_TTYP_PUT on object { lv_name }|.

      CASE sy-subrc.
        WHEN 1.
          lv_msg = lv_msg && | (TTYP_NOT_FOUND)|.
        WHEN 2.
          lv_msg = lv_msg && | (NAME_INCONSISTENT)|.
        WHEN 3.
          lv_msg = lv_msg && | (TTYP_INCONSISTENT)|.
        WHEN 4.
          lv_msg = lv_msg && | (PUT_FAILURE)|.
        WHEN 5.
          lv_msg = lv_msg && | (PUT_REFUSED)|.
        WHEN OTHERS.
      ENDCASE.

      zcx_abapgit_exception=>raise( lv_msg ).
    ENDIF.

    " Fields that are not part of dd40v
    io_xml->read( EXPORTING iv_name = 'DD40L_EXTRA'
                  CHANGING  cg_data = ls_extra ).

    TRY.
        set_abap_language_version( CHANGING cv_abap_language_version = ls_extra-abap_language_version ).

        UPDATE ('DD40L') SET abap_language_version = ls_extra-abap_language_version WHERE typename = lv_name.
      CATCH cx_sy_dynamic_osql_semantics ##NO_HANDLER.
    ENDTRY.

    deserialize_longtexts( ii_xml         = io_xml
                           iv_longtext_id = c_longtext_id_ttyp ).

    zcl_abapgit_objects_activation=>add_item( ms_item ).

  ENDMETHOD.


  METHOD zif_abapgit_object~exists.

    DATA: lv_typename TYPE dd40l-typename.

    SELECT SINGLE typename FROM dd40l INTO lv_typename
      WHERE typename = ms_item-obj_name.
    rv_bool = boolc( sy-subrc = 0 ).

  ENDMETHOD.


  METHOD zif_abapgit_object~get_comparator.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~get_deserialize_order.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~get_deserialize_steps.
    APPEND zif_abapgit_object=>gc_step_id-ddic TO rt_steps.
    APPEND zif_abapgit_object=>gc_step_id-lxe TO rt_steps.
  ENDMETHOD.


  METHOD zif_abapgit_object~get_metadata.
    rs_metadata = get_metadata( ).
  ENDMETHOD.


  METHOD zif_abapgit_object~is_active.
    rv_active = is_active( ).
  ENDMETHOD.


  METHOD zif_abapgit_object~is_locked.

    rv_is_locked = exists_a_lock_entry_for( iv_lock_object = 'ESDICT'
                                            iv_argument    = |{ ms_item-obj_type }{ ms_item-obj_name }| ).

  ENDMETHOD.


  METHOD zif_abapgit_object~jump.
    " Covered by ZCL_ABAPGIT_OBJECT=>JUMP
  ENDMETHOD.


  METHOD zif_abapgit_object~map_filename_to_object.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~map_object_to_filename.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~serialize.

    CONSTANTS lc_no_log TYPE sy-tabix VALUE -2.

    DATA: lv_name      TYPE dd40l-typename,
          ls_get_state TYPE dcttypget,
          ls_got_state TYPE dcttypget,
          lv_withtext  TYPE ddrefstruc-bool,
          lt_dd42v     TYPE dd42v_tab,
          lt_dd43v     TYPE dd43v_tab,
          ls_extra     TYPE ty_extra,
          ls_dd40v     TYPE dd40v.

    FIELD-SYMBOLS <lg_field> TYPE any.

    lv_name = ms_item-obj_name.
    ls_get_state-tthd = 'A'.
    ls_get_state-ttkf = 'A'.
    IF mv_language IS NOT INITIAL.
      lv_withtext = abap_true.
    ENDIF.

    CALL FUNCTION 'DD_TTYP_GET'
      EXPORTING
        ttyp_name     = lv_name
        get_state     = ls_get_state
        langu         = mv_language
        prid          = lc_no_log
        withtext      = lv_withtext
      IMPORTING
        dd40v_wa_a    = ls_dd40v
        got_state     = ls_got_state
      TABLES
        dd42v_tab_a   = lt_dd42v
        dd43v_tab_a   = lt_dd43v
      EXCEPTIONS
        illegal_value = 1
        op_failure    = 2
        OTHERS        = 3.

    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    IF ls_dd40v IS INITIAL OR ls_got_state-tthd <> 'A'.
      RETURN.
    ENDIF.

    IF ls_dd40v-keyfdcount = 0.
      CLEAR lt_dd42v.
    ENDIF.

    IF needs_accumulate( ls_dd40v ) = abap_true.
      CALL FUNCTION 'DD_INT_TTYP_ACCUMULATE'
        EXPORTING
          prid     = lc_no_log
        CHANGING
          dd40v_wa = ls_dd40v
        EXCEPTIONS
          OTHERS   = 1 ##SUBRC_OK.
    ENDIF.

    CLEAR: ls_dd40v-as4user,
           ls_dd40v-as4date,
           ls_dd40v-as4time.

    IF NOT ls_dd40v-rowkind IS INITIAL.
      CLEAR ls_dd40v-typelen.
    ENDIF.

    ASSIGN COMPONENT 'ACTFLAG' OF STRUCTURE ls_dd40v TO <lg_field>.
    IF sy-subrc = 0.
      CLEAR <lg_field>.
    ENDIF.

    io_xml->add( iv_name = 'DD40V'
                 ig_data = ls_dd40v ).
    io_xml->add( iv_name = 'DD42V'
                 ig_data = lt_dd42v ).
    io_xml->add( iv_name = 'DD43V'
                 ig_data = lt_dd43v ).

    ls_extra-abap_language_version = get_abap_language_version( ls_dd40v ).

    io_xml->add( iv_name = 'DD40L_EXTRA'
                 ig_data = ls_extra ).

    serialize_longtexts( ii_xml         = io_xml
                         iv_longtext_id = c_longtext_id_ttyp ).

  ENDMETHOD.
ENDCLASS.
