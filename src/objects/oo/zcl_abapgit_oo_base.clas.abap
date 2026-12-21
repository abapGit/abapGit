CLASS zcl_abapgit_oo_base DEFINITION
  PUBLIC
  ABSTRACT
  CREATE PROTECTED.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_oo_object_fnc .
    CONSTANTS c_cp_program_type TYPE c LENGTH 1 VALUE 'K'.
    CONSTANTS c_include_program_type TYPE c LENGTH 1 VALUE 'I'.
    CONSTANTS c_ip_program_type TYPE c LENGTH 1 VALUE 'J'.

    CLASS-METHODS preload
      IMPORTING
        !it_tadir TYPE zif_abapgit_definitions=>ty_tadir_tt.
    CLASS-METHODS clear_preload.
    CLASS-METHODS get_preloaded_local_include
      IMPORTING
        !iv_clsname TYPE seoclsname
        !iv_program TYPE progname
      EXPORTING
        !ev_hit     TYPE abap_bool
        !ev_exists  TYPE abap_bool.
    CLASS-METHODS get_preloaded_d010tinf
      IMPORTING
        !iv_prog         TYPE progname
        !iv_main_langu   TYPE sy-langu
        !it_langu_filter TYPE zif_abapgit_environment=>ty_system_language_filter
      EXPORTING
        !ev_hit          TYPE abap_bool
        !et_languages    TYPE zif_abapgit_lang_definitions=>ty_langus.
    CLASS-METHODS get_preloaded_dokhl
      IMPORTING
        !iv_id            TYPE dokhl-id
        !iv_object        TYPE clike
        !iv_exclude_langu TYPE sy-langu OPTIONAL
        !it_langu_filter  TYPE zif_abapgit_environment=>ty_system_language_filter OPTIONAL
      EXPORTING
        !ev_hit           TYPE abap_bool
        !et_languages     TYPE zif_abapgit_lang_definitions=>ty_langus.
    CLASS-METHODS is_preloaded_cs_valid
      IMPORTING
        !iv_clsname     TYPE seoclsname
      RETURNING
        VALUE(rv_valid) TYPE abap_bool.
  PROTECTED SECTION.
    CLASS-METHODS:
      convert_attrib_to_vseoattrib
        IMPORTING iv_clsname           TYPE seoclsname
                  it_attributes        TYPE zif_abapgit_oo_object_fnc=>ty_obj_attribute_tt
        RETURNING VALUE(rt_vseoattrib) TYPE seoo_attributes_r.

  PRIVATE SECTION.
    TYPES:
      ty_clsnames TYPE HASHED TABLE OF seoclsname WITH UNIQUE KEY table_line,
      ty_clsname_std_tt TYPE STANDARD TABLE OF seoclsname WITH DEFAULT KEY,
      ty_prognames TYPE HASHED TABLE OF progname WITH UNIQUE KEY table_line,
      BEGIN OF ty_cs_cache_row,
        clsname            TYPE seoclsname,
        no_of_method_impls TYPE i,
      END OF ty_cs_cache_row,
      ty_cs_cache_tt TYPE HASHED TABLE OF ty_cs_cache_row WITH UNIQUE KEY clsname,
      BEGIN OF ty_tmdir_row,
        classname  TYPE seoclsname,
        methodindx TYPE n LENGTH 5,
      END OF ty_tmdir_row,
      ty_tmdir_tt TYPE STANDARD TABLE OF ty_tmdir_row WITH DEFAULT KEY,
      BEGIN OF ty_reposrc_ts,
        progname TYPE progname,
        udat     TYPE d,
        utime    TYPE t,
      END OF ty_reposrc_ts,
      ty_reposrc_ts_tt TYPE STANDARD TABLE OF ty_reposrc_ts WITH DEFAULT KEY,
      BEGIN OF ty_cs_state,
        clsname    TYPE seoclsname,
        has_cs     TYPE abap_bool,
        cs_udat    TYPE d,
        cs_utime   TYPE t,
        max_udat   TYPE d,
        max_utime  TYPE t,
        sec_found  TYPE i,
        cm_found   TYPE i,
        method_cnt TYPE i,
        invalid    TYPE abap_bool,
      END OF ty_cs_state,
      ty_cs_state_tt TYPE HASHED TABLE OF ty_cs_state WITH UNIQUE KEY clsname,
      BEGIN OF ty_d010tinf,
        prog     TYPE progname,
        language TYPE spras,
      END OF ty_d010tinf,
      ty_d010tinf_tt TYPE SORTED TABLE OF ty_d010tinf WITH UNIQUE KEY prog language,
      BEGIN OF ty_dokhl_key,
        id     TYPE dokhl-id,
        object TYPE dokhl-object,
      END OF ty_dokhl_key,
      ty_dokhl_keys TYPE HASHED TABLE OF ty_dokhl_key WITH UNIQUE KEY id object,
      BEGIN OF ty_dokhl,
        id     TYPE dokhl-id,
        object TYPE dokhl-object,
        langu  TYPE dokhl-langu,
      END OF ty_dokhl,
      ty_dokhl_tt TYPE SORTED TABLE OF ty_dokhl WITH UNIQUE KEY id object langu,
      BEGIN OF ty_preloaded_attr,
        clsname   TYPE seoclsname,
        cmpname   TYPE seocmpname,
        attbusobj TYPE seobusobj,
        attkeyfld TYPE seokeyfld,
        exposure  TYPE seoexpose,
      END OF ty_preloaded_attr,
      ty_preloaded_attrs TYPE SORTED TABLE OF ty_preloaded_attr WITH NON-UNIQUE KEY clsname cmpname,
      BEGIN OF ty_compotx,
        clsname  TYPE seoclsname,
        cmpname  TYPE seocmpname,
        langu    TYPE spras,
        descript TYPE seodescr,
      END OF ty_compotx,
      ty_compotx_tt TYPE SORTED TABLE OF ty_compotx WITH UNIQUE KEY clsname cmpname langu,
      BEGIN OF ty_subcotx,
        clsname  TYPE seoclsname,
        cmpname  TYPE seocmpname,
        sconame  TYPE seosconame,
        langu    TYPE spras,
        descript TYPE seodescr,
      END OF ty_subcotx,
      ty_subcotx_tt TYPE SORTED TABLE OF ty_subcotx WITH UNIQUE KEY clsname cmpname sconame langu.

    CONSTANTS c_docu_state_active TYPE dokstate VALUE 'A'. " See include SDOC_CONSTANTS
    CONSTANTS c_base36 TYPE c LENGTH 36 VALUE '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ'.
    CONSTANTS c_max_method_index TYPE i VALUE 46655.

    CLASS-DATA gv_preloaded TYPE abap_bool.
    CLASS-DATA gt_preloaded_clas TYPE ty_clsnames.
    CLASS-DATA gt_preloaded_cs_valid TYPE ty_clsnames.
    CLASS-DATA gt_preloaded_oo TYPE ty_clsnames.
    CLASS-DATA gt_preloaded_classpools TYPE ty_prognames.
    CLASS-DATA gt_preloaded_includes TYPE ty_prognames.
    CLASS-DATA gt_preloaded_d010tinf TYPE ty_d010tinf_tt.
    CLASS-DATA gt_preloaded_dokhl_keys TYPE ty_dokhl_keys.
    CLASS-DATA gt_preloaded_dokhl TYPE ty_dokhl_tt.
    CLASS-DATA gt_preloaded_attrs TYPE ty_preloaded_attrs.
    CLASS-DATA gt_preloaded_compotx TYPE ty_compotx_tt.
    CLASS-DATA gt_preloaded_subcotx TYPE ty_subcotx_tt.

    DATA mv_skip_test_classes TYPE abap_bool .

    CLASS-METHODS build_local_include_name
      IMPORTING
        !iv_clsname       TYPE seoclsname
        !iv_type          TYPE seop_include_ext_app
      RETURNING
        VALUE(rv_program) TYPE progname.
    CLASS-METHODS build_cs_include_name
      IMPORTING
        !iv_clsname       TYPE seoclsname
        !iv_suffix        TYPE clike
      RETURNING
        VALUE(rv_program) TYPE progname.
    CLASS-METHODS build_method_include_name
      IMPORTING
        !iv_clsname       TYPE seoclsname
        !iv_method_index  TYPE i
      RETURNING
        VALUE(rv_program) TYPE progname.
    CLASS-METHODS evaluate_cs_valid
      IMPORTING
        !it_clas        TYPE ty_clsname_std_tt
        !it_tmdir       TYPE ty_tmdir_tt
        !it_cs_cache    TYPE ty_cs_cache_tt
        !it_reposrc     TYPE ty_reposrc_ts_tt
      RETURNING
        VALUE(rt_valid) TYPE ty_clsnames.
    CLASS-METHODS preload_cs_valid
      IMPORTING
        !it_clas TYPE ty_clsname_std_tt.

ENDCLASS.



CLASS ZCL_ABAPGIT_OO_BASE IMPLEMENTATION.


  METHOD build_cs_include_name.

    DATA lv_root TYPE c LENGTH 30.

    lv_root = iv_clsname.
    OVERLAY lv_root WITH '=============================='.
    CONCATENATE lv_root iv_suffix INTO rv_program.

  ENDMETHOD.


  METHOD build_local_include_name.

    DATA ls_include TYPE progstruc.

    ls_include-rootname  = iv_clsname.
    OVERLAY ls_include-rootname WITH '=============================='.
    ls_include-categorya = iv_type(1).
    ls_include-codea     = iv_type+1(4).

    rv_program = ls_include.

  ENDMETHOD.


  METHOD build_method_include_name.

    DATA: lv_code   TYPE c LENGTH 3,
          lv_suffix TYPE c LENGTH 5,
          lv_quot   TYPE i,
          lv_rem    TYPE i.

    IF iv_method_index < 1 OR iv_method_index > c_max_method_index.
      RETURN.
    ENDIF.

    lv_quot = iv_method_index.
    lv_rem = lv_quot MOD 36.
    lv_code+2(1) = c_base36+lv_rem(1).
    lv_quot = lv_quot DIV 36.
    lv_rem = lv_quot MOD 36.
    lv_code+1(1) = c_base36+lv_rem(1).
    lv_quot = lv_quot DIV 36.
    lv_rem = lv_quot MOD 36.
    lv_code+0(1) = c_base36+lv_rem(1).

    CONCATENATE 'CM' lv_code INTO lv_suffix.
    rv_program = build_cs_include_name(
      iv_clsname = iv_clsname
      iv_suffix  = lv_suffix ).

  ENDMETHOD.


  METHOD clear_preload.

    CLEAR: gv_preloaded,
           gt_preloaded_clas,
           gt_preloaded_cs_valid,
           gt_preloaded_oo,
           gt_preloaded_classpools,
           gt_preloaded_includes,
           gt_preloaded_d010tinf,
           gt_preloaded_dokhl_keys,
           gt_preloaded_dokhl,
           gt_preloaded_attrs,
           gt_preloaded_compotx,
           gt_preloaded_subcotx.

  ENDMETHOD.


  METHOD evaluate_cs_valid.

    DATA: lt_states TYPE ty_cs_state_tt,
          ls_state  TYPE ty_cs_state,
          lv_cls    TYPE seoclsname,
          lv_suf    TYPE c LENGTH 2,
          lv_ts_ok  TYPE abap_bool.

    FIELD-SYMBOLS: <ls_tmdir> TYPE ty_tmdir_row,
                   <ls_rsrc>  TYPE ty_reposrc_ts,
                   <ls_state> TYPE ty_cs_state,
                   <ls_cache> TYPE ty_cs_cache_row.

    LOOP AT it_clas INTO lv_cls.
      CLEAR ls_state.
      ls_state-clsname = lv_cls.
      INSERT ls_state INTO TABLE lt_states.
    ENDLOOP.

    LOOP AT it_tmdir ASSIGNING <ls_tmdir>.
      READ TABLE lt_states ASSIGNING <ls_state> WITH TABLE KEY clsname = <ls_tmdir>-classname.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      IF <ls_tmdir>-methodindx < 1 OR <ls_tmdir>-methodindx > c_max_method_index.
        <ls_state>-invalid = abap_true.
      ELSE.
        <ls_state>-method_cnt = <ls_state>-method_cnt + 1.
      ENDIF.
    ENDLOOP.

    LOOP AT it_reposrc ASSIGNING <ls_rsrc>.
      IF strlen( <ls_rsrc>-progname ) < 32.
        CONTINUE.
      ENDIF.
      lv_suf = <ls_rsrc>-progname+30(2).
      lv_cls = <ls_rsrc>-progname(30).
      REPLACE ALL OCCURRENCES OF '=' IN lv_cls WITH ''.
      READ TABLE lt_states ASSIGNING <ls_state> WITH TABLE KEY clsname = lv_cls.
      IF sy-subrc <> 0.
        CONTINUE.
      ENDIF.
      IF lv_suf = 'CS'.
        IF <ls_rsrc>-udat IS NOT INITIAL.
          <ls_state>-has_cs   = abap_true.
          <ls_state>-cs_udat  = <ls_rsrc>-udat.
          <ls_state>-cs_utime = <ls_rsrc>-utime.
        ENDIF.
      ELSEIF lv_suf = 'CU' OR lv_suf = 'CO' OR lv_suf = 'CI' OR lv_suf = 'CM'.
        IF lv_suf = 'CM'.
          <ls_state>-cm_found = <ls_state>-cm_found + 1.
        ELSE.
          <ls_state>-sec_found = <ls_state>-sec_found + 1.
        ENDIF.
        IF <ls_rsrc>-udat IS NOT INITIAL AND
            ( <ls_rsrc>-udat > <ls_state>-max_udat OR
              ( <ls_rsrc>-udat = <ls_state>-max_udat AND <ls_rsrc>-utime > <ls_state>-max_utime ) ).
          <ls_state>-max_udat  = <ls_rsrc>-udat.
          <ls_state>-max_utime = <ls_rsrc>-utime.
        ENDIF.
      ENDIF.
    ENDLOOP.

    LOOP AT lt_states ASSIGNING <ls_state>.
      IF <ls_state>-invalid = abap_true OR <ls_state>-has_cs = abap_false OR
          <ls_state>-sec_found <> 3 OR <ls_state>-cm_found <> <ls_state>-method_cnt.
        CONTINUE.
      ENDIF.
      READ TABLE it_cs_cache ASSIGNING <ls_cache> WITH TABLE KEY clsname = <ls_state>-clsname.
      IF sy-subrc <> 0 OR <ls_cache>-no_of_method_impls < 0 OR
          <ls_cache>-no_of_method_impls <> <ls_state>-method_cnt.
        CONTINUE.
      ENDIF.
      lv_ts_ok = boolc( <ls_state>-cs_udat > <ls_state>-max_udat OR
        ( <ls_state>-cs_udat = <ls_state>-max_udat AND <ls_state>-cs_utime >= <ls_state>-max_utime ) ).
      IF lv_ts_ok = abap_true.
        INSERT <ls_state>-clsname INTO TABLE rt_valid.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD is_preloaded_cs_valid.

    IF gv_preloaded = abap_false.
      rv_valid = abap_false.
      RETURN.
    ENDIF.

    READ TABLE gt_preloaded_cs_valid TRANSPORTING NO FIELDS
      WITH TABLE KEY table_line = iv_clsname.
    rv_valid = boolc( sy-subrc = 0 ).

  ENDMETHOD.


  METHOD preload_cs_valid.

    DATA: lt_cs_cache     TYPE ty_cs_cache_tt,
          lt_cached_clas  TYPE ty_clsname_std_tt,
          lt_tmdir        TYPE ty_tmdir_tt,
          lt_exact        TYPE STANDARD TABLE OF progname WITH DEFAULT KEY,
          lt_reposrc      TYPE ty_reposrc_ts_tt,
          lv_clsname      TYPE seoclsname,
          lv_program      TYPE progname,
          lv_method_index TYPE i,
          lv_cache_table  TYPE c LENGTH 12 VALUE 'SEO_CS_CACHE'.

    FIELD-SYMBOLS: <ls_cs_cache> TYPE ty_cs_cache_row,
                   <ls_tmdir>    TYPE ty_tmdir_row.

    IF it_clas IS INITIAL.
      RETURN.
    ENDIF.

    TRY.
        SELECT clsname no_of_method_impls
          FROM (lv_cache_table)
          INTO TABLE lt_cs_cache
          FOR ALL ENTRIES IN it_clas
          WHERE clsname = it_clas-table_line. "#EC CI_SUBRC
      CATCH cx_sy_dynamic_osql_semantics cx_sy_open_sql_db.
        RETURN.
    ENDTRY.

    IF lt_cs_cache IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT lt_cs_cache ASSIGNING <ls_cs_cache>.
      APPEND <ls_cs_cache>-clsname TO lt_cached_clas.
    ENDLOOP.

    SELECT classname methodindx
      FROM tmdir BYPASSING BUFFER
      INTO TABLE lt_tmdir
      FOR ALL ENTRIES IN lt_cached_clas
      WHERE classname  = lt_cached_clas-table_line
        AND methodindx <> 0. "#EC CI_SUBRC

    LOOP AT lt_cached_clas INTO lv_clsname.
      APPEND build_cs_include_name( iv_clsname = lv_clsname
                                    iv_suffix  = 'CS' ) TO lt_exact.
      APPEND build_cs_include_name( iv_clsname = lv_clsname
                                    iv_suffix  = 'CU' ) TO lt_exact.
      APPEND build_cs_include_name( iv_clsname = lv_clsname
                                    iv_suffix  = 'CO' ) TO lt_exact.
      APPEND build_cs_include_name( iv_clsname = lv_clsname
                                    iv_suffix  = 'CI' ) TO lt_exact.
    ENDLOOP.

    LOOP AT lt_tmdir ASSIGNING <ls_tmdir>.
      lv_method_index = <ls_tmdir>-methodindx.
      lv_program = build_method_include_name(
        iv_clsname      = <ls_tmdir>-classname
        iv_method_index = lv_method_index ).
      IF lv_program IS NOT INITIAL.
        APPEND lv_program TO lt_exact.
      ENDIF.
    ENDLOOP.

    IF lt_exact IS NOT INITIAL.
      SELECT progname udat utime
        FROM reposrc
        INTO TABLE lt_reposrc
        FOR ALL ENTRIES IN lt_exact
        WHERE progname = lt_exact-table_line
          AND r3state  = 'A'. "#EC CI_SUBRC
    ENDIF.

    gt_preloaded_cs_valid = evaluate_cs_valid(
      it_clas     = lt_cached_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cs_cache
      it_reposrc  = lt_reposrc ).

  ENDMETHOD.


  METHOD get_preloaded_d010tinf.

    FIELD-SYMBOLS <ls_row> LIKE LINE OF gt_preloaded_d010tinf.

    CLEAR: ev_hit, et_languages.

    IF gv_preloaded = abap_false.
      RETURN.
    ENDIF.

    READ TABLE gt_preloaded_classpools TRANSPORTING NO FIELDS
      WITH TABLE KEY table_line = iv_prog.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ev_hit = abap_true.
    LOOP AT gt_preloaded_d010tinf ASSIGNING <ls_row> WHERE prog = iv_prog.
      IF <ls_row>-language IN it_langu_filter OR <ls_row>-language = iv_main_langu.
        APPEND <ls_row>-language TO et_languages.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD get_preloaded_dokhl.

    DATA lv_object TYPE dokhl-object.

    FIELD-SYMBOLS <ls_row> LIKE LINE OF gt_preloaded_dokhl.

    CLEAR: ev_hit, et_languages.

    IF gv_preloaded = abap_false.
      RETURN.
    ENDIF.

    lv_object = iv_object.
    READ TABLE gt_preloaded_dokhl_keys TRANSPORTING NO FIELDS
      WITH TABLE KEY id = iv_id object = lv_object.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ev_hit = abap_true.
    LOOP AT gt_preloaded_dokhl ASSIGNING <ls_row>
        WHERE id = iv_id AND object = lv_object.
      IF iv_exclude_langu IS NOT INITIAL AND <ls_row>-langu = iv_exclude_langu.
        CONTINUE.
      ENDIF.
      IF it_langu_filter IS SUPPLIED.
        IF <ls_row>-langu IN it_langu_filter.
          APPEND <ls_row>-langu TO et_languages.
        ENDIF.
      ELSE.
        APPEND <ls_row>-langu TO et_languages.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD get_preloaded_local_include.

    CLEAR: ev_hit, ev_exists.

    IF gv_preloaded = abap_false.
      RETURN.
    ENDIF.

    READ TABLE gt_preloaded_clas TRANSPORTING NO FIELDS
      WITH TABLE KEY table_line = iv_clsname.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ev_hit = abap_true.
    READ TABLE gt_preloaded_includes TRANSPORTING NO FIELDS
      WITH TABLE KEY table_line = iv_program.
    ev_exists = boolc( sy-subrc = 0 ).

  ENDMETHOD.


  METHOD preload.

    DATA: lt_clas       TYPE STANDARD TABLE OF seoclsname WITH DEFAULT KEY,
          lt_oo         TYPE STANDARD TABLE OF seoclsname WITH DEFAULT KEY,
          lt_classpools TYPE STANDARD TABLE OF progname WITH DEFAULT KEY,
          lt_inc_names  TYPE STANDARD TABLE OF progname WITH DEFAULT KEY,
          lt_dokhl_keys TYPE STANDARD TABLE OF ty_dokhl_key WITH DEFAULT KEY,
          ls_dokhl_key  TYPE ty_dokhl_key,
          lv_clsname    TYPE seoclsname,
          lv_classpool  TYPE progname.

    FIELD-SYMBOLS <ls_tadir> LIKE LINE OF it_tadir.

    clear_preload( ).

    LOOP AT it_tadir ASSIGNING <ls_tadir>.
      CASE <ls_tadir>-object.
        WHEN 'CLAS'.
          lv_clsname = <ls_tadir>-obj_name.
          INSERT lv_clsname INTO TABLE gt_preloaded_clas.
          IF sy-subrc = 0.
            INSERT lv_clsname INTO TABLE gt_preloaded_oo.
            lv_classpool = cl_oo_classname_service=>get_classpool_name( lv_clsname ).
            INSERT lv_classpool INTO TABLE gt_preloaded_classpools.

            APPEND build_local_include_name( iv_clsname = lv_clsname
                                             iv_type    = seop_ext_class_locals_def ) TO lt_inc_names.
            APPEND build_local_include_name( iv_clsname = lv_clsname
                                             iv_type    = seop_ext_class_locals_imp ) TO lt_inc_names.
            APPEND build_local_include_name( iv_clsname = lv_clsname
                                             iv_type    = seop_ext_class_macros ) TO lt_inc_names.
            APPEND build_local_include_name( iv_clsname = lv_clsname
                                             iv_type    = seop_ext_class_testclasses ) TO lt_inc_names.

            ls_dokhl_key-id     = 'CL'.
            ls_dokhl_key-object = lv_clsname.
            INSERT ls_dokhl_key INTO TABLE gt_preloaded_dokhl_keys.
          ENDIF.
        WHEN 'INTF'.
          lv_clsname = <ls_tadir>-obj_name.
          INSERT lv_clsname INTO TABLE gt_preloaded_oo.
          ls_dokhl_key-id     = 'IF'.
          ls_dokhl_key-object = lv_clsname.
          INSERT ls_dokhl_key INTO TABLE gt_preloaded_dokhl_keys.
      ENDCASE.
    ENDLOOP.

    IF gt_preloaded_clas IS INITIAL AND gt_preloaded_dokhl_keys IS INITIAL.
      RETURN.
    ENDIF.

    IF lt_inc_names IS NOT INITIAL.
      SELECT progname FROM reposrc INTO TABLE gt_preloaded_includes
        FOR ALL ENTRIES IN lt_inc_names
        WHERE progname = lt_inc_names-table_line
          AND r3state  = 'A'. "#EC CI_SUBRC
    ENDIF.

    IF gt_preloaded_classpools IS NOT INITIAL.
      lt_classpools = gt_preloaded_classpools.
      SELECT prog language FROM d010tinf INTO TABLE gt_preloaded_d010tinf
        FOR ALL ENTRIES IN lt_classpools
        WHERE prog    = lt_classpools-table_line
          AND r3state = 'A'. "#EC CI_SUBRC
    ENDIF.

    IF gt_preloaded_dokhl_keys IS NOT INITIAL.
      lt_dokhl_keys = gt_preloaded_dokhl_keys.
      SELECT id object langu FROM dokhl INTO TABLE gt_preloaded_dokhl
        FOR ALL ENTRIES IN lt_dokhl_keys
        WHERE id     = lt_dokhl_keys-id
          AND object = lt_dokhl_keys-object. "#EC CI_SUBRC
    ENDIF.

    IF gt_preloaded_clas IS NOT INITIAL.
      lt_clas = gt_preloaded_clas.
      SELECT clsname cmpname attbusobj attkeyfld exposure
        FROM seocompodf
        INTO TABLE gt_preloaded_attrs
        FOR ALL ENTRIES IN lt_clas
        WHERE clsname = lt_clas-table_line
          AND ( attbusobj <> space OR attkeyfld <> space )
          AND version = '1'. "#EC CI_SUBRC
      preload_cs_valid( lt_clas ).
    ENDIF.

    IF gt_preloaded_oo IS NOT INITIAL.
      lt_oo = gt_preloaded_oo.
      SELECT clsname cmpname langu descript
        FROM seocompotx
        INTO TABLE gt_preloaded_compotx
        FOR ALL ENTRIES IN lt_oo
        WHERE clsname  = lt_oo-table_line
          AND descript <> ''. "#EC CI_SUBRC
      SELECT clsname cmpname sconame langu descript
        FROM seosubcotx
        INTO TABLE gt_preloaded_subcotx
        FOR ALL ENTRIES IN lt_oo
        WHERE clsname  = lt_oo-table_line
          AND descript <> ''. "#EC CI_SUBRC
    ENDIF.

    gv_preloaded = abap_true.

  ENDMETHOD.


  METHOD convert_attrib_to_vseoattrib.
    FIELD-SYMBOLS: <ls_attribute>  LIKE LINE OF it_attributes,
                   <ls_vseoattrib> LIKE LINE OF rt_vseoattrib.

    LOOP AT it_attributes ASSIGNING <ls_attribute>.
      INSERT INITIAL LINE INTO TABLE rt_vseoattrib ASSIGNING <ls_vseoattrib>.
      MOVE-CORRESPONDING <ls_attribute> TO <ls_vseoattrib>.
      <ls_vseoattrib>-clsname = iv_clsname.
      <ls_vseoattrib>-state = seoc_state_implemented.
      <ls_vseoattrib>-exposure = <ls_attribute>-exposure.
      UNASSIGN <ls_vseoattrib>.
    ENDLOOP.
    UNASSIGN <ls_attribute>.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~add_to_activation_list.
    zcl_abapgit_objects_activation=>add_item( is_item ).
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create_documentation.
    CALL FUNCTION 'DOCU_UPD'
      EXPORTING
        id            = iv_id
        langu         = iv_language
        object        = iv_object_name
        no_masterlang = iv_no_masterlang
        state         = c_docu_state_active
      TABLES
        line          = it_lines
      EXCEPTIONS
        ret_code      = 1
        OTHERS        = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create_sotr.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~delete.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~delete_documentation.
    CALL FUNCTION 'DOCU_DEL'
      EXPORTING
        id       = iv_id
        langu    = iv_language
        object   = iv_object_name
        typ      = 'E'
      EXCEPTIONS
        ret_code = 1
        OTHERS   = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'Error from DOCU_DEL' ).
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~deserialize_source.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~exists.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~generate_locals.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_class_properties.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_includes.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_interface_properties.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_skip_test_classes.
    rv_skip = mv_skip_test_classes.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~insert_text_pool.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_attributes.
    DATA ls_attr LIKE LINE OF rt_attributes.
    FIELD-SYMBOLS <ls_preloaded> LIKE LINE OF gt_preloaded_attrs.

    IF gv_preloaded = abap_true.
      READ TABLE gt_preloaded_clas TRANSPORTING NO FIELDS
        WITH TABLE KEY table_line = iv_object_name.
      IF sy-subrc = 0.
        LOOP AT gt_preloaded_attrs ASSIGNING <ls_preloaded> WHERE clsname = iv_object_name.
          MOVE-CORRESPONDING <ls_preloaded> TO ls_attr.
          APPEND ls_attr TO rt_attributes.
        ENDLOOP.
        RETURN.
      ENDIF.
    ENDIF.

    SELECT cmpname attbusobj attkeyfld exposure
      FROM seocompodf
      INTO CORRESPONDING FIELDS OF TABLE rt_attributes
      WHERE clsname = iv_object_name
        AND ( attbusobj <> space OR attkeyfld <> space )
        AND version = '1'
      ORDER BY PRIMARY KEY.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_class.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    " Only translations i.e. not the main language
    SELECT * FROM seoclasstx INTO TABLE rt_descriptions
            WHERE clsname   = iv_object_name
              AND langu    <> iv_language
              AND descript <> ''
            ORDER BY PRIMARY KEY.                         "#EC CI_SUBRC

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_compo.
    DATA ls_description LIKE LINE OF rt_descriptions.
    FIELD-SYMBOLS: <ls_description> LIKE LINE OF rt_descriptions,
                   <ls_preloaded>   LIKE LINE OF gt_preloaded_compotx.

    IF gv_preloaded = abap_true.
      READ TABLE gt_preloaded_oo TRANSPORTING NO FIELDS
        WITH TABLE KEY table_line = iv_object_name.
      IF sy-subrc = 0.
        LOOP AT gt_preloaded_compotx ASSIGNING <ls_preloaded> WHERE clsname = iv_object_name.
          IF iv_language IS NOT INITIAL AND <ls_preloaded>-langu <> iv_language.
            CONTINUE.
          ENDIF.
          CLEAR ls_description.
          ls_description-cmpname  = <ls_preloaded>-cmpname.
          ls_description-langu    = <ls_preloaded>-langu.
          ls_description-descript = <ls_preloaded>-descript.
          APPEND ls_description TO rt_descriptions.
        ENDLOOP.
        RETURN.
      ENDIF.
    ENDIF.

    IF iv_language IS INITIAL.
      " load all languages
      SELECT * FROM seocompotx INTO TABLE rt_descriptions
             WHERE clsname   = iv_object_name
               AND descript <> ''
             ORDER BY PRIMARY KEY.                        "#EC CI_SUBRC
    ELSE.
      " load main language
      SELECT * FROM seocompotx INTO TABLE rt_descriptions
              WHERE clsname   = iv_object_name
                AND langu     = iv_language
                AND descript <> ''
              ORDER BY PRIMARY KEY.                       "#EC CI_SUBRC
    ENDIF.

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_subco.
    DATA ls_description LIKE LINE OF rt_descriptions.
    FIELD-SYMBOLS: <ls_description> LIKE LINE OF rt_descriptions,
                   <ls_preloaded>   LIKE LINE OF gt_preloaded_subcotx.

    IF gv_preloaded = abap_true.
      READ TABLE gt_preloaded_oo TRANSPORTING NO FIELDS
        WITH TABLE KEY table_line = iv_object_name.
      IF sy-subrc = 0.
        LOOP AT gt_preloaded_subcotx ASSIGNING <ls_preloaded> WHERE clsname = iv_object_name.
          IF iv_language IS NOT INITIAL AND <ls_preloaded>-langu <> iv_language.
            CONTINUE.
          ENDIF.
          CLEAR ls_description.
          ls_description-cmpname  = <ls_preloaded>-cmpname.
          ls_description-sconame  = <ls_preloaded>-sconame.
          ls_description-langu    = <ls_preloaded>-langu.
          ls_description-descript = <ls_preloaded>-descript.
          APPEND ls_description TO rt_descriptions.
        ENDLOOP.
        RETURN.
      ENDIF.
    ENDIF.

    IF iv_language IS INITIAL.
      " load all languages
      SELECT * FROM seosubcotx INTO TABLE rt_descriptions
             WHERE clsname   = iv_object_name
               AND descript <> ''
             ORDER BY PRIMARY KEY.                        "#EC CI_SUBRC
    ELSE.
      " load main language
      SELECT * FROM seosubcotx INTO TABLE rt_descriptions
              WHERE clsname   = iv_object_name
                AND langu     = iv_language
                AND descript <> ''
              ORDER BY PRIMARY KEY.                       "#EC CI_SUBRC
    ENDIF.

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_documentation.
    DATA: lv_state  TYPE dokstate,
          lt_lines  TYPE tlinetab,
          lv_object TYPE dokhl-object.

    IF gv_preloaded = abap_true.
      lv_object = iv_object_name.
      READ TABLE gt_preloaded_dokhl_keys TRANSPORTING NO FIELDS
        WITH TABLE KEY id = iv_id object = lv_object.
      IF sy-subrc = 0.
        READ TABLE gt_preloaded_dokhl TRANSPORTING NO FIELDS
          WITH TABLE KEY id = iv_id object = lv_object langu = iv_language.
        IF sy-subrc <> 0.
          RETURN.
        ENDIF.
      ENDIF.
    ENDIF.

    CALL FUNCTION 'DOCU_GET'
      EXPORTING
        id                     = iv_id
        langu                  = iv_language
        object                 = iv_object_name
        version_active_or_last = space " retrieve active version
      IMPORTING
        dokstate               = lv_state
      TABLES
        line                   = lt_lines
      EXCEPTIONS
        no_docu_on_screen      = 1
        no_docu_self_def       = 2
        no_docu_temp           = 3
        ret_code               = 4
        OTHERS                 = 5.
    IF sy-subrc = 0 AND lv_state = c_docu_state_active.
      rt_lines = lt_lines.
    ELSE.
      CLEAR rt_lines.
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_sotr.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_superclass.
    SELECT SINGLE refclsname FROM seometarel INTO rv_superclass
      WHERE clsname = iv_classname
        AND reltype = '2'.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_text_pool.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~serialize_abap.
    DATA lo_oo_serializer TYPE REF TO zcl_abapgit_oo_serializer.
    CREATE OBJECT lo_oo_serializer.
    CASE iv_type.
      WHEN seop_ext_class_locals_def.
        rt_source = lo_oo_serializer->serialize_locals_def( is_class_key ).
      WHEN seop_ext_class_locals_imp.
        rt_source = lo_oo_serializer->serialize_locals_imp( is_class_key ).
      WHEN seop_ext_class_macros.
        rt_source = lo_oo_serializer->serialize_macros( is_class_key ).
      WHEN seop_ext_class_testclasses.
        rt_source = lo_oo_serializer->serialize_testclasses( is_class_key ).
        mv_skip_test_classes = lo_oo_serializer->are_test_classes_skipped( ).
      WHEN OTHERS.
        rt_source = lo_oo_serializer->serialize_abap_clif_source( is_class_key ).
    ENDCASE.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~syntax_check.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_class.
    DATA lt_descriptions LIKE it_descriptions.
    DATA ls_description LIKE LINE OF it_descriptions.

    " Make sure we keep main language
    SELECT * FROM seoclasstx INTO TABLE lt_descriptions
      WHERE clsname = is_key-clsname AND langu = iv_language
      ORDER BY PRIMARY KEY.

    LOOP AT it_descriptions INTO ls_description WHERE langu <> iv_language.
      ls_description-clsname = is_key-clsname.
      INSERT ls_description INTO TABLE lt_descriptions.
    ENDLOOP.

    DELETE FROM seoclasstx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seoclasstx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_compo.
    DATA lt_descriptions LIKE it_descriptions.
    DATA lt_components   TYPE seo_components.
    DATA ls_description  LIKE LINE OF it_descriptions.
    DATA lv_lang         TYPE tadir-masterlang.

    FIELD-SYMBOLS <ls_description> LIKE LINE OF it_descriptions.
    FIELD-SYMBOLS <ls_component> TYPE vseocompdf.

    lt_descriptions = it_descriptions.
    LOOP AT lt_descriptions ASSIGNING <ls_description>.
      <ls_description>-clsname = is_key-clsname.
    ENDLOOP.

    " make sure to not damage VSEO* views by deleting texts of all components - an empty text must be kept!!
    SELECT * FROM vseocompdf INTO TABLE lt_components
      WHERE clsname = is_key-clsname
        AND version <> seoc_version_deleted
        AND state = seoc_state_implemented
        AND alias = seox_false ORDER BY clsname cmpname version.

    IF lt_components IS NOT INITIAL.
      SELECT SINGLE masterlang FROM tadir INTO lv_lang
        WHERE pgmid = 'R3TR' AND ( object = 'CLAS' OR object = 'INTF' )
          AND obj_name = is_key-clsname.                "#EC CI_GENBUFF
      IF sy-subrc <> 0.
        lv_lang = sy-langu.
      ENDIF.

      LOOP AT lt_components ASSIGNING <ls_component>.
        READ TABLE lt_descriptions TRANSPORTING NO FIELDS WITH KEY
          clsname = is_key-clsname
          cmpname = <ls_component>-cmpname.
        IF sy-subrc <> 0.
          ls_description-clsname = is_key-clsname.
          ls_description-cmpname = <ls_component>-cmpname.
          ls_description-langu  = lv_lang.
          ls_description-descript = space.
          APPEND ls_description TO lt_descriptions.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DELETE FROM seocompotx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seocompotx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_subco.
    DATA lt_descriptions  LIKE it_descriptions.
    DATA lt_subcomponents TYPE seo_subcomponents.
    DATA ls_description   LIKE LINE OF it_descriptions.
    DATA lv_lang          TYPE tadir-masterlang.

    FIELD-SYMBOLS <ls_description> LIKE LINE OF it_descriptions.
    FIELD-SYMBOLS <ls_subcomponent> TYPE vseosubcdf.

    lt_descriptions = it_descriptions.
    LOOP AT lt_descriptions ASSIGNING <ls_description>.
      <ls_description>-clsname = is_key-clsname.
    ENDLOOP.

    " make sure to not damage VSEO* views by deleting texts of all subcomponents - an empty text must be kept!!
    SELECT * FROM vseosubcdf INTO TABLE lt_subcomponents
      WHERE clsname = is_key-clsname
        AND version <> seoc_version_deleted ORDER BY clsname cmpname sconame version.

    IF lt_subcomponents IS NOT INITIAL.
      SELECT SINGLE masterlang FROM tadir INTO lv_lang
        WHERE pgmid = 'R3TR' AND ( object = 'CLAS' OR object = 'INTF' )
          AND obj_name = is_key-clsname.                "#EC CI_GENBUFF
      IF sy-subrc <> 0.
        lv_lang = sy-langu.
      ENDIF.

      LOOP AT lt_subcomponents ASSIGNING <ls_subcomponent>.
        READ TABLE lt_descriptions TRANSPORTING NO FIELDS WITH KEY
          clsname = is_key-clsname
          cmpname = <ls_subcomponent>-cmpname
          sconame = <ls_subcomponent>-sconame.
        IF sy-subrc <> 0.
          ls_description-clsname = is_key-clsname.
          ls_description-cmpname = <ls_subcomponent>-cmpname.
          ls_description-sconame = <ls_subcomponent>-sconame.
          ls_description-langu  = lv_lang.
          ls_description-descript = space.
          APPEND ls_description TO lt_descriptions.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DELETE FROM seosubcotx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seosubcotx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.
ENDCLASS.
