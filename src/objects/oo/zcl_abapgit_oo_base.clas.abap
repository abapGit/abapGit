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
      ty_prognames TYPE HASHED TABLE OF progname WITH UNIQUE KEY table_line,
      BEGIN OF ty_include,
        progname TYPE progname,
        udat     TYPE d,
        utime    TYPE t,
      END OF ty_include,
      ty_includes TYPE SORTED TABLE OF ty_include WITH UNIQUE KEY progname,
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

    CLASS-METHODS preload_includes.
    CLASS-METHODS is_cs_current
      IMPORTING
        iv_cs_name      TYPE progname
        iv_method_count TYPE i
        it_includes     TYPE ty_includes
      RETURNING
        VALUE(rv_valid) TYPE abap_bool.

ENDCLASS.



CLASS ZCL_ABAPGIT_OO_BASE IMPLEMENTATION.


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


  METHOD is_cs_current.

    DATA lv_methods TYPE i.
    DATA lv_sections TYPE i.
    FIELD-SYMBOLS <ls_cs> TYPE ty_include.
    FIELD-SYMBOLS <ls_include> TYPE ty_include.

    READ TABLE it_includes ASSIGNING <ls_cs> WITH TABLE KEY progname = iv_cs_name.
    IF sy-subrc <> 0 OR <ls_cs>-udat IS INITIAL.
      RETURN.
    ENDIF.

    " Like CL_OO_CLIF_SOURCE_HELPER, consider all active CM* includes, even outside TMDIR.
    LOOP AT it_includes ASSIGNING <ls_include> WHERE progname(30) = iv_cs_name(30).
      IF <ls_include>-progname+30(2) = 'CM'.
        lv_methods = lv_methods + 1.
      ELSEIF <ls_include>-progname+30 = 'CU' OR <ls_include>-progname+30 = 'CO'
          OR <ls_include>-progname+30 = 'CI'.
        lv_sections = lv_sections + 1.
      ELSE.
        CONTINUE.
      ENDIF.
      IF <ls_include>-udat IS INITIAL OR <ls_include>-udat > <ls_cs>-udat
          OR ( <ls_include>-udat = <ls_cs>-udat AND <ls_include>-utime > <ls_cs>-utime ).
        RETURN.
      ENDIF.
    ENDLOOP.

    rv_valid = boolc( lv_sections = 3 AND lv_methods = iv_method_count ).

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


  METHOD preload_includes.

    TYPES: BEGIN OF ty_count,
             clsname TYPE seoclsname,
             methods TYPE i,
           END OF ty_count.

    DATA: lt_classes   TYPE RANGE OF seoclsname,
          ls_class     LIKE LINE OF lt_classes,
          lt_programs  TYPE RANGE OF progname,
          ls_program   LIKE LINE OF lt_programs,
          lt_includes  TYPE ty_includes,
          lt_cache     TYPE HASHED TABLE OF ty_count WITH UNIQUE KEY clsname,
          ls_cache     TYPE ty_count,
          lt_counts    TYPE HASHED TABLE OF ty_count WITH UNIQUE KEY clsname,
          ls_count     TYPE ty_count,
          lv_cs_name   TYPE progname,
          lv_cache_tab TYPE tabname VALUE 'SEO_CS_CACHE'.

    FIELD-SYMBOLS <ls_include> TYPE ty_include.

    IF gt_preloaded_clas IS INITIAL.
      RETURN.
    ENDIF.

    " One C* range per class covers both local includes and CS dependencies.
    ls_program-sign = 'I'.
    ls_program-option = 'CP'.
    ls_class-sign = 'I'.
    ls_class-option = 'EQ'.
    LOOP AT gt_preloaded_clas INTO ls_class-low.
      APPEND ls_class TO lt_classes.
      lv_cs_name = cl_oo_classname_service=>get_cs_name( ls_class-low ).
      CONCATENATE lv_cs_name(31) '*' INTO ls_program-low.
      APPEND ls_program TO lt_programs.
    ENDLOOP.

    SELECT progname udat utime FROM reposrc INTO TABLE lt_includes
      WHERE progname IN lt_programs AND r3state = 'A'. "#EC CI_SUBRC
    LOOP AT lt_includes ASSIGNING <ls_include> WHERE progname+30(2) = 'CC'.
      INSERT <ls_include>-progname INTO TABLE gt_preloaded_includes.
    ENDLOOP.

    " Older releases without the CS cache still benefit from local include preloading.
    TRY.
        SELECT clsname no_of_method_impls FROM (lv_cache_tab) INTO TABLE lt_cache
          WHERE clsname IN lt_classes. "#EC CI_SUBRC
      CATCH cx_sy_dynamic_osql_semantics cx_sy_open_sql_db.
        RETURN.
    ENDTRY.
    IF lt_cache IS INITIAL.
      RETURN.
    ENDIF.

    SELECT classname COUNT( * ) FROM tmdir BYPASSING BUFFER INTO TABLE lt_counts
      WHERE classname IN lt_classes AND methodindx <> 0
      GROUP BY classname. "#EC CI_SUBRC

    LOOP AT lt_cache INTO ls_cache.
      CLEAR ls_count.
      READ TABLE lt_counts INTO ls_count WITH TABLE KEY clsname = ls_cache-clsname.
      IF ls_count-methods = ls_cache-methods AND is_cs_current(
          iv_cs_name      = cl_oo_classname_service=>get_cs_name( ls_cache-clsname )
          iv_method_count = ls_cache-methods
          it_includes     = lt_includes ) = abap_true.
        INSERT ls_cache-clsname INTO TABLE gt_preloaded_cs_valid.
      ENDIF.
    ENDLOOP.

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

    preload_includes( ).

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
