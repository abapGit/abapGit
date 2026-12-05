CLASS zcl_abapgit_longtexts DEFINITION
  PUBLIC
  CREATE PRIVATE
  GLOBAL FRIENDS zcl_abapgit_factory.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_longtexts.

  PROTECTED SECTION.

    METHODS read
      IMPORTING
        !iv_object_name     TYPE clike
        !iv_longtext_id     TYPE dokil-id
        !it_dokil           TYPE zif_abapgit_definitions=>ty_dokil_tt
        !iv_main_lang_only  TYPE abap_bool DEFAULT abap_false
        !iv_clear_fields    TYPE abap_bool DEFAULT abap_true
        !io_i18n_params     TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
      RETURNING
        VALUE(rt_longtexts) TYPE zif_abapgit_longtexts=>ty_longtexts
      RAISING
        zcx_abapgit_exception .
  PRIVATE SECTION.

    CONSTANTS c_docu_state_active TYPE dokstate VALUE 'A' ##NO_TEXT.
    CONSTANTS c_docu_type_general TYPE dokil-typ VALUE 'E' ##NO_TEXT.

    TYPES:
      ty_id_range TYPE RANGE OF dokil-id,
      BEGIN OF ty_dokil_by_id,
        id    TYPE dokil-id,
        name  TYPE string,
        dokil TYPE zif_abapgit_definitions=>ty_dokil_tt,
      END OF ty_dokil_by_id,
      ty_dokil_by_id_tt TYPE STANDARD TABLE OF ty_dokil_by_id WITH DEFAULT KEY.

    METHODS escape_name
      IMPORTING
        !iv_longtext_id  TYPE dokil-id
        !iv_object_name  TYPE clike
      RETURNING
        VALUE(rv_object) TYPE dokil-object.
    METHODS filter_dokil
      IMPORTING
        !io_i18n_params    TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
        !iv_main_lang_only TYPE abap_bool DEFAULT abap_false
      CHANGING
        !ct_dokil          TYPE zif_abapgit_definitions=>ty_dokil_tt.
    METHODS select_dokil
      IMPORTING
        !it_id_range       TYPE ty_id_range
        !iv_object         TYPE dokil-object
        !io_i18n_params    TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
        !iv_main_lang_only TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(rt_dokil)    TYPE zif_abapgit_definitions=>ty_dokil_tt.
    METHODS split_by_id
      IMPORTING
        !it_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids
        !it_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt
      RETURNING
        VALUE(rt_split)  TYPE ty_dokil_by_id_tt.
ENDCLASS.



CLASS zcl_abapgit_longtexts IMPLEMENTATION.


  METHOD escape_name.
    " Prepare name for SQL LIKE condition
    rv_object = iv_object_name.

    IF 'CA,CE,CO,CT,IA,IE,IO,WC,FU,FX,DI,IS,PS' CS iv_longtext_id.
      " Document types of objects with sub-objects
      rv_object+30 = '%'.
    ELSEIF 'OD' CS iv_longtext_id.
      rv_object+10 = '%'.
    ENDIF.

    rv_object = replace(
      val  = rv_object
      sub  = '_'
      with = '#_'
      occ  = 0 ).
  ENDMETHOD.


  METHOD filter_dokil.

    DATA: lv_main_language   TYPE sy-langu,
          lt_language_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

    IF io_i18n_params IS BOUND AND io_i18n_params->ms_params-main_language_only = abap_true.
      lv_main_language = io_i18n_params->ms_params-main_language.
      DELETE ct_dokil WHERE langu <> lv_main_language.
    ELSEIF io_i18n_params IS BOUND.
      lv_main_language = io_i18n_params->ms_params-main_language.
      lt_language_filter = io_i18n_params->build_language_filter( ).
      DELETE ct_dokil WHERE langu NOT IN lt_language_filter AND langu <> lv_main_language.
    ELSEIF iv_main_lang_only = abap_true.
      DELETE ct_dokil WHERE masterlang <> abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD read.

    DATA: ls_longtext TYPE zif_abapgit_longtexts=>ty_longtext,
          lv_object   TYPE dokil-object,
          lt_id_range TYPE ty_id_range,
          ls_id_range TYPE LINE OF ty_id_range,
          lt_dokil    TYPE zif_abapgit_definitions=>ty_dokil_tt.

    FIELD-SYMBOLS: <ls_dokil> LIKE LINE OF lt_dokil.

    IF iv_object_name CA '#'.
      zcx_abapgit_exception=>raise( |Invalid name for longtext: { iv_longtext_id } { iv_object_name }| ).
    ENDIF.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    IF lines( it_dokil ) > 0.

      lt_dokil = it_dokil.
      filter_dokil(
        EXPORTING
          io_i18n_params    = io_i18n_params
          iv_main_lang_only = iv_main_lang_only
        CHANGING
          ct_dokil          = lt_dokil ).

    ELSEIF iv_longtext_id IS NOT INITIAL.
      ls_id_range-sign   = 'I'.
      ls_id_range-option = 'EQ'.
      ls_id_range-low    = iv_longtext_id.
      INSERT ls_id_range INTO TABLE lt_id_range.

      lt_dokil = select_dokil(
        it_id_range       = lt_id_range
        iv_object         = lv_object
        io_i18n_params    = io_i18n_params
        iv_main_lang_only = iv_main_lang_only ).
    ELSE.

      zcx_abapgit_exception=>raise( |serialize_longtexts parameter error| ).

    ENDIF.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>
                     WHERE txtlines > 0.

      CLEAR: ls_longtext.

      ls_longtext-dokil = <ls_dokil>.

      CALL FUNCTION 'DOCU_READ'
        EXPORTING
          id      = <ls_dokil>-id
          langu   = <ls_dokil>-langu
          object  = <ls_dokil>-object
          typ     = <ls_dokil>-typ
          version = <ls_dokil>-version
        IMPORTING
          head    = ls_longtext-head
        TABLES
          line    = ls_longtext-lines.

      IF iv_clear_fields = abap_true.
        CLEAR: ls_longtext-dokil-dokstate,
               ls_longtext-head-tdfuser,
               ls_longtext-head-tdfreles,
               ls_longtext-head-tdfdate,
               ls_longtext-head-tdftime,
               ls_longtext-head-tdluser,
               ls_longtext-head-tdlreles,
               ls_longtext-head-tdldate,
               ls_longtext-head-tdltime.
      ENDIF.

      INSERT ls_longtext INTO TABLE rt_longtexts.

    ENDLOOP.

  ENDMETHOD.


  METHOD select_dokil.

    DATA: lv_main_language   TYPE sy-langu,
          lt_language_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

    IF io_i18n_params IS BOUND AND io_i18n_params->ms_params-main_language_only = abap_true.
      lv_main_language = io_i18n_params->ms_params-main_language.
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
          AND langu = lv_main_language
        ORDER BY PRIMARY KEY.
    ELSEIF io_i18n_params IS BOUND.
      lv_main_language = io_i18n_params->ms_params-main_language.
      lt_language_filter = io_i18n_params->build_language_filter( ).
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
          AND ( langu IN lt_language_filter OR langu = lv_main_language )
        ORDER BY PRIMARY KEY.
    ELSEIF iv_main_lang_only = abap_true.
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
          AND masterlang = abap_true
        ORDER BY PRIMARY KEY.
    ELSE.
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
        ORDER BY PRIMARY KEY.
    ENDIF.

  ENDMETHOD.


  METHOD split_by_id.

    DATA ls_split LIKE LINE OF rt_split.

    FIELD-SYMBOLS: <ls_id>    LIKE LINE OF it_longtext_ids,
                   <ls_dokil> LIKE LINE OF it_dokil.

    LOOP AT it_longtext_ids ASSIGNING <ls_id>.
      CLEAR ls_split.
      LOOP AT it_dokil ASSIGNING <ls_dokil> WHERE id = <ls_id>-id.
        INSERT <ls_dokil> INTO TABLE ls_split-dokil.
      ENDLOOP.

      IF ls_split-dokil IS INITIAL.
        CONTINUE.
      ENDIF.

      ls_split-id   = <ls_id>-id.
      ls_split-name = <ls_id>-name.
      IF ls_split-name IS INITIAL.
        ls_split-name = 'LONGTEXTS'.
      ENDIF.

      APPEND ls_split TO rt_split.
    ENDLOOP.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~changed_by.

    DATA: lt_longtexts TYPE zif_abapgit_longtexts=>ty_longtexts.
    FIELD-SYMBOLS: <ls_longtext> TYPE zif_abapgit_longtexts=>ty_longtext.

    lt_longtexts = read( iv_object_name  = iv_object_name
                         iv_longtext_id  = iv_longtext_id
                         it_dokil        = it_dokil
                         iv_clear_fields = abap_false ).

    READ TABLE lt_longtexts INDEX 1 ASSIGNING <ls_longtext>.
    IF sy-subrc = 0.
      rv_user = <ls_longtext>-head-tdluser.
      IF rv_user IS INITIAL.
        rv_user = <ls_longtext>-head-tdfuser.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~delete.

    DATA: lt_dokil  TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lv_object TYPE dokil-object.

    FIELD-SYMBOLS: <ls_dokil> TYPE dokil.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    SELECT * FROM dokil
      INTO TABLE lt_dokil
      WHERE id = iv_longtext_id AND object LIKE lv_object ESCAPE '#'
      ORDER BY PRIMARY KEY.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>.

      CALL FUNCTION 'DOCU_DEL'
        EXPORTING
          id       = <ls_dokil>-id
          langu    = <ls_dokil>-langu
          object   = <ls_dokil>-object
          typ      = <ls_dokil>-typ
        EXCEPTIONS
          ret_code = 1
          OTHERS   = 2.

      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise_t100( ).
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~deserialize_aff.

    DATA ls_docu         TYPE zif_abapgit_aff_docu_v1=>ty_main.
    DATA ls_docu_info    TYPE dokil.
    DATA ls_head         TYPE thead.
    DATA lt_lines        TYPE tline_tab.
    DATA lt_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA lv_object       TYPE dokil-object.
    DATA lv_docu_object  TYPE doku_obj.
    DATA lv_json_string  TYPE string.
    DATA lv_version      TYPE dokvers.
    DATA lo_json_handler TYPE REF TO zcl_abapgit_json_handler.
    DATA lx_exception    TYPE REF TO cx_root.

    FIELD-SYMBOLS <ls_docu_line> TYPE zif_abapgit_aff_docu_v1=>ty_line.
    FIELD-SYMBOLS <ls_line>      TYPE tline.
    FIELD-SYMBOLS <ls_dokil>     TYPE dokil.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    IF io_files->contains_file( iv_extra = 'docu'
                                iv_ext   = 'json' ) = abap_true.

      lv_json_string = io_files->read_string(
        iv_extra = 'docu'
        iv_ext   = 'json' ).

      CREATE OBJECT lo_json_handler.

      TRY.
          lo_json_handler->deserialize(
            EXPORTING
              iv_content = lv_json_string
            IMPORTING
              ev_data    = ls_docu ).
        CATCH cx_root INTO lx_exception.
          zcx_abapgit_exception=>raise_with_text( lx_exception ).
      ENDTRY.

      LOOP AT ls_docu-lines ASSIGNING <ls_docu_line>.
        APPEND INITIAL LINE TO lt_lines ASSIGNING <ls_line>.
        <ls_line>-tdformat = <ls_docu_line>-format.
        <ls_line>-tdline   = <ls_docu_line>-line.
      ENDLOOP.

      lv_docu_object = iv_object_name.

      CALL FUNCTION 'DOCU_INIT'
        EXPORTING
          id     = iv_longtext_id
          langu  = iv_main_language
          object = lv_docu_object
          typ    = c_docu_type_general
        IMPORTING
          xdokil = ls_docu_info.

      lv_version = ls_docu_info-version.

      ls_head-tdobject = 'DOKU'.
      ls_head-tdname   = iv_object_name.
      ls_head-tdid     = iv_longtext_id.
      ls_head-tdspras  = iv_main_language.

      CALL FUNCTION 'DOCU_UPDATE'
        EXPORTING
          head    = ls_head
          state   = c_docu_state_active
          typ     = c_docu_type_general
          version = lv_version
        TABLES
          line    = lt_lines.

    ENDIF.

    SELECT * FROM dokil
      INTO TABLE lt_dokil
      WHERE id = iv_longtext_id
      AND object LIKE lv_object ESCAPE '#'
      AND masterlang = abap_true
      ORDER BY PRIMARY KEY.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>
        WHERE langu <> iv_main_language
        OR object <> iv_object_name
        OR typ <> c_docu_type_general.

      CALL FUNCTION 'DOCU_DEL'
        EXPORTING
          id       = <ls_dokil>-id
          langu    = <ls_dokil>-langu
          object   = <ls_dokil>-object
          typ      = <ls_dokil>-typ
        EXCEPTIONS
          ret_code = 1
          OTHERS   = 2.

      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise_t100( ).
      ENDIF.

    ENDLOOP.

    IF ls_docu-lines IS INITIAL.
      READ TABLE lt_dokil TRANSPORTING NO FIELDS WITH KEY
        langu  = iv_main_language
        object = iv_object_name
        typ    = c_docu_type_general.
      IF sy-subrc = 0.
        CALL FUNCTION 'DOCU_DEL'
          EXPORTING
            id       = iv_longtext_id
            langu    = iv_main_language
            object   = iv_object_name
            typ      = c_docu_type_general
          EXCEPTIONS
            ret_code = 1
            OTHERS   = 2.

        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise_t100( ).
        ENDIF.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~deserialize.

    DATA: lt_longtexts    TYPE zif_abapgit_longtexts=>ty_longtexts,
          lv_object       TYPE dokil-object,
          lt_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lv_no_main_lang TYPE dokil-masterlang.

    FIELD-SYMBOLS: <ls_longtext> TYPE zif_abapgit_longtexts=>ty_longtext,
                   <ls_dokil>    TYPE dokil.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    ii_xml->read(
      EXPORTING
        iv_name = iv_longtext_name
      CHANGING
        cg_data = lt_longtexts ).

    LOOP AT lt_longtexts ASSIGNING <ls_longtext>.

      lv_no_main_lang = boolc( <ls_longtext>-dokil-masterlang IS INITIAL ).

      CALL FUNCTION 'DOCU_UPDATE'
        EXPORTING
          head          = <ls_longtext>-head
          state         = c_docu_state_active
          typ           = <ls_longtext>-dokil-typ
          version       = <ls_longtext>-dokil-version
          no_masterlang = lv_no_main_lang
        TABLES
          line          = <ls_longtext>-lines.

    ENDLOOP.

    " Read existing texts and check if they were deserialized above
    " If not, delete the texts
    SELECT * FROM dokil
      INTO TABLE lt_dokil
      WHERE id = iv_longtext_id AND object LIKE lv_object ESCAPE '#'
      ORDER BY PRIMARY KEY.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>.

      READ TABLE lt_longtexts TRANSPORTING NO FIELDS WITH KEY
        dokil-id     = <ls_dokil>-id
        dokil-langu  = <ls_dokil>-langu
        dokil-object = <ls_dokil>-object
        dokil-typ    = <ls_dokil>-typ.
      IF sy-subrc <> 0.
        CALL FUNCTION 'DOCU_DEL'
          EXPORTING
            id       = <ls_dokil>-id
            langu    = <ls_dokil>-langu
            object   = <ls_dokil>-object
            typ      = <ls_dokil>-typ
          EXCEPTIONS
            ret_code = 1
            OTHERS   = 2.

        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise_t100( ).
        ENDIF.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~serialize.

    rt_longtexts = read( iv_object_name = iv_object_name
                         iv_longtext_id = iv_longtext_id
                         it_dokil       = it_dokil
                         io_i18n_params = io_i18n_params ).

    IF rt_longtexts IS SUPPLIED.
      RETURN.
    ENDIF.

    ii_xml->add( iv_name = iv_longtext_name
                 ig_data = rt_longtexts ).

  ENDMETHOD.

  METHOD zif_abapgit_longtexts~serialize_aff.

    DATA ls_longtext     LIKE LINE OF rt_longtexts.
    DATA ls_docu         TYPE zif_abapgit_aff_docu_v1=>ty_main.
    DATA ls_tdline       LIKE LINE OF ls_longtext-lines.
    DATA ls_line         LIKE LINE OF ls_docu-lines.
    DATA lo_json_handler TYPE REF TO zcl_abapgit_json_handler.
    DATA lv_xstr         TYPE xstring.
    DATA lx_exception    TYPE REF TO cx_root.


    rt_longtexts = read( iv_object_name    = iv_object_name
                         iv_longtext_id    = iv_longtext_id
                         it_dokil          = it_dokil
                         iv_main_lang_only = abap_true ).

    IF rt_longtexts IS SUPPLIED.
      RETURN.
    ENDIF.

    READ TABLE rt_longtexts INDEX 1 INTO ls_longtext.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ls_docu-format_version = '1'.
    LOOP AT ls_longtext-lines INTO ls_tdline.
      CLEAR ls_line.
      ls_line-format = ls_tdline-tdformat.
      ls_line-line   = ls_tdline-tdline.
      INSERT ls_line INTO TABLE ls_docu-lines.
    ENDLOOP.

    CREATE OBJECT lo_json_handler.

    TRY.
        lv_xstr = lo_json_handler->serialize( ls_docu ).
      CATCH cx_root INTO lx_exception.
        zcx_abapgit_exception=>raise_with_text( lx_exception ).
    ENDTRY.

    io_files->add_string(
      iv_string = zcl_abapgit_convert=>xstring_to_string_utf8( lv_xstr )
      iv_extra  = 'docu'
      iv_ext    = 'json' ).

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~serialize_multiple.

    TYPES:
      BEGIN OF ty_group,
        object   TYPE dokil-object,
        id_range TYPE ty_id_range,
      END OF ty_group.

    DATA: lt_groups    TYPE STANDARD TABLE OF ty_group WITH DEFAULT KEY,
          ls_id_range  TYPE LINE OF ty_id_range,
          lv_object    TYPE dokil-object,
          lt_dokil     TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lt_dokil_all TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lt_split     TYPE ty_dokil_by_id_tt,
          lt_longtexts TYPE zif_abapgit_longtexts=>ty_longtexts.

    FIELD-SYMBOLS: <ls_id>    LIKE LINE OF it_longtext_ids,
                   <ls_group> TYPE ty_group,
                   <ls_split> LIKE LINE OF lt_split.

    IF it_longtext_ids IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT it_longtext_ids ASSIGNING <ls_id>.
      IF <ls_id>-id IS INITIAL.
        zcx_abapgit_exception=>raise( |serialize_longtexts parameter error| ).
      ENDIF.
      IF iv_object_name CA '#'.
        zcx_abapgit_exception=>raise( |Invalid name for longtext: { <ls_id>-id } { iv_object_name }| ).
      ENDIF.

      lv_object = escape_name(
        iv_longtext_id = <ls_id>-id
        iv_object_name = iv_object_name ).

      READ TABLE lt_groups ASSIGNING <ls_group> WITH KEY object = lv_object.
      IF sy-subrc <> 0.
        APPEND INITIAL LINE TO lt_groups ASSIGNING <ls_group>.
        <ls_group>-object = lv_object.
      ENDIF.

      CLEAR ls_id_range.
      ls_id_range-sign   = 'I'.
      ls_id_range-option = 'EQ'.
      ls_id_range-low    = <ls_id>-id.
      INSERT ls_id_range INTO TABLE <ls_group>-id_range.
    ENDLOOP.

    LOOP AT lt_groups ASSIGNING <ls_group>.
      lt_dokil = select_dokil(
        it_id_range    = <ls_group>-id_range
        iv_object      = <ls_group>-object
        io_i18n_params = io_i18n_params ).

      APPEND LINES OF lt_dokil TO lt_dokil_all.
    ENDLOOP.

    IF lt_dokil_all IS INITIAL.
      RETURN.
    ENDIF.

    lt_split = split_by_id(
      it_longtext_ids = it_longtext_ids
      it_dokil        = lt_dokil_all ).

    LOOP AT lt_split ASSIGNING <ls_split>.
      lt_longtexts = read(
        iv_object_name = iv_object_name
        iv_longtext_id = <ls_split>-id
        it_dokil       = <ls_split>-dokil
        io_i18n_params = io_i18n_params ).

      ii_xml->add(
        iv_name = <ls_split>-name
        ig_data = lt_longtexts ).
    ENDLOOP.

  ENDMETHOD.
ENDCLASS.
