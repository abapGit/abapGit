CLASS zcl_abapgit_object_pdts DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_object_pdxx_super
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        !is_item        TYPE zif_abapgit_definitions=>ty_item
        !iv_language    TYPE spras
        !io_files       TYPE REF TO zcl_abapgit_objects_files OPTIONAL
        !io_i18n_params TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
      RAISING
        zcx_abapgit_exception.

    METHODS zif_abapgit_object~delete REDEFINITION.
    METHODS zif_abapgit_object~serialize REDEFINITION.
    METHODS zif_abapgit_object~deserialize REDEFINITION.
    METHODS zif_abapgit_object~get_metadata REDEFINITION.

  PROTECTED SECTION.

  PRIVATE SECTION.

    " v1.1.0 files contain every node: a missing CONTAINER_TEXTS, EXTRA_DATA or TEXTS node means
    " "no rows". Older files never had them, so their absence must not delete anything.
    CONSTANTS c_serializer_version TYPE string VALUE 'v1.1.0'.

    CONSTANTS:
      BEGIN OF c_scope,
        all               TYPE c LENGTH 1 VALUE 'A',
        main_descriptions TYPE c LENGTH 1 VALUE 'M',
        translations      TYPE c LENGTH 1 VALUE 'T',
        container_texts   TYPE c LENGTH 1 VALUE 'C',
      END OF c_scope.

    DATA mv_objid TYPE hrobjid.

    METHODS get_container_xml
      IMPORTING
        ii_task                 TYPE REF TO lif_task_definition
      RETURNING
        VALUE(ri_first_element) TYPE REF TO if_ixml_element
      RAISING
        zcx_abapgit_exception.

    METHODS extract_container
      IMPORTING
        io_xml           TYPE REF TO zif_abapgit_xml_input
      RETURNING
        VALUE(rv_result) TYPE xstring.

    METHODS serialize_container_texts
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception.

    METHODS deserialize_container_texts
      IMPORTING
        io_xml      TYPE REF TO zif_abapgit_xml_input
        iv_complete TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

    METHODS serialize_extra_data
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception.

    METHODS deserialize_extra_data
      IMPORTING
        io_xml      TYPE REF TO zif_abapgit_xml_input
        iv_complete TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

    METHODS serialize_texts
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception.

    METHODS deserialize_texts
      IMPORTING
        io_xml      TYPE REF TO zif_abapgit_xml_input
        iv_complete TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

    METHODS refresh_buffers.

    METHODS is_translation_language
      IMPORTING
        iv_langu      TYPE langu
      RETURNING
        VALUE(rv_yes) TYPE abap_bool.

    METHODS is_in_scope
      IMPORTING
        is_row        TYPE any
        iv_scope      TYPE c
      RETURNING
        VALUE(rv_yes) TYPE abap_bool.

    METHODS read_rows
      IMPORTING
        iv_table TYPE tabname
        iv_scope TYPE c
      EXPORTING
        et_rows  TYPE STANDARD TABLE
      RAISING
        zcx_abapgit_exception.

    METHODS replace_rows
      IMPORTING
        iv_table    TYPE tabname
        iv_scope    TYPE c
        it_rows     TYPE STANDARD TABLE
        iv_complete TYPE abap_bool
      RAISING
        zcx_abapgit_exception.

ENDCLASS.



CLASS zcl_abapgit_object_pdts IMPLEMENTATION.


  METHOD constructor.

    super->constructor(
      is_item        = is_item
      iv_language    = iv_language
      io_files       = io_files
      io_i18n_params = io_i18n_params ).

    ms_objkey-otype = 'TS'.
    ms_objkey-objid = ms_item-obj_name.

    mv_objid = ms_item-obj_name.

  ENDMETHOD.


  METHOD deserialize_container_texts.

    DATA lt_texts TYPE lif_task_definition=>ty_hrs1211_tt.

    io_xml->read(
      EXPORTING
        iv_name = 'CONTAINER_TEXTS'
      CHANGING
        cg_data = lt_texts ).

    replace_rows(
      iv_table    = 'HRS1211'
      iv_scope    = c_scope-container_texts
      it_rows     = lt_texts
      iv_complete = iv_complete ).

  ENDMETHOD.


  METHOD deserialize_extra_data.

    DATA ls_extra TYPE lif_task_definition=>ty_extra_data.

    io_xml->read(
      EXPORTING
        iv_name = 'EXTRA_DATA'
      CHANGING
        cg_data = ls_extra ).

    replace_rows( iv_table    = 'HRS1002'
                  iv_scope    = c_scope-main_descriptions
                  it_rows     = ls_extra-hrs1002
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1200'
                  iv_scope    = c_scope-all
                  it_rows     = ls_extra-hrs1200
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1202'
                  iv_scope    = c_scope-all
                  it_rows     = ls_extra-hrs1202
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1213'
                  iv_scope    = c_scope-all
                  it_rows     = ls_extra-hrs1213
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1216'
                  iv_scope    = c_scope-all
                  it_rows     = ls_extra-hrs1216
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1220'
                  iv_scope    = c_scope-all
                  it_rows     = ls_extra-hrs1220
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1221'
                  iv_scope    = c_scope-all
                  it_rows     = ls_extra-hrs1221
                  iv_complete = iv_complete ).

  ENDMETHOD.


  METHOD deserialize_texts.

    DATA ls_texts TYPE lif_task_definition=>ty_texts_data.

    io_xml->read(
      EXPORTING
        iv_name = 'TEXTS'
      CHANGING
        cg_data = ls_texts ).

    replace_rows( iv_table    = 'HRS1000'
                  iv_scope    = c_scope-translations
                  it_rows     = ls_texts-hrs1000
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1002'
                  iv_scope    = c_scope-translations
                  it_rows     = ls_texts-hrs1002
                  iv_complete = iv_complete ).
    replace_rows( iv_table    = 'HRS1206'
                  iv_scope    = c_scope-translations
                  it_rows     = ls_texts-hrs1206
                  iv_complete = iv_complete ).

  ENDMETHOD.


  METHOD extract_container.

    DATA li_stream TYPE REF TO if_ixml_ostream.
    DATA li_container_element TYPE REF TO if_ixml_element.
    DATA li_document TYPE REF TO if_ixml_document.

    li_document = io_xml->get_raw( ).

    li_container_element = li_document->find_from_name_ns( 'CONTAINER' ).

    IF li_container_element IS BOUND.

      li_document = cl_ixml=>create( )->create_document( ).

      li_stream = cl_ixml=>create( )->create_stream_factory( )->create_ostream_xstring( rv_result ).

      li_document->append_child( li_container_element ).

      cl_ixml=>create( )->create_renderer(
          document = li_document
          ostream  = li_stream
      )->render( ).

    ENDIF.

  ENDMETHOD.


  METHOD get_container_xml.

    DATA li_xml_dom TYPE REF TO if_ixml_document.
    DATA li_elements TYPE REF TO if_ixml_node_collection.
    DATA li_iterator TYPE REF TO if_ixml_node_iterator.
    DATA li_element TYPE REF TO if_ixml_node.
    DATA li_children TYPE REF TO if_ixml_node_list.
    DATA li_child_iterator TYPE REF TO if_ixml_node_iterator.
    DATA li_attributes TYPE REF TO if_ixml_named_node_map.
    DATA lv_name TYPE string.
    DATA li_container TYPE REF TO if_swf_cnt_container.

    "Todo: get_user_container strips out system elements, but to_xml adds them back in (hardcoded internally)
    "      Dirty hack further down to remove them from XML until we get this to work properly
    li_container = ii_task->get_user_container( ).

    IF li_container IS NOT BOUND.
      RETURN.
    ENDIF.

    li_container->to_xml(
      EXPORTING
        include_null_values        = abap_true
        include_initial_values     = abap_true
        include_typenames          = abap_true
        include_change_data        = abap_true
        include_texts              = abap_false
        include_extension_elements = abap_true
        save_delta_handling_info   = abap_true
        use_xslt                   = abap_false
      IMPORTING
        xml_dom                    = li_xml_dom
      EXCEPTIONS
        conversion_error           = 1
        OTHERS                     = 2 ).                 "#EC SUBRC_OK

    check_subrc_for( `TO_XML` ).

    ri_first_element ?= li_xml_dom->get_first_child( ).
    li_elements = ri_first_element->get_elements_by_tag_name( 'ELEMENTS' ).
    li_iterator = li_elements->create_iterator( ).

    DO.
      li_element = li_iterator->get_next( ).

      IF li_element IS NOT BOUND.
        EXIT.
      ENDIF.

      li_children = li_element->get_children( ).
      li_child_iterator = li_children->create_iterator( ).

      DO.

        li_element = li_child_iterator->get_next( ).
        IF li_element IS NOT BOUND.
          EXIT.
        ENDIF.

        "Remove system container elements - causing too much trouble
        li_attributes = li_element->get_attributes( ).
        lv_name = li_attributes->get_named_item( 'NAME' )->get_value( ).
        IF lv_name(1) = '_'.
          li_element->remove_node( ).
          li_child_iterator->reset( ).
          CONTINUE.
        ENDIF.

        li_attributes->remove_named_item( 'CHGDTA' ).

      ENDDO.

    ENDDO.

  ENDMETHOD.


  METHOD is_in_scope.

    DATA: lv_langu   TYPE langu,
          lv_element TYPE swc_elem.

    FIELD-SYMBOLS <lv_value> TYPE any.

    ASSIGN COMPONENT 'LANGU' OF STRUCTURE is_row TO <lv_value>.
    IF sy-subrc = 0.
      lv_langu = <lv_value>.
    ENDIF.

    CASE iv_scope.
      WHEN c_scope-all.
        rv_yes = abap_true.
      WHEN c_scope-main_descriptions.
        " Descriptions other than the main one (0120) are content, not translations
        ASSIGN COMPONENT 'SUBTY' OF STRUCTURE is_row TO <lv_value>.
        IF sy-subrc = 0 AND lv_langu = mv_language AND <lv_value> <> '0120'.
          rv_yes = abap_true.
        ENDIF.
      WHEN c_scope-translations.
        rv_yes = is_translation_language( lv_langu ).
      WHEN c_scope-container_texts.
        " System elements (_*) are maintained by the workflow runtime
        ASSIGN COMPONENT 'ELEMENT' OF STRUCTURE is_row TO <lv_value>.
        IF sy-subrc = 0.
          lv_element = <lv_value>.
        ENDIF.
        IF lv_element(1) <> '_' AND
            ( lv_langu = mv_language OR is_translation_language( lv_langu ) = abap_true ).
          rv_yes = abap_true.
        ENDIF.
    ENDCASE.

  ENDMETHOD.


  METHOD is_translation_language.

    DATA lt_language_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

    IF iv_langu = mv_language OR mo_i18n_params->ms_params-main_language_only = abap_true.
      RETURN.
    ENDIF.

    lt_language_filter = mo_i18n_params->build_language_filter( ).
    rv_yes = boolc( iv_langu IN lt_language_filter ).

  ENDMETHOD.


  METHOD read_rows.

    DATA: lv_where TYPE string,
          lv_table TYPE string,
          lv_tabix TYPE i.

    FIELD-SYMBOLS: <ls_row>   TYPE any,
                   <lv_value> TYPE any.

    CLEAR et_rows.

    lv_where = |OTYPE = '{ ms_objkey-otype }' AND OBJID = '{ ms_objkey-objid }'|.

    " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
    TRY.
        lv_table = cl_abap_dyn_prg=>check_table_name_str(
          val      = iv_table
          packages = '' ).
      CATCH cx_abap_not_a_table cx_abap_not_in_package.
        zcx_abapgit_exception=>raise( |Invalid database table { iv_table }| ).
    ENDTRY.

    SELECT * FROM (lv_table)
      INTO TABLE et_rows
      WHERE (lv_where)
      ORDER BY PRIMARY KEY.

    LOOP AT et_rows ASSIGNING <ls_row>.
      lv_tabix = sy-tabix.
      IF is_in_scope( is_row   = <ls_row>
                      iv_scope = iv_scope ) = abap_false.
        DELETE et_rows INDEX lv_tabix.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT 'AEDTM' OF STRUCTURE <ls_row> TO <lv_value>.
      IF sy-subrc = 0.
        CLEAR <lv_value>.
      ENDIF.
      ASSIGN COMPONENT 'UNAME' OF STRUCTURE <ls_row> TO <lv_value>.
      IF sy-subrc = 0.
        CLEAR <lv_value>.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD refresh_buffers.

    CALL FUNCTION 'RH_REFRESH_HRS_BUFFER'
      EXPORTING
        act_otype = ms_objkey-otype
        act_objid = ms_objkey-objid.

    CALL FUNCTION 'RH_WF_OM_INDICES_TIMESTAMP_CIN'.

  ENDMETHOD.


  METHOD replace_rows.

    DATA: lr_existing TYPE REF TO data,
          lr_rows     TYPE REF TO data,
          lv_tabix    TYPE i.

    FIELD-SYMBOLS: <lt_existing> TYPE STANDARD TABLE,
                   <lt_rows>     TYPE STANDARD TABLE,
                   <ls_row>      TYPE any,
                   <lv_value>    TYPE any.

    " Files before v1.1.0 never contained these rows, so leave the system's rows alone
    IF iv_complete = abap_false AND it_rows IS INITIAL.
      RETURN.
    ENDIF.

    CREATE DATA lr_existing TYPE STANDARD TABLE OF (iv_table).
    ASSIGN lr_existing->* TO <lt_existing>.

    read_rows( EXPORTING iv_table = iv_table
                         iv_scope = iv_scope
               IMPORTING et_rows  = <lt_existing> ).

    IF <lt_existing> IS NOT INITIAL.
      DELETE (iv_table) FROM TABLE <lt_existing>.
    ENDIF.

    CREATE DATA lr_rows TYPE STANDARD TABLE OF (iv_table).
    ASSIGN lr_rows->* TO <lt_rows>.
    <lt_rows> = it_rows.

    LOOP AT <lt_rows> ASSIGNING <ls_row>.
      lv_tabix = sy-tabix.
      ASSIGN COMPONENT 'OTYPE' OF STRUCTURE <ls_row> TO <lv_value>.
      <lv_value> = ms_objkey-otype.
      ASSIGN COMPONENT 'OBJID' OF STRUCTURE <ls_row> TO <lv_value>.
      <lv_value> = ms_objkey-objid.
      IF is_in_scope( is_row   = <ls_row>
                      iv_scope = iv_scope ) = abap_false.
        DELETE <lt_rows> INDEX lv_tabix.
        CONTINUE.
      ENDIF.
      ASSIGN COMPONENT 'AEDTM' OF STRUCTURE <ls_row> TO <lv_value>.
      IF sy-subrc = 0.
        <lv_value> = sy-datum.
      ENDIF.
      ASSIGN COMPONENT 'UNAME' OF STRUCTURE <ls_row> TO <lv_value>.
      IF sy-subrc = 0.
        <lv_value> = sy-uname.
      ENDIF.
    ENDLOOP.

    IF <lt_rows> IS NOT INITIAL.
      MODIFY (iv_table) FROM TABLE <lt_rows>.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( |Error updating { iv_table }| ).
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD serialize_container_texts.

    DATA lt_texts TYPE lif_task_definition=>ty_hrs1211_tt.

    read_rows( EXPORTING iv_table = 'HRS1211'
                         iv_scope = c_scope-container_texts
               IMPORTING et_rows  = lt_texts ).

    IF lt_texts IS NOT INITIAL.
      io_xml->add(
        iv_name = 'CONTAINER_TEXTS'
        ig_data = lt_texts ).
    ENDIF.

  ENDMETHOD.


  METHOD serialize_extra_data.

    DATA ls_extra TYPE lif_task_definition=>ty_extra_data.

    read_rows( EXPORTING iv_table = 'HRS1002'
                         iv_scope = c_scope-main_descriptions
               IMPORTING et_rows  = ls_extra-hrs1002 ).
    read_rows( EXPORTING iv_table = 'HRS1200'
                         iv_scope = c_scope-all
               IMPORTING et_rows  = ls_extra-hrs1200 ).
    read_rows( EXPORTING iv_table = 'HRS1202'
                         iv_scope = c_scope-all
               IMPORTING et_rows  = ls_extra-hrs1202 ).
    read_rows( EXPORTING iv_table = 'HRS1213'
                         iv_scope = c_scope-all
               IMPORTING et_rows  = ls_extra-hrs1213 ).
    read_rows( EXPORTING iv_table = 'HRS1216'
                         iv_scope = c_scope-all
               IMPORTING et_rows  = ls_extra-hrs1216 ).
    read_rows( EXPORTING iv_table = 'HRS1220'
                         iv_scope = c_scope-all
               IMPORTING et_rows  = ls_extra-hrs1220 ).
    read_rows( EXPORTING iv_table = 'HRS1221'
                         iv_scope = c_scope-all
               IMPORTING et_rows  = ls_extra-hrs1221 ).

    IF ls_extra IS NOT INITIAL.
      io_xml->add(
        iv_name = 'EXTRA_DATA'
        ig_data = ls_extra ).
    ENDIF.

  ENDMETHOD.


  METHOD serialize_texts.

    DATA ls_texts TYPE lif_task_definition=>ty_texts_data.

    read_rows( EXPORTING iv_table = 'HRS1000'
                         iv_scope = c_scope-translations
               IMPORTING et_rows  = ls_texts-hrs1000 ).
    read_rows( EXPORTING iv_table = 'HRS1002'
                         iv_scope = c_scope-translations
               IMPORTING et_rows  = ls_texts-hrs1002 ).
    read_rows( EXPORTING iv_table = 'HRS1206'
                         iv_scope = c_scope-translations
               IMPORTING et_rows  = ls_texts-hrs1206 ).

    IF ls_texts IS NOT INITIAL.
      io_xml->add(
        iv_name = 'TEXTS'
        ig_data = ls_texts ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    CALL FUNCTION 'RH_HRS_DELETE_HRP_CLEAN_UP'
      EXPORTING
        act_otype    = ms_objkey-otype
        act_objid    = ms_objkey-objid
        commit_flg   = abap_false
      EXCEPTIONS
        no_authority = 1
        OTHERS       = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    DELETE FROM hrs1000 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1002 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1200 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1201 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1202 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1206 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1210 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1211 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1212 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1213 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1214 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1216 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1220 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrs1221 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrscont WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM swdscntidx WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    DELETE FROM hrsobject WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.

    zcl_abapgit_factory=>get_cts_api( )->insert_transport_object(
      iv_object    = ms_item-obj_type
      iv_obj_name  = ms_item-obj_name
      iv_package   = iv_package
      iv_transport = iv_transport
      iv_language  = mv_language
      iv_mode      = zif_abapgit_cts_api=>c_transport_mode-delete ).

    tadir_delete( ).

    refresh_buffers( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.

    DATA: ls_task       TYPE lif_task_definition=>ty_task_data,
          lv_xml_string TYPE xstring,
          lv_complete   TYPE abap_bool,
          li_task       TYPE REF TO lif_task_definition.

    io_xml->read( EXPORTING iv_name = 'PDTS'
                  CHANGING  cg_data = ls_task ).

    li_task = lcl_task_definition=>create(
      iv_objid     = mv_objid
      is_task_data = ls_task ).

    IF zif_abapgit_object~exists( ) = abap_true.
      li_task->load_for_update( ).
      li_task->change_texts( ).
    ELSE.
      li_task->create_task( ).
    ENDIF.

    li_task->change_wi_text( ).
    li_task->change_method( ).

    lv_xml_string = extract_container( io_xml ).
    li_task->import_container( lv_xml_string ).

    li_task->change_start_events( ).
    li_task->change_terminating_events( ).
    li_task->change_text( ).

    tadir_insert( iv_package ).

    li_task->save( iv_package ).
    li_task->save_method_binding( ).

    lv_complete = boolc( io_xml->get_metadata( )-version = c_serializer_version ).

    deserialize_container_texts( io_xml      = io_xml
                                 iv_complete = lv_complete ).
    deserialize_extra_data( io_xml      = io_xml
                            iv_complete = lv_complete ).
    deserialize_texts( io_xml      = io_xml
                       iv_complete = lv_complete ).

    refresh_buffers( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~get_metadata.

    rs_metadata = super->zif_abapgit_object~get_metadata( ).
    rs_metadata-version = c_serializer_version.

  ENDMETHOD.


  METHOD zif_abapgit_object~serialize.

    DATA li_task          TYPE REF TO lif_task_definition.
    DATA li_container_xml TYPE REF TO if_ixml_element.

    li_task = lcl_task_definition=>load( mv_objid ).
    li_task->clear_origin_data( ).
    io_xml->add( iv_name = 'PDTS'
                 ig_data = li_task->get_definition( ) ).

    li_container_xml = get_container_xml( li_task ).
    IF li_container_xml IS BOUND.
      io_xml->add_xml( iv_name = 'CONTAINER'
                       ii_xml  = li_container_xml ).
    ENDIF.

    serialize_container_texts( io_xml ).
    serialize_extra_data( io_xml ).
    serialize_texts( io_xml ).

  ENDMETHOD.
ENDCLASS.
