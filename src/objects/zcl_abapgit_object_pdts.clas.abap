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

  PROTECTED SECTION.

  PRIVATE SECTION.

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
        io_xml TYPE REF TO zif_abapgit_xml_input
      RAISING
        zcx_abapgit_exception.

    METHODS serialize_extra_data
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception.

    METHODS deserialize_extra_data
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_input
      RAISING
        zcx_abapgit_exception.

    METHODS serialize_texts
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception.

    METHODS deserialize_texts
      IMPORTING
        io_xml TYPE REF TO zif_abapgit_xml_input
      RAISING
        zcx_abapgit_exception.

    METHODS refresh_buffers.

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

    DATA: lt_texts    TYPE lif_task_definition=>ty_hrs1211_tt,
          lt_existing TYPE lif_task_definition=>ty_hrs1211_tt.
    FIELD-SYMBOLS <ls_text> TYPE hrs1211.

    io_xml->read(
      EXPORTING
        iv_name = 'CONTAINER_TEXTS'
      CHANGING
        cg_data = lt_texts ).

    IF lt_texts IS INITIAL.
      RETURN.
    ENDIF.

    SELECT * FROM hrs1211
      INTO TABLE lt_existing
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.

    LOOP AT lt_existing ASSIGNING <ls_text>.
      IF <ls_text>-element(1) = '_'.
        DELETE lt_existing INDEX sy-tabix.
      ENDIF.
    ENDLOOP.

    IF lt_existing IS NOT INITIAL.
      DELETE hrs1211 FROM TABLE lt_existing.
    ENDIF.

    LOOP AT lt_texts ASSIGNING <ls_text>.
      <ls_text>-otype = ms_objkey-otype.
      <ls_text>-objid = ms_objkey-objid.
      <ls_text>-aedtm = sy-datum.
      <ls_text>-uname = sy-uname.
    ENDLOOP.

    MODIFY hrs1211 FROM TABLE lt_texts.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'Error updating HRS1211 container texts' ).
    ENDIF.

  ENDMETHOD.


  METHOD deserialize_extra_data.

    DATA ls_extra TYPE lif_task_definition=>ty_extra_data.

    FIELD-SYMBOLS: <ls_1200> TYPE hrs1200,
                   <ls_1202> TYPE hrs1202,
                   <ls_1213> TYPE hrs1213,
                   <ls_1216> TYPE hrs1216,
                   <ls_1220> TYPE hrs1220,
                   <ls_1221> TYPE hrs1221.

    io_xml->read(
      EXPORTING
        iv_name = 'EXTRA_DATA'
      CHANGING
        cg_data = ls_extra ).

    DELETE FROM hrs1200 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    LOOP AT ls_extra-hrs1200 ASSIGNING <ls_1200>.
      <ls_1200>-otype = ms_objkey-otype.
      <ls_1200>-objid = ms_objkey-objid.
      <ls_1200>-aedtm = sy-datum.
      <ls_1200>-uname = sy-uname.
    ENDLOOP.
    IF ls_extra-hrs1200 IS NOT INITIAL.
      INSERT hrs1200 FROM TABLE ls_extra-hrs1200.
    ENDIF.

    DELETE FROM hrs1202 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    LOOP AT ls_extra-hrs1202 ASSIGNING <ls_1202>.
      <ls_1202>-otype = ms_objkey-otype.
      <ls_1202>-objid = ms_objkey-objid.
      <ls_1202>-aedtm = sy-datum.
      <ls_1202>-uname = sy-uname.
    ENDLOOP.
    IF ls_extra-hrs1202 IS NOT INITIAL.
      INSERT hrs1202 FROM TABLE ls_extra-hrs1202.
    ENDIF.

    DELETE FROM hrs1213 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    LOOP AT ls_extra-hrs1213 ASSIGNING <ls_1213>.
      <ls_1213>-otype = ms_objkey-otype.
      <ls_1213>-objid = ms_objkey-objid.
      <ls_1213>-aedtm = sy-datum.
      <ls_1213>-uname = sy-uname.
    ENDLOOP.
    IF ls_extra-hrs1213 IS NOT INITIAL.
      INSERT hrs1213 FROM TABLE ls_extra-hrs1213.
    ENDIF.

    DELETE FROM hrs1216 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    LOOP AT ls_extra-hrs1216 ASSIGNING <ls_1216>.
      <ls_1216>-otype = ms_objkey-otype.
      <ls_1216>-objid = ms_objkey-objid.
      <ls_1216>-aedtm = sy-datum.
      <ls_1216>-uname = sy-uname.
    ENDLOOP.
    IF ls_extra-hrs1216 IS NOT INITIAL.
      INSERT hrs1216 FROM TABLE ls_extra-hrs1216.
    ENDIF.

    DELETE FROM hrs1220 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    LOOP AT ls_extra-hrs1220 ASSIGNING <ls_1220>.
      <ls_1220>-otype = ms_objkey-otype.
      <ls_1220>-objid = ms_objkey-objid.
      <ls_1220>-aedtm = sy-datum.
      <ls_1220>-uname = sy-uname.
    ENDLOOP.
    IF ls_extra-hrs1220 IS NOT INITIAL.
      INSERT hrs1220 FROM TABLE ls_extra-hrs1220.
    ENDIF.

    DELETE FROM hrs1221 WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid.
    LOOP AT ls_extra-hrs1221 ASSIGNING <ls_1221>.
      <ls_1221>-otype = ms_objkey-otype.
      <ls_1221>-objid = ms_objkey-objid.
      <ls_1221>-aedtm = sy-datum.
      <ls_1221>-uname = sy-uname.
    ENDLOOP.
    IF ls_extra-hrs1221 IS NOT INITIAL.
      INSERT hrs1221 FROM TABLE ls_extra-hrs1221.
    ENDIF.

  ENDMETHOD.


  METHOD deserialize_texts.

    DATA ls_texts TYPE lif_task_definition=>ty_texts_data.

    FIELD-SYMBOLS: <ls_1000> TYPE hrs1000,
                   <ls_1002> TYPE hrs1002,
                   <ls_1206> TYPE hrs1206.

    io_xml->read(
      EXPORTING
        iv_name = 'TEXTS'
      CHANGING
        cg_data = ls_texts ).

    DELETE FROM hrs1000
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
        AND langu <> mv_language.
    IF ls_texts-hrs1000 IS NOT INITIAL.
      LOOP AT ls_texts-hrs1000 ASSIGNING <ls_1000>.
        <ls_1000>-otype = ms_objkey-otype.
        <ls_1000>-objid = ms_objkey-objid.
        <ls_1000>-aedtm = sy-datum.
        <ls_1000>-uname = sy-uname.
      ENDLOOP.
      MODIFY hrs1000 FROM TABLE ls_texts-hrs1000.
    ENDIF.

    DELETE FROM hrs1002
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
        AND ( langu <> mv_language OR subty <> '0120' ).
    IF ls_texts-hrs1002 IS NOT INITIAL.
      LOOP AT ls_texts-hrs1002 ASSIGNING <ls_1002>.
        <ls_1002>-otype = ms_objkey-otype.
        <ls_1002>-objid = ms_objkey-objid.
        <ls_1002>-aedtm = sy-datum.
        <ls_1002>-uname = sy-uname.
      ENDLOOP.
      MODIFY hrs1002 FROM TABLE ls_texts-hrs1002.
    ENDIF.

    DELETE FROM hrs1206
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
        AND langu <> mv_language.
    IF ls_texts-hrs1206 IS NOT INITIAL.
      LOOP AT ls_texts-hrs1206 ASSIGNING <ls_1206>.
        <ls_1206>-otype = ms_objkey-otype.
        <ls_1206>-objid = ms_objkey-objid.
        <ls_1206>-aedtm = sy-datum.
        <ls_1206>-uname = sy-uname.
      ENDLOOP.
      MODIFY hrs1206 FROM TABLE ls_texts-hrs1206.
    ENDIF.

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


  METHOD refresh_buffers.

    CALL FUNCTION 'RH_REFRESH_HRS_BUFFER'
      EXPORTING
        act_otype = ms_objkey-otype
        act_objid = ms_objkey-objid.

    CALL FUNCTION 'RH_WF_OM_INDICES_TIMESTAMP_CIN'.

  ENDMETHOD.


  METHOD serialize_container_texts.

    DATA lt_texts TYPE lif_task_definition=>ty_hrs1211_tt.
    FIELD-SYMBOLS <ls_text> TYPE hrs1211.

    SELECT * FROM hrs1211
      INTO TABLE lt_texts
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.

    LOOP AT lt_texts ASSIGNING <ls_text>.
      IF <ls_text>-element(1) = '_'.
        DELETE lt_texts INDEX sy-tabix.
        CONTINUE.
      ENDIF.
      CLEAR: <ls_text>-aedtm,
             <ls_text>-uname.
    ENDLOOP.

    IF lt_texts IS NOT INITIAL.
      io_xml->add(
        iv_name = 'CONTAINER_TEXTS'
        ig_data = lt_texts ).
    ENDIF.

  ENDMETHOD.


  METHOD serialize_extra_data.

    DATA ls_extra TYPE lif_task_definition=>ty_extra_data.

    FIELD-SYMBOLS: <ls_1200> TYPE hrs1200,
                   <ls_1202> TYPE hrs1202,
                   <ls_1213> TYPE hrs1213,
                   <ls_1216> TYPE hrs1216,
                   <ls_1220> TYPE hrs1220,
                   <ls_1221> TYPE hrs1221.

    SELECT * FROM hrs1200 INTO TABLE ls_extra-hrs1200
      WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.
    LOOP AT ls_extra-hrs1200 ASSIGNING <ls_1200>.
      CLEAR: <ls_1200>-aedtm, <ls_1200>-uname.
    ENDLOOP.

    SELECT * FROM hrs1202 INTO TABLE ls_extra-hrs1202
      WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.
    LOOP AT ls_extra-hrs1202 ASSIGNING <ls_1202>.
      CLEAR: <ls_1202>-aedtm, <ls_1202>-uname.
    ENDLOOP.

    SELECT * FROM hrs1213 INTO TABLE ls_extra-hrs1213
      WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.
    LOOP AT ls_extra-hrs1213 ASSIGNING <ls_1213>.
      CLEAR: <ls_1213>-aedtm, <ls_1213>-uname.
    ENDLOOP.

    SELECT * FROM hrs1216 INTO TABLE ls_extra-hrs1216
      WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.
    LOOP AT ls_extra-hrs1216 ASSIGNING <ls_1216>.
      CLEAR: <ls_1216>-aedtm, <ls_1216>-uname.
    ENDLOOP.

    SELECT * FROM hrs1220 INTO TABLE ls_extra-hrs1220
      WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.
    LOOP AT ls_extra-hrs1220 ASSIGNING <ls_1220>.
      CLEAR: <ls_1220>-aedtm, <ls_1220>-uname.
    ENDLOOP.

    SELECT * FROM hrs1221 INTO TABLE ls_extra-hrs1221
      WHERE otype = ms_objkey-otype AND objid = ms_objkey-objid
      ORDER BY PRIMARY KEY.
    LOOP AT ls_extra-hrs1221 ASSIGNING <ls_1221>.
      CLEAR: <ls_1221>-aedtm, <ls_1221>-uname.
    ENDLOOP.

    IF ls_extra IS NOT INITIAL.
      io_xml->add(
        iv_name = 'EXTRA_DATA'
        ig_data = ls_extra ).
    ENDIF.

  ENDMETHOD.


  METHOD serialize_texts.

    DATA ls_texts TYPE lif_task_definition=>ty_texts_data.

    FIELD-SYMBOLS: <ls_1000> TYPE hrs1000,
                   <ls_1002> TYPE hrs1002,
                   <ls_1206> TYPE hrs1206.

    SELECT * FROM hrs1000 INTO TABLE ls_texts-hrs1000
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
        AND langu <> mv_language
      ORDER BY PRIMARY KEY.
    LOOP AT ls_texts-hrs1000 ASSIGNING <ls_1000>.
      CLEAR: <ls_1000>-aedtm, <ls_1000>-uname.
    ENDLOOP.

    SELECT * FROM hrs1002 INTO TABLE ls_texts-hrs1002
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
        AND ( langu <> mv_language OR subty <> '0120' )
      ORDER BY PRIMARY KEY.
    LOOP AT ls_texts-hrs1002 ASSIGNING <ls_1002>.
      CLEAR: <ls_1002>-aedtm, <ls_1002>-uname.
    ENDLOOP.

    SELECT * FROM hrs1206 INTO TABLE ls_texts-hrs1206
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid
        AND langu <> mv_language
      ORDER BY PRIMARY KEY.
    LOOP AT ls_texts-hrs1206 ASSIGNING <ls_1206>.
      CLEAR: <ls_1206>-aedtm, <ls_1206>-uname.
    ENDLOOP.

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
        OTHERS       = 2 ##FM_SUBRC_OK.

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
      iv_language  = mv_language ).

    tadir_delete( ).

    refresh_buffers( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.

    DATA: ls_task       TYPE lif_task_definition=>ty_task_data,
          lv_xml_string TYPE xstring,
          li_task       TYPE REF TO lif_task_definition.

    io_xml->read( EXPORTING iv_name = 'PDTS'
      CHANGING cg_data = ls_task ).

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

    deserialize_container_texts( io_xml ).
    deserialize_extra_data( io_xml ).
    deserialize_texts( io_xml ).

    refresh_buffers( ).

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
