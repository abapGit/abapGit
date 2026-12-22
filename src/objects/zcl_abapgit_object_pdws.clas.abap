CLASS zcl_abapgit_object_pdws DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_object_pdxx_super
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS zif_abapgit_object~changed_by REDEFINITION.
    METHODS zif_abapgit_object~delete REDEFINITION.
    METHODS zif_abapgit_object~deserialize REDEFINITION.
    METHODS zif_abapgit_object~exists REDEFINITION.
    METHODS zif_abapgit_object~is_active REDEFINITION.
    METHODS zif_abapgit_object~serialize REDEFINITION.

  PROTECTED SECTION.
  PRIVATE SECTION.
    CONSTANTS c_transport_version TYPE swd_versio VALUE '9999'.
    CONSTANTS c_exetyp_definition TYPE swd_exetyp VALUE 'S'.

    METHODS get_generic
      RETURNING
        VALUE(ro_generic) TYPE REF TO zcl_abapgit_objects_generic
      RAISING
        zcx_abapgit_exception.

    METHODS get_field_rules
      RETURNING
        VALUE(ri_rules) TYPE REF TO zif_abapgit_field_rules.

    METHODS get_wfd_id
      RETURNING
        VALUE(rv_wfd_id) TYPE swd_wfd_id.

    METHODS add_hrs_audit_rules
      IMPORTING
        ii_rules TYPE REF TO zif_abapgit_field_rules
        iv_table TYPE tabname.

    METHODS activate_workflow
      RAISING
        zcx_abapgit_exception.

    METHODS refresh_buffers.

    METHODS clear_flex_pre_content_cache.

ENDCLASS.



CLASS zcl_abapgit_object_pdws IMPLEMENTATION.


  METHOD activate_workflow.

    DATA: lv_task TYPE swd_step_t,
          lo_svc  TYPE REF TO object.

    lv_task = get_wfd_id( ).

    CALL FUNCTION 'SWD_WFD_REPLICATE_FROM_9999'
      EXPORTING
        im_task                     = lv_task
      EXCEPTIONS
        replication_error           = 1
        transport_version_not_found = 2
        invalid_object_type         = 3
        replication_not_necessary   = 4
        OTHERS                      = 5.
    IF sy-subrc = 1 OR sy-subrc = 3 OR sy-subrc = 5.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    refresh_buffers( ).

    TRY.
        CALL METHOD ('CL_SWF_CNT_STRUCTURE_SERVICE')=>('GET_INSTANCE')
          RECEIVING
            re_instance = lo_svc.
        IF lo_svc IS BOUND.
          CALL METHOD lo_svc->('TRIGGER_GENERATION_AIM').
        ENDIF.
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
        " Older releases without CL_SWF_CNT_STRUCTURE_SERVICE
    ENDTRY.

  ENDMETHOD.


  METHOD add_hrs_audit_rules.

    ii_rules->add(
      iv_table     = iv_table
      iv_field     = 'AEDTM'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = iv_table
      iv_field     = 'UNAME'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user ).

  ENDMETHOD.


  METHOD clear_flex_pre_content_cache.

*   CL_WFD_FLEX_PRE_CONTENT_HDL (Flexible Workflow) caches the pre-content written by
*   SWD_STORE. SWD_DELETE then considers it persisted and skips SWD_DELETE_WF_PRECONT_TABLE,
*   leaving orphaned SWDSPRECONT* rows for runtime versions. The class does not exist on
*   older releases, and the name of the GET_INSTANCE returning parameter is read via RTTI.

    CONSTANTS lc_class TYPE seoclsname VALUE 'CL_WFD_FLEX_PRE_CONTENT_HDL'.

    DATA: lo_type     TYPE REF TO cl_abap_typedescr,
          lo_class    TYPE REF TO cl_abap_classdescr,
          lt_ptab     TYPE abap_parmbind_tab,
          ls_ptab     TYPE abap_parmbind,
          lo_instance TYPE REF TO object.

    FIELD-SYMBOLS: <ls_method> LIKE LINE OF lo_class->methods,
                   <ls_param>  TYPE abap_parmdescr.

    cl_abap_typedescr=>describe_by_name(
      EXPORTING
        p_name         = lc_class
      RECEIVING
        p_descr_ref    = lo_type
      EXCEPTIONS
        type_not_found = 1
        OTHERS         = 2 ).
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    lo_class ?= lo_type.

    READ TABLE lo_class->methods ASSIGNING <ls_method> WITH KEY name = 'GET_INSTANCE'.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    READ TABLE <ls_method>-parameters ASSIGNING <ls_param>
      WITH KEY parm_kind = cl_abap_objectdescr=>returning.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ls_ptab-name = <ls_param>-name.
    ls_ptab-kind = cl_abap_objectdescr=>receiving.
    GET REFERENCE OF lo_instance INTO ls_ptab-value.
    INSERT ls_ptab INTO TABLE lt_ptab.

    TRY.
        CALL METHOD (lc_class)=>('GET_INSTANCE')
          PARAMETER-TABLE lt_ptab.
        IF lo_instance IS BOUND.
          CALL METHOD lo_instance->('CLEAR_INSTANCE').
        ENDIF.
      CATCH cx_sy_dyn_call_error ##NO_HANDLER.
        " Older releases without Flexible Workflow
    ENDTRY.

  ENDMETHOD.


  METHOD get_field_rules.

    ri_rules = zcl_abapgit_field_rules=>create( ).

*   HRS* infotype tables
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1000' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1002' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1201' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1206' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1210' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1211' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1212' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1214' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1216' ).

*   SWDSHEADER volatile audit, release, version, and transport fields
    ri_rules->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CREATED_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CREATED_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CREATED_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CREATED_RL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CREATED_UL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CHANGED_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CHANGED_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CHANGED_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CHANGED_RL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'CHANGED_UL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'ACTIVAT_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'ACTIVAT_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'ACTIVAT_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'ACTIVAT_RL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'ORIG_VERS'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'ORIG_UUID'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'TR_REQUEST'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSHEADER'
      iv_field     = 'LANGU_UPDATE'
      iv_fill_rule = '' ).

*   SWDSDSTEPS audit fields
    ri_rules->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CREATED_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CREATED_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CREATED_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CREATED_RL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CHANGED_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CHANGED_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CHANGED_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSDSTEPS'
      iv_field     = 'CHANGED_RL'
      iv_fill_rule = '' ).

*   SWDSFLXRUSE audit fields (S/4HANA Flexible Workflow)
    ri_rules->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CREATED_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CREATED_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CREATED_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CREATED_RL'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CHANGED_BY'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CHANGED_ON'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CHANGED_AT'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'SWDSFLXRUSE'
      iv_field     = 'CHANGED_RL'
      iv_fill_rule = '' ).

*   SWDSCNTIDX timestamps
    ri_rules->add(
      iv_table     = 'SWDSCNTIDX'
      iv_field     = 'CREATED_AT'
      iv_fill_rule = ''
    )->add(
      iv_table     = 'SWDSCNTIDX'
      iv_field     = 'CHANGED_AT'
      iv_fill_rule = '' ).

  ENDMETHOD.


  METHOD get_generic.

    DATA: lo_scope   TYPE REF TO lcl_language_scope,
          lo_rules   TYPE REF TO lcl_field_rules,
          lo_generic TYPE REF TO lcl_generic_pdws.

    CREATE OBJECT lo_scope
      EXPORTING
        iv_main_language = mv_language
        io_i18n_params   = mo_i18n_params.

    CREATE OBJECT lo_rules
      EXPORTING
        ii_rules = get_field_rules( )
        io_scope = lo_scope.

    CREATE OBJECT lo_generic
      EXPORTING
        is_item        = ms_item
        iv_language    = mv_language
        io_field_rules = lo_rules.

    lo_generic->set_language_scope( lo_scope ).
    ro_generic = lo_generic.

  ENDMETHOD.


  METHOD get_wfd_id.

    CONCATENATE ms_objkey-otype ms_objkey-objid INTO rv_wfd_id.

  ENDMETHOD.


  METHOD refresh_buffers.

    CALL FUNCTION 'RH_REFRESH_HRS_BUFFER'
      EXPORTING
        act_otype = ms_objkey-otype
        act_objid = ms_objkey-objid.

    CALL FUNCTION 'RH_WF_OM_INDICES_TIMESTAMP_CIN'.

  ENDMETHOD.


  METHOD zif_abapgit_object~changed_by.

    DATA: lv_wfd_id     TYPE swd_wfd_id,
          lv_created_by TYPE syuname.

    lv_wfd_id = get_wfd_id( ).

    SELECT SINGLE changed_by created_by
      INTO (rv_user, lv_created_by)
      FROM swdsheader
      WHERE wfd_id = lv_wfd_id
        AND version = c_transport_version
        AND exetyp = c_exetyp_definition.
    IF sy-subrc = 0.
      IF rv_user IS INITIAL.
        rv_user = lv_created_by.
      ENDIF.
      IF rv_user IS NOT INITIAL.
        RETURN.
      ENDIF.
    ENDIF.

    rv_user = super->zif_abapgit_object~changed_by( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    DATA: lv_wfd_id   TYPE swd_wfd_id,
          lv_task     TYPE swd_step_t,
          lt_versions TYPE STANDARD TABLE OF swd_versio WITH DEFAULT KEY,
          lv_version  TYPE swd_versio,
          ls_wfdkey   TYPE swd_wfdkey,
          lo_generic  TYPE REF TO lcl_generic_pdws,
          li_cts_api  TYPE REF TO zif_abapgit_cts_api.

*   Record the deletion first: if this fails, for example because the object is locked in the
*   request of another user, nothing may be deleted, since the caller does not roll back
    li_cts_api = zcl_abapgit_factory=>get_cts_api( ).

    li_cts_api->insert_transport_object(
      iv_object    = ms_item-obj_type
      iv_obj_name  = ms_item-obj_name
      iv_package   = iv_package
      iv_transport = iv_transport
      iv_language  = mv_language
      iv_mode      = zif_abapgit_cts_api=>c_transport_mode-delete ).

    lv_wfd_id = get_wfd_id( ).
    lv_task   = lv_wfd_id.

*   Delete all workflow definition versions (0000..9999) and runtime versions
    SELECT version
      FROM swdsheader
      INTO TABLE lt_versions
      WHERE wfd_id = lv_wfd_id
      ORDER BY PRIMARY KEY.
    SORT lt_versions.
    DELETE ADJACENT DUPLICATES FROM lt_versions.

    clear_flex_pre_content_cache( ).

    LOOP AT lt_versions INTO lv_version.
      CLEAR ls_wfdkey.
      ls_wfdkey-wfd_id  = lv_wfd_id.
      ls_wfdkey-version = lv_version.
      ls_wfdkey-exetyp  = '*'.

      CALL FUNCTION 'SWD_DELETE'
        EXPORTING
          act_task   = lv_task
          act_wfdkey = ls_wfdkey.
    ENDLOOP.

*   Delete client-dependent OM infotypes (HRP*)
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

*   Delete version pointer table and all container index versions
    DELETE FROM hrs1205
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid.

    DELETE FROM swdscntidx
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid.

*   Delete all remaining OBJSL tables (HRS*, SWDSGLOBAL, SWF_FLEX_*, SWBRULECOU).
*   Not via the generic DELETE, which records the object in mode 'I'.
    lo_generic ?= get_generic( ).
    lo_generic->delete_tables( ).

*   In transportable packages, TRINT_TADIR_DELETE refuses objects locked in or recorded
*   for a request. The TADIR entry is removed when the deletion is released.
    IF li_cts_api->is_chrec_possible_for_package( iv_package ) = abap_false.
      tadir_delete( ).
    ENDIF.

    refresh_buffers( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.

    get_generic( )->deserialize(
      iv_package   = iv_package
      io_xml       = io_xml
      iv_transport = iv_transport ).

    activate_workflow( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~exists.

    rv_bool = get_generic( )->exists( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~is_active.

    DATA: lv_wfd_id TYPE swd_wfd_id,
          lv_activ  TYPE swd_actflg.

    lv_wfd_id = get_wfd_id( ).

    SELECT SINGLE activ
      INTO lv_activ
      FROM swdsheader
      WHERE wfd_id = lv_wfd_id
        AND version = c_transport_version
        AND exetyp = c_exetyp_definition.
    rv_active = boolc( sy-subrc = 0 AND lv_activ = abap_true ).

  ENDMETHOD.


  METHOD zif_abapgit_object~serialize.

    get_generic( )->serialize( io_xml ).

  ENDMETHOD.
ENDCLASS.
