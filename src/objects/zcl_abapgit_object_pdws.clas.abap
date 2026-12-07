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

ENDCLASS.



CLASS zcl_abapgit_object_pdws IMPLEMENTATION.


  METHOD activate_workflow.

    DATA: lv_task   TYPE swd_step_t,
          ls_wfdkey TYPE swd_wfdkey,
          lo_svc    TYPE REF TO object.

    lv_task = get_wfd_id( ).

    CALL FUNCTION 'SWD_WFD_REPLICATE_FROM_9999'
      EXPORTING
        im_task                     = lv_task
      IMPORTING
        ex_wfdkey                   = ls_wfdkey
      EXCEPTIONS
        replication_error           = 1
        transport_version_not_found = 2
        invalid_object_type         = 3
        replication_not_necessary   = 4
        OTHERS                      = 5.
    IF sy-subrc = 1 OR sy-subrc = 5.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    CALL FUNCTION 'RH_WF_OM_INDICES_TIMESTAMP_CIN'.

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

    CREATE OBJECT ro_generic TYPE lcl_generic_pdws
      EXPORTING
        is_item        = ms_item
        iv_language    = mv_language
        io_field_rules = get_field_rules( ).

  ENDMETHOD.


  METHOD get_wfd_id.

    CONCATENATE ms_objkey-otype ms_objkey-objid INTO rv_wfd_id.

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

    SELECT SINGLE uname
      INTO rv_user
      FROM hrs1201
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid.
    IF sy-subrc <> 0 OR rv_user IS INITIAL.
      rv_user = c_user_unknown.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    DATA: lv_wfd_id   TYPE swd_wfd_id,
          lv_task     TYPE swd_step_t,
          lt_versions TYPE STANDARD TABLE OF swd_versio WITH DEFAULT KEY,
          lv_version  TYPE swd_versio,
          ls_wfdkey   TYPE swd_wfdkey.

    lv_wfd_id = get_wfd_id( ).
    lv_task   = lv_wfd_id.

*   Delete all workflow definition versions (0000..9999) and runtime versions
    SELECT DISTINCT version
      FROM swdsheader
      INTO TABLE lt_versions
      WHERE wfd_id = lv_wfd_id
      ORDER BY version.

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

*   Delete version pointer table and all container index versions
    DELETE FROM hrs1205
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid.

    DELETE FROM swdscntidx
      WHERE otype = ms_objkey-otype
        AND objid = ms_objkey-objid.

*   Delete all remaining OBJSL tables (HRS*, SWDSGLOBAL, SWF_FLEX_*, SWBRULECOU)
    get_generic( )->delete(
      iv_package   = iv_package
      iv_transport = iv_transport ).

    tadir_delete( ).

    CALL FUNCTION 'RH_WF_OM_INDICES_TIMESTAMP_CIN'.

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
