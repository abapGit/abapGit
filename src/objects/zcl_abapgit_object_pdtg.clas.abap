CLASS zcl_abapgit_object_pdtg DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_object_pdxx_super
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS zif_abapgit_object~changed_by REDEFINITION.
    METHODS zif_abapgit_object~delete REDEFINITION.
    METHODS zif_abapgit_object~deserialize REDEFINITION.
    METHODS zif_abapgit_object~exists REDEFINITION.
    METHODS zif_abapgit_object~jump REDEFINITION.
    METHODS zif_abapgit_object~serialize REDEFINITION.

  PROTECTED SECTION.
    METHODS get_field_rules REDEFINITION.

  PRIVATE SECTION.
ENDCLASS.



CLASS zcl_abapgit_object_pdtg IMPLEMENTATION.


  METHOD get_field_rules.

    ri_rules = zcl_abapgit_field_rules=>create( ).

    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1000' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1002' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1200' ).
    add_hrs_audit_rules( ii_rules = ri_rules
                         iv_table = 'HRS1201' ).

  ENDMETHOD.


  METHOD zif_abapgit_object~changed_by.

    rv_user = super->zif_abapgit_object~changed_by( ).

*   Most task groups have no HRS1201 entry, so fall back to the header
    IF rv_user = c_user_unknown.
      SELECT SINGLE uname
        INTO rv_user
        FROM hrs1000
        WHERE otype = ms_objkey-otype AND
              objid = ms_objkey-objid.
      IF sy-subrc <> 0 OR rv_user IS INITIAL.
        rv_user = c_user_unknown.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    record_deletion( iv_package   = iv_package
                     iv_transport = iv_transport ).

    delete_client_data( ).
    delete_tables( ).
    delete_tadir_if_local( iv_package ).
    refresh_buffers( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.

    get_generic( )->deserialize(
      iv_package   = iv_package
      io_xml       = io_xml
      iv_transport = iv_transport ).

    refresh_buffers( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~exists.

    rv_bool = get_generic( )->exists( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~jump.

*   PDTG is not registered in the workbench (EUOBJV), so the generic jump does not work
    CALL FUNCTION 'RH_TASK_DISPLAY'
      EXPORTING
        act_otype           = ms_objkey-otype
        act_objid           = ms_objkey-objid
      EXCEPTIONS
        no_active_plvar     = 1
        task_not_found      = 2
        task_type_not_valid = 3
        OTHERS              = 4.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    rv_exit = abap_true.

  ENDMETHOD.


  METHOD zif_abapgit_object~serialize.

    get_generic( )->serialize( io_xml ).

  ENDMETHOD.
ENDCLASS.
