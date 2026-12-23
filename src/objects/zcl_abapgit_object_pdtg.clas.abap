CLASS zcl_abapgit_object_pdtg DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_object_pdxx_super
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS zif_abapgit_object~delete REDEFINITION.
    METHODS zif_abapgit_object~deserialize REDEFINITION.
    METHODS zif_abapgit_object~exists REDEFINITION.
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


  METHOD zif_abapgit_object~serialize.

    get_generic( )->serialize( io_xml ).

  ENDMETHOD.
ENDCLASS.
