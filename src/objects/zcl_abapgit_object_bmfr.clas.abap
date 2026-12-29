CLASS zcl_abapgit_object_bmfr DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_objects_super
  CREATE PUBLIC .

  PUBLIC SECTION.

    INTERFACES zif_abapgit_object .
  PROTECTED SECTION.
  PRIVATE SECTION.

    METHODS get_generic
      RETURNING
        VALUE(ro_generic) TYPE REF TO zcl_abapgit_objects_generic
      RAISING
        zcx_abapgit_exception .

    METHODS get_field_rules
      RETURNING
        VALUE(ro_result) TYPE REF TO zif_abapgit_field_rules.
ENDCLASS.



CLASS zcl_abapgit_object_bmfr IMPLEMENTATION.


  METHOD get_field_rules.

    ro_result = zcl_abapgit_field_rules=>create( ).

    ro_result->add(
      iv_table     = 'DF14L'
      iv_field     = 'FSTUSER'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'FSTDATE'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'FSTTIME'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'LSTUSER'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-user
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'LSTDATE'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-date
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'LSTTIME'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-time
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'TSTAMP'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-timestamp
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'RELE'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-sap_release
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'LSTRELE'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-sap_release
    )->add(
      iv_table     = 'DF14L'
      iv_field     = 'AS4LOCAL'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-constant
      iv_constant  = 'A'
    )->add(
      iv_table     = 'DF14T'
      iv_field     = 'AS4LOCAL'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-constant
      iv_constant  = 'A'
    )->add(
      iv_table     = 'DF14A'
      iv_field     = 'AS4LOCAL'
      iv_fill_rule = zif_abapgit_field_rules=>c_fill_rule-constant
      iv_constant  = 'A' ).

  ENDMETHOD.


  METHOD get_generic.
    " transaction SBACH02
    CREATE OBJECT ro_generic
      EXPORTING
        is_item        = ms_item
        io_field_rules = get_field_rules( )
        iv_language    = mv_language.

  ENDMETHOD.


  METHOD zif_abapgit_object~changed_by.
    SELECT SINGLE lstuser FROM df14l INTO rv_user
      WHERE fctr_id = ms_item-obj_name AND as4local = 'A'.
    IF sy-subrc <> 0.
      rv_user = c_user_unknown.
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    set_default_transport( iv_transport ).

    get_generic( )->delete( iv_package   = iv_package
                            iv_transport = iv_transport ).

*   The generic delete leaves TADIR in local packages. In transportable packages
*   the TADIR entry is removed when the deletion is released.
    IF zcl_abapgit_factory=>get_cts_api( )->is_chrec_possible_for_package( iv_package ) = abap_false.
      tadir_delete( ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.

    set_default_transport( iv_transport ).

    get_generic( )->deserialize(
      iv_package   = iv_package
      io_xml       = io_xml
      iv_transport = iv_transport ).

  ENDMETHOD.


  METHOD zif_abapgit_object~exists.

    rv_bool = get_generic( )->exists( ).

  ENDMETHOD.


  METHOD zif_abapgit_object~get_comparator.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~get_deserialize_order.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~get_deserialize_steps.
    APPEND zif_abapgit_object=>gc_step_id-abap TO rt_steps.
  ENDMETHOD.


  METHOD zif_abapgit_object~get_metadata.
    rs_metadata = get_metadata( ).
  ENDMETHOD.


  METHOD zif_abapgit_object~is_active.
    rv_active = is_active( ).
  ENDMETHOD.


  METHOD zif_abapgit_object~is_locked.

    rv_is_locked = abap_false.

  ENDMETHOD.


  METHOD zif_abapgit_object~jump.

    DATA lv_object_id TYPE df14vd-fctr_id.

*   BMFR is not registered in the workbench (EUOBJV), so the generic jump does not work
    lv_object_id = ms_item-obj_name.

    CALL FUNCTION 'BM_COMPONENT_SHOW'
      EXPORTING
        object_id = lv_object_id.

    rv_exit = abap_true.

  ENDMETHOD.


  METHOD zif_abapgit_object~map_filename_to_object.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~map_object_to_filename.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~serialize.

    get_generic( )->serialize( io_xml ).

  ENDMETHOD.
ENDCLASS.
