CLASS zcl_abapgit_object_asis DEFINITION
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
ENDCLASS.



CLASS zcl_abapgit_object_asis IMPLEMENTATION.


  METHOD get_generic.

    CREATE OBJECT ro_generic
      EXPORTING
        is_item     = ms_item
        iv_language = mv_language.

  ENDMETHOD.


  METHOD zif_abapgit_object~changed_by.
    rv_user = c_user_unknown. " not stored by SAP
  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    DATA lv_gentab TYPE aind_str2-gentab.

*   Activation in SARJ generates a table, which only SARJ deletes
    SELECT SINGLE gentab FROM aind_str2 INTO lv_gentab
      WHERE archindex = ms_item-obj_name.
    IF sy-subrc = 0 AND lv_gentab IS NOT INITIAL.
      zcx_abapgit_exception=>raise( |Infostructure { ms_item-obj_name } has table { lv_gentab }, delete it in SARJ| ).
    ENDIF.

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

    DATA lv_archindex TYPE c LENGTH 15.

*   ASIS is not registered in the workbench (EUOBJV), so the generic jump does not work
    lv_archindex = ms_item-obj_name.

    CALL FUNCTION 'AIND_SARJ_WITH_INFOSTRUC'
      EXPORTING
        iv_archindex   = lv_archindex
      EXCEPTIONS
        not_authorized = 1
        OTHERS         = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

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
