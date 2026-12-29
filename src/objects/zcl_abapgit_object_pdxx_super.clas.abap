CLASS zcl_abapgit_object_pdxx_super DEFINITION
  PUBLIC
  INHERITING FROM zcl_abapgit_objects_super
  ABSTRACT.

  PUBLIC SECTION.
    INTERFACES zif_abapgit_object.

    METHODS constructor
      IMPORTING
        !is_item        TYPE zif_abapgit_definitions=>ty_item
        !iv_language    TYPE spras
        !io_files       TYPE REF TO zcl_abapgit_objects_files OPTIONAL
        !io_i18n_params TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
      RAISING
        zcx_abapgit_exception.

  PROTECTED SECTION.
    DATA ms_objkey TYPE hrsobject.

    METHODS check_subrc_for IMPORTING iv_call TYPE clike OPTIONAL
                            RAISING   zcx_abapgit_exception.

    METHODS get_generic
      RETURNING
        VALUE(ro_generic) TYPE REF TO zcl_abapgit_objects_generic
      RAISING
        zcx_abapgit_exception.

    METHODS get_field_rules
      RETURNING
        VALUE(ri_rules) TYPE REF TO zif_abapgit_field_rules.

    METHODS add_hrs_audit_rules
      IMPORTING
        ii_rules TYPE REF TO zif_abapgit_field_rules
        iv_table TYPE tabname.

    METHODS record_deletion
      IMPORTING
        iv_package   TYPE devclass
        iv_transport TYPE trkorr
      RAISING
        zcx_abapgit_exception.

    METHODS delete_client_data
      RAISING
        zcx_abapgit_exception.

    METHODS delete_tables
      RAISING
        zcx_abapgit_exception.

    METHODS delete_tadir_if_local
      IMPORTING
        iv_package TYPE devclass
      RAISING
        zcx_abapgit_exception.

    METHODS refresh_buffers.

  PRIVATE SECTION.

ENDCLASS.



CLASS zcl_abapgit_object_pdxx_super IMPLEMENTATION.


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


  METHOD check_subrc_for.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( iv_call && ' returned ' && sy-subrc ).
    ENDIF.
  ENDMETHOD.


  METHOD constructor.

    super->constructor(
      is_item        = is_item
      iv_language    = iv_language
      io_files       = io_files
      io_i18n_params = io_i18n_params ).

    ms_objkey-otype = is_item-obj_type+2(2).
    ms_objkey-objid = ms_item-obj_name.

  ENDMETHOD.


  METHOD delete_client_data.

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

  ENDMETHOD.


  METHOD delete_tables.

*   Not via the generic DELETE, which records the object in mode 'I'

    DATA lo_generic TYPE REF TO lcl_generic.

    lo_generic ?= get_generic( ).
    lo_generic->delete_tables( ).

  ENDMETHOD.


  METHOD delete_tadir_if_local.

*   In transportable packages, TRINT_TADIR_DELETE refuses objects locked in or recorded
*   for a request. The TADIR entry is removed when the deletion is released.
    IF zcl_abapgit_factory=>get_cts_api( )->is_chrec_possible_for_package( iv_package ) = abap_false.
      tadir_delete( ).
    ENDIF.

  ENDMETHOD.


  METHOD get_field_rules.

*   To be redefined if fields have to be cleared or filled

    ri_rules = zcl_abapgit_field_rules=>create( ).

  ENDMETHOD.


  METHOD get_generic.

    CREATE OBJECT ro_generic TYPE lcl_generic
      EXPORTING
        is_item        = ms_item
        iv_language    = mv_language
        io_field_rules = get_field_rules( )
        io_i18n_params = mo_i18n_params.

  ENDMETHOD.


  METHOD record_deletion.

*   Record the deletion first: if this fails, for example because the object is locked in the
*   request of another user, nothing may be deleted, since the caller does not roll back
    zcl_abapgit_factory=>get_cts_api( )->insert_transport_object(
      iv_object    = ms_item-obj_type
      iv_obj_name  = ms_item-obj_name
      iv_package   = iv_package
      iv_transport = iv_transport
      iv_language  = mv_language
      iv_mode      = zif_abapgit_cts_api=>c_transport_mode-delete ).

  ENDMETHOD.


  METHOD refresh_buffers.

    CALL FUNCTION 'RH_REFRESH_HRS_BUFFER'
      EXPORTING
        act_otype = ms_objkey-otype
        act_objid = ms_objkey-objid.

    CALL FUNCTION 'RH_WF_OM_INDICES_TIMESTAMP_CIN'.

  ENDMETHOD.


  METHOD zif_abapgit_object~changed_by.

    SELECT SINGLE uname
      INTO rv_user
      FROM hrs1201
      WHERE otype = ms_objkey-otype AND
            objid = ms_objkey-objid.

    IF sy-subrc <> 0 OR rv_user IS INITIAL.
      rv_user = c_user_unknown.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_object~delete.

    CALL FUNCTION 'RH_HRSOBJECT_DELETE'
      EXPORTING
        act_otype           = ms_objkey-otype
        act_objid           = ms_objkey-objid
        no_confirmation_msg = abap_true
      EXCEPTIONS
        enqueue_failed      = 1
        object_not_deleted  = 2
        object_not_found    = 3
        OTHERS              = 4 ##FM_SUBRC_OK.

    check_subrc_for( `RH_HRSOBJECT_DELETE` ).

  ENDMETHOD.


  METHOD zif_abapgit_object~deserialize.
    ASSERT 1 = 2. "Must be redefined
  ENDMETHOD.


  METHOD zif_abapgit_object~exists.

    CALL FUNCTION 'RH_READ_OBJECT'
      EXPORTING
        plvar     = '01'
        otype     = ms_objkey-otype
        objid     = ms_objkey-objid
        istat     = '1'
        begda     = sy-datum
        endda     = '99991231'
        ointerval = 'X'
        read_db   = 'X'
      EXCEPTIONS
        not_found = 1
        OTHERS    = 2.

    rv_bool = boolc( sy-subrc = 0 ).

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
    rv_active = abap_true.
  ENDMETHOD.


  METHOD zif_abapgit_object~is_locked.
    rv_is_locked = exists_a_lock_entry_for( iv_lock_object = 'HRSOBJECT'
                                            iv_argument    = ms_objkey-otype && ms_objkey-objid ).
  ENDMETHOD.


  METHOD zif_abapgit_object~jump.
    " Covered by ZCL_ABAPGIT_OBJECTS=>JUMP
  ENDMETHOD.


  METHOD zif_abapgit_object~map_filename_to_object.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~map_object_to_filename.
    RETURN.
  ENDMETHOD.


  METHOD zif_abapgit_object~serialize.
    ASSERT 1 = 2. "Must be redefined
  ENDMETHOD.
ENDCLASS.
