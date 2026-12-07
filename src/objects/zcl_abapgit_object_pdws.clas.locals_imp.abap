CLASS lcl_generic_pdws DEFINITION
  INHERITING FROM zcl_abapgit_objects_generic
  FINAL
  CREATE PUBLIC.

  PROTECTED SECTION.
    METHODS after_import REDEFINITION.
    METHODS get_where_clause REDEFINITION.

ENDCLASS.

CLASS lcl_generic_pdws IMPLEMENTATION.

  METHOD after_import.
*   RH_ACTIVATE_WFOBJECT_AFTER_IMP calls TR_FLUSH_LOG which displays a classic list
*   (SAPMSSY0 0120) outside of CTS/tp. Activation is performed directly in
*   ZCL_ABAPGIT_OBJECT_PDWS=>ACTIVATE_WORKFLOW instead.
    RETURN.
  ENDMETHOD.

  METHOD get_where_clause.

    rv_where = super->get_where_clause( iv_tobj_name ).

*   SWDSCNTIDX has OBJSL key 'WS/&/*' which matches all local runtime versions (0000..9998).
*   Only serialize/replace workflow-level ('') and transport version ('9999') index rows
*   so local runtime versions do not cause diffs across systems or get deleted on update.
    IF iv_tobj_name = 'SWDSCNTIDX'.
      rv_where = rv_where && ` AND ( VERSION = '' OR VERSION = '9999' )`.
    ENDIF.

  ENDMETHOD.

ENDCLASS.
