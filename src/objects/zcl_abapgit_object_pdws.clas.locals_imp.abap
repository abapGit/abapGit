CLASS lcl_generic_pdws DEFINITION
  INHERITING FROM zcl_abapgit_objects_generic
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.
    METHODS delete_tables
      RAISING
        zcx_abapgit_exception.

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

  METHOD delete_tables.

*   Like DELETE of the superclass, but without CORR_INSERT: that records the object
*   in mode 'I', which locks it and makes TADIR deletion fail in transportable packages.

    DATA lv_where TYPE string.

    FIELD-SYMBOLS <ls_table> LIKE LINE OF mt_object_table.

    LOOP AT mt_object_table ASSIGNING <ls_table>.
      lv_where = get_where_clause( <ls_table>-tobj_name ).
      ASSERT lv_where IS NOT INITIAL.

      DELETE FROM (<ls_table>-tobj_name) WHERE (lv_where).
    ENDLOOP.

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
