CLASS lcl_generic DEFINITION
  INHERITING FROM zcl_abapgit_objects_generic
  CREATE PUBLIC.

  PROTECTED SECTION.
    METHODS apply_clear_logic REDEFINITION.
    METHODS apply_fill_logic REDEFINITION.

ENDCLASS.

CLASS lcl_generic IMPLEMENTATION.

  METHOD apply_clear_logic.

    FIELD-SYMBOLS <ls_data> TYPE any.
    FIELD-SYMBOLS <lv_value> TYPE any.

    super->apply_clear_logic(
      EXPORTING
        iv_table = iv_table
      CHANGING
        ct_data  = ct_data ).

*   Version and release are system specific
    LOOP AT ct_data ASSIGNING <ls_data>.
      ASSIGN COMPONENT 'AS4LOCAL' OF STRUCTURE <ls_data> TO <lv_value>.
      IF sy-subrc = 0.
        CLEAR <lv_value>.
      ENDIF.
      ASSIGN COMPONENT 'RELE' OF STRUCTURE <ls_data> TO <lv_value>.
      IF sy-subrc = 0.
        CLEAR <lv_value>.
      ENDIF.
      ASSIGN COMPONENT 'LSTRELE' OF STRUCTURE <ls_data> TO <lv_value>.
      IF sy-subrc = 0.
        CLEAR <lv_value>.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

  METHOD apply_fill_logic.

    FIELD-SYMBOLS <ls_data> TYPE any.
    FIELD-SYMBOLS <lv_value> TYPE any.

    super->apply_fill_logic(
      EXPORTING
        iv_table   = iv_table
        iv_package = iv_package
      CHANGING
        ct_data    = ct_data ).

    LOOP AT ct_data ASSIGNING <ls_data>.
      ASSIGN COMPONENT 'AS4LOCAL' OF STRUCTURE <ls_data> TO <lv_value>.
      IF sy-subrc = 0.
        <lv_value> = 'A'.
      ENDIF.
      ASSIGN COMPONENT 'RELE' OF STRUCTURE <ls_data> TO <lv_value>.
      IF sy-subrc = 0.
        <lv_value> = sy-saprl.
      ENDIF.
      ASSIGN COMPONENT 'LSTRELE' OF STRUCTURE <ls_data> TO <lv_value>.
      IF sy-subrc = 0.
        <lv_value> = sy-saprl.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.

ENDCLASS.
