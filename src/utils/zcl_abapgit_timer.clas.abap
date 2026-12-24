CLASS zcl_abapgit_timer DEFINITION
  PUBLIC
  FINAL
  CREATE PRIVATE.

  PUBLIC SECTION.

    CLASS-METHODS create
      IMPORTING
        !iv_text        TYPE string OPTIONAL
        !iv_count       TYPE i OPTIONAL
          PREFERRED PARAMETER iv_text
      RETURNING
        VALUE(ro_timer) TYPE REF TO zcl_abapgit_timer.

    METHODS constructor
      IMPORTING
        !iv_text  TYPE string OPTIONAL
        !iv_count TYPE i OPTIONAL.

    METHODS start
      RETURNING
        VALUE(ro_timer) TYPE REF TO zcl_abapgit_timer.

    METHODS end
      IMPORTING
        !iv_output_as_status_message TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(rv_result)             TYPE string.

    "! Forget the last status message
    CLASS-METHODS clear_status_message.

    "! Repeat the last status message and add the runtime of this timer as total
    "! Does nothing if there was no status message since clear_status_message
    METHODS add_total_to_status_message
      RETURNING
        VALUE(rv_result) TYPE string.

  PROTECTED SECTION.
  PRIVATE SECTION.

    CLASS-DATA gv_status_text TYPE string.
    CLASS-DATA gv_status_result TYPE string.

    DATA mv_text TYPE string.
    DATA mv_count TYPE i.
    DATA mv_timer TYPE timestampl.

    METHODS get_runtime
      RETURNING
        VALUE(rv_result) TYPE string.

ENDCLASS.



CLASS zcl_abapgit_timer IMPLEMENTATION.


  METHOD add_total_to_status_message.

    DATA lv_total TYPE string.

    IF gv_status_result IS INITIAL OR mv_timer IS INITIAL.
      RETURN.
    ENDIF.

    lv_total = |(total { get_runtime( ) })|.

    MESSAGE s000(oo) WITH gv_status_text gv_status_result lv_total.

    rv_result = |{ gv_status_text } { gv_status_result } { lv_total }|.

  ENDMETHOD.


  METHOD clear_status_message.
    CLEAR: gv_status_text, gv_status_result.
  ENDMETHOD.


  METHOD constructor.
    mv_text  = iv_text.
    mv_count = iv_count.
  ENDMETHOD.


  METHOD create.
    CREATE OBJECT ro_timer
      EXPORTING
        iv_text  = iv_text
        iv_count = iv_count.
  ENDMETHOD.


  METHOD end.

    IF mv_timer IS INITIAL.
      rv_result = 'Runtime measurement has not been started'.
    ELSE.
      IF mv_count = 1.
        rv_result = |1 object, |.
      ELSEIF mv_count > 1.
        rv_result = |{ mv_count } objects, |.
      ENDIF.

      rv_result = rv_result && get_runtime( ).
    ENDIF.

    IF iv_output_as_status_message = abap_true.
      gv_status_text   = mv_text.
      gv_status_result = rv_result.
      MESSAGE s000(oo) WITH mv_text rv_result.
    ENDIF.

    IF mv_text IS NOT INITIAL.
      rv_result = |{ mv_text } { rv_result }|.
    ENDIF.

  ENDMETHOD.


  METHOD get_runtime.

    DATA:
      lv_timestamp TYPE timestampl,
      lv_runtime   TYPE timestampl,
      lv_sec       TYPE p LENGTH 11 DECIMALS 2.

    GET TIME STAMP FIELD lv_timestamp.

    TRY.
        lv_runtime = cl_abap_tstmp=>subtract(
          tstmp1 = lv_timestamp
          tstmp2 = mv_timer ).

        lv_sec = lv_runtime. " round to 2 decimal places

        rv_result = |{ lv_sec } seconds|.

      CATCH cx_parameter_invalid.
        rv_result = 'Error getting runtime measurement'.
    ENDTRY.

  ENDMETHOD.


  METHOD start.
    GET TIME STAMP FIELD mv_timer.
    ro_timer = me.
  ENDMETHOD.
ENDCLASS.
