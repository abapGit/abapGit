CLASS ltcl_timer DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.

    METHODS setup.
    METHODS teardown.
    METHODS end_with_text_and_count FOR TESTING.
    METHODS end_not_started FOR TESTING.
    METHODS total_added FOR TESTING.
    METHODS total_without_message FOR TESTING.
    METHODS total_after_clear FOR TESTING.
    METHODS total_ignores_silent_timer FOR TESTING.

ENDCLASS.


CLASS ltcl_timer IMPLEMENTATION.

  METHOD setup.
    zcl_abapgit_timer=>clear_status_message( ).
  ENDMETHOD.

  METHOD teardown.
    zcl_abapgit_timer=>clear_status_message( ).
  ENDMETHOD.

  METHOD end_with_text_and_count.

    cl_abap_unit_assert=>assert_char_cp(
      act = zcl_abapgit_timer=>create(
              iv_text  = 'Serialize:'
              iv_count = 3 )->start( )->end( )
      exp = 'Serialize: 3 objects, *.++ seconds' ).

    cl_abap_unit_assert=>assert_char_cp(
      act = zcl_abapgit_timer=>create( iv_count = 1 )->start( )->end( )
      exp = '1 object, *.++ seconds' ).

  ENDMETHOD.

  METHOD end_not_started.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_timer=>create( )->end( )
      exp = 'Runtime measurement has not been started' ).

  ENDMETHOD.

  METHOD total_added.

    DATA lo_total TYPE REF TO zcl_abapgit_timer.

    lo_total = zcl_abapgit_timer=>create( )->start( ).

    zcl_abapgit_timer=>create(
      iv_text  = 'Serialize:'
      iv_count = 3 )->start( )->end( abap_true ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lo_total->add_total_to_status_message( )
      exp = 'Serialize: 3 objects, *.++ seconds (total *.++ seconds)' ).

  ENDMETHOD.

  METHOD total_without_message.

    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_timer=>create( )->start( )->add_total_to_status_message( ) ).

  ENDMETHOD.

  METHOD total_after_clear.

    zcl_abapgit_timer=>create( 'Serialize:' )->start( )->end( abap_true ).
    zcl_abapgit_timer=>clear_status_message( ).

    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_timer=>create( )->start( )->add_total_to_status_message( ) ).

  ENDMETHOD.

  METHOD total_ignores_silent_timer.

    zcl_abapgit_timer=>create( 'Render:' )->start( )->end( ).

    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_timer=>create( )->start( )->add_total_to_status_message( ) ).

  ENDMETHOD.

ENDCLASS.
