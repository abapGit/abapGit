CLASS zcl_abapgit_login_manager DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    CLASS-METHODS load
      IMPORTING
        !iv_uri                 TYPE string
      RETURNING
        VALUE(rv_authorization) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS save
      IMPORTING
        !iv_uri           TYPE string
        !iv_authorization TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS clear .
    CLASS-METHODS set_basic
      IMPORTING
        !iv_uri        TYPE string
        !iv_username   TYPE string
        !iv_password   TYPE string
      RETURNING
        VALUE(rv_auth) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS set_bearer
      IMPORTING
        !iv_uri        TYPE string
        !iv_token      TYPE string
      RETURNING
        VALUE(rv_auth) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS get
      IMPORTING
        !iv_uri        TYPE string
      RETURNING
        VALUE(rv_auth) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS get_username
      IMPORTING
        !iv_uri            TYPE string
      RETURNING
        VALUE(rv_username) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS get_password
      IMPORTING
        !iv_uri            TYPE string
      RETURNING
        VALUE(rv_password) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS remove
      IMPORTING
        !iv_uri TYPE string
      RAISING
        zcx_abapgit_exception .
  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_auth,
        uri           TYPE string,
        authorization TYPE string,
      END OF ty_auth .

    CLASS-DATA:
      gt_auth TYPE TABLE OF ty_auth WITH DEFAULT KEY .

    CLASS-METHODS append
      IMPORTING
        !iv_uri  TYPE string
        !iv_auth TYPE string
      RAISING
        zcx_abapgit_exception .
ENDCLASS.



CLASS zcl_abapgit_login_manager IMPLEMENTATION.


  METHOD append.

    FIELD-SYMBOLS: <ls_auth> LIKE LINE OF gt_auth.

    " Overwrite any existing entry, the caller is the authority on the credentials
    " to be used for the host from now on
    READ TABLE gt_auth ASSIGNING <ls_auth> WITH KEY uri = zcl_abapgit_url=>host( iv_uri ).
    IF sy-subrc <> 0.
      APPEND INITIAL LINE TO gt_auth ASSIGNING <ls_auth>.
      <ls_auth>-uri = zcl_abapgit_url=>host( iv_uri ).
    ENDIF.

    <ls_auth>-authorization = iv_auth.

  ENDMETHOD.


  METHOD clear.

    CLEAR gt_auth.

  ENDMETHOD.


  METHOD get.

    DATA ls_auth LIKE LINE OF gt_auth.

    READ TABLE gt_auth INTO ls_auth WITH KEY uri = zcl_abapgit_url=>host( iv_uri ).
    IF sy-subrc = 0.
      rv_auth = ls_auth-authorization.
    ENDIF.

  ENDMETHOD.


  METHOD get_username.

    DATA lv_auth    TYPE string.
    DATA lv_decoded TYPE string.

    lv_auth = get( iv_uri ).
    IF lv_auth IS INITIAL.
      RETURN.
    ENDIF.

    IF lv_auth CP 'Basic *'.
      lv_auth = lv_auth+6.
      lv_decoded = cl_http_utility=>decode_base64( lv_auth ).
      SPLIT lv_decoded AT ':' INTO rv_username lv_decoded.
    ENDIF.

  ENDMETHOD.


  METHOD get_password.

    DATA lv_auth     TYPE string.
    DATA lv_username TYPE string.

    lv_auth = get( iv_uri ).
    IF lv_auth IS INITIAL.
      RETURN.
    ENDIF.

    IF lv_auth CP 'Basic *'.
      lv_auth = lv_auth+6.
      lv_auth = cl_http_utility=>decode_base64( lv_auth ).
      " Keep everything after the first colon, passwords/tokens may contain colons
      SPLIT lv_auth AT ':' INTO lv_username rv_password.
    ENDIF.

  ENDMETHOD.


  METHOD remove.

    DELETE gt_auth WHERE uri = zcl_abapgit_url=>host( iv_uri ).

  ENDMETHOD.


  METHOD load.

    DATA ls_auth LIKE LINE OF gt_auth.

    READ TABLE gt_auth INTO ls_auth WITH KEY uri = zcl_abapgit_url=>host( iv_uri ).
    IF sy-subrc = 0.
      rv_authorization = ls_auth-authorization.
    ENDIF.

  ENDMETHOD.


  METHOD save.

    IF NOT iv_authorization IS INITIAL.
      append( iv_uri  = iv_uri
              iv_auth = iv_authorization ).
    ENDIF.

  ENDMETHOD.


  METHOD set_basic.

    DATA: lv_concat   TYPE string,
          lv_username TYPE string.

    ASSERT NOT iv_uri IS INITIAL.

    " Leading or trailing blanks in the username are invisible but make the server answer 401 (#8045).
    " The login popup trims them, but background mode passes the saved username straight here.
    lv_username = shift_left( shift_right( iv_username ) ).

    IF lv_username IS INITIAL OR iv_password IS INITIAL.
      RETURN.
    ENDIF.

    CONCATENATE lv_username ':' iv_password INTO lv_concat.

    rv_auth = cl_http_utility=>encode_base64( lv_concat ).

    CONCATENATE 'Basic' rv_auth INTO rv_auth SEPARATED BY space.

    append( iv_uri  = iv_uri
            iv_auth = rv_auth ).

  ENDMETHOD.


  METHOD set_bearer.

    ASSERT NOT iv_uri IS INITIAL.

    IF iv_token IS INITIAL.
      RETURN.
    ENDIF.

    CONCATENATE 'Bearer' iv_token INTO rv_auth SEPARATED BY space.

    append( iv_uri  = iv_uri
            iv_auth = rv_auth ).

  ENDMETHOD.
ENDCLASS.
