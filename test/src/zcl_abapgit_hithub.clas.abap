CLASS zcl_abapgit_hithub DEFINITION PUBLIC.
  PUBLIC SECTION.
    CLASS-METHODS create_repo
      IMPORTING
        iv_name       TYPE string
      RETURNING
        VALUE(rv_url) TYPE string
      RAISING
        zcx_abapgit_exception.

  PRIVATE SECTION.
    CONSTANTS c_base TYPE string VALUE 'http://127.0.0.1:3000/sap/zhithub'.
ENDCLASS.

CLASS zcl_abapgit_hithub IMPLEMENTATION.
  METHOD create_repo.

    DATA li_agent    TYPE REF TO zif_abapgit_http_agent.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA lv_json     TYPE string.


    li_agent = zcl_abapgit_http_agent=>create( ).

    li_agent->global_headers( )->set(
      iv_key = 'Accept'
      iv_val = 'application/json' ).

    li_agent->global_headers( )->set(
      iv_key = 'Content-Type'
      iv_val = 'application/json' ).

* the repository is created with an initial commit containing README.md
    lv_json = `{` && |\n| &&
      `  "default_branch": "main",` && |\n| &&
      `  "description": "description",` && |\n| &&
      `  "name": "` && iv_name && `"` && |\n| &&
      `}`.

    li_response = li_agent->request(
      iv_url     = c_base && '/api/repos'
      iv_method  = 'POST'
      iv_payload = lv_json ).

    IF li_response->code( ) <> 201.
      zcx_abapgit_exception=>raise( |Error creating repository, HTTP { li_response->code( ) }| ).
    ENDIF.

    rv_url = |{ c_base }/{ iv_name }.git|.

  ENDMETHOD.
ENDCLASS.
