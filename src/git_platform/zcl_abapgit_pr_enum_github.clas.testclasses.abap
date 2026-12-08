CLASS ltcl_parse_url DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS github_com FOR TESTING.
    METHODS github_com_http FOR TESTING.
    METHODS github_com_mixed_case FOR TESTING.
    METHODS ghe_cloud FOR TESTING.
    METHODS user_info FOR TESTING.
    METHODS not_github FOR TESTING.
    METHODS no_repo FOR TESTING.

    METHODS assert
      IMPORTING
        iv_url           TYPE string
        iv_web_url       TYPE string
        iv_api_url       TYPE string
        iv_graphql_url   TYPE string
        iv_user_and_repo TYPE string.

ENDCLASS.


CLASS ltcl_parse_url IMPLEMENTATION.

  METHOD assert.

    DATA ls_url TYPE zcl_abapgit_pr_enum_github=>ty_repo_url.

    ls_url = zcl_abapgit_pr_enum_github=>parse_url( iv_url ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_url-web_url
      exp = iv_web_url ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_url-api_url
      exp = iv_api_url ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_url-graphql_url
      exp = iv_graphql_url ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_url-user_and_repo
      exp = iv_user_and_repo ).

  ENDMETHOD.

  METHOD github_com.
    assert(
      iv_url           = 'https://github.com/abapGit/abapGit.git'
      iv_web_url       = 'https://github.com'
      iv_api_url       = 'https://api.github.com'
      iv_graphql_url   = 'https://api.github.com/graphql'
      iv_user_and_repo = 'abapGit/abapGit' ).
  ENDMETHOD.

  METHOD github_com_http.
    assert(
      iv_url           = 'http://github.com/abapGit/abapGit'
      iv_web_url       = 'http://github.com'
      iv_api_url       = 'https://api.github.com'
      iv_graphql_url   = 'https://api.github.com/graphql'
      iv_user_and_repo = 'abapGit/abapGit' ).
  ENDMETHOD.

  METHOD github_com_mixed_case.
    assert(
      iv_url           = 'HTTPS://GitHub.com/abapGit/abapGit.git'
      iv_web_url       = 'https://github.com'
      iv_api_url       = 'https://api.github.com'
      iv_graphql_url   = 'https://api.github.com/graphql'
      iv_user_and_repo = 'abapGit/abapGit' ).
  ENDMETHOD.

  METHOD ghe_cloud.
    assert(
      iv_url           = 'https://octocorp.ghe.com/team/repo.git'
      iv_web_url       = 'https://octocorp.ghe.com'
      iv_api_url       = 'https://api.octocorp.ghe.com'
      iv_graphql_url   = 'https://api.octocorp.ghe.com/graphql'
      iv_user_and_repo = 'team/repo' ).
  ENDMETHOD.

  METHOD user_info.
    assert(
      iv_url           = 'https://someone@github.com/abapGit/abapGit.git'
      iv_web_url       = 'https://github.com'
      iv_api_url       = 'https://api.github.com'
      iv_graphql_url   = 'https://api.github.com/graphql'
      iv_user_and_repo = 'abapGit/abapGit' ).
  ENDMETHOD.

  METHOD not_github.
    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_pr_enum_github=>parse_url( 'https://gitlab.com/abapGit/abapGit.git' ) ).
    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_pr_enum_github=>parse_url( 'http://localhost:3050/user/repo' ) ).
    " GitHub Enterprise Server is currently not supported
    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_pr_enum_github=>parse_url( 'https://github.mycorp.example/team/repo.git' ) ).
  ENDMETHOD.

  METHOD no_repo.
    cl_abap_unit_assert=>assert_initial(
      zcl_abapgit_pr_enum_github=>parse_url( 'https://github.com/abapGit' ) ).
    cl_abap_unit_assert=>assert_initial( zcl_abapgit_pr_enum_github=>parse_url( '' ) ).
  ENDMETHOD.

ENDCLASS.
