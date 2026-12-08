CLASS zcl_abapgit_pr_enum_github DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    INTERFACES zif_abapgit_pr_enum_provider .

    TYPES:
      BEGIN OF ty_repo_url,
        web_url       TYPE string,
        api_url       TYPE string,
        graphql_url   TYPE string,
        user_and_repo TYPE string,
      END OF ty_repo_url.

    " Returns initial if the url does not point to a GitHub repository,
    " supported: github.com and GitHub Enterprise Cloud (*.ghe.com)
    CLASS-METHODS parse_url
      IMPORTING
        !iv_url       TYPE string
      RETURNING
        VALUE(rs_url) TYPE ty_repo_url.

    " Returns unbound if the url does not point to a GitHub repository
    CLASS-METHODS create_by_url
      IMPORTING
        !iv_url          TYPE string
        !ii_http_agent   TYPE REF TO zif_abapgit_http_agent
      RETURNING
        VALUE(ro_github) TYPE REF TO zcl_abapgit_pr_enum_github
      RAISING
        zcx_abapgit_exception.

    " iv_web_url: scheme and host of the GitHub instance, eg. https://octocorp.ghe.com
    METHODS constructor
      IMPORTING
        !iv_user_and_repo TYPE string
        !ii_http_agent    TYPE REF TO zif_abapgit_http_agent
        !iv_web_url       TYPE string DEFAULT 'https://github.com'
      RAISING
        zcx_abapgit_exception.

    METHODS create_pull_request
      IMPORTING
        iv_title TYPE clike
        iv_body  TYPE clike OPTIONAL
        iv_head  TYPE string
        iv_base  TYPE string
      RAISING
        zcx_abapgit_exception.

    METHODS merge_pull_request
      IMPORTING
        iv_pull_number  TYPE i
        iv_commit_title TYPE clike OPTIONAL
      RAISING
        zcx_abapgit_exception.

    METHODS update_pull_request_title
      IMPORTING
        iv_pull_number TYPE i
        iv_title       TYPE clike
      RAISING
        zcx_abapgit_exception.

    METHODS update_pull_request_branch
      IMPORTING
        iv_pull_number       TYPE i
        iv_expected_head_sha TYPE zif_abapgit_git_definitions=>ty_sha1
      RAISING
        zcx_abapgit_exception.

    METHODS ready_for_review
      IMPORTING
        iv_pull_number TYPE i
      RAISING
        zcx_abapgit_exception.

    TYPES: BEGIN OF ty_status,
             name       TYPE string,
             status     TYPE string,
             conclusion TYPE string,
             title      TYPE string,
           END OF ty_status.
    TYPES ty_status_tt TYPE STANDARD TABLE OF ty_status WITH DEFAULT KEY.
    METHODS get_check_runs
      IMPORTING
        iv_ref           TYPE string
      RETURNING
        VALUE(rt_status) TYPE ty_status_tt
      RAISING
        zcx_abapgit_exception.

    METHODS create_deployment
      IMPORTING
        iv_ref                  TYPE string
        iv_environment          TYPE clike DEFAULT 'production'
        iv_description          TYPE clike OPTIONAL
      RETURNING
        VALUE(rv_deployment_id) TYPE string
      RAISING
        zcx_abapgit_exception.

    " iv_state: error, failure, inactive, in_progress, queued, pending, success
    METHODS set_deployment_status
      IMPORTING
        iv_deployment_id   TYPE string
        iv_state           TYPE string
        iv_description     TYPE clike OPTIONAL
        iv_log_url         TYPE clike OPTIONAL
        iv_environment_url TYPE clike OPTIONAL
      RAISING
        zcx_abapgit_exception.
  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_info,
        repo_json TYPE REF TO zif_abapgit_ajson,
        pulls     TYPE zif_abapgit_pr_enum_provider=>ty_pull_requests,
      END OF ty_info.

    DATA mi_http_agent TYPE REF TO zif_abapgit_http_agent.
    DATA mv_api_url TYPE string.
    DATA mv_graphql_url TYPE string.
    DATA mv_repo_url TYPE string.
    DATA mv_user_and_repo TYPE string.

    CLASS-METHODS build_api_urls
      IMPORTING
        !iv_web_url TYPE string
      CHANGING
        !cs_url     TYPE ty_repo_url.

    METHODS fetch_repo_by_url
      IMPORTING
        iv_repo_url    TYPE string
      RETURNING
        VALUE(rs_info) TYPE ty_info
      RAISING
        zcx_abapgit_exception.

    METHODS convert_list
      IMPORTING
        ii_json         TYPE REF TO zif_abapgit_ajson
      RETURNING
        VALUE(rt_pulls) TYPE zif_abapgit_pr_enum_provider=>ty_pull_requests.

    METHODS clean_url
      IMPORTING
        iv_url        TYPE string
      RETURNING
        VALUE(rv_url) TYPE string.
ENDCLASS.



CLASS zcl_abapgit_pr_enum_github IMPLEMENTATION.


  METHOD clean_url.
    rv_url = replace(
      val = iv_url
      regex = '\{.*\}$'
      with = '' ) ##REGEX_POSIX.
  ENDMETHOD.


  METHOD build_api_urls.

    DATA lv_scheme TYPE string.
    DATA lv_host   TYPE string.

    FIND FIRST OCCURRENCE OF REGEX '^(https?)://([^/]+)'
      IN iv_web_url IGNORING CASE
      SUBMATCHES lv_scheme lv_host ##REGEX_POSIX.
    IF sy-subrc <> 0.
      lv_scheme = 'https'.
      lv_host   = iv_web_url.
    ENDIF.
    lv_scheme = to_lower( lv_scheme ).
    lv_host   = to_lower( lv_host ).

    cs_url-web_url = |{ lv_scheme }://{ lv_host }|.

    IF lv_host CP '*.ghe.com'.
      " GitHub Enterprise Cloud with data residency, api.SUBDOMAIN.ghe.com
      cs_url-api_url     = |{ lv_scheme }://api.{ lv_host }|.
      cs_url-graphql_url = |{ cs_url-api_url }/graphql|.
    ELSE.
      " https://docs.github.com/en/rest/quickstart
      cs_url-api_url     = 'https://api.github.com'.
      cs_url-graphql_url = 'https://api.github.com/graphql'.
    ENDIF.

  ENDMETHOD.


  METHOD create_by_url.

    DATA ls_url TYPE ty_repo_url.

    ls_url = parse_url( iv_url ).
    IF ls_url IS INITIAL.
      RETURN.
    ENDIF.

    CREATE OBJECT ro_github
      EXPORTING
        iv_user_and_repo = ls_url-user_and_repo
        ii_http_agent    = ii_http_agent
        iv_web_url       = ls_url-web_url.

  ENDMETHOD.


  METHOD parse_url.

    DATA lv_scheme TYPE string.
    DATA lv_host   TYPE string.
    DATA lv_user   TYPE string.
    DATA lv_repo   TYPE string.

    FIND FIRST OCCURRENCE OF REGEX '^(https?)://(?:[^@/]+@)?([^/]+)/([^/]+)/([^/?#]+)'
      IN iv_url IGNORING CASE
      SUBMATCHES lv_scheme lv_host lv_user lv_repo ##REGEX_POSIX.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    lv_host = to_lower( lv_host ).
    IF lv_host <> 'github.com' AND lv_host NP '*.github.com' AND lv_host NP '*.ghe.com'.
      RETURN.
    ENDIF.

    lv_repo = replace(
      val   = lv_repo
      regex = '\.git$'
      with  = '' ) ##REGEX_POSIX.

    rs_url-user_and_repo = |{ lv_user }/{ lv_repo }|.

    build_api_urls(
      EXPORTING
        iv_web_url = |{ lv_scheme }://{ lv_host }|
      CHANGING
        cs_url     = rs_url ).

  ENDMETHOD.


  METHOD constructor.

    DATA ls_url    TYPE ty_repo_url.
    DATA lv_search TYPE string.

    build_api_urls(
      EXPORTING
        iv_web_url = iv_web_url
      CHANGING
        cs_url     = ls_url ).

    mv_user_and_repo = iv_user_and_repo.
    mv_api_url       = ls_url-api_url.
    mv_graphql_url   = ls_url-graphql_url.
    mv_repo_url      = |{ mv_api_url }/repos/{ iv_user_and_repo }|.
    mi_http_agent    = ii_http_agent.
    mi_http_agent->global_headers( )->set(
      iv_key = 'Accept'
      iv_val = 'application/vnd.github.v3+json' ).

    " https://docs.github.com/en/rest/about-the-rest-api/api-versions
    mi_http_agent->global_headers( )->set(
      iv_key = 'X-GitHub-Api-Version'
      iv_val = '2022-11-28' ).

    IF zcl_abapgit_login_manager=>get( mv_repo_url ) IS NOT INITIAL.
      mi_http_agent->global_headers( )->set(
        iv_key = 'Authorization'
        iv_val = zcl_abapgit_login_manager=>get( mv_repo_url ) ).
    ELSE.
* fallback, try searching for the git credentials
      lv_search = |{ ls_url-web_url }/{ iv_user_and_repo }|.
      IF zcl_abapgit_login_manager=>get( lv_search ) IS NOT INITIAL.
        mi_http_agent->global_headers( )->set(
          iv_key = 'Authorization'
          iv_val = zcl_abapgit_login_manager=>get( lv_search ) ).
      ENDIF.

    ENDIF.

  ENDMETHOD.


  METHOD convert_list.

    DATA lt_items TYPE string_table.
    DATA lt_labels TYPE string_table.
    DATA lv_label_i TYPE string.
    DATA lv_i TYPE string.
    FIELD-SYMBOLS <ls_p> LIKE LINE OF rt_pulls.

    lt_items = ii_json->members( '/' ).

    LOOP AT lt_items INTO lv_i.
      APPEND INITIAL LINE TO rt_pulls ASSIGNING <ls_p>.
      <ls_p>-base_url        = ii_json->get( |/{ lv_i }/base/repo/clone_url| ).
      <ls_p>-number          = ii_json->get( |/{ lv_i }/number| ).
      <ls_p>-title           = ii_json->get( |/{ lv_i }/title| ).
      <ls_p>-user            = ii_json->get( |/{ lv_i }/user/login| ).
      <ls_p>-head_url        = ii_json->get( |/{ lv_i }/head/repo/clone_url| ).
      <ls_p>-head_branch     = ii_json->get( |/{ lv_i }/head/ref| ).
      <ls_p>-created_at      = ii_json->get( |/{ lv_i }/created_at| ).
      <ls_p>-draft           = ii_json->get_boolean( |/{ lv_i }/draft| ).
      <ls_p>-html_url        = ii_json->get( |/{ lv_i }/html_url| ).

      lt_labels = ii_json->members( |/{ lv_i }/labels| ).
      LOOP AT lt_labels INTO lv_label_i.
        APPEND ii_json->get( |/{ lv_i }/labels/{ lv_label_i }/name| ) TO <ls_p>-labels.
      ENDLOOP.

    ENDLOOP.

  ENDMETHOD.


  METHOD create_pull_request.
* https://docs.github.com/en/rest/pulls/pulls?apiVersion=2022-11-28#create-a-pull-request

    DATA lv_owner    TYPE string.
    DATA lv_repo     TYPE string.
    DATA lv_url      TYPE string.
    DATA lv_json     TYPE string.
    DATA li_response TYPE REF TO zif_abapgit_http_response.

    lv_url = mv_repo_url && '/pulls'.
    SPLIT mv_user_and_repo AT '/' INTO lv_owner lv_repo.

    lv_json = |\{\n| &&
              |  "owner": "{ lv_owner }",\n| &&
              |  "repo": "{ lv_repo }",\n| &&
              |  "title": "{ iv_title }",\n| &&
              |  "head": "{ iv_head }",\n| &&
              |  "body": "{ iv_body }",\n| &&
              |  "maintainer_can_modify": true,\n| &&
              |  "draft": true,\n| &&
              |  "base": "{ iv_base }"\n| &&
              |\}|.

    li_response = mi_http_agent->request(
      iv_url     = lv_url
      iv_method  = zif_abapgit_http_agent=>c_methods-post
      iv_payload = lv_json ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error creating pull request: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.


  METHOD update_pull_request_title.
* https://docs.github.com/en/rest/pulls/pulls?apiVersion=2022-11-28#update-a-pull-request

    DATA lv_url      TYPE string.
    DATA li_json     TYPE REF TO zif_abapgit_ajson.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA lx_ajson    TYPE REF TO zcx_abapgit_ajson_error.

    lv_url = mv_repo_url && '/pulls/' && iv_pull_number.

    TRY.
        li_json = zcl_abapgit_ajson=>create_empty( ).
        li_json->set_string(
          iv_path = '/title'
          iv_val  = iv_title ).

        li_response = mi_http_agent->request(
          iv_url     = lv_url
          iv_method  = zif_abapgit_http_agent=>c_methods-patch
          iv_payload = li_json->stringify( ) ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error updating pull request title: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.


  METHOD fetch_repo_by_url.

    DATA li_pulls_json TYPE REF TO zif_abapgit_ajson.
    DATA lv_pull_url TYPE string.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA lx_ajson TYPE REF TO zcx_abapgit_ajson_error.

    li_response = mi_http_agent->request( iv_repo_url ).

    TRY.
        rs_info-repo_json = li_response->json( ).
        li_response->headers( ). " for debug
        lv_pull_url = clean_url( rs_info-repo_json->get( '/pulls_url' ) ).
        IF lv_pull_url IS INITIAL OR rs_info-repo_json->get( '/message' ) = 'Not Found'.
          RETURN.
        ENDIF.
        li_pulls_json = mi_http_agent->request( lv_pull_url )->json( ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    rs_info-pulls = convert_list( li_pulls_json ).

  ENDMETHOD.


  METHOD merge_pull_request.
* https://docs.github.com/en/rest/pulls/pulls?apiVersion=2022-11-28#merge-a-pull-request

    DATA lv_url          TYPE string.
    DATA lv_commit_title TYPE string.
    DATA li_json         TYPE REF TO zif_abapgit_ajson.
    DATA li_response     TYPE REF TO zif_abapgit_http_response.
    DATA lx_ajson        TYPE REF TO zcx_abapgit_ajson_error.

    lv_url = mv_repo_url && '/pulls/' && iv_pull_number && '/merge'.

    IF iv_commit_title IS NOT INITIAL.
      lv_commit_title = iv_commit_title.
    ELSE.
      lv_commit_title = |Merge pull request #{ iv_pull_number }|.
    ENDIF.

    TRY.
        li_json = zcl_abapgit_ajson=>create_empty( ).
        li_json->set_string(
          iv_path = '/commit_title'
          iv_val  = lv_commit_title ).
        li_json->set_string(
          iv_path = '/merge_method'
          iv_val  = 'squash' ).

        li_response = mi_http_agent->request(
          iv_url     = lv_url
          iv_method  = zif_abapgit_http_agent=>c_methods-put
          iv_payload = li_json->stringify( ) ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error merging pull request: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.


  METHOD ready_for_review.
* https://docs.github.com/en/graphql/reference/mutations#markpullrequestreadyforreview
* https://gist.github.com/jeromepl/02e70f3ea4a4e8103da6f96f14eb213c

    DATA lv_url      TYPE string.
    DATA lv_json     TYPE string.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA lx_ajson    TYPE REF TO zcx_abapgit_ajson_error.
    DATA lv_node_id  TYPE string.

    lv_url = mv_repo_url && '/pulls/' && iv_pull_number.

    li_response = mi_http_agent->request(
      iv_url     = lv_url
      iv_method  = zif_abapgit_http_agent=>c_methods-get ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error getting pull request information: { li_response->error( ) }| ).
    ENDIF.

    TRY.
        lv_node_id = li_response->json( )->get( |/node_id| ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    lv_json = |\{"query": "mutation \{ markPullRequestReadyForReview(input: | &&
      |\{ pullRequestId: \\"{ lv_node_id }\\" \}) \{ pullRequest \{ id \} \} \}" \}|.

    li_response = mi_http_agent->request(
      iv_url     = mv_graphql_url
      iv_method  = zif_abapgit_http_agent=>c_methods-post
      iv_payload = lv_json ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error setting to ready: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.


  METHOD update_pull_request_branch.
* https://docs.github.com/en/rest/pulls/pulls?apiVersion=2022-11-28#update-a-pull-request-branch

    DATA lv_url      TYPE string.
    DATA lv_json     TYPE string.
    DATA li_response TYPE REF TO zif_abapgit_http_response.

    lv_url = mv_repo_url && '/pulls/' && iv_pull_number && '/update-branch'.

    lv_json = |\{\n| &&
              |  "expected_head_sha": "{ to_lower( iv_expected_head_sha ) }"\n| &&
              |\}|.

    li_response = mi_http_agent->request(
      iv_url     = lv_url
      iv_method  = zif_abapgit_http_agent=>c_methods-put
      iv_payload = lv_json ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error updating pull request branch: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.

  METHOD get_check_runs.
* https://docs.github.com/en/rest/commits/statuses?apiVersion=2022-11-28#get-the-combined-status-for-a-specific-reference

    DATA lv_url      TYPE string.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA li_json     TYPE REF TO zif_abapgit_ajson.
    DATA lt_statuses TYPE string_table.
    DATA ls_status   TYPE ty_status.
    DATA lv_item     LIKE LINE OF lt_statuses.
    DATA lx_ajson    TYPE REF TO zcx_abapgit_ajson_error.


    lv_url = mv_repo_url && '/commits/' && iv_ref && '/check-runs'.

    li_response = mi_http_agent->request(
      iv_url     = lv_url
      iv_method  = zif_abapgit_http_agent=>c_methods-get ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error getting check-runs for ref { iv_ref }: { li_response->error( ) }| ).
    ENDIF.

    TRY.
        li_json = li_response->json( ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    lt_statuses = li_json->members( '/check_runs' ).
    LOOP AT lt_statuses INTO lv_item.
      ls_status-name = li_json->get( |/check_runs/{ lv_item }/name| ).
      ls_status-status = li_json->get( |/check_runs/{ lv_item }/status| ).
      ls_status-conclusion = li_json->get( |/check_runs/{ lv_item }/conclusion| ).
      ls_status-title = li_json->get( |/check_runs/{ lv_item }/output/title| ).
      APPEND ls_status TO rt_status.
    ENDLOOP.

  ENDMETHOD.


  METHOD create_deployment.
* https://docs.github.com/en/rest/deployments/deployments?apiVersion=2022-11-28#create-a-deployment

    DATA lv_url      TYPE string.
    DATA li_json     TYPE REF TO zif_abapgit_ajson.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA lx_ajson    TYPE REF TO zcx_abapgit_ajson_error.

    lv_url = mv_repo_url && '/deployments'.

    TRY.
        li_json = zcl_abapgit_ajson=>create_empty( ).
        li_json->set_string(
          iv_path = '/ref'
          iv_val  = iv_ref ).
        li_json->set_string(
          iv_path = '/environment'
          iv_val  = iv_environment ).
        " dont let GitHub merge the default branch into the ref
        li_json->set_boolean(
          iv_path = '/auto_merge'
          iv_val  = abap_false ).
        IF iv_description IS NOT INITIAL.
          li_json->set_string(
            iv_path = '/description'
            iv_val  = iv_description ).
        ENDIF.

        li_response = mi_http_agent->request(
          iv_url     = lv_url
          iv_method  = zif_abapgit_http_agent=>c_methods-post
          iv_payload = li_json->stringify( ) ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error creating deployment for ref { iv_ref }: { li_response->error( ) }| ).
    ENDIF.

    TRY.
        rv_deployment_id = li_response->json( )->get( '/id' ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    IF rv_deployment_id IS INITIAL.
      zcx_abapgit_exception=>raise( |Error creating deployment for ref { iv_ref }, no id returned| ).
    ENDIF.

  ENDMETHOD.


  METHOD set_deployment_status.
* https://docs.github.com/en/rest/deployments/statuses?apiVersion=2022-11-28#create-a-deployment-status

    DATA lv_url      TYPE string.
    DATA li_json     TYPE REF TO zif_abapgit_ajson.
    DATA li_response TYPE REF TO zif_abapgit_http_response.
    DATA lx_ajson    TYPE REF TO zcx_abapgit_ajson_error.

    lv_url = mv_repo_url && '/deployments/' && iv_deployment_id && '/statuses'.

    TRY.
        li_json = zcl_abapgit_ajson=>create_empty( ).
        li_json->set_string(
          iv_path = '/state'
          iv_val  = iv_state ).
        IF iv_description IS NOT INITIAL.
          li_json->set_string(
            iv_path = '/description'
            iv_val  = iv_description ).
        ENDIF.
        IF iv_log_url IS NOT INITIAL.
          li_json->set_string(
            iv_path = '/log_url'
            iv_val  = iv_log_url ).
        ENDIF.
        IF iv_environment_url IS NOT INITIAL.
          li_json->set_string(
            iv_path = '/environment_url'
            iv_val  = iv_environment_url ).
        ENDIF.

        li_response = mi_http_agent->request(
          iv_url     = lv_url
          iv_method  = zif_abapgit_http_agent=>c_methods-post
          iv_payload = li_json->stringify( ) ).
      CATCH zcx_abapgit_ajson_error INTO lx_ajson.
        zcx_abapgit_exception=>raise_with_text( lx_ajson ).
    ENDTRY.

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error setting deployment { iv_deployment_id } status: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_pr_enum_provider~create_initial_branch.
* https://docs.github.com/en/rest/repos/contents?apiVersion=2022-11-28#create-or-update-file-contents--parameters

    DATA lv_owner    TYPE string.
    DATA lv_repo     TYPE string.
    DATA lv_url      TYPE string.
    DATA lv_contents TYPE string.
    DATA lv_json     TYPE string.
    DATA li_response TYPE REF TO zif_abapgit_http_response.

    lv_url = mv_repo_url && '/contents/README.md'.
    SPLIT mv_user_and_repo AT '/' INTO lv_owner lv_repo.

    lv_contents = iv_readme.

    IF lv_contents IS INITIAL.
      lv_contents = |# { to_upper( lv_repo ) }|.
    ENDIF.

    lv_json = |\{\n| &&
              |  "message": "Initial commit",\n| &&
              |  "content": "{ cl_http_utility=>encode_base64( lv_contents ) }",\n| &&
              |  "branch": "{ iv_branch_name }"\n| &&
              |\}|.

    li_response = mi_http_agent->request(
      iv_url     = lv_url
      iv_method  = zif_abapgit_http_agent=>c_methods-put
      iv_payload = lv_json ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error creating initial { iv_branch_name } branch: { li_response->error( ) }| ).
    ENDIF.

    rv_branch_name = iv_branch_name.

  ENDMETHOD.


  METHOD zif_abapgit_pr_enum_provider~create_repository.
* https://docs.github.com/en/rest/repos/repos?apiVersion=2022-11-28#create-an-organization-repository

    DATA lv_owner     TYPE string.
    DATA lv_repo      TYPE string.
    DATA lv_url       TYPE string.
    DATA lv_private   TYPE string.
    DATA lv_auto_init TYPE string.
    DATA lv_json      TYPE string.
    DATA li_response  TYPE REF TO zif_abapgit_http_response.

    SPLIT mv_user_and_repo AT '/' INTO lv_owner lv_repo.

    " repo for organization or authenticated user
    IF iv_is_org = abap_true.
      lv_url = |{ mv_api_url }/orgs/{ lv_owner }/repos|.
    ELSE.
      lv_url = |{ mv_api_url }/user/repos|.
    ENDIF.

    IF iv_private = abap_true.
      lv_private = 'true'.
    ELSE.
      lv_private = 'false'.
    ENDIF.

    " create an initial commit with empty README
    IF iv_auto_init = abap_true.
      lv_auto_init = 'true'.
    ELSE.
      lv_auto_init = 'false'.
    ENDIF.

    lv_json = |\{\n| &&
              |  "name": "{ lv_repo }",\n| &&
              |  "description": "{ iv_description }",\n| &&
              |  "private": { lv_private },\n| &&
              |  "auto_init": { lv_auto_init }\n| &&
              |\}|.

    li_response = mi_http_agent->request(
      iv_url     = lv_url
      iv_method  = zif_abapgit_http_agent=>c_methods-post
      iv_payload = lv_json ).

    IF li_response->is_ok( ) = abap_false.
      zcx_abapgit_exception=>raise( |Error creating repository { mv_user_and_repo }: { li_response->error( ) }| ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_pr_enum_provider~list_pull_requests.

    DATA lv_upstream_url TYPE string.
    DATA ls_repo_info TYPE ty_info.
    FIELD-SYMBOLS <ls_p> LIKE LINE OF ls_repo_info-pulls.

    ls_repo_info = fetch_repo_by_url( mv_repo_url ).
    APPEND LINES OF ls_repo_info-pulls TO rt_pulls.

    IF ls_repo_info-repo_json->get_boolean( '/fork' ) = abap_true.
      lv_upstream_url = ls_repo_info-repo_json->get( '/source/url' ). " parent ?
      ls_repo_info = fetch_repo_by_url( lv_upstream_url ).
      LOOP AT ls_repo_info-pulls ASSIGNING <ls_p>.
        <ls_p>-is_for_upstream = abap_true.
        APPEND <ls_p> TO rt_pulls.
      ENDLOOP.
    ENDIF.

  ENDMETHOD.
ENDCLASS.
