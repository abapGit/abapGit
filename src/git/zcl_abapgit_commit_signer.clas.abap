CLASS zcl_abapgit_commit_signer DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.

    CLASS-METHODS create_signature
      IMPORTING
        !iv_commit          TYPE xstring
        !ii_frontend        TYPE REF TO zif_abapgit_frontend_services OPTIONAL
        !is_settings        TYPE zif_abapgit_persist_user=>ty_s_user_settings OPTIONAL
      RETURNING
        VALUE(rv_signature) TYPE string
      RAISING
        zcx_abapgit_exception .

    CLASS-METHODS build_parameter
      IMPORTING
        !iv_key             TYPE string
        !iv_payload         TYPE string
        !iv_is_java_gui     TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(rv_parameter) TYPE string .

    CLASS-METHODS normalize_path
      IMPORTING
        !iv_path       TYPE string
      RETURNING
        VALUE(rv_path) TYPE string .

    CLASS-METHODS validate_settings
      IMPORTING
        !iv_ssh_keygen TYPE string
        !iv_ssh_key    TYPE string
      RAISING
        zcx_abapgit_exception .

  PROTECTED SECTION.
  PRIVATE SECTION.

    CLASS-DATA gv_counter TYPE i .

    CLASS-METHODS trim_spaces
      IMPORTING
        !iv_val       TYPE string
      RETURNING
        VALUE(rv_val) TYPE string .

    CLASS-METHODS validate_local_path
      IMPORTING
        !iv_path  TYPE string
        !iv_label TYPE string
      RAISING
        zcx_abapgit_exception .

    CLASS-METHODS extract_filename
      IMPORTING
        !iv_path           TYPE string
      RETURNING
        VALUE(rv_filename) TYPE string .

    CLASS-METHODS quote_argument
      IMPORTING
        !iv_value       TYPE string
        !iv_is_java_gui TYPE abap_bool
      RETURNING
        VALUE(rv_arg)   TYPE string .

    CLASS-METHODS get_separator
      IMPORTING
        !ii_frontend        TYPE REF TO zif_abapgit_frontend_services
        !iv_dir             TYPE string
      RETURNING
        VALUE(rv_separator) TYPE string
      RAISING
        zcx_abapgit_exception .

    CLASS-METHODS create_name
      RETURNING
        VALUE(rv_name) TYPE string .

    CLASS-METHODS cleanup
      IMPORTING
        !ii_frontend TYPE REF TO zif_abapgit_frontend_services
        !iv_payload  TYPE string
        !iv_sig      TYPE string .

ENDCLASS.



CLASS zcl_abapgit_commit_signer IMPLEMENTATION.


  METHOD build_parameter.

    DATA: lv_key_arg     TYPE string,
          lv_payload_arg TYPE string.

    lv_key_arg = quote_argument(
      iv_value       = iv_key
      iv_is_java_gui = iv_is_java_gui ).
    lv_payload_arg = quote_argument(
      iv_value       = iv_payload
      iv_is_java_gui = iv_is_java_gui ).

    rv_parameter = |-Y sign -n git -f { lv_key_arg } { lv_payload_arg }|.

  ENDMETHOD.


  METHOD cleanup.

    " The payload is the commit as pushed, the .sig is public; still, do not leave them behind.
    " A failing delete must not hide the signature or the original error.
    TRY.
        ii_frontend->file_delete( iv_payload ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    TRY.
        ii_frontend->file_delete( iv_sig ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

  ENDMETHOD.


  METHOD create_name.

    DATA: lv_time TYPE c LENGTH 14,
          lv_user TYPE string.

    gv_counter = gv_counter + 1.
    lv_user = sy-uname.
    REPLACE ALL OCCURRENCES OF REGEX '[^A-Za-z0-9_-]'
      IN lv_user WITH '_' ##REGEX_POSIX.

    " one file pair per push, never reuse a name from an earlier run
    lv_time = |{ sy-datum }{ sy-uzeit }|.
    rv_name = |abapgit_commit_{ lv_user }_{ lv_time }_{ gv_counter }|.

  ENDMETHOD.


  METHOD create_signature.

    DATA: li_frontend     TYPE REF TO zif_abapgit_frontend_services,
          ls_settings     TYPE zif_abapgit_persist_user=>ty_s_user_settings,
          lv_keygen       TYPE string,
          lv_key          TYPE string,
          lv_dir          TYPE string,
          lv_sep          TYPE string,
          lv_last         TYPE string,
          lv_payload      TYPE string,
          lv_sig          TYPE string,
          lv_sig_xstr     TYPE xstring,
          lv_is_java      TYPE abap_bool,
          lv_minimized    TYPE string,
          lx_error        TYPE REF TO zcx_abapgit_exception,
          lx_upload_error TYPE REF TO zcx_abapgit_exception.

    IF is_settings IS SUPPLIED.
      ls_settings = is_settings.
    ELSE.
      ls_settings = zcl_abapgit_persist_factory=>get_user( )->get_settings( ).
    ENDIF.

    lv_keygen = normalize_path( ls_settings-sign_ssh_keygen ).
    lv_key    = normalize_path( ls_settings-sign_ssh_key ).

    " not configured by this user: nothing to sign, push as before
    IF lv_keygen IS INITIAL AND lv_key IS INITIAL.
      RETURN.
    ENDIF.

    validate_settings(
      iv_ssh_keygen = lv_keygen
      iv_ssh_key    = lv_key ).

    li_frontend = ii_frontend.
    IF li_frontend IS NOT BOUND.
      li_frontend = zcl_abapgit_ui_factory=>get_frontend_services( ).
    ENDIF.

    IF li_frontend->gui_is_available( ) = abap_false
        OR li_frontend->is_webgui( ) = abap_true.
      zcx_abapgit_exception=>raise(
        'Commit signing needs SAP GUI for Windows/Java; it is not available in WebGUI or in the background' ).
    ENDIF.

    lv_dir = normalize_path( li_frontend->get_temp_directory( ) ).
    IF lv_dir IS INITIAL.
      zcx_abapgit_exception=>raise( 'Commit signing: temp directory of the frontend not found' ).
    ENDIF.
    validate_local_path(
      iv_path  = lv_dir
      iv_label = 'frontend temp directory' ).

    lv_sep = get_separator(
      ii_frontend = li_frontend
      iv_dir      = lv_dir ).
    lv_last = substring(
      val = lv_dir
      off = strlen( lv_dir ) - 1
      len = 1 ).
    IF lv_last <> lv_sep.
      lv_dir = lv_dir && lv_sep.
    ENDIF.

    lv_payload = lv_dir && create_name( ).
    lv_sig     = lv_payload && '.sig'.
    lv_is_java = li_frontend->is_sapgui_for_java( ).
    IF li_frontend->is_sapgui_for_windows( ) = abap_true.
      lv_minimized = 'X'.
    ENDIF.

    TRY.
        li_frontend->file_download(
          iv_path = lv_payload
          iv_xstr = iv_commit ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cleanup(
          ii_frontend = li_frontend
          iv_payload  = lv_payload
          iv_sig      = lv_sig ).
        zcx_abapgit_exception=>raise(
          iv_text     = 'Commit signing: failed to write temporary commit file on PC'
          ix_previous = lx_error ).
    ENDTRY.

    TRY.
        " synchronous, otherwise the signature is read before ssh-keygen finished
        li_frontend->execute(
          iv_application = lv_keygen
          iv_parameter   = build_parameter(
            iv_key         = lv_key
            iv_payload     = lv_payload
            iv_is_java_gui = lv_is_java )
          iv_minimized   = lv_minimized
          iv_synchronous = 'X' ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cleanup(
          ii_frontend = li_frontend
          iv_payload  = lv_payload
          iv_sig      = lv_sig ).
        zcx_abapgit_exception=>raise(
          iv_text     = 'Commit signing: failed to run ssh-keygen (check path and SAP GUI Security)'
          ix_previous = lx_error ).
    ENDTRY.

    " In SAP GUI, gui_upload raises file_open_error when ssh-keygen did not create the .sig file
    TRY.
        lv_sig_xstr = li_frontend->file_upload( lv_sig ).
      CATCH zcx_abapgit_exception INTO lx_upload_error.
        CLEAR lv_sig_xstr.
    ENDTRY.

    cleanup(
      ii_frontend = li_frontend
      iv_payload  = lv_payload
      iv_sig      = lv_sig ).

    IF lv_sig_xstr IS INITIAL.
      zcx_abapgit_exception=>raise(
        iv_text     = 'Commit signing: ssh-keygen did not create a signature (check key path, permissions, or ssh-agent)'
        ix_previous = lx_upload_error ).
    ENDIF.

    rv_signature = zcl_abapgit_convert=>xstring_to_string_utf8( lv_sig_xstr ).

  ENDMETHOD.


  METHOD extract_filename.

    DATA: lt_parts TYPE string_table,
          lv_work  TYPE string,
          lv_count TYPE i.

    lv_work = iv_path.
    REPLACE ALL OCCURRENCES OF '\' IN lv_work WITH '/'.
    SPLIT lv_work AT '/' INTO TABLE lt_parts.
    lv_count = lines( lt_parts ).
    IF lv_count > 0.
      READ TABLE lt_parts INTO rv_filename INDEX lv_count.
    ENDIF.

  ENDMETHOD.


  METHOD get_separator.

    DATA lv_char TYPE zif_abapgit_frontend_services=>ty_char1.

    ii_frontend->get_file_separator( CHANGING cv_file_separator = lv_char ).
    rv_separator = lv_char.

    IF rv_separator IS INITIAL.
      IF iv_dir CS '\'.
        rv_separator = '\'.
      ELSE.
        rv_separator = '/'.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD normalize_path.

    DATA: lv_last TYPE i,
          lv_len  TYPE i.

    rv_path = trim_spaces( iv_path ).

    " Windows "Copy as path" wraps paths in outer double quotes
    IF strlen( rv_path ) >= 2 AND rv_path(1) = '"'.
      lv_last = strlen( rv_path ) - 1.
      IF rv_path+lv_last(1) = '"'.
        lv_len = strlen( rv_path ) - 2.
        rv_path = substring(
          val = rv_path
          off = 1
          len = lv_len ).
        rv_path = trim_spaces( rv_path ).
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD quote_argument.

    " SAP GUI for Java does not run through Windows CommandLineToArgvW; avoid quotes when not needed
    IF iv_is_java_gui = abap_true AND NOT iv_value CS ` `.
      rv_arg = iv_value.
    ELSE.
      rv_arg = |"{ iv_value }"|.
    ENDIF.

  ENDMETHOD.


  METHOD trim_spaces.

    DATA lv_last TYPE i.

    rv_val = iv_val.

    WHILE strlen( rv_val ) > 0 AND rv_val(1) = ` `.
      rv_val = rv_val+1.
    ENDWHILE.

    WHILE strlen( rv_val ) > 0.
      lv_last = strlen( rv_val ) - 1.
      IF rv_val+lv_last(1) <> ` `.
        EXIT.
      ENDIF.
      rv_val = substring(
        val = rv_val
        len = lv_last ).
    ENDWHILE.

  ENDMETHOD.


  METHOD validate_local_path.

    DATA: lv_cr     TYPE c LENGTH 1,
          lv_drive  TYPE string,
          lv_second TYPE c LENGTH 1,
          lv_third  TYPE c LENGTH 1,
          lv_is_abs TYPE abap_bool.

    lv_cr = cl_abap_char_utilities=>cr_lf(1).

    IF iv_path CS '"'
        OR iv_path CS cl_abap_char_utilities=>newline
        OR iv_path CS lv_cr
        OR iv_path CS cl_abap_char_utilities=>horizontal_tab.
      zcx_abapgit_exception=>raise( |Commit signing: invalid characters in { iv_label }| ).
    ENDIF.

    IF strlen( iv_path ) >= 2 AND ( iv_path(2) = '\\' OR iv_path(2) = '//' ).
      zcx_abapgit_exception=>raise( |Commit signing: network/UNC paths are not allowed in { iv_label }| ).
    ENDIF.

    IF strlen( iv_path ) >= 1 AND iv_path(1) = '/'.
      lv_is_abs = abap_true.
    ELSEIF strlen( iv_path ) >= 3.
      lv_drive  = to_upper( iv_path(1) ).
      lv_second = iv_path+1(1).
      lv_third  = iv_path+2(1).
      IF lv_drive CA sy-abcde AND lv_second = ':' AND ( lv_third = '\' OR lv_third = '/' ).
        lv_is_abs = abap_true.
      ENDIF.
    ENDIF.

    IF lv_is_abs = abap_false.
      zcx_abapgit_exception=>raise( |Commit signing: { iv_label } must be a full local path| ).
    ENDIF.

  ENDMETHOD.


  METHOD validate_settings.

    DATA: lv_keygen TYPE string,
          lv_key    TYPE string,
          lv_exe    TYPE string.

    lv_keygen = normalize_path( iv_ssh_keygen ).
    lv_key    = normalize_path( iv_ssh_key ).

    IF lv_keygen IS INITIAL AND lv_key IS INITIAL.
      RETURN.
    ENDIF.

    IF lv_keygen IS INITIAL OR lv_key IS INITIAL.
      zcx_abapgit_exception=>raise(
        'Commit signing: configure both ssh-keygen path and SSH key path, or leave both empty' ).
    ENDIF.

    validate_local_path(
      iv_path  = lv_keygen
      iv_label = 'ssh-keygen path' ).

    lv_exe = to_lower( extract_filename( lv_keygen ) ).
    IF lv_exe <> 'ssh-keygen' AND lv_exe <> 'ssh-keygen.exe'.
      zcx_abapgit_exception=>raise( 'Commit signing: executable must be ssh-keygen or ssh-keygen.exe' ).
    ENDIF.

    validate_local_path(
      iv_path  = lv_key
      iv_label = 'SSH key path' ).

  ENDMETHOD.
ENDCLASS.
