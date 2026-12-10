CLASS ltd_frontend DEFINITION FINAL FOR TESTING.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_frontend_services.

    DATA mv_gui TYPE abap_bool VALUE abap_true.
    DATA mv_webgui TYPE abap_bool.
    DATA mv_windows_gui TYPE abap_bool VALUE abap_true.
    DATA mv_java_gui TYPE abap_bool.
    DATA mv_sign TYPE abap_bool VALUE abap_true.
    DATA mv_upload_raises TYPE abap_bool.
    DATA mv_temp_dir TYPE string VALUE 'C:\Temp'.
    DATA mv_sep TYPE zif_abapgit_frontend_services=>ty_char1 VALUE '\'.
    DATA mv_downloaded TYPE xstring.
    DATA mv_application TYPE string.
    DATA mv_parameter TYPE string.
    DATA mv_minimized TYPE string.
    DATA mv_synchronous TYPE string.
    DATA mt_deleted TYPE string_table.

ENDCLASS.

CLASS ltd_frontend IMPLEMENTATION.

  METHOD zif_abapgit_frontend_services~gui_is_available.
    rv_gui_is_available = mv_gui.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~is_webgui.
    rv_is_webgui = mv_webgui.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~get_temp_directory.
    rv_directory = mv_temp_dir.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~get_file_separator.
    cv_file_separator = mv_sep.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~file_download.
    mv_downloaded = iv_xstr.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~execute.
    mv_application = iv_application.
    mv_parameter = iv_parameter.
    mv_minimized = iv_minimized.
    mv_synchronous = iv_synchronous.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~file_upload.
    IF mv_upload_raises = abap_true.
      zcx_abapgit_exception=>raise( 'gui_upload file_open_error' ).
    ENDIF.
    IF mv_sign = abap_true.
      rv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8(
        |-----BEGIN SSH SIGNATURE-----\nU1NIU0lH\n-----END SSH SIGNATURE-----\n| ).
    ENDIF.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~file_delete.
    INSERT iv_path INTO TABLE mt_deleted.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~clipboard_export.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~directory_browse.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~directory_create.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~directory_exist.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~get_gui_type.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~get_gui_version.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~get_system_directory.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~is_sapgui_for_java.
    rv_result = mv_java_gui.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~is_sapgui_for_windows.
    rv_result = mv_windows_gui.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~open_ie_devtools.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~show_file_open_dialog.
  ENDMETHOD.

  METHOD zif_abapgit_frontend_services~show_file_save_dialog.
  ENDMETHOD.

ENDCLASS.


CLASS ltcl_commit_signer DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    DATA mo_frontend TYPE REF TO ltd_frontend.
    DATA ms_settings TYPE zif_abapgit_persist_user=>ty_s_user_settings.

    METHODS setup.
    METHODS build_parameter_windows FOR TESTING.
    METHODS build_parameter_java FOR TESTING.
    METHODS normalize_path FOR TESTING.
    METHODS validate_ok FOR TESTING RAISING zcx_abapgit_exception.
    METHODS validate_rejects_bad_exe FOR TESTING.
    METHODS validate_rejects_unc FOR TESTING.
    METHODS validate_rejects_injection FOR TESTING.
    METHODS validate_rejects_partial FOR TESTING.
    METHODS not_configured FOR TESTING RAISING zcx_abapgit_exception.
    METHODS signs FOR TESTING RAISING zcx_abapgit_exception.
    METHODS signs_java_gui FOR TESTING RAISING zcx_abapgit_exception.
    METHODS cleans_up FOR TESTING RAISING zcx_abapgit_exception.
    METHODS no_signature_created FOR TESTING.
    METHODS upload_exception_diagnostic FOR TESTING.
    METHODS no_gui FOR TESTING.
    METHODS webgui FOR TESTING.
ENDCLASS.

CLASS ltcl_commit_signer IMPLEMENTATION.

  METHOD setup.
    CREATE OBJECT mo_frontend.
    ms_settings-sign_ssh_keygen = 'C:\ssh\ssh-keygen.exe'.
    ms_settings-sign_ssh_key = 'C:\Users\me\.ssh\id.pub'.
  ENDMETHOD.

  METHOD build_parameter_windows.
    cl_abap_unit_assert=>assert_equals(
      exp = |-Y sign -n git -f "C:\\k\\id" "C:\\t\\p"|
      act = zcl_abapgit_commit_signer=>build_parameter(
        iv_key     = 'C:\k\id'
        iv_payload = 'C:\t\p' ) ).
  ENDMETHOD.

  METHOD build_parameter_java.
    cl_abap_unit_assert=>assert_equals(
      exp = |-Y sign -n git -f /Users/me/.ssh/id.pub /tmp/p|
      act = zcl_abapgit_commit_signer=>build_parameter(
        iv_key         = '/Users/me/.ssh/id.pub'
        iv_payload     = '/tmp/p'
        iv_is_java_gui = abap_true ) ).

    cl_abap_unit_assert=>assert_equals(
      exp = |-Y sign -n git -f "/Users/my user/.ssh/id.pub" /tmp/p|
      act = zcl_abapgit_commit_signer=>build_parameter(
        iv_key         = '/Users/my user/.ssh/id.pub'
        iv_payload     = '/tmp/p'
        iv_is_java_gui = abap_true ) ).
  ENDMETHOD.

  METHOD normalize_path.
    " Trims outer blanks, strips outer quotes from Windows Copy as path, preserves internal double spaces
    cl_abap_unit_assert=>assert_equals(
      exp = 'C:\Users\My  User\.ssh\id_ed25519.pub'
      act = zcl_abapgit_commit_signer=>normalize_path( '  "C:\Users\My  User\.ssh\id_ed25519.pub"  ' ) ).
  ENDMETHOD.

  METHOD validate_ok.
    zcl_abapgit_commit_signer=>validate_settings(
      iv_ssh_keygen = '"C:\Windows\System32\OpenSSH\ssh-keygen.exe"'
      iv_ssh_key    = '"C:\Users\me\.ssh\commit-signing.pub"' ).

    zcl_abapgit_commit_signer=>validate_settings(
      iv_ssh_keygen = '/usr/bin/ssh-keygen'
      iv_ssh_key    = '/Users/me/.ssh/commit-signing.pub' ).
  ENDMETHOD.

  METHOD validate_rejects_bad_exe.
    TRY.
        zcl_abapgit_commit_signer=>validate_settings(
          iv_ssh_keygen = 'C:\Windows\System32\powershell.exe'
          iv_ssh_key    = 'C:\Users\me\.ssh\id' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD validate_rejects_unc.
    TRY.
        zcl_abapgit_commit_signer=>validate_settings(
          iv_ssh_keygen = '\\attacker\share\ssh-keygen.exe'
          iv_ssh_key    = 'C:\Users\me\.ssh\id' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD validate_rejects_injection.
    TRY.
        zcl_abapgit_commit_signer=>validate_settings(
          iv_ssh_keygen = 'C:\ssh\ssh-keygen.exe'
          iv_ssh_key    = 'C:\Users\me\id" -D "C:\evil.dll' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD validate_rejects_partial.
    TRY.
        zcl_abapgit_commit_signer=>validate_settings(
          iv_ssh_keygen = ''
          iv_ssh_key    = 'C:\Users\me\.ssh\id.pub' ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.
  ENDMETHOD.

  METHOD not_configured.

    DATA ls_empty TYPE zif_abapgit_persist_user=>ty_s_user_settings.

    cl_abap_unit_assert=>assert_initial( zcl_abapgit_commit_signer=>create_signature(
      iv_commit   = '0102'
      ii_frontend = mo_frontend
      is_settings = ls_empty ) ).

    " nothing must be touched on the PC when signing is not configured
    cl_abap_unit_assert=>assert_initial( mo_frontend->mv_downloaded ).
    cl_abap_unit_assert=>assert_initial( mo_frontend->mv_application ).

  ENDMETHOD.

  METHOD signs.

    DATA lv_signature TYPE string.

    ms_settings-sign_ssh_keygen = ' "C:\ssh\ssh-keygen.exe" '.
    ms_settings-sign_ssh_key    = ' "C:\Users\me\.ssh\id.pub" '.

    lv_signature = zcl_abapgit_commit_signer=>create_signature(
      iv_commit   = '0102'
      ii_frontend = mo_frontend
      is_settings = ms_settings ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_signature
      exp = '-----BEGIN SSH SIGNATURE-----*-----END SSH SIGNATURE-----*' ).
    cl_abap_unit_assert=>assert_equals(
      exp = '0102'
      act = mo_frontend->mv_downloaded ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'C:\ssh\ssh-keygen.exe'
      act = mo_frontend->mv_application ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'X'
      act = mo_frontend->mv_minimized ).
    cl_abap_unit_assert=>assert_equals(
      exp = 'X'
      act = mo_frontend->mv_synchronous ).
    cl_abap_unit_assert=>assert_char_cp(
      act = mo_frontend->mv_parameter
      exp = '-Y sign -n git -f "C:\Users\me\.ssh\id.pub" "C:\Temp\abapgit_commit_*"' ).

  ENDMETHOD.

  METHOD signs_java_gui.

    mo_frontend->mv_windows_gui = abap_false.
    mo_frontend->mv_java_gui    = abap_true.
    mo_frontend->mv_temp_dir    = '/tmp'.
    mo_frontend->mv_sep         = '/'.
    ms_settings-sign_ssh_keygen = '/usr/bin/ssh-keygen'.
    ms_settings-sign_ssh_key    = '/Users/me/.ssh/id.pub'.

    zcl_abapgit_commit_signer=>create_signature(
      iv_commit   = '0102'
      ii_frontend = mo_frontend
      is_settings = ms_settings ).

    cl_abap_unit_assert=>assert_initial( mo_frontend->mv_minimized ).
    cl_abap_unit_assert=>assert_char_cp(
      act = mo_frontend->mv_parameter
      exp = '-Y sign -n git -f /Users/me/.ssh/id.pub /tmp/abapgit_commit_*' ).

  ENDMETHOD.

  METHOD cleans_up.

    zcl_abapgit_commit_signer=>create_signature(
      iv_commit   = '0102'
      ii_frontend = mo_frontend
      is_settings = ms_settings ).

    " payload and .sig are both removed
    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( mo_frontend->mt_deleted ) ).

  ENDMETHOD.

  METHOD no_signature_created.

    mo_frontend->mv_sign = abap_false.

    TRY.
        zcl_abapgit_commit_signer=>create_signature(
          iv_commit   = '0102'
          ii_frontend = mo_frontend
          is_settings = ms_settings ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    " the temporary files are removed also when signing failed
    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( mo_frontend->mt_deleted ) ).

  ENDMETHOD.

  METHOD upload_exception_diagnostic.

    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    mo_frontend->mv_upload_raises = abap_true.

    TRY.
        zcl_abapgit_commit_signer=>create_signature(
          iv_commit   = '0102'
          ii_frontend = mo_frontend
          is_settings = ms_settings ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_error->get_text( )
          exp = '*ssh-keygen did not create a signature*' ).
    ENDTRY.

    cl_abap_unit_assert=>assert_equals(
      exp = 2
      act = lines( mo_frontend->mt_deleted ) ).

  ENDMETHOD.

  METHOD no_gui.

    mo_frontend->mv_gui = abap_false.

    TRY.
        zcl_abapgit_commit_signer=>create_signature(
          iv_commit   = '0102'
          ii_frontend = mo_frontend
          is_settings = ms_settings ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    cl_abap_unit_assert=>assert_initial( mo_frontend->mv_downloaded ).

  ENDMETHOD.

  METHOD webgui.

    mo_frontend->mv_webgui = abap_true.

    TRY.
        zcl_abapgit_commit_signer=>create_signature(
          iv_commit   = '0102'
          ii_frontend = mo_frontend
          is_settings = ms_settings ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception ##NO_HANDLER.
    ENDTRY.

    cl_abap_unit_assert=>assert_initial( mo_frontend->mv_downloaded ).

  ENDMETHOD.

ENDCLASS.
