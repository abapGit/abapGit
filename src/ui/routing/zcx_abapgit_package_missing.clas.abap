CLASS zcx_abapgit_package_missing DEFINITION
  PUBLIC
  INHERITING FROM zcx_abapgit_exception
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        !iv_package TYPE devclass.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS zcx_abapgit_package_missing IMPLEMENTATION.


  METHOD constructor ##ADT_SUPPRESS_GENERATION.

    super->constructor(
      longtext = 'Either select an existing package, create a new one, or add a package to the repository' ).

    cl_message_helper=>set_msg_vars_for_clike(
      |Package { iv_package } does not exist and there's no package included in the repository| ).

    if_t100_message~t100key-msgid = sy-msgid.
    if_t100_message~t100key-msgno = sy-msgno.
    if_t100_message~t100key-attr1 = 'MSGV1'.
    if_t100_message~t100key-attr2 = 'MSGV2'.
    if_t100_message~t100key-attr3 = 'MSGV3'.
    if_t100_message~t100key-attr4 = 'MSGV4'.
    msgv1 = sy-msgv1.
    msgv2 = sy-msgv2.
    msgv3 = sy-msgv3.
    msgv4 = sy-msgv4.

  ENDMETHOD.
ENDCLASS.
