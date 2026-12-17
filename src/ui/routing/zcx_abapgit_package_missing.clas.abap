CLASS zcx_abapgit_package_missing DEFINITION
  PUBLIC
  INHERITING FROM zcx_abapgit_exception
  FINAL
  CREATE PUBLIC.

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        !textid     LIKE if_t100_message=>t100key OPTIONAL
        !previous   LIKE previous OPTIONAL
        !log        TYPE REF TO zif_abapgit_log OPTIONAL
        !msgv1      TYPE symsgv OPTIONAL
        !msgv2      TYPE symsgv OPTIONAL
        !msgv3      TYPE symsgv OPTIONAL
        !msgv4      TYPE symsgv OPTIONAL
        !longtext   TYPE csequence OPTIONAL
        !iv_package TYPE devclass OPTIONAL.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.



CLASS zcx_abapgit_package_missing IMPLEMENTATION.


  METHOD constructor ##ADT_SUPPRESS_GENERATION.

    DATA ls_textid   TYPE scx_t100key.
    DATA lv_msgv1    TYPE symsgv.
    DATA lv_msgv2    TYPE symsgv.
    DATA lv_msgv3    TYPE symsgv.
    DATA lv_msgv4    TYPE symsgv.
    DATA lv_longtext TYPE string.

    ls_textid   = textid.
    lv_msgv1    = msgv1.
    lv_msgv2    = msgv2.
    lv_msgv3    = msgv3.
    lv_msgv4    = msgv4.
    lv_longtext = longtext.

    IF ls_textid IS INITIAL.
      cl_message_helper=>set_msg_vars_for_clike(
        |Package { iv_package } does not exist and there's no package included in the repository| ).
      ls_textid-msgid = sy-msgid.
      ls_textid-msgno = sy-msgno.
      ls_textid-attr1 = 'MSGV1'.
      ls_textid-attr2 = 'MSGV2'.
      ls_textid-attr3 = 'MSGV3'.
      ls_textid-attr4 = 'MSGV4'.
      lv_msgv1 = sy-msgv1.
      lv_msgv2 = sy-msgv2.
      lv_msgv3 = sy-msgv3.
      lv_msgv4 = sy-msgv4.
    ENDIF.

    IF lv_longtext IS INITIAL.
      lv_longtext = 'Either select an existing package, create a new one, or add a package to the repository'.
    ENDIF.

    super->constructor(
      textid   = ls_textid
      previous = previous
      log      = log
      msgv1    = lv_msgv1
      msgv2    = lv_msgv2
      msgv3    = lv_msgv3
      msgv4    = lv_msgv4
      longtext = lv_longtext ).

  ENDMETHOD.
ENDCLASS.
