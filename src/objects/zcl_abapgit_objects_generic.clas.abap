CLASS zcl_abapgit_objects_generic DEFINITION
  PUBLIC
  CREATE PUBLIC .

  PUBLIC SECTION.

    METHODS constructor
      IMPORTING
        !is_item       TYPE zif_abapgit_definitions=>ty_item
        !iv_language   TYPE spras DEFAULT sy-langu
        io_field_rules TYPE REF TO zif_abapgit_field_rules OPTIONAL
      RAISING
        zcx_abapgit_exception .
    METHODS delete
      IMPORTING
        !iv_package   TYPE devclass
        !iv_transport TYPE trkorr
      RAISING
        zcx_abapgit_exception .
    METHODS deserialize
      IMPORTING
        !iv_package   TYPE devclass
        !io_xml       TYPE REF TO zif_abapgit_xml_input
        !iv_transport TYPE trkorr
      RAISING
        zcx_abapgit_exception .
    METHODS exists
      RETURNING
        VALUE(rv_bool) TYPE abap_bool
      RAISING
        zcx_abapgit_exception .
    METHODS serialize
      IMPORTING
        !io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception .
  PROTECTED SECTION.

    DATA ms_object_header TYPE objh .
    DATA:
      mt_object_table TYPE STANDARD TABLE OF objsl WITH DEFAULT KEY .
    DATA:
      mt_object_method TYPE STANDARD TABLE OF objm WITH DEFAULT KEY .
    DATA ms_item TYPE zif_abapgit_definitions=>ty_item .
    DATA mv_language TYPE spras .

    METHODS after_import .
    METHODS apply_clear_logic
      IMPORTING
        !iv_table TYPE objsl-tobj_name
      CHANGING
        !ct_data  TYPE STANDARD TABLE .
    METHODS apply_fill_logic
      IMPORTING
        !iv_table   TYPE objsl-tobj_name
        !iv_package TYPE devclass
      CHANGING
        !ct_data    TYPE STANDARD TABLE .
    METHODS before_export .
    METHODS corr_insert
      IMPORTING
        !iv_package   TYPE devclass
        !iv_transport TYPE trkorr
      RAISING
        zcx_abapgit_exception .
    METHODS deserialize_data
      IMPORTING
        !io_xml     TYPE REF TO zif_abapgit_xml_input
        !iv_package TYPE devclass
      RAISING
        zcx_abapgit_exception .
    METHODS get_key_fields
      IMPORTING
        !iv_table      TYPE objsl-tobj_name
      RETURNING
        VALUE(rt_keys) TYPE ddfields
      RAISING
        zcx_abapgit_exception .
    METHODS get_primary_table
      RETURNING
        VALUE(rv_table) TYPE objsl-tobj_name
      RAISING
        zcx_abapgit_exception .
    METHODS get_where_clause
      IMPORTING
        !iv_tobj_name   TYPE objsl-tobj_name
      RETURNING
        VALUE(rv_where) TYPE string
      RAISING
        zcx_abapgit_exception .
    METHODS serialize_data
      IMPORTING
        !io_xml TYPE REF TO zif_abapgit_xml_output
      RAISING
        zcx_abapgit_exception .
    METHODS validate
      IMPORTING
        !io_xml TYPE REF TO zif_abapgit_xml_input
      RAISING
        zcx_abapgit_exception .
  PRIVATE SECTION.

    DATA mo_field_rules TYPE REF TO zif_abapgit_field_rules .
ENDCLASS.



CLASS zcl_abapgit_objects_generic IMPLEMENTATION.


  METHOD after_import.

    DATA: lt_cts_object_entry TYPE STANDARD TABLE OF e071 WITH DEFAULT KEY,
          ls_cts_object_entry LIKE LINE OF lt_cts_object_entry,
          lt_cts_key          TYPE STANDARD TABLE OF e071k WITH DEFAULT KEY.

    FIELD-SYMBOLS <ls_object_method> LIKE LINE OF mt_object_method.


    ls_cts_object_entry-pgmid    = 'R3TR'.
    ls_cts_object_entry-object   = ms_item-obj_type.
    ls_cts_object_entry-obj_name = ms_item-obj_name.
    INSERT ls_cts_object_entry INTO TABLE lt_cts_object_entry.

    READ TABLE mt_object_method ASSIGNING <ls_object_method>
      WITH KEY
        objectname = ms_item-obj_type
        objecttype = 'L'
        method = 'AFTER_IMP'.
    IF sy-subrc = 0.
* client is actually optional for most AIM, but let's supply it and hope
* that those client-independent-ones just ignore it
      CALL FUNCTION <ls_object_method>-methodname
        EXPORTING
          iv_tarclient  = sy-mandt
          iv_is_upgrade = abap_false
        TABLES
          tt_e071       = lt_cts_object_entry
          tt_e071k      = lt_cts_key.
    ENDIF.

  ENDMETHOD.


  METHOD apply_clear_logic.
    IF mo_field_rules IS BOUND.
      mo_field_rules->apply_clear_logic( EXPORTING iv_table = |{ iv_table }|
                                         CHANGING  ct_data  = ct_data ).
    ENDIF.
  ENDMETHOD.


  METHOD apply_fill_logic.
    IF mo_field_rules IS BOUND.
      mo_field_rules->apply_fill_logic(
        EXPORTING
          iv_table   = |{ iv_table }|
          iv_package = iv_package
        CHANGING
          ct_data    = ct_data ).
    ENDIF.
  ENDMETHOD.


  METHOD before_export.

    DATA: lt_cts_object_entry TYPE STANDARD TABLE OF e071 WITH DEFAULT KEY,
          ls_cts_object_entry LIKE LINE OF lt_cts_object_entry,
          lt_cts_key          TYPE STANDARD TABLE OF e071k WITH DEFAULT KEY,
          lv_client           TYPE trclient.

    FIELD-SYMBOLS <ls_object_method> LIKE LINE OF mt_object_method.


    READ TABLE mt_object_method ASSIGNING <ls_object_method>
      WITH KEY
        objectname = ms_item-obj_type
        objecttype = 'L'
        method     = 'BEFORE_EXP'.
    IF sy-subrc = 0.
      lv_client = sy-mandt.

      ls_cts_object_entry-pgmid    = 'R3TR'.
      ls_cts_object_entry-object   = ms_item-obj_type.
      ls_cts_object_entry-obj_name = ms_item-obj_name.
      INSERT ls_cts_object_entry INTO TABLE lt_cts_object_entry.

      CALL FUNCTION <ls_object_method>-methodname
        EXPORTING
          iv_client = lv_client
        TABLES
          tt_e071   = lt_cts_object_entry
          tt_e071k  = lt_cts_key.
    ENDIF.

  ENDMETHOD.


  METHOD constructor.

    CONSTANTS lc_logical_transport_object TYPE c LENGTH 1 VALUE 'L'.


    SELECT SINGLE * FROM objh INTO ms_object_header
      WHERE objectname = is_item-obj_type
      AND objecttype = lc_logical_transport_object.
    IF sy-subrc <> 0.
      RAISE EXCEPTION TYPE zcx_abapgit_type_not_supported EXPORTING obj_type = is_item-obj_type.
    ENDIF.

    " object tables
    SELECT * FROM objsl INTO CORRESPONDING FIELDS OF TABLE mt_object_table
      WHERE objectname = is_item-obj_type
      AND objecttype = lc_logical_transport_object
      AND tobject = 'TABU'
      ORDER BY PRIMARY KEY.
    IF mt_object_table IS INITIAL.
      zcx_abapgit_exception=>raise( |Obviously corrupted object-type { is_item-obj_type }: No tables defined| ).
    ENDIF.

    " remove duplicate table/table-key entries
    " same table with different keys is ok
    SORT mt_object_table BY tobj_name tobjkey.
    DELETE ADJACENT DUPLICATES FROM mt_object_table COMPARING tobj_name tobjkey.

    " object methods
    SELECT * FROM objm INTO TABLE mt_object_method
      WHERE objectname = is_item-obj_type
      AND objecttype = lc_logical_transport_object
      ORDER BY PRIMARY KEY.

    ms_item = is_item.
    mv_language = iv_language.
    mo_field_rules = io_field_rules.

  ENDMETHOD.


  METHOD corr_insert.

* this will also insert into TADIR
    zcl_abapgit_factory=>get_cts_api( )->insert_transport_object(
      iv_object    = ms_item-obj_type
      iv_obj_name  = ms_item-obj_name
      iv_package   = iv_package
      iv_transport = iv_transport
      iv_language  = mv_language ).

  ENDMETHOD.


  METHOD delete.

    DATA: lv_where   TYPE string,
          lv_primary TYPE objsl-tobj_name,
          lv_table   TYPE string.

    FIELD-SYMBOLS <ls_table> LIKE LINE OF mt_object_table.


*   Record the object first: if this fails, for example because the object is locked in the
*   request of another user, nothing may be deleted, since the caller does not roll back
    corr_insert( iv_package   = iv_package
                 iv_transport = iv_transport ).

    lv_primary = get_primary_table( ).

    LOOP AT mt_object_table ASSIGNING <ls_table>.
      " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
      TRY.
          lv_table = cl_abap_dyn_prg=>check_table_name_str(
            val      = <ls_table>-tobj_name
            packages = '' ).
        CATCH cx_abap_not_a_table cx_abap_not_in_package.
          zcx_abapgit_exception=>raise( |Invalid database table { <ls_table>-tobj_name }| ).
      ENDTRY.
      lv_where = get_where_clause( <ls_table>-tobj_name ).
      ASSERT NOT lv_where IS INITIAL.

      DELETE FROM (lv_table) WHERE (lv_where).

      IF <ls_table>-tobj_name = lv_primary.
        ASSERT sy-dbcnt <= 1. "Just to be on the very safe side
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD deserialize.

    validate( io_xml ).

    delete( iv_package   = iv_package
            iv_transport = iv_transport ).

    deserialize_data(
      io_xml     = io_xml
      iv_package = iv_package ).

    after_import( ).

    corr_insert( iv_package   = iv_package
                 iv_transport = iv_transport ).

  ENDMETHOD.


  METHOD deserialize_data.

    DATA: lr_ref TYPE REF TO data,
          lv_table TYPE string.

    FIELD-SYMBOLS: <lt_data>  TYPE STANDARD TABLE,
                   <ls_table> LIKE LINE OF mt_object_table.


    LOOP AT mt_object_table ASSIGNING <ls_table>.

      " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
      TRY.
          lv_table = cl_abap_dyn_prg=>check_table_name_str(
            val      = <ls_table>-tobj_name
            packages = '' ).
        CATCH cx_abap_not_a_table cx_abap_not_in_package.
          zcx_abapgit_exception=>raise( |Invalid database table { <ls_table>-tobj_name }| ).
      ENDTRY.

      CREATE DATA lr_ref TYPE STANDARD TABLE OF (<ls_table>-tobj_name).
      ASSIGN lr_ref->* TO <lt_data>.

      io_xml->read(
        EXPORTING
          iv_name = <ls_table>-tobj_name
        CHANGING
          cg_data = <lt_data> ).
      apply_fill_logic(
        EXPORTING
          iv_table   = <ls_table>-tobj_name
          iv_package = iv_package
        CHANGING
          ct_data    = <lt_data> ).

      INSERT (lv_table) FROM TABLE <lt_data>.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( |Error inserting data, { <ls_table>-tobj_name }| ).
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD exists.

    DATA: lv_where_clause TYPE string,
          lv_primary      TYPE objsl-tobj_name,
          lv_table        TYPE string,
          lr_table_line   TYPE REF TO data.

    FIELD-SYMBOLS: <lg_table_line> TYPE any.

    lv_primary = get_primary_table( ).
    " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
    TRY.
        lv_table = cl_abap_dyn_prg=>check_table_name_str(
          val      = lv_primary
          packages = '' ).
      CATCH cx_abap_not_a_table cx_abap_not_in_package.
        zcx_abapgit_exception=>raise( |Invalid database table { lv_primary }| ).
    ENDTRY.

    lv_where_clause = get_where_clause( lv_primary ).

    CREATE DATA lr_table_line TYPE (lv_primary).
    ASSIGN lr_table_line->* TO <lg_table_line>.

    SELECT SINGLE * FROM (lv_table) INTO <lg_table_line> WHERE (lv_where_clause).
    rv_bool = boolc( sy-dbcnt > 0 ).

  ENDMETHOD.


  METHOD get_key_fields.

    DATA: lv_table TYPE ddobjname.


    lv_table = iv_table.

    CALL FUNCTION 'DDIF_NAMETAB_GET'
      EXPORTING
        tabname   = lv_table
      TABLES
        dfies_tab = rt_keys
      EXCEPTIONS
        not_found = 1
        OTHERS    = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.

    DELETE rt_keys WHERE keyflag = abap_false.

  ENDMETHOD.


  METHOD get_primary_table.

    DATA: ls_object_table LIKE LINE OF mt_object_table.
    DATA: lt_object_table LIKE mt_object_table.

    " There might be several tables marked as "primary"
    " Sort by DB key so we get first one in the list
    lt_object_table = mt_object_table.
    SORT lt_object_table.

    READ TABLE lt_object_table INTO ls_object_table WITH KEY prim_table = abap_true.
    IF sy-subrc <> 0.
      " Fallback. For some objects, no primary table is explicitly flagged
      " Then, the one with only one key field shall be chosen
      READ TABLE lt_object_table INTO ls_object_table WITH KEY tobjkey = '/&'. "#EC CI_SUBRC
    ENDIF.
    IF ls_object_table IS INITIAL.
      zcx_abapgit_exception=>raise( |Object { ms_item-obj_type } has got no defined primary table| ).
    ENDIF.

    rv_table = ls_object_table-tobj_name.

  ENDMETHOD.


  METHOD get_where_clause.

    DATA: lv_objkey_pos      TYPE i,
          lv_next_objkey_pos TYPE i,
          lv_objkey_length   TYPE i,
          lv_objnamelen      TYPE i,
          lv_flat_key        TYPE c LENGTH 256,
          lv_flat_len        TYPE i,
          lv_has_wildcard    TYPE abap_bool,
          lv_offset          TYPE i,
          lv_field_len       TYPE i,
          lv_rem_len         TYPE i,
          lv_field_val       TYPE c LENGTH 257,
          lt_key_fields      TYPE ddfields,
          lv_where_statement TYPE string,
          lv_like_pattern    TYPE string,
          lv_value128        TYPE string,
          lv_condition       TYPE string,
          lv_operator        TYPE string.

    FIELD-SYMBOLS <ls_object_table> LIKE LINE OF mt_object_table.
    FIELD-SYMBOLS <ls_table_field> LIKE LINE OF lt_key_fields.


    READ TABLE mt_object_table ASSIGNING <ls_object_table> WITH KEY tobj_name = iv_tobj_name.
    ASSERT sy-subrc = 0.

    lt_key_fields = get_key_fields( iv_tobj_name ).

*   Expand OBJSL key mask (TOBJKEY) into a flat key buffer using OBJH-OBJNAMELEN
*   (e.g. 'WS/&9999/*' -> 'WS<8-char obj_name>9999' + wildcard)
    lv_objnamelen = ms_object_header-objnamelen.
    IF lv_objnamelen <= 0 OR strlen( ms_item-obj_name ) > lv_objnamelen.
      lv_objnamelen = strlen( ms_item-obj_name ).
    ENDIF.

    lv_objkey_pos = 0.
    lv_flat_len = 0.
    lv_has_wildcard = abap_false.
    lv_objkey_length = strlen( <ls_object_table>-tobjkey ).

    WHILE lv_objkey_pos < lv_objkey_length.
      IF <ls_object_table>-tobjkey+lv_objkey_pos(1) = '/' AND lv_objkey_pos + 1 < lv_objkey_length.
        lv_next_objkey_pos = lv_objkey_pos + 1.
        CASE <ls_object_table>-tobjkey+lv_next_objkey_pos(1).
          WHEN '*'.
            lv_has_wildcard = abap_true.
            EXIT.
          WHEN '&'.
            IF lv_objnamelen > 0.
              lv_flat_key+lv_flat_len(lv_objnamelen) = ms_item-obj_name.
              lv_flat_len = lv_flat_len + lv_objnamelen.
            ENDIF.
            lv_objkey_pos = lv_objkey_pos + 2.
          WHEN 'L'.
            lv_flat_key+lv_flat_len(1) = mv_language.
            lv_flat_len = lv_flat_len + 1.
            lv_objkey_pos = lv_objkey_pos + 2.
          WHEN 'C'.
            lv_flat_key+lv_flat_len(3) = sy-mandt.
            lv_flat_len = lv_flat_len + 3.
            lv_objkey_pos = lv_objkey_pos + 2.
          WHEN OTHERS.
            lv_flat_key+lv_flat_len(1) = <ls_object_table>-tobjkey+lv_objkey_pos(1).
            lv_flat_len = lv_flat_len + 1.
            lv_objkey_pos = lv_objkey_pos + 1.
        ENDCASE.
      ELSE.
        lv_flat_key+lv_flat_len(1) = <ls_object_table>-tobjkey+lv_objkey_pos(1).
        lv_flat_len = lv_flat_len + 1.
        lv_objkey_pos = lv_objkey_pos + 1.
      ENDIF.
    ENDWHILE.

*   Slice the flat key buffer across key fields to compose the WHERE clause
    lv_offset = 0.

    LOOP AT lt_key_fields ASSIGNING <ls_table_field>.
      IF lv_offset >= lv_flat_len.
        EXIT.
      ENDIF.

      lv_field_len = <ls_table_field>-leng.
      CLEAR lv_field_val.
      lv_operator = '='.

      IF lv_offset + lv_field_len <= lv_flat_len.
        lv_field_val = lv_flat_key+lv_offset(lv_field_len).
        lv_offset = lv_offset + lv_field_len.
      ELSE.
        lv_rem_len = lv_flat_len - lv_offset.
        lv_field_val = lv_flat_key+lv_offset(lv_rem_len).
        lv_offset = lv_flat_len.
        IF lv_has_wildcard = abap_true.
          lv_operator = 'LIKE'.
        ENDIF.
      ENDIF.

      IF <ls_table_field>-fieldname = 'LANGU'.
        CONTINUE.
      ENDIF.

      IF lv_operator = 'LIKE'.
*       Preserve exact lv_rem_len characters (including trailing spaces) and escape SQL LIKE wildcards
        lv_field_val+lv_rem_len(1) = '.'.
        lv_like_pattern = lv_field_val.
        lv_like_pattern = substring(
          val = lv_like_pattern
          len = strlen( lv_like_pattern ) - 1 ).
        REPLACE ALL OCCURRENCES OF '#' IN lv_like_pattern WITH '##'.
        REPLACE ALL OCCURRENCES OF '%' IN lv_like_pattern WITH '#%'.
        REPLACE ALL OCCURRENCES OF '_' IN lv_like_pattern WITH '#_'.
        CONCATENATE lv_like_pattern '%' INTO lv_like_pattern.
        lv_value128 = cl_abap_dyn_prg=>quote( lv_like_pattern ).
        lv_condition = |{ <ls_table_field>-fieldname } LIKE { lv_value128 } ESCAPE '#'|.
      ELSE.
        lv_value128 = cl_abap_dyn_prg=>quote( lv_field_val ).
        lv_condition = |{ <ls_table_field>-fieldname } = { lv_value128 }|.
      ENDIF.

      IF lv_where_statement IS INITIAL.
        lv_where_statement = lv_condition.
      ELSE.
        lv_where_statement = |{ lv_where_statement } AND { lv_condition }|.
      ENDIF.
    ENDLOOP.

    rv_where = lv_where_statement.

  ENDMETHOD.


  METHOD serialize.

    before_export( ).

    serialize_data( io_xml ).

  ENDMETHOD.


  METHOD serialize_data.

    DATA: lr_ref   TYPE REF TO data,
          lv_where TYPE string,
          lv_table TYPE string.

    FIELD-SYMBOLS: <lt_data>         TYPE STANDARD TABLE,
                   <ls_object_table> LIKE LINE OF mt_object_table.


    LOOP AT mt_object_table ASSIGNING <ls_object_table>.

      " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
      TRY.
          lv_table = cl_abap_dyn_prg=>check_table_name_str(
            val      = <ls_object_table>-tobj_name
            packages = '' ).
        CATCH cx_abap_not_a_table cx_abap_not_in_package.
          zcx_abapgit_exception=>raise( |Invalid database table { <ls_object_table>-tobj_name }| ).
      ENDTRY.

      CREATE DATA lr_ref TYPE STANDARD TABLE OF (<ls_object_table>-tobj_name).
      ASSIGN lr_ref->* TO <lt_data>.

      lv_where = get_where_clause( <ls_object_table>-tobj_name ).

      SELECT * FROM (lv_table)
        INTO TABLE <lt_data>
        WHERE (lv_where)
        ORDER BY PRIMARY KEY.

      apply_clear_logic( EXPORTING iv_table = <ls_object_table>-tobj_name
                         CHANGING  ct_data  = <lt_data> ).

      io_xml->add(
        iv_name = <ls_object_table>-tobj_name
        ig_data = <lt_data> ).

    ENDLOOP.

  ENDMETHOD.


  METHOD validate.

    DATA: lv_where   TYPE string,
          lv_primary TYPE objsl-tobj_name,
          lv_table   TYPE string,
          lr_ref     TYPE REF TO data.

    FIELD-SYMBOLS: <lt_data> TYPE STANDARD TABLE.

    lv_primary = get_primary_table( ).
    " Keep in this method: SAP CVA (check 1118) only accepts the check in the method of the dynamic SELECT
    TRY.
        lv_table = cl_abap_dyn_prg=>check_table_name_str(
          val      = lv_primary
          packages = '' ).
      CATCH cx_abap_not_a_table cx_abap_not_in_package.
        zcx_abapgit_exception=>raise( |Invalid database table { lv_primary }| ).
    ENDTRY.

    CREATE DATA lr_ref TYPE STANDARD TABLE OF (lv_primary).
    ASSIGN lr_ref->* TO <lt_data>.

    io_xml->read(
      EXPORTING
        iv_name = lv_primary
      CHANGING
        cg_data = <lt_data> ).

    IF lines( <lt_data> ) = 0.
      zcx_abapgit_exception=>raise( |Primary table { lv_primary } not found in imported container| ).
    ELSEIF lines( <lt_data> ) <> 1.
      zcx_abapgit_exception=>raise( |Primary table { lv_primary } contains more than one instance!| ).
    ENDIF.

    lv_where = get_where_clause( lv_primary ).

*  validate that max one local instance was affected by the import
    SELECT COUNT(*) FROM (lv_table) WHERE (lv_where).
    IF sy-dbcnt > 1.
      zcx_abapgit_exception=>raise( |More than one instance exists locally in primary table { lv_primary }| ).
    ENDIF.

  ENDMETHOD.
ENDCLASS.
