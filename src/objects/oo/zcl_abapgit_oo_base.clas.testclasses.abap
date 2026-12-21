CLASS ltcl_oo_base_cs_valid DEFINITION DEFERRED.
CLASS zcl_abapgit_oo_base DEFINITION LOCAL FRIENDS ltcl_oo_base_cs_valid.

CLASS ltcl_oo_base_cs_valid DEFINITION FINAL FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS.

  PRIVATE SECTION.
    METHODS:
      build_method_inc_idx_1 FOR TESTING,
      build_method_inc_idx_10 FOR TESTING,
      build_method_inc_idx_36 FOR TESTING,
      build_method_inc_idx_max FOR TESTING,
      build_method_inc_idx_0 FOR TESTING,
      build_method_inc_idx_over FOR TESTING,
      build_method_inc_len_30 FOR TESTING,
      build_method_inc_namespaced FOR TESTING,
      eval_valid_equal_ts FOR TESTING,
      eval_valid_zero_methods FOR TESTING,
      eval_invalid_stale_cm_time FOR TESTING,
      eval_invalid_stale_cu_date FOR TESTING,
      eval_invalid_cache_mismatch FOR TESTING,
      eval_invalid_missing_cs FOR TESTING,
      eval_invalid_missing_cache FOR TESTING,
      eval_invalid_missing_cm FOR TESTING,
      eval_invalid_missing_ci FOR TESTING,
      eval_invalid_bad_method_idx FOR TESTING,
      clear_preload_resets_cs FOR TESTING,

      add_std_sections
        IMPORTING
          iv_clsname TYPE seoclsname
          iv_udat    TYPE d
          iv_utime   TYPE t
          iv_skip_ci TYPE abap_bool DEFAULT abap_false
        CHANGING
          ct_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
      add_reposrc
        IMPORTING
          iv_progname TYPE progname
          iv_udat     TYPE d
          iv_utime    TYPE t
        CHANGING
          ct_reposrc  TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
      build_base_fixture
        IMPORTING
          iv_clsname  TYPE seoclsname
          iv_methods  TYPE i DEFAULT 1
          iv_cs_udat  TYPE d
          iv_cs_utime TYPE t
          iv_sec_udat TYPE d
          iv_sec_time TYPE t
        EXPORTING
          et_clas     TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt
          et_tmdir    TYPE zcl_abapgit_oo_base=>ty_tmdir_tt
          et_cache    TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt
          et_reposrc  TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt.

ENDCLASS.


CLASS ltcl_oo_base_cs_valid IMPLEMENTATION.

  METHOD add_reposrc.

    DATA ls_row TYPE zcl_abapgit_oo_base=>ty_reposrc_ts.

    ls_row-progname = iv_progname.
    ls_row-udat     = iv_udat.
    ls_row-utime    = iv_utime.
    APPEND ls_row TO ct_reposrc.

  ENDMETHOD.


  METHOD add_std_sections.

    add_reposrc(
      EXPORTING
        iv_progname = zcl_abapgit_oo_base=>build_cs_include_name( iv_clsname = iv_clsname iv_suffix = 'CU' )
        iv_udat     = iv_udat
        iv_utime    = iv_utime
      CHANGING
        ct_reposrc  = ct_reposrc ).
    add_reposrc(
      EXPORTING
        iv_progname = zcl_abapgit_oo_base=>build_cs_include_name( iv_clsname = iv_clsname iv_suffix = 'CO' )
        iv_udat     = iv_udat
        iv_utime    = iv_utime
      CHANGING
        ct_reposrc  = ct_reposrc ).
    IF iv_skip_ci = abap_false.
      add_reposrc(
        EXPORTING
          iv_progname = zcl_abapgit_oo_base=>build_cs_include_name( iv_clsname = iv_clsname iv_suffix = 'CI' )
          iv_udat     = iv_udat
          iv_utime    = iv_utime
        CHANGING
          ct_reposrc  = ct_reposrc ).
    ENDIF.

  ENDMETHOD.


  METHOD build_base_fixture.

    DATA: ls_tmdir TYPE zcl_abapgit_oo_base=>ty_tmdir_row,
          ls_cache TYPE zcl_abapgit_oo_base=>ty_cs_cache_row,
          lv_idx   TYPE i.

    CLEAR: et_clas, et_tmdir, et_cache, et_reposrc.
    APPEND iv_clsname TO et_clas.

    ls_cache-clsname            = iv_clsname.
    ls_cache-no_of_method_impls = iv_methods.
    INSERT ls_cache INTO TABLE et_cache.

    add_reposrc(
      EXPORTING
        iv_progname = zcl_abapgit_oo_base=>build_cs_include_name( iv_clsname = iv_clsname iv_suffix = 'CS' )
        iv_udat     = iv_cs_udat
        iv_utime    = iv_cs_utime
      CHANGING
        ct_reposrc  = et_reposrc ).

    add_std_sections(
      EXPORTING
        iv_clsname = iv_clsname
        iv_udat    = iv_sec_udat
        iv_utime   = iv_sec_time
      CHANGING
        ct_reposrc = et_reposrc ).

    DO iv_methods TIMES.
      lv_idx = sy-index.
      ls_tmdir-classname  = iv_clsname.
      ls_tmdir-methodindx = lv_idx.
      APPEND ls_tmdir TO et_tmdir.
      add_reposrc(
        EXPORTING
          iv_progname = zcl_abapgit_oo_base=>build_method_include_name(
            iv_clsname      = iv_clsname
            iv_method_index = lv_idx )
          iv_udat     = iv_sec_udat
          iv_utime    = iv_sec_time
        CHANGING
          ct_reposrc  = et_reposrc ).
    ENDDO.

  ENDMETHOD.


  METHOD build_method_inc_idx_1.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = 'ZCL_FOO' iv_method_index = 1 )
      exp = 'ZCL_FOO=======================CM001' ).

  ENDMETHOD.


  METHOD build_method_inc_idx_10.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = 'ZCL_FOO' iv_method_index = 10 )
      exp = 'ZCL_FOO=======================CM00A' ).

  ENDMETHOD.


  METHOD build_method_inc_idx_36.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = 'ZCL_FOO' iv_method_index = 36 )
      exp = 'ZCL_FOO=======================CM010' ).

  ENDMETHOD.


  METHOD build_method_inc_idx_max.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = 'ZCL_FOO' iv_method_index = 46655 )
      exp = 'ZCL_FOO=======================CMZZZ' ).

  ENDMETHOD.


  METHOD build_method_inc_idx_0.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = 'ZCL_FOO' iv_method_index = 0 )
      exp = '' ).

  ENDMETHOD.


  METHOD build_method_inc_idx_over.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = 'ZCL_FOO' iv_method_index = 46656 )
      exp = '' ).

  ENDMETHOD.


  METHOD build_method_inc_len_30.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name(
        iv_clsname      = 'ZCL_ABAPGIT_012345678901234567'
        iv_method_index = 2 )
      exp = 'ZCL_ABAPGIT_012345678901234567CM002' ).

  ENDMETHOD.


  METHOD build_method_inc_namespaced.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>build_method_include_name( iv_clsname = '/EMI/CL_TAX' iv_method_index = 12 )
      exp = '/EMI/CL_TAX===================CM00C' ).

  ENDMETHOD.


  METHOD eval_valid_equal_ts.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    build_base_fixture(
      EXPORTING
        iv_clsname  = '/EMI/CL_TAX'
        iv_methods  = 2
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 1 ).

  ENDMETHOD.


  METHOD eval_valid_zero_methods.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_EMPTY'
        iv_methods  = 0
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120001'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 1 ).

  ENDMETHOD.


  METHOD eval_invalid_stale_cm_time.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    FIELD-SYMBOLS <ls_rsrc> TYPE zcl_abapgit_oo_base=>ty_reposrc_ts.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_STALE_CM'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '115959'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    READ TABLE lt_reposrc ASSIGNING <ls_rsrc>
      WITH KEY progname = 'ZCL_STALE_CM==================CM001'.
    <ls_rsrc>-utime = '120001'.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_stale_cu_date.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    FIELD-SYMBOLS <ls_rsrc> TYPE zcl_abapgit_oo_base=>ty_reposrc_ts.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_STALE_CU'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '235959'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    READ TABLE lt_reposrc ASSIGNING <ls_rsrc>
      WITH KEY progname = 'ZCL_STALE_CU==================CU'.
    <ls_rsrc>-udat  = '20261202'.
    <ls_rsrc>-utime = '000000'.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_cache_mismatch.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    FIELD-SYMBOLS <ls_cache> TYPE zcl_abapgit_oo_base=>ty_cs_cache_row.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_MISMATCH'
        iv_methods  = 2
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    READ TABLE lt_cache ASSIGNING <ls_cache> WITH TABLE KEY clsname = 'ZCL_MISMATCH'.
    <ls_cache>-no_of_method_impls = 1.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_missing_cs.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_NO_CS'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    DELETE lt_reposrc WHERE progname = 'ZCL_NO_CS=====================CS'.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_missing_cache.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_NO_CACHE'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    CLEAR lt_cache.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_missing_cm.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_NO_CM'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    DELETE lt_reposrc WHERE progname = 'ZCL_NO_CM=====================CM001'.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_missing_ci.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_NO_CI'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    DELETE lt_reposrc WHERE progname = 'ZCL_NO_CI=====================CI'.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD eval_invalid_bad_method_idx.

    DATA: lt_clas    TYPE zcl_abapgit_oo_base=>ty_clsname_std_tt,
          lt_tmdir   TYPE zcl_abapgit_oo_base=>ty_tmdir_tt,
          lt_cache   TYPE zcl_abapgit_oo_base=>ty_cs_cache_tt,
          lt_reposrc TYPE zcl_abapgit_oo_base=>ty_reposrc_ts_tt,
          lt_valid   TYPE zcl_abapgit_oo_base=>ty_clsnames.

    FIELD-SYMBOLS <ls_tmdir> TYPE zcl_abapgit_oo_base=>ty_tmdir_row.

    build_base_fixture(
      EXPORTING
        iv_clsname  = 'ZCL_BAD_IDX'
        iv_methods  = 1
        iv_cs_udat  = '20261201'
        iv_cs_utime = '120000'
        iv_sec_udat = '20261201'
        iv_sec_time = '120000'
      IMPORTING
        et_clas     = lt_clas
        et_tmdir    = lt_tmdir
        et_cache    = lt_cache
        et_reposrc  = lt_reposrc ).

    READ TABLE lt_tmdir ASSIGNING <ls_tmdir> INDEX 1.
    <ls_tmdir>-methodindx = 46656.

    lt_valid = zcl_abapgit_oo_base=>evaluate_cs_valid(
      it_clas     = lt_clas
      it_tmdir    = lt_tmdir
      it_cs_cache = lt_cache
      it_reposrc  = lt_reposrc ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_valid )
      exp = 0 ).

  ENDMETHOD.


  METHOD clear_preload_resets_cs.

    DATA lv_clsname TYPE seoclsname VALUE 'ZCL_FOO'.

    zcl_abapgit_oo_base=>gv_preloaded = abap_true.
    INSERT lv_clsname INTO TABLE zcl_abapgit_oo_base=>gt_preloaded_cs_valid.

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>is_preloaded_cs_valid( lv_clsname )
      exp = abap_true ).

    zcl_abapgit_oo_base=>clear_preload( ).

    cl_abap_unit_assert=>assert_equals(
      act = zcl_abapgit_oo_base=>is_preloaded_cs_valid( lv_clsname )
      exp = abap_false ).

  ENDMETHOD.

ENDCLASS.
