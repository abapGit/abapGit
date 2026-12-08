INTERFACE lif_task_definition.

  TYPES: BEGIN OF ty_task_data,
           short_text                 TYPE hr_mcshort,
           text                       TYPE stext,
           plvar                      TYPE plvar,
           wi_text                    TYPE witext,
           method                     TYPE hrs1201,
           method_binding             TYPE hrsmtbind,
           starting_events            TYPE hrsevtab,
           starting_events_binding    TYPE hrsevbind,
           terminating_events         TYPE hrsetmtab,
           terminating_events_binding TYPE hrsevbind,
           descriptions               TYPE wstexts,
         END OF ty_task_data.

  TYPES: ty_hrs1000_tt TYPE STANDARD TABLE OF hrs1000 WITH DEFAULT KEY,
         ty_hrs1002_tt TYPE STANDARD TABLE OF hrs1002 WITH DEFAULT KEY,
         ty_hrs1200_tt TYPE STANDARD TABLE OF hrs1200 WITH DEFAULT KEY,
         ty_hrs1202_tt TYPE STANDARD TABLE OF hrs1202 WITH DEFAULT KEY,
         ty_hrs1206_tt TYPE STANDARD TABLE OF hrs1206 WITH DEFAULT KEY,
         ty_hrs1211_tt TYPE STANDARD TABLE OF hrs1211 WITH DEFAULT KEY,
         ty_hrs1213_tt TYPE STANDARD TABLE OF hrs1213 WITH DEFAULT KEY,
         ty_hrs1216_tt TYPE STANDARD TABLE OF hrs1216 WITH DEFAULT KEY,
         ty_hrs1220_tt TYPE STANDARD TABLE OF hrs1220 WITH DEFAULT KEY,
         ty_hrs1221_tt TYPE STANDARD TABLE OF hrs1221 WITH DEFAULT KEY.

  TYPES: BEGIN OF ty_extra_data,
           hrs1002 TYPE ty_hrs1002_tt,
           hrs1200 TYPE ty_hrs1200_tt,
           hrs1202 TYPE ty_hrs1202_tt,
           hrs1213 TYPE ty_hrs1213_tt,
           hrs1216 TYPE ty_hrs1216_tt,
           hrs1220 TYPE ty_hrs1220_tt,
           hrs1221 TYPE ty_hrs1221_tt,
         END OF ty_extra_data.

  TYPES: BEGIN OF ty_texts_data,
           hrs1000 TYPE ty_hrs1000_tt,
           hrs1002 TYPE ty_hrs1002_tt,
           hrs1206 TYPE ty_hrs1206_tt,
         END OF ty_texts_data.

  METHODS clear_origin_data.
  METHODS get_definition RETURNING VALUE(rs_result) TYPE ty_task_data.
  METHODS get_container RETURNING VALUE(ri_result) TYPE REF TO if_swf_cnt_container.
  METHODS get_user_container RETURNING VALUE(ri_result) TYPE REF TO if_swf_cnt_container.
  METHODS import_container IMPORTING iv_xml_string TYPE xstring
                           RAISING   zcx_abapgit_exception.
  METHODS create_task RAISING zcx_abapgit_exception.
  METHODS load_for_update RAISING zcx_abapgit_exception.
  METHODS save IMPORTING iv_package TYPE devclass OPTIONAL
               RAISING   zcx_abapgit_exception.
  METHODS save_method_binding RAISING zcx_abapgit_exception.
  METHODS change_texts RAISING zcx_abapgit_exception.
  METHODS change_wi_text RAISING zcx_abapgit_exception.
  METHODS change_method RAISING zcx_abapgit_exception.
  METHODS change_start_events RAISING zcx_abapgit_exception.
  METHODS change_terminating_events RAISING zcx_abapgit_exception.
  METHODS change_text RAISING zcx_abapgit_exception.

ENDINTERFACE.
