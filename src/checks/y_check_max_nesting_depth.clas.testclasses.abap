CLASS local_test_class DEFINITION INHERITING FROM y_unit_test_base FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PROTECTED SECTION.
    METHODS get_cut REDEFINITION.
    METHODS get_code_with_issue REDEFINITION.
    METHODS get_code_without_issue REDEFINITION.
    METHODS get_code_with_exemption REDEFINITION.
ENDCLASS.

CLASS local_test_class IMPLEMENTATION.

  METHOD get_cut.
    result ?= NEW y_check_max_nesting_depth( ).
  ENDMETHOD.

  METHOD get_code_with_issue.
    result = VALUE #(
      ( 'REPORT ut_test.' )
      ( 'START-OF-SELECTION.' )

      ( 'DATA val_a TYPE i VALUE 1.' )
      ( 'DATA val_b TYPE i VALUE 2.' )
      ( 'DATA itab TYPE STANDARD TABLE OF i.' )

      ( 'IF val_a = 1.' )
      ( ' val_b = 2.' )
      ( ' LOOP AT itab INTO DATA(line).' )
      ( '  AT FIRST.' )
      ( '  ENDAT.' )
      ( '  CASE line.' )
      ( '   WHEN 0.' )
      ( '     IF sy-tabix = 1.' )
      ( '       IF val_b <> 1.' )
      ( '         val_b = 3.' )
      ( '       ENDIF.' )
      ( '     ENDIF.' )
      ( '  ENDCASE.' )
      ( ' ENDLOOP.' )
      ( 'ENDIF.' )
    ).
  ENDMETHOD.

  METHOD get_code_without_issue.
    result = VALUE #(
      ( 'REPORT ut_test.' )
      ( 'START-OF-SELECTION.' )

      ( 'DATA val_a TYPE i VALUE 1.' )
      ( 'DATA val_b TYPE i VALUE 2.' )
      ( 'IF val_a = 1.' )
      ( ' val_b = 2.' )
      ( 'ENDIF.' )
    ).
  ENDMETHOD.

  METHOD get_code_with_exemption.
    result = VALUE #(
      ( 'REPORT ut_test.' )
      ( 'START-OF-SELECTION.' )

      ( 'DATA val_a TYPE i VALUE 1.' )
      ( 'DATA val_b TYPE i VALUE 2.' )
      ( 'DATA itab TYPE STANDARD TABLE OF i.' )

      ( 'IF val_a = 1.' )
      ( ' val_b = 2.' )
      ( ' LOOP AT itab INTO DATA(line).' )
      ( '  AT FIRST.' )
      ( '  ENDAT.' )
      ( '  CASE line.' )
      ( '   WHEN 0.' )
      ( '     IF sy-tabix = 1.' )
      ( '       IF val_b <> 1.' )
      ( '         val_b = 3.' )
      ( '       ENDIF.' )
      ( '     ENDIF.' )
      ( '  ENDCASE.' )
      ( ' ENDLOOP.' )
      ( 'ENDIF. "#EC CI_NESTING' )
    ).
  ENDMETHOD.

ENDCLASS.


CLASS ltc_macro DEFINITION INHERITING FROM local_test_class FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PROTECTED SECTION.
    METHODS get_code_without_issue REDEFINITION.
ENDCLASS.

CLASS ltc_macro IMPLEMENTATION.

  METHOD get_code_without_issue.
    result = VALUE #(
      ( 'REPORT ut_test.' )

      ( ' DEFINE example. ' )
      ( '   IF &1 = &2. ' )
      ( '   ENDIF. ' )
      ( ' END-OF-DEFINITION.' )

      ( ' START-OF-SELECTION.' )
      ( '   DATA val_a TYPE i VALUE 1.' )
      ( '   DATA val_b TYPE i VALUE 2.' )
      ( '   DATA itab TYPE STANDARD TABLE OF i.' )

      ( '   IF val_a = 1.' )
      ( '     val_b = 2.' )
      ( '     LOOP AT itab INTO DATA(line).' )
      ( '       AT FIRST.' )
      ( '       ENDAT.' )
      ( '       CASE line.' )
      ( '         WHEN 0.' )
      ( '           IF sy-tabix = 1.' )
      ( '             example sy-uname sy-sysid.' )
      ( '           ENDIF.' )
      ( '       ENDCASE.' )
      ( '     ENDLOOP.' )
      ( '   ENDIF.' )
    ).
  ENDMETHOD.

ENDCLASS.


CLASS ltc_sql_case DEFINITION INHERITING FROM local_test_class FOR TESTING RISK LEVEL HARMLESS DURATION SHORT.
  PROTECTED SECTION.
    METHODS get_code_without_issue REDEFINITION.
ENDCLASS.

CLASS ltc_sql_case IMPLEMENTATION.

  METHOD get_code_without_issue.
    result = VALUE #(
      ( 'REPORT ut_test.' )
      ( 'START-OF-SELECTION.' )

      ( 'SELECT FROM mara' )
      ( '  FIELDS matnr,' )
      ( '         CASE mtart WHEN ''QBMI'' THEN ''X'' END AS f1,' )
      ( '         CASE mtart WHEN ''QBMU'' THEN ''X'' END AS f2,' )
      ( '         CASE mtart WHEN ''QFHM'' THEN ''X'' END AS f3,' )
      ( '         CASE mtart WHEN ''QPRO'' THEN ''X'' END AS f4,' )
      ( '         CASE mtart WHEN ''QBMV'' THEN ''X'' END AS f5,' )
      ( '         CASE mtart WHEN ''QBMW'' THEN ''X'' END AS f6' )
      ( '  WHERE matnr = ''4711''' )
      ( '  INTO TABLE @DATA(tmara).' )
      ( 'IF sy-subrc IS INITIAL.' )
      ( '  sy-tvar0 = lines( tmara ).' )
      ( 'ENDIF.' )
    ).
  ENDMETHOD.

ENDCLASS.
