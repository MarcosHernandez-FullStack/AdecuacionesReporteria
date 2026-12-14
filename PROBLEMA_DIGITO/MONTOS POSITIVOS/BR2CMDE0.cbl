      *  BR2CMDE0: MODULO DATOS DE CHEQUES
      ******************************************************************
      *                                                                *
      *                  IDENTIFICATION DIVISION                       *
      *                                                                *
      ******************************************************************
       IDENTIFICATION DIVISION.
      *
       PROGRAM-ID.   BR2CMDE0.
       AUTHOR.       RICARDO CABRERA SANCHEZ.
       DATE-WRITTEN. 20/08/96.
      ******************************************************************
      *                                                                *
      *                         BR2CMDE0                               *
      *                         --------                               *
      *                                                                *
      *    OBTIENE UN NUMERO PEDIDO DE CHEQUES     (EN UNA COLA TS A   *
      *   INFORMAR) DE UNA CUENTA, ENTRE DOS FECHAS, CON UN MAXIMO DE  *
      *   500. SI EXISTEN MAS   CHEQUES   DE LOS SOLICITADOS DENTRO    *
      *   DEL RANGO PEDIDO, LO INDICA. ADMITE TAMBIEN NUMERO DE CHQ.   *
      *   A PARTIR DEL QUE LISTAR.                                     *
      *                                                                *
      *   N O T A    I M P O R T A N T E :                             *
      *                                                                *
      *         CON EL FIN DE NO ABRIR OTRO CURSOR, OTRA COLA TS Y MAS *
      *   CODIGO PARA OBTENER SOLO EL BENEFICIARIO DE LA TABLA DE DATOS*
      *   COMPLEMENTARIOS DE CHEQUES,  VOY A UTILIZAR EL CAMPO DE LIBRE*
      *   (CON LONGITUD 18) Y EL CAMPO TIMESTAMP (LONGITUD 26) PARA    *
      *   ENVIAR EL NOMBRE DEL BENEFICIARIO, ESTO OCACIONA SOLO DECLA- *
      *   RAR OTRA VARIABLE Y UN REDEFINE PARA QUE QUEDE DENTRO DE ESTOS
      *   DOS CAMPOS, POR LO QUE PARA OBTENERLO SE REQUERIRA DEL PRO-  *
      *   CESO INVERSO POR PARTE DEL PROGRAMA QUE LO LLAMA.            *
      *                                                                *
      *         LO MISMO PASA CON EL NUMERO DE RETENCION, ESTE VA A SER*
      *   ALOJADO EN EL CAMPO CHQ-USERID-CHE, PARA EXTRAER SU VALOR EN *
      *   EL PROGRAMA BG2C4950.                                        *
      *                                                                *
      ******************************************************************
      *        L O G    D E   M O D I F I C A C I O N E S              *
      ******************************************************************
      *  AUTOR   FECHA          DESCRIPCION                            *
      ******************************************************************
      *  REF.       FECHA     PGMADOR    DESCRIPCION                   *
      * -------------------------------------------------------------- *
      * 200302229 07-03-2003 E. VERA MODIFICACION DEL CURSOR PARA      *
      *                              ACCESO DE CHEQUES DE GERENCIA     *
      ******************************************************************
      ******************************************************************
      *                                                                *
      *              ENVIRONMENT DIVISION                              *
      *                                                                *
      ******************************************************************
       ENVIRONMENT DIVISION.

       CONFIGURATION SECTION.

       SOURCE-COMPUTER.
           IBM-3090.
       OBJECT-COMPUTER.
           IBM-3090.
       SPECIAL-NAMES.
      /
      ******************************************************************
      *                                                                *
      *                  DATA DIVISION                                 *
      *                                                                *
      ******************************************************************
       DATA DIVISION.
      /
      ******************************************************************
      *                                                                *
      *                  WORKING-STORAGE SECTION                       *
      *                                                                *
      ******************************************************************

       WORKING-STORAGE SECTION.

      **********  IDENTIFICADOR DE INICIO DE WORKING STORAGE  **********

       01 LT-INICIO-WS.
          05 LT-INICIO-W                    PIC X(42) VALUE
                   '*** INICIO WORKING STORAGE (BR2CMDE0) ***'.
      *
      *************  DECLARE DE LAS TABLAS DB2  ************************
           EXEC SQL
              INCLUDE SQLCA
           END-EXEC.

      *************  DCLGEN DE LA TABLA MAESTRA DE CUENTAS  ************
      *
           EXEC SQL
              INCLUDE BGGTMAE
           END-EXEC.
      /
      *************  COPY COBOL DE LA TABLA MAESTRA DE CUENTAS  ********
      *                                                                *
           EXEC SQL
              INCLUDE BGTCMAE
           END-EXEC.
      /
      *************  DCLGEN DE LA TABLA DE CHEQUES         *************
      *
           EXEC SQL
              INCLUDE BQGTCHQ
           END-EXEC.
      /
      *************  COPY COBOL DE LA TABLA DE CHEQUES          ********
      *                                                                *
           EXEC SQL
              INCLUDE BQTCCHQ
           END-EXEC.
      /
      *************  DCLGEN DE LA TABLA DE DATOS COMPLEMENTARIOS *******
      *
           EXEC SQL
              INCLUDE BQGTDCC
           END-EXEC.
      /
      *************  COPY COBOL DE LA TABLA DE DATOS COMPLEMENTARIOS ***
      *                                                                *
           EXEC SQL
              INCLUDE BQTCDCC
           END-EXEC.
      /
       01 QGECABC-01.
           COPY QGECABC.

      /*********************** SWITCHES ********************************

       01 SW-SWITCHES.
          05 SW-SELECCIONADA                   PIC X(1)   VALUE 'N'.
             88  SI-SELECCIONADA               VALUE 'S'.
             88  NO-SELECCIONADA               VALUE 'N'.

          05 SW-CORRECTO                       PIC X(1)   VALUE 'S'.
             88  CORRECTO                      VALUE 'S'.
             88  NO-CORRECTO                   VALUE 'N'.

          05 SW-OPEN-1                         PIC X(1)   VALUE 'N'.
             88  NO-OPEN-1                     VALUE 'N'.
             88  OPEN-PEN-1                    VALUE 'P'.
             88  OPEN-UMO-1                    VALUE 'U'.

          05 SW-OPEN-2                         PIC X(1)   VALUE 'N'.
             88  NO-OPEN-2                     VALUE 'N'.
             88  OPEN-PEN-2                    VALUE 'P'.
             88  OPEN-UMO-2                    VALUE 'U'.

      **********  OTRAS AREAS DE LA WORKING STORAGE SECTION  ***********
       01 W-VARIABLES.

          05 A-IND                        PIC S9(5) COMP-3 VALUE ZEROS.
          05 A-CONT                       PIC S9(5) COMP-3 VALUE ZEROS.
          05 A-CONT-CHQ                   PIC S9(5) COMP-3 VALUE ZEROS.
          05 W-MAXIMO-NUM-CHQ             PIC S9(5) COMP-3 VALUE ZEROS.
          05 W-LENGTH                     PIC S9(4) COMP   VALUE ZEROS.
          05 W-NUMCHQ                     PIC S9(9) COMP-3 VALUE ZEROS.
          05 W-WORK                       PIC S9(5) COMP-3 VALUE ZEROS.
          05 W-TOTAL-IMPORTE          PIC S9(13)V99 COMP-3 VALUE ZEROS.
          05 W-NOMBRE-TS                  PIC X(8)   VALUE SPACES.
          05 W-BENEFICIARIO.
             10 W-BENEF-18                PIC X(18).
             10 W-BENEF-26                PIC X(26).

          05 W-NUMER-RET-9                PIC 9(9).
          05 W-NUMER-RET  REDEFINES W-NUMER-RET-9.
             10 W-NUMER-4                    PIC X(4).
             10 W-NUMER-5                    PIC X(5).

      *200302229-INI
          05 W-NUMCHQ-D                   PIC S9(9)V COMP-3.
          05 W-NUMCHQ-H                   PIC S9(9)V COMP-3.
          05 W-FECHA-INI                  PIC X(10).
          05 W-FECHA-FIN                  PIC X(10).
      *200302229-FIN
          05 W-TABLA.
             10 W-TABLA-OCCURS OCCURS 100 TIMES.
                15  W-TABLA-O             PIC X(250) VALUE SPACES.

      **********  IDENTIFICADOR DE FINAL DE WORKING STORAGE  ***********

       01 LT-FINAL-WS.
          05 LT-FINAL-W                   PIC X(42) VALUE
                   '*** FINAL WORKING STORAGE  (BR2CMDE0) ***'.
      /
      ******************************************************************
      *                                                                *
      *                LINKAGE SECTION                                 *
      *                                                                *
      ******************************************************************
       LINKAGE SECTION.

       01 DFHCOMMAREA.
          COPY BGECMDE.
      /
      ******************************************************************
      *                                                                *
      *                PROCEDURE DIVISION                              *
      *                                                                *
      ******************************************************************
       PROCEDURE DIVISION.

           PERFORM 1-INICIO

           PERFORM 2-PROCESO

           PERFORM 3-FIN.

      /*****************************************************************
      *                                                                *
      *                    1-INICIO                                    *
      *                                                                *
      *    INICIALIZACION DE LAS VARABLES.                             *
      *                                                                *
      ******************************************************************
       1-INICIO.


           INITIALIZE MDE-SALIDA
                      W-VARIABLES

           MOVE  100  TO W-MAXIMO-NUM-CHQ.

      /*****************************************************************
      *                                                                *
      *                    2-PROCESO                                   *
      *                                                                *
      *       - DELETEQ DE LA COLA TS INFORMADA, POR SI YA EXISTIERA   *
      *         UNA TAREA PENDIENTE                                    *
      *       - VALIDACIONES DE LOS CAMPOS DE ENTRADA                  *
      *       - ACCESO A LA TABLA MAESTRA DE CUENTAS PARA VALIDAR      *
      *         QUE LA CUENTA EXISTE.                                  *
      *       - ACCESO A LA TABLA DE CHEQUES     QUE CORRESPONDA.      *
      *       - GRABACION DE LA COLA TS DE SALIDA.                     *
      *       - INFORMACION DE LOS CAMPOS DE SALIDA                    *
      *                                                                *
      ******************************************************************
       2-PROCESO.

           PERFORM 20-BORRAR-TS

           IF CORRECTO
              PERFORM 21-VALIDACIONES
           END-IF

           IF CORRECTO
              PERFORM 22-ACCESO-MAE
           END-IF

           IF CORRECTO

              IF MAE-IND-ESPERA = '7'
                 PERFORM 25-ACCESO-CHEQUES-CERT
              ELSE
                 PERFORM 25-ACCESO-CHEQUES-NO-CERT
              END-IF
           END-IF

           IF CORRECTO AND A-CONT-CHQ GREATER THAN ZEROS
              PERFORM 26-GRABAR-TS
           ELSE
              MOVE A-CONT-CHQ          TO MDE-NUMCHQ-DEV
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    20-BORRAR-TS                                *
      *                                                                *
      *  DELETEQ DE LA COLA TS DE SALIDA, POR SI EXISTIERA ALGUNA      *
      *  TAREA PENDIENTE.                                              *
      *                                                                *
      ******************************************************************
        20-BORRAR-TS.

           MOVE  MDE-NOMBRE-TS         TO W-NOMBRE-TS

           EXEC CICS
              DELETEQ TS
              QUEUE(W-NOMBRE-TS)
              NOHANDLE
           END-EXEC

           EVALUATE EIBRESP
              WHEN (DFHRESP(NORMAL))
              WHEN (DFHRESP(QIDERR))
                 CONTINUE
              WHEN OTHER
                 SET NO-CORRECTO       TO TRUE
                 MOVE 'BRE0021'        TO MDE-CODERR
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    21-VALIDACIONES                             *
      *                                                                *
      *      - VALIDACION DEL CODIGO CUENTA CLIENTE.                   *
      *      - VALIDACION DE LAS FECHAS INICIO Y FIN.                  *
      *      - VALIDACION DE QUE SE INFORMO EL NOMBRE DEL TS SALIDA    *
      *      - VALIDACION DEL NUMERO DE CHEQUES  SOLICITADO.           *
      *                                                                *
      ******************************************************************

       21-VALIDACIONES.

           PERFORM 211-VAL-CUENTA

           IF CORRECTO
              PERFORM 212-VAL-FECHAS
           END-IF

           IF CORRECTO
              PERFORM 213-VAL-NOMBRE-TS
           END-IF

           IF CORRECTO
              PERFORM 214-VAL-NUMCHE-PED
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    211-VAL-CUENTA                              *
      *                                                                *
      *   VALIDACION DE QUE SE HA INFORMADO EL CODIGO CUENTA CLIENTE   *
      *                                                                *
      ******************************************************************
       211-VAL-CUENTA.

           INSPECT MDE-CCC REPLACING ALL LOW-VALUES BY SPACES

           IF MDE-CCC EQUAL SPACES
              SET NO-CORRECTO           TO TRUE
              MOVE 'BRE0011'            TO MDE-CODERR
           END-IF

           IF MDE-ENTIDAD = SPACES OR
              MDE-ENTIDAD = LOW-VALUES OR
              MDE-ENTIDAD = '0000'

              MOVE 'BGE9006'      TO MDE-CODERR
              SET NO-CORRECTO     TO TRUE
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    212-VAL-FECHAS                              *
      *                                                                *
      *      - SI NO SE INFORMO FECHA DESDE, SE LE ASIGNA 01/01/0001.  *
      *      - SI NO SE INFORMO FECHA HASTA, SE LE ASIGNA 31/12/9999.  *
      *      - SE VALIDA QUE LA FECHA DESDE ES MENOR O IGUAL QUE LA    *
      *        FECHA HASTA.                                            *
      *                                                                *
      ******************************************************************
       212-VAL-FECHAS.

           INSPECT MDE-FECHA-INI REPLACING ALL LOW-VALUES BY SPACES
           INSPECT MDE-FECHA-FIN REPLACING ALL LOW-VALUES BY SPACES

           IF MDE-FECHA-INI EQUAL SPACES
              MOVE '0001-01-01'            TO MDE-FECHA-INI
           END-IF

           IF MDE-FECHA-FIN EQUAL SPACES
              MOVE '9999-12-31'            TO MDE-FECHA-FIN
           END-IF

           IF MDE-FECHA-INI GREATER MDE-FECHA-FIN
              MOVE 'BRE0012'               TO MDE-CODERR
              SET NO-CORRECTO              TO TRUE
           END-IF.
      /*****************************************************************
      *                                                                *
      *                    213-VAL-NOMBRE-TS                           *
      *                                                                *
      *        VALIDA QUE SE INFORME EL NOMBRE DE LA COLA TS DE SALIDA *
      *                                                                *
      ******************************************************************
       213-VAL-NOMBRE-TS.

           INSPECT MDE-NOMBRE-TS REPLACING ALL LOW-VALUES BY SPACES

           IF MDE-NOMBRE-TS  EQUAL SPACES
              MOVE 'BRE0013'              TO MDE-CODERR
              SET NO-CORRECTO             TO TRUE
           END-IF.
      /*****************************************************************
      *                                                                *
      *                    214-VAL-NUMCHE-PED                          *
      *                                                                *
      *     VALIDA QUE EL NUMERO DE CHEQUES     PEDIDOS SEA MAYOR QUE  *
      *     CERO, Y MENOR O IGUAL QUE EL MAXIMO NUMERO POSIBLE.        *
      *                                                                *
      ******************************************************************
       214-VAL-NUMCHE-PED.

           IF MDE-NUMCHQ-D IS NOT NUMERIC
              MOVE ZEROS TO MDE-NUMCHQ-D
           END-IF

           IF MDE-NUMCHQ-H IS NOT NUMERIC  OR  MDE-NUMCHQ-H = ZEROS
              MOVE +999999999 TO MDE-NUMCHQ-H
           END-IF

           IF MDE-NUMCHQ-PED EQUAL ZEROS
              SET NO-CORRECTO              TO TRUE
              MOVE 'BRE0058'               TO MDE-CODERR
           END-IF

           IF MDE-NUMCHQ-PED GREATER THAN W-MAXIMO-NUM-CHQ
              SET NO-CORRECTO              TO TRUE
              MOVE 'BRE0059'               TO MDE-CODERR
           END-IF

           IF MDE-NUMCHQ-PED NOT EQUAL ZEROS
              MOVE MDE-NUMCHQ-PED          TO MDE-NUMCHQ-DEV
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    22-ACCESO-MAE                               *
      *                                                                *
      *    ACCESO AL MAESTRO DE CUENTAS PARA VALIDAR LA EXISTENCIA     *
      *  DE LA CUENTA DE ENTRADA, Y LA OBTENCION DEL SUBRPODUCTO       *
      *                                                                *
      ******************************************************************
       22-ACCESO-MAE.

           INITIALIZE BGTCMAE
           MOVE MDE-CCC                 TO MAE-CCC

           EXEC SQL
                SELECT MAE_IND_ESPERA

                INTO  :MAE-IND-ESPERA

                FROM BGDTMAE
                WHERE  MAE_ENTIDAD     = :MAE-ENTIDAD      AND
                       MAE_CENTRO_ALTA = :MAE-CENTRO-ALTA  AND
                       MAE_CUENTA      = :MAE-CUENTA
           END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
              WHEN +100
      *          MOVE 'CUENTA ESPERA' TO CAA-VAR1-ERROR
                 MOVE 'BRE0016'       TO MDE-CODERR
                 SET NO-CORRECTO      TO TRUE
              WHEN OTHER
                 MOVE 'BGDTMAE'       TO MDE-CODERR
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    25-ACCESO-CHEQUES-NO-CERT                   *
      *                                                                *
      *      - DECLARE Y OPEN CURSOR DE LA TABLA DE CHEQUES CORRES-    *
      *        PONDIENTE.                                              *
      *      - BUCLE DE FETCH HASTA QUE NO EXISTAN MAS CHEQUES     DE  *
      *        LA CUENTA, O SE HAYAN ENCONTRADO EL NUMERO DE CHEQUES   *
      *        SOLICITADO MAS UNO.                                     *
      *      - CLOSE DEL CURSOR CORRESPONDIENTE.                       *
      *                                                                *
      ******************************************************************
       25-ACCESO-CHEQUES-NO-CERT.

      *IPROB-01
           IF MDE-IND-ES-ORDPAG NOT = '6'
              MOVE MDE-ENTIDAD            TO CHQ-ENTIDAD
              MOVE MDE-CENTRO-ALTA        TO CHQ-CENTRO
              MOVE MDE-CUENTA             TO CHQ-CUENTA
      *200302229-INI
              MOVE MDE-NUMCHQ-D           TO W-NUMCHQ-D
              MOVE MDE-NUMCHQ-H           TO W-NUMCHQ-H
              MOVE MDE-FECHA-INI          TO W-FECHA-INI
              MOVE MDE-FECHA-FIN          TO W-FECHA-FIN
      *200302229-FIN

                PERFORM 252-DECLARE-OPEN-CHQ
                IF CORRECTO
                  SET OPEN-UMO-1      TO TRUE
                  PERFORM 2532-FETCH-CHQ

                  EVALUATE SQLCODE
                    WHEN ZERO
      *?
      *?              EXEC SQL
      *?                  SELECT SUM(MOV_IMPORTE)
      *?                  INTO W-TOTAL-IMPORTE
      *?                  FROM BGDTUMO
      *?                  WHERE MOV_ENTIDAD     = :MOV-ENTIDAD     AND
      *?                        MOV_CENTRO_ALTA = :MOV-CENTRO-ALTA AND
      *?                        MOV_CUENTA      = :MOV-CUENTA      AND
      *?                        MOV_NUMER_MOV  >= 0
      *?
      *?                    AND MOV_NUMER_MOV  <= :MAE-NUMER-MOV
      *?                    AND MOV_IND_ANU    ¬= 'S'
      *?
      *?              END-EXEC
      *?
      *?              IF SQLCODE NOT EQUAL ZEROS
      *?                    MOVE 'BQDTMOV' TO MDE-CODERR
      *?                 PERFORM 999998-ERROR-DB2
      *?              END-IF

                      PERFORM 253-BUCLE-FETCH-CHQ
                                               UNTIL SQLCODE EQUAL +100
                        OR NO-CORRECTO

                      PERFORM 254-CLOSE-CURSOR-CHQ

                    WHEN +100
                      SET NO-CORRECTO       TO TRUE
                      MOVE 'BRE0060'        TO MDE-CODERR
                   WHEN OTHER
                      SET NO-CORRECTO       TO TRUE
                      MOVE 'BQDTCHQ' TO MDE-CODERR
                      PERFORM 999998-ERROR-DB2
                END-EVALUATE
                END-IF
           ELSE
           IF MDE-IND-ORDEN-PAGO-CORR  = 'N'

              MOVE MDE-CENTRO-ALTA        TO DCC-CENTRO
              PERFORM 252-DECLARE-OPEN-DCC-SUC
              IF CORRECTO
                 PERFORM 2532-FETCH-DCC-SUC
              END-IF
           ELSE

              PERFORM 252-DECLARE-OPEN-DCC
              IF CORRECTO
                 PERFORM 2532-FETCH-DCC
              END-IF
           END-IF

           IF CORRECTO
              EVALUATE SQLCODE
                 WHEN ZERO
                    PERFORM 253-BUCLE-FETCH-DCC UNTIL SQLCODE EQUAL +100
                       OR NO-CORRECTO

                    IF MDE-IND-ORDEN-PAGO-CORR  = 'N'
                       PERFORM 254-CLOSE-CURSOR-DCC-SUC
                    ELSE
                       PERFORM 254-CLOSE-CURSOR-DCC
                    END-IF

                 WHEN +100
                    SET NO-CORRECTO       TO TRUE
                    MOVE 'BRE0060'        TO MDE-CODERR
                 WHEN OTHER
                    MOVE 'BQDTDCC' TO MDE-CODERR
                    PERFORM 999998-ERROR-DB2
                 END-EVALUATE
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    26-ACCESO-CHEQUES-CERT                      *
      *                                                                *
      *      - DECLARE Y OPEN CURSOR DE LA TABLA DE DATOS COMPLEMENTA- *
      *        RIOS DE CHEQUES.                                        *
      *      - BUCLE DE FETCH HASTA QUE NO EXISTAN MAS DATOS COMPLEMEN-*
      *        TARIOS DE CHEQUES CON CUENTA DE ESPERA INFORMADA IGUAL  *
      *        A LA CUENTA DE ENTRADA.                                 *
      *      - CLOSE DEL CURSOR CORRESPONDIENTE.                       *
      *                                                                *
      ******************************************************************
       25-ACCESO-CHEQUES-CERT.

           MOVE MDE-ENTIDAD            TO DCC-ENTIDAD-ESPERA
           MOVE MDE-CENTRO-ALTA        TO DCC-CENTRO-ESPERA
           MOVE MDE-CUENTA             TO DCC-CUENTA-ESPERA
      *200302229-INI
           MOVE MDE-NUMCHQ-D           TO W-NUMCHQ-D
           MOVE MDE-NUMCHQ-H           TO W-NUMCHQ-H
      *200302229-FIN

           PERFORM 262-DECLARE-OPEN-DCC
           IF CORRECTO
              SET OPEN-UMO-2      TO TRUE
              PERFORM 2632-FETCH-DCC

              EVALUATE SQLCODE
                 WHEN ZERO

                    PERFORM 263-BUCLE-FETCH-DCC UNTIL SQLCODE EQUAL +100
                          OR NO-CORRECTO

                    PERFORM 264-CLOSE-CURSOR-DCC

                 WHEN +100
                    MOVE 'BRE0060'        TO MDE-CODERR
                    SET NO-CORRECTO       TO TRUE
                 WHEN OTHER
                    MOVE 'BQDTDCC' TO MDE-CODERR
                    SET NO-CORRECTO TO TRUE
                    PERFORM 999998-ERROR-DB2
              END-EVALUATE
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    252-DECLARE-OPEN-CHQ                        *
      *                                                                *
      *     DECLARE CURSOR DE LA TABLA DE CHEQUES.                     *
      *     LA OPCION ES DESCENDING PARA OBTENER LOS ULTIMOS CHEQUES.  *
      *     SE UTILIZAN COMO CAMPOS CLAVE EL CCC.                      *
      *                                                                *
      ******************************************************************
       252-DECLARE-OPEN-CHQ.

           EXEC SQL
              DECLARE CURCHQ CURSOR FOR
               SELECT CHQ_IMPORTE_PAG,
                      CHQ_FHA_VALOR_PAGO,
                      CHQ_CHEQUE,
                      CHQ_ESTADO_CHEQUE

              FROM BQDTCHQ
              WHERE CHQ_ENTIDAD        = :CHQ-ENTIDAD          AND
                    CHQ_CENTRO         = :CHQ-CENTRO           AND
                    CHQ_CUENTA         = :CHQ-CUENTA           AND
      *200302229-INI
      *             CHQ_CHEQUE         >= 0
                    CHQ_CHEQUE         >= :W-NUMCHQ-D     AND
                    CHQ_CHEQUE         <= :W-NUMCHQ-H     AND
                    CHQ_FHA_VALOR_PAGO >= :W-FECHA-INI    AND
                    CHQ_FHA_VALOR_PAGO <= :W-FECHA-FIN
      *200302229-FIN

              ORDER BY
                    CHQ_CHEQUE
           END-EXEC

           EXEC SQL
              OPEN CURCHQ
           END-EXEC

           IF SQLCODE NOT EQUAL ZEROS
              MOVE 'BQDTCHQ'         TO MDE-CODERR
              PERFORM 999998-ERROR-DB2
           END-IF.
      /*****************************************************************
      *                                                                *
      *                    252-DECLARE-OPEN-DCC                        *
      *                                                                *
      *     DECLARE CURSOR DE LA TABLA DE COMPLEMENTARIA DE CHEQUES.   *
      *     LA OPCION ES DESCENDING PARA OBTENER LOS ULTIMOS CHEQUES.  *
      *     SE UTILIZAN COMO CAMPOS CLAVE EL CCC.                      *
      *                                                                *
      ******************************************************************
       252-DECLARE-OPEN-DCC.

           EXEC SQL
              DECLARE CURDCC2 CURSOR FOR
               SELECT DCC_ENTIDAD,
                      DCC_CENTRO,
                      DCC_CUENTA,
                      DCC_CHEQUE,
                      DCC_BENEFICIARIO,
                      DCC_NUMER_RET

              FROM BQDTDCC
              WHERE DCC_ENTIDAD        < '9999'                AND
                    DCC_ENTIDAD        > '0000'                AND
                    DCC_CENTRO         < '9999'                AND
                    DCC_CENTRO         > '0000'                AND
                    DCC_CUENTA        <> '          '          AND
                    DCC_CLASE_CHEQUE   = '6'                   AND
                    DCC_CORRESPONSAL  <> '                    ' AND
      *             DCC_CORRESPONSAL  <> 'BANCO CONTINENTAL'
                    DCC_CORRESPONSAL  <> 'BBVA'

              ORDER BY
                    DCC_CHEQUE
           END-EXEC

           EXEC SQL
              OPEN CURDCC2
           END-EXEC

           IF SQLCODE NOT EQUAL ZEROS
              MOVE 'BQDTDCC'         TO MDE-CODERR
              PERFORM 999998-ERROR-DB2
           END-IF.
      /*****************************************************************
      *                                                                *
      *              252-DECLARE-OPEN-DCC-SUC                          *
      *                                                                *
      *     DECLARE CURSOR DE LA TABLA DE COMPLEMENTARIA DE CHEQUES.   *
      *     LA OPCION ES DESCENDING PARA OBTENER LOS ULTIMOS CHEQUES.  *
      *     SE UTILIZAN COMO CAMPOS CLAVE EL CCC.                      *
      *                                                                *
      ******************************************************************
       252-DECLARE-OPEN-DCC-SUC.

           EXEC SQL
              DECLARE CURDCC3 CURSOR FOR
               SELECT DCC_ENTIDAD,
                      DCC_CUENTA,
                      DCC_CHEQUE,
                      DCC_BENEFICIARIO,
                      DCC_NUMER_RET

              FROM BQDTDCC
              WHERE (DCC_OFICINA_DEST   = :DCC-CENTRO           OR
                     DCC_CENTRO_EMISOR  = :DCC-CENTRO)          AND
                     DCC_ENTIDAD        < '9999'                AND
                     DCC_ENTIDAD        > '0000'                AND
                     DCC_CENTRO         < '9999'                AND
                     DCC_CENTRO         > '0000'                AND
                     DCC_CUENTA        <> '          '          AND
                     DCC_CLASE_CHEQUE   = '6'

              ORDER BY
                    DCC_CHEQUE
           END-EXEC

           EXEC SQL
              OPEN CURDCC3
           END-EXEC

           IF SQLCODE NOT EQUAL ZEROS
              MOVE 'BQDTDCC'         TO MDE-CODERR
              PERFORM 999998-ERROR-DB2
           END-IF.
      /*****************************************************************
      *                                                                *
      *                    262-DECLARE-OPEN-DCC                        *
      *                                                                *
      *     DECLARE CURSOR DE LA TABLA DE CHEQUES.                     *
      *     LA OPCION ES DESCENDING PARA OBTENER LOS ULTIMOS CHEQUES.  *
      *     SE UTILIZAN COMO CAMPOS CLAVE EL CCC.                      *
      *                                                                *
      ******************************************************************
       262-DECLARE-OPEN-DCC.

           EXEC SQL
              DECLARE CURDCC CURSOR FOR
               SELECT DCC_ENTIDAD,
                      DCC_CENTRO,
                      DCC_CUENTA,
                      DCC_CHEQUE,
                      DCC_BENEFICIARIO,
                      DCC_NUMER_RET,
                      DCC_NUMCLI_COMP

              FROM BQDTDCC
              WHERE DCC_ENTIDAD_ESPERA = :DCC-ENTIDAD-ESPERA   AND
                    DCC_CENTRO_ESPERA  = :DCC-CENTRO-ESPERA    AND
                    DCC_CUENTA_ESPERA  = :DCC-CUENTA-ESPERA
      *200302229-INI
              AND   DCC_CHEQUE        >=  :W-NUMCHQ-D
              AND   DCC_CHEQUE        <=  :W-NUMCHQ-H
      *200302229-FIN

              ORDER BY
                    DCC_CUENTA, DCC_CHEQUE
           END-EXEC

           EXEC SQL
              OPEN CURDCC
           END-EXEC

           IF SQLCODE NOT EQUAL ZEROS
              MOVE 'BQDTDCC'         TO MDE-CODERR
              PERFORM 999998-ERROR-DB2
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    253-BUCLE-FETCH                             *
      *                                                                *
      *       - FETCH DE LA TABLA CORRESPONDIENTE                      *
      ******************************************************************
       253-BUCLE-FETCH-CHQ.

      *?   IF MOV-IND-ANU NOT EQUAL 'S'
              SET NO-SELECCIONADA TO TRUE
      *200302229-INI
      *       IF CHQ-CHEQUE  >= MDE-NUMCHQ-D AND
      *          CHQ-CHEQUE <= MDE-NUMCHQ-H AND
      *          CHQ-FHA-VALOR-PAGO >=    MDE-FECHA-INI AND
      *          CHQ-FHA-VALOR-PAGO <=    MDE-FECHA-FIN
      *200302229-FIN

                 IF SQLCODE EQUAL ZEROS

                    PERFORM 2531-ACCESO-DCC
                    IF MDE-CODERR  = SPACES OR LOW-VALUES

                         MOVE DCC-BENEFICIARIO      TO W-BENEFICIARIO
                         MOVE DCC-NUMER-RET         TO W-NUMER-RET-9
                    ELSE
                         MOVE SPACES   TO W-BENEFICIARIO
                                          MDE-CODERR
                         MOVE ZEROS    TO W-NUMER-RET-9
                    END-IF
                 END-IF

                 MOVE W-BENEF-18            TO CHQ-LIBRES
                 MOVE W-BENEF-26            TO CHQ-TIMEST-CHE
                 MOVE W-NUMER-5             TO CHQ-USERID-CHE

                 SET SI-SELECCIONADA TO TRUE
      *200302229-INI
      *       END-IF
      *200302229-FIN

              IF CORRECTO
                 IF SI-SELECCIONADA

                    ADD +1                  TO A-CONT
                                               A-CONT-CHQ
                    IF A-CONT EQUAL (W-MAXIMO-NUM-CHQ + 1)
                       MOVE +1              TO A-CONT
                    END-IF
                    MOVE BQTCCHQ            TO W-TABLA-O(A-CONT)
      *?         ELSE
      *?            ADD MOV-IMPORTE         TO MDE-SALDO-ANTERIOR
                 END-IF

                 PERFORM 2532-FETCH-CHQ

                 EVALUATE SQLCODE
                    WHEN ZEROS
                      CONTINUE

                    WHEN +100
                      CONTINUE

                    WHEN OTHER
                      MOVE 'BGDTPEN-CHQ'        TO MDE-CODERR
                      PERFORM 999998-ERROR-DB2
                      MOVE 'BRE0061'            TO MDE-CODERR

                 END-EVALUATE
              END-IF.

      /*****************************************************************
      *                                                                *
      *                    253-BUCLE-FETCH-DCC                         *
      *                                                                *
      *       - FETCH DE LA TABLA CORRESPONDIENTE                      *
      ******************************************************************
       253-BUCLE-FETCH-DCC.

             SET NO-SELECCIONADA TO TRUE
             IF DCC-CHEQUE  >= MDE-NUMCHQ-D AND
                DCC-CHEQUE <= MDE-NUMCHQ-H

                IF SQLCODE EQUAL ZEROS

                   PERFORM 2531-ACCESO-CHQ
                   IF MDE-CODERR = SPACES OR LOW-VALUES

                        MOVE DCC-BENEFICIARIO      TO W-BENEFICIARIO
                        MOVE DCC-NUMER-RET         TO W-NUMER-RET-9
                   ELSE
                        MOVE SPACES   TO W-BENEFICIARIO
                                         MDE-CODERR
                        MOVE ZEROS    TO W-NUMER-RET-9
                   END-IF
                END-IF

                MOVE W-BENEF-18            TO CHQ-LIBRES
                MOVE W-BENEF-26            TO CHQ-TIMEST-CHE
                MOVE W-NUMER-5             TO CHQ-USERID-CHE

                SET SI-SELECCIONADA TO TRUE
             END-IF

             IF SI-SELECCIONADA

                ADD +1                  TO A-CONT
                                           A-CONT-CHQ
                IF A-CONT EQUAL (W-MAXIMO-NUM-CHQ + 1)
                   MOVE +1              TO A-CONT
                END-IF
                MOVE BQTCCHQ            TO W-TABLA-O(A-CONT)
              END-IF

           IF MDE-IND-ORDEN-PAGO-CORR  = 'N'
               PERFORM 2532-FETCH-DCC-SUC
           ELSE
               PERFORM 2532-FETCH-DCC
           END-IF

           EVALUATE SQLCODE
              WHEN ZEROS
                CONTINUE

              WHEN +100
                CONTINUE

              WHEN OTHER
                MOVE 'BGDTPEN-DCC'        TO MDE-CODERR
                PERFORM 999998-ERROR-DB2
                MOVE 'BRE0061'            TO MDE-CODERR

           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    263-BUCLE-FETCH-DCC                         *
      *                                                                *
      *       - FETCH DE LA TABLA CORRESPONDIENTE                      *
      ******************************************************************
        263-BUCLE-FETCH-DCC.

           SET NO-SELECCIONADA TO TRUE

           PERFORM 2631-ACCESO-CHQ

      *200302229-INI
      *    IF CHQ-CHEQUE  >= MDE-NUMCHQ-D AND
      *       CHQ-CHEQUE <= MDE-NUMCHQ-H AND
           IF
      *200302229-FIN
              CHQ-FHA-VALOR-PAGO >=    MDE-FECHA-INI AND
              CHQ-FHA-VALOR-PAGO <=    MDE-FECHA-FIN

              STRING CHQ-CENTRO '-' CHQ-CUENTA ' ' DCC-NUMCLI-COMP(1:2)
                '-' DCC-NUMCLI-COMP(3:2) '-' DCC-NUMCLI-COMP(5:4)
                DELIMITED BY SIZE INTO W-BENEFICIARIO

              MOVE W-BENEF-18            TO CHQ-LIBRES
              MOVE W-BENEF-26            TO CHQ-TIMEST-CHE
              MOVE DCC-NUMER-RET         TO W-NUMER-RET-9
              MOVE W-NUMER-5             TO CHQ-USERID-CHE

              SET SI-SELECCIONADA TO TRUE
           END-IF

           IF SI-SELECCIONADA

              ADD +1                  TO A-CONT
                                         A-CONT-CHQ
              IF A-CONT EQUAL (W-MAXIMO-NUM-CHQ + 1)
                 MOVE +1              TO A-CONT
              END-IF
              MOVE BQTCCHQ            TO W-TABLA-O(A-CONT)
           END-IF

           PERFORM 2632-FETCH-DCC

           EVALUATE SQLCODE
              WHEN ZEROS
                CONTINUE

              WHEN +100
                CONTINUE

              WHEN OTHER
                MOVE 'BGDTPEN-DCC'        TO MDE-CODERR
                PERFORM 999998-ERROR-DB2
                MOVE 'BRE0061'            TO MDE-CODERR

           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    2531-ACCESO-DCC                             *
      *                                                                *
      *       - ACCESO A LA TABLA DE DATOS COMPLEMENTARIOS DE CHEQUES  *
      * PARA OBTENER EL BENEFICIARIO                                   *
      *                                                                *
      ******************************************************************
       2531-ACCESO-DCC.

           INITIALIZE BQTCDCC
           MOVE CHQ-CLAVE               TO DCC-CLAVE

           EXEC SQL
                SELECT DCC_BENEFICIARIO,
                       DCC_NUMER_RET

                INTO  :DCC-BENEFICIARIO,
                      :DCC-NUMER-RET

                FROM BQDTDCC
                WHERE  DCC_ENTIDAD     = :DCC-ENTIDAD      AND
                       DCC_CENTRO      = :DCC-CENTRO       AND
                       DCC_CUENTA      = :DCC-CUENTA       AND
                       DCC_CHEQUE      = :DCC-CHEQUE
           END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
              WHEN +100
      *          MOVE 'DATOS COMP. CHQ' TO CAA-VAR1-ERROR
                 MOVE 'BRE0016'         TO MDE-CODERR
              WHEN OTHER
                 MOVE 'BQDTDCC'      TO MDE-CODERR
                 SET NO-CORRECTO     TO TRUE
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    2531-ACCESO-CHQ                             *
      *                                                                *
      *       - ACCESO A LA TABLA DE CHEQUES PARA OBTENER  DE CHEQUES  *
      * PARA OBTENER EL BENEFICIARIO                                   *
      *                                                                *
      ******************************************************************
       2531-ACCESO-CHQ.

           INITIALIZE BQTCCHQ
           MOVE DCC-CLAVE               TO CHQ-CLAVE

           EXEC SQL
                SELECT CHQ_IMPORTE_PAG,
                       CHQ_FHA_VALOR_PAGO,
                       CHQ_ESTADO_CHEQUE

                INTO  :CHQ-IMPORTE-PAG,
                      :CHQ-FHA-VALOR-PAGO,
                      :CHQ-ESTADO-CHEQUE
                FROM BQDTCHQ
                WHERE  CHQ_ENTIDAD     = :DCC-ENTIDAD      AND
                       CHQ_CENTRO      = :DCC-CENTRO       AND
                       CHQ_CUENTA      = :DCC-CUENTA       AND
                       CHQ_CHEQUE      = :DCC-CHEQUE
           END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
              WHEN +100
      *          MOVE 'DATOS T.CHEQUES' TO CAA-VAR1-ERROR
                 MOVE 'BRE0016'         TO MDE-CODERR
              WHEN OTHER
                 SET NO-CORRECTO     TO TRUE
                 MOVE 'BQDTCHQ'      TO MDE-CODERR
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    2631-ACCESO-CHQ                             *
      *                                                                *
      *       - ACCESO A LA TABLA DE CHEQUES PARA OBTENER LA FECHA DE  *
      * EMISION ,IMPORTE Y ESTADO DEL CHEQUE.                          *
      *                                                                *
      ******************************************************************
       2631-ACCESO-CHQ.

           INITIALIZE BQTCCHQ
           MOVE DCC-CLAVE               TO CHQ-CLAVE

           EXEC SQL
               SELECT CHQ_IMPORTE_PAG,
                      CHQ_FHA_VALOR_PAGO,
                      CHQ_ESTADO_CHEQUE

               INTO  :CHQ-IMPORTE-PAG,
                     :CHQ-FHA-VALOR-PAGO,
                     :CHQ-ESTADO-CHEQUE

               FROM BQDTCHQ
               WHERE CHQ_ENTIDAD        = :CHQ-ENTIDAD          AND
                     CHQ_CENTRO         = :CHQ-CENTRO           AND
                     CHQ_CUENTA         = :CHQ-CUENTA           AND
                     CHQ_CHEQUE         = :CHQ-CHEQUE
           END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
              WHEN +100
      *          MOVE 'CHEQUE'       TO CAA-VAR1-ERROR
                 MOVE 'BRE0016'      TO MDE-CODERR
              WHEN OTHER
                 MOVE 'BQDTCHQ'      TO MDE-CODERR
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    2532-FETCH-CHQ                              *
      *                                                                *
      *       - FETCH DE LA TABLA DE ULTIMOS CHEQUES                   *
      *                                                                *
      ******************************************************************
       2532-FETCH-CHQ.

           EXEC SQL
                FETCH  CURCHQ
                INTO :CHQ-IMPORTE-PAG,
                     :CHQ-FHA-VALOR-PAGO,
                     :CHQ-CHEQUE,
                     :CHQ-ESTADO-CHEQUE

           END-EXEC.
      /*****************************************************************
      *                                                                *
      *                    2532-FETCH-DCC                              *
      *                                                                *
      *       - FETCH DE LA TABLA DE ULTIMOS CHEQUES                   *
      *                                                                *
      ******************************************************************
       2532-FETCH-DCC.

           EXEC SQL
                FETCH  CURDCC2
                INTO :DCC-ENTIDAD,
                     :DCC-CENTRO,
                     :DCC-CUENTA,
                     :DCC-CHEQUE,
                     :DCC-BENEFICIARIO,
                     :DCC-NUMER-RET

           END-EXEC.
      /*****************************************************************
      *                                                                *
      *                    2532-FETCH-DCC-SUC                          *
      *                                                                *
      *       - FETCH DE LA TABLA DE ULTIMOS CHEQUES                   *
      *                                                                *
      ******************************************************************
       2532-FETCH-DCC-SUC.

           EXEC SQL
                FETCH  CURDCC3
                INTO :DCC-ENTIDAD,
                     :DCC-CUENTA,
                     :DCC-CHEQUE,
                     :DCC-BENEFICIARIO,
                     :DCC-NUMER-RET

           END-EXEC.
      /*****************************************************************
      *                                                                *
      *                    2632-FETCH-DCC                              *
      *                                                                *
      *       - FETCH DE LA TABLA DE ULTIMOS CHEQUES                   *
      *                                                                *
      ******************************************************************
       2632-FETCH-DCC.

           EXEC SQL
                FETCH  CURDCC
                INTO :DCC-ENTIDAD,
                     :DCC-CENTRO,
                     :DCC-CUENTA,
                     :DCC-CHEQUE,
                     :DCC-BENEFICIARIO,
                     :DCC-NUMER-RET,
                     :DCC-NUMCLI-COMP

           END-EXEC.
      /*****************************************************************
      *                                                                *
      *                    254-CLOSE-CURSOR-CHQ                        *
      *                                                                *
      *    CLOSE DEL CURSOR CORRESPONDIENTE                            *
      *                                                                *
      ******************************************************************
       254-CLOSE-CURSOR-CHQ.

              EXEC SQL
                 CLOSE CURCHQ
              END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 SET NO-OPEN-1 TO TRUE
              WHEN OTHER
                 MOVE 'BQDTCHQ' TO MDE-CODERR
                 SET NO-CORRECTO     TO TRUE
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    254-CLOSE-CURSOR-DCC                        *
      *                                                                *
      *    CLOSE DEL CURSOR CORRESPONDIENTE                            *
      *                                                                *
      ******************************************************************
       254-CLOSE-CURSOR-DCC.

           EXEC SQL
                CLOSE CURDCC2
           END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 SET NO-OPEN-1 TO TRUE
              WHEN OTHER
                 SET NO-CORRECTO  TO TRUE
                 MOVE 'BQDTDCC'   TO MDE-CODERR
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    254-CLOSE-CURSOR-DCC-SUC                    *
      *                                                                *
      *    CLOSE DEL CURSOR CORRESPONDIENTE                            *
      *                                                                *
      ******************************************************************
       254-CLOSE-CURSOR-DCC-SUC.

              EXEC SQL
                 CLOSE CURDCC3
              END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 SET NO-OPEN-1 TO TRUE
              WHEN OTHER
                 SET NO-CORRECTO  TO TRUE
                 MOVE 'BQDTDCC' TO MDE-CODERR
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    264-CLOSE-CURSOR-DCC                        *
      *                                                                *
      *    CLOSE DEL CURSOR CORRESPONDIENTE                            *
      *                                                                *
      ******************************************************************
       264-CLOSE-CURSOR-DCC.

              EXEC SQL
                 CLOSE CURDCC
              END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 SET NO-OPEN-2 TO TRUE
              WHEN OTHER
                 SET NO-CORRECTO  TO TRUE
                 MOVE 'BQDTDCC' TO MDE-CODERR
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.

      /*****************************************************************
      *                                                                *
      *                    26-GRABAR-TS                                *
      *                                                                *
      ******************************************************************
       26-GRABAR-TS.

           IF MDE-NUMCHQ-PED >= A-CONT-CHQ

              SET MDE-88-IND-MASCHQ-NO  TO TRUE
              MOVE 0              TO A-IND
           ELSE

              SET MDE-88-IND-MASCHQ-SI  TO TRUE
              IF A-CONT-CHQ > W-MAXIMO-NUM-CHQ

                 SUBTRACT MDE-NUMCHQ-PED  FROM A-CONT-CHQ GIVING W-WORK
                 DIVIDE W-WORK BY W-MAXIMO-NUM-CHQ
                    GIVING W-WORK REMAINDER A-IND
              ELSE

                 SUBTRACT MDE-NUMCHQ-PED FROM A-CONT-CHQ GIVING A-IND
              END-IF
           END-IF

           IF A-IND = 0

              MOVE W-TABLA-O(1)          TO BQTCCHQ
           ELSE

              MOVE W-TABLA-O(A-IND)      TO BQTCCHQ
           END-IF

           ADD +1              TO A-IND

           INITIALIZE BQTCCHQ
           MOVE LENGTH OF BQTCCHQ       TO W-LENGTH

           IF A-CONT-CHQ < MDE-NUMCHQ-PED

              MOVE A-CONT-CHQ    TO MDE-NUMCHQ-DEV
           ELSE

              MOVE MDE-NUMCHQ-PED     TO MDE-NUMCHQ-DEV
           END-IF

           PERFORM MDE-NUMCHQ-DEV TIMES
               MOVE W-TABLA-O(A-IND)    TO BQTCCHQ
               PERFORM 261-WRITEQ
               IF A-IND EQUAL (W-MAXIMO-NUM-CHQ + 1)
                  MOVE +1               TO A-IND
               END-IF
           END-PERFORM.

      /*****************************************************************
      *                                                                *
      *                    261-WRITEQ                                  *
      *                                                                *
      *      GRABACION DE LA COLA TS DE SALIDA                         *
      *                                                                *
      ******************************************************************
       261-WRITEQ.

           EXEC CICS
              WRITEQ TS
                 QUEUE (W-NOMBRE-TS)
                 FROM (BQTCCHQ)
                 LENGTH (W-LENGTH)
                 NOHANDLE
           END-EXEC

           IF EIBRESP = DFHRESP(NORMAL)
              ADD +1              TO A-IND
           ELSE
              MOVE 'BRE0021'      TO MDE-CODERR
              SET NO-CORRECTO     TO TRUE
           END-IF.

      /*****************************************************************
      *                                                                *
      *                    3-FIN                                       *
      *                                                                *
      ******************************************************************
       3-FIN.

           IF OPEN-PEN-1 OR OPEN-UMO-1
              PERFORM 254-CLOSE-CURSOR-CHQ
           END-IF

           IF OPEN-PEN-2 OR OPEN-UMO-2
              PERFORM 264-CLOSE-CURSOR-DCC
           END-IF

           EXEC CICS
              RETURN
           END-EXEC.

      /*****************************************************************
      *                                                                *
      *               999998-ERROR-DB2                                 *
      *                                                                *
      *   EN CASO DE ERROR DB2  NO CONTROLADO, SE LLAMA A QG1CABC      *
      *                                                                *
      ******************************************************************

       999998-ERROR-DB2.

           INITIALIZE         QGECABC
           MOVE 'S'           TO ABC-ABEND
           MOVE 'BR2CMDE0'    TO ABC-PROGRAMA
           MOVE MDE-CODERR    TO ABC-OBJETO-ERROR
           MOVE SQLCODE       TO ABC-SQLCODE
           MOVE SQLERRM       TO ABC-SQLERRM

           EXEC CICS
              LINK PROGRAM('QG1CABC')
              COMMAREA(QGECABC)
           END-EXEC.
      /
