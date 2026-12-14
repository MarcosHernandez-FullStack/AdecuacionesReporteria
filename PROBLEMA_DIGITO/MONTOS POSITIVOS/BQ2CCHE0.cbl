      *  BQ2CCHE0  MODULO DE PAGO DE CHEQUES                           *
      ******************************************************************
      *                  IDENTIFICATION DIVISION                       *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID.   BQ2CCHE0.
       AUTHOR.       VERD:BBV-PROBURSA MEXICO.
       DATE-WRITTEN. JUL/AGO 1996.
      ******************************************************************
      *                  BQ2CCHE0                                      *
      *                  --------                                      *
      *       ESTE PROGRAMA, A PARTIR DE LA COMMAREA DE MODULOS DE CON-*
      *   TROL DE CHEQUE, ACTUALIZARA LA TABLA BQDTTLN Y LA BQDTCHQ    *
      *   DEPENDIENDO DEL CAMPO OPCION DE LA COMMAREA Y SEGUN LAS      *
      *   SIGUIENTES CONDICIONES:                                      *
      *    * OPCION '0'                                                *
      *         - DEVOLVER EL ESTADO DEL CHEQUE EN CHE-ESTADO-ANT      *
      *    * OPCIONES '1', '2', '3', '4', '8', '9', 'A' O 'B'          *
      *         - DEVOLVER ERROR EN CASO DE QUE EL ESTADO DEL CHEQUE   *
      *           SEA INCOMPATIBLE CON LA OPCION.                      *
      *         - EN CASO DE OPCION '1' GRABAR ESTADO(CHEQUE) A '4'.   *
      *         - EN CASO DE OPCION '2' GRABAR ESTADO(CHEQUE) A '3'.   *
      *         - EN CASO DE OPCION '8' GRABAR ESTADO(CHEQUE) A '9'.   *
      *         - EN CASO DE OPCION '9' GRABAR ESTADO(CHEQUE) A 'A'.   *
      *         - EN CASO DE OPCION 'A' GRABAR ESTADO(CHEQUE) A 'B'.   *
      *         - EN CASO DE OPCION 'B' GRABAR ESTADO(CHEQUE) A 'C'.   *
      *         - ACTUALIZAR TABLA BQDTCHQ INSERTANDO UNA FILA ( SI    *
      *           LA OPCION ES 'A' O 'B' SE ACTUALIZA)                 *
      *         - COMPROBAR MEDIANTE TABLA BQDTCTL QUE NO SE HA LLEGA- *
      *           DO AL MINIMO AUTOMATICO PARA PEDIR OTRO TALONARIO;   *
      *           (EN CASO DE OPCION DISTINTA DE 'A' Y 'B')            *
      *           EN CASO AFIRMATIVO, SE LLAMARA A BG2CPET PARA QUE    *
      *           ESE MODULO DE DE ALTA OTRO TALONARIO, ACTUALIZANDO   *
      *           TAMBIEN LA TABLA BQDTTLN Y LA COMMAREA.              *
      *    * OPCION '5'                                                *
      *         - GRABAR EL ESTADO DEL CHEQUE A '0' EN CASO DE QUE     *
      *           SEA UN CHEQUE PAGADO (ESTE EN ' ','3','4','5','6','8'*
      *    * OPCION '7'                                                *
      *         - PONER EL CHEQUE A '0'.                               *
      *         - SI EL TALONARIO ES DE EFECTOS A NUESTRO CARGO EL     *
      *           ESTADO DEL TALONARIO SE ACTUALIZA A 'EN OFICINA' EN  *
      *           LUGAR DE 'ENTREGADO AL CLIENTE'                      *
      *    * OPCION '8'                                                *
      *         - PONER EL CHEQUE A '9'.                               *
      *    * OPCION '9'                                                *
      *         - PONER EL CHEQUE A 'A'.                               *
      *    * OPCION 'A'                                                *
      *         - PONER EL CHEQUE A 'B'.                               *
      *    * OPCION 'B'                                                *
      *         - PONER EL CHEQUE A 'C'.                               *
      *    * OTRA OPCION IMPLICA DEVOLVER ERROR                        *
      *  NOTA:                                                         *
      *  - EN CUALQUIER OPCION SE COMPROBARA LA EXISTENCIA DEL NUMERO  *
      *    DE CHEQUE EN BQDTTLN PARA LA CUENTA DADA.                   *
      *  FICHEROS / TABLAS / AREAS                                     *
      *  -------------------------                                     *
      *    NOMBRE         E/S             DESCRIPCION                  *
      *   ---------      -----  -----------------------------------    *
      *    BQDTTLN        E/S    TABLA DE TALONARIOS                   *
      *    BQDTCTL         E     TABLA DE TIPOS DE TALONARIOS          *
      *    BQDTCHQ         S     TABLA DE CHEQUES PAGADOS              *
      ******************************************************************
      *        L O G    D E   M O D I F I C A C I O N E S              *
      ******************************************************************
      ******************************************************************
      * @M099  25/02/1997  SE RECUPERA DE LA TABLA BQDTCTL SI EL       *
      * A1138              TALONARIO ES DE CONTICHEQUES Y EN CASO      *
      *                    AFIRMATIVO DEVUELVE EL IMPORTE AUTORIZADO   *
      *                    EN EL CAMPO CHE-IND-LIBRES                  *
      ******************************************************************
      * @MCHQ  29/03/1997  CAMBIOS EN UPDATE BQDTCHQ.                  *
      * A1191                                                          *
      ******************************************************************
      * @MCH2  09/04/1997  CAMBIOS PARA CONTABILIDAD CHEQUES GERENCIA. *
      * A1191                                                          *
      ******************************************************************
      * IGS01  30/10/2000  VERIFICA QUE CHEQUE DIFERIDO CORRESPONDA A  *
      * C542A              TALONARIO DE CHEQUES DIFERIDOS.             *
      ******************************************************************
      * 2006-07-035        PETICION MODIFICACION TABLA DE CHEQUES      *
      * C20691 12/09/2006  MODIFICACION FECHA CONTABLE Y FECHA VALOR *
      *                    CHEQUES                                     *
      ******************************************************************
      * 201303026          EXTORNO DE UN CHEQUE CERTIFICADO            *
      ******************************************************************
      *              ENVIRONMENT DIVISION                              *
      ******************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER.  IBM-3090.
       OBJECT-COMPUTER.  IBM-3090.
      ******************************************************************
      *                  DATA DIVISION                                 *
      ******************************************************************
       DATA DIVISION.
      ******************************************************************
      *                  WORKING-STORAGE SECTION                       *
      ******************************************************************
       WORKING-STORAGE SECTION.
      **********  IDENTIFICADOR DE INICIO DE WORKING STORAGE  **********
       01 LT-INICIO-WS.
          05 LT-INICIO-W                    PIC X(41) VALUE
                   '*** INICIO WORKING STORAGE (BQ2CCHE0) ***'.
      *********************  SQLCA  ************************************
           EXEC SQL
              INCLUDE SQLCA
           END-EXEC.
      **********  DECLARE  DE TABLA TALONARIOS *************************
           EXEC SQL
              INCLUDE BQGTTLN
           END-EXEC.
      **********  COPY DE TABLA TALONARIOS *****************************
           EXEC SQL
              INCLUDE BQTCTLN
           END-EXEC.
      **********  DECLARE  DE TABLA DE TIPOS DE TAL. *******************
           EXEC SQL
              INCLUDE BQGTCTL
           END-EXEC.
      *************** DECLARE TABLA DE CHEQUES PAGADOS *****************
           EXEC SQL
              INCLUDE BQGTCHQ
           END-EXEC.
      *************** COPY DE TABLA DE CHEQUES PAGADOS *****************
           EXEC SQL
              INCLUDE BQTCCHQ
           END-EXEC.
      *********** COPY DE TABLA COMPLEMENTARIA DE CHEQUES **************
           EXEC SQL
              INCLUDE BQGTDCC
           END-EXEC.
      *********** COPY DE TABLA COMPLEMENTARIA DE CHEQUES **************
           EXEC SQL
              INCLUDE BQTCDCC
           END-EXEC.
      *****PAN0020D*****************************************************
           EXEC SQL
              INCLUDE BGGTUMO
           END-EXEC.
      *********************** COPY PROGRAMA BQ2CPET ********************
           EXEC SQL
              INCLUDE BQECPET
           END-EXEC.
      *@M091-I
      *********************** COPY TABLA BGDTMOD    ********************
           EXEC SQL
              INCLUDE BGTCMOD
           END-EXEC.
      *********************** DECLARE TABLA BGDTMOD ********************
           EXEC SQL
              INCLUDE BGGTMOD
           END-EXEC.
      *@M091-F
      **********  OTRAS COPYS COBOL    *********************************
       01 QGECABC-01.
           COPY QGECABC.
      *****************  COPY PARA RUTINA ENO                ***********
           COPY TCWC2010.
      *****************  COPY PARA RUTINA DE FECHAS          ***********
           COPY QRECDDF.
      ***************  INDICES *****************************************
       01 INDICES.
          05 I                              PIC S9(4) COMP.
          05 J                              PIC S9(4) COMP.
      ****************  SWITCHES  **************************************
       01 SW-SWITCHES.
          05 SW-SEGUIR                      PIC X(1) VALUE 'S'.
             88 SEGUIR                      VALUE 'S'.
             88 NO-SEGUIR                   VALUE 'N'.
          05 SW-CORRECTO                    PIC X(1) VALUE 'S'.
             88 CORRECTO                    VALUE 'S'.
             88 NO-CORRECTO                 VALUE 'N'.
          05 SW-PEDIR-OTRO                  PIC X(1) VALUE 'N'.
             88 SI-PEDIR-OTRO               VALUE 'S'.
             88 NO-PEDIR-OTRO               VALUE 'N'.
          05 SW-FIN-CURSTP                  PIC X(1) VALUE 'N'.
             88 FIN-CURSTP                  VALUE 'S'.
             88 NO-FIN-CURSTP               VALUE 'N'.
          05 SW-EXISTE-TLN                  PIC X(1) VALUE 'N'.
             88 EXISTE-TLN                  VALUE 'S'.
             88 NO-EXISTE-TLN               VALUE 'N'.
          05 SW-E-CHEQUE-CHQ                PIC X(1) VALUE 'N'.
             88 E-CHEQUE-CHQ                VALUE 'S'.
             88 NO-E-CHEQUE-CHQ             VALUE 'N'.
          05 SW-E-CHEQUE-DCC                PIC X(1) VALUE 'N'.
             88 E-CHEQUE-DCC                VALUE 'S'.
             88 NO-E-CHEQUE-DCC             VALUE 'N'.
      **********  OTRAS AREAS DE LA WORKING STORAGE SECTION  ***********
       01 W-VARIABLES.
          05 W-ABC-REFERENCIA               PIC X(20)  VALUE SPACES.
          05 W-SQLCODE-CHQ                  PIC S9(4) COMP.
          05 W-CCC.
             10 W-ENTIDAD                   PIC X(4).
             10 W-CENTRO                    PIC X(4).
             10 W-CUENTA                    PIC X(10).
             10 W-ENO-ENTCTO                PIC 9(9) VALUE ZEROS.
             10 FILLER                      PIC X(41) VALUE SPACES.
          05 W-ENO-VAR.
             10 W-ENO-DIG                   PIC 9(9) VALUE ZEROS.
             10 FILLER                      PIC X(19) VALUE SPACES.
          05 WS-CONTA-STP                   PIC S9(5) COMP VALUE +0.
          05 WS-CONTA-CHQ                   PIC S9(5) COMP VALUE +0.
          05 WS-CONTA-PAG                   PIC S9(5) COMP VALUE +0.
          05 WS-IMPORTE-ABS                 PIC 9(13)V9(2) COMP-3
                                                           VALUE ZEROS.
          05 W-CONTA                        PIC X(10)  VALUE SPACES.
          05 W-VALOR                        PIC X(10)  VALUE SPACES.
          05 W-ESTADO-CHEQUE                PIC X(1)  VALUE SPACE.
          05 W-CHEQUE                       PIC S9(9) COMP-3 VALUE ZERO.
          05 W-CHEQUE-NUM                   PIC  9(9) VALUE ZERO.
          05 W-CHEQUES-DISPONIBLES          PIC S9(9) COMP   VALUE ZERO.
          05 W-IMPORTE-CHE-S                PIC  9(13)V9(2) COMP-3.
          05 W-IMPORTE-CHE                  PIC S9(13)V9(2) COMP-3.
          05 W-IMPORTE-CHQ                  PIC S9(13)V9(2) COMP-3.
          05 W-IMPORTE                      PIC S9(13)V9(2) COMP-3
                                                           VALUE ZEROS.
          05 W-IMPORTE-AUX                  PIC S9(15)V9(2) COMP-3
                                                           VALUE ZEROS.
          05 W-NUMERO-LECTO                 PIC 9(10) COMP-3.
          05 W-NUMERO-LECTO-9               PIC 9(10).
          05 W-NUMERO-LECTO-9-R REDEFINES W-NUMERO-LECTO-9.
             10 W-RUN-LECTO-9               PIC 9(2).
             10 W-BATCH-LECTO-9             PIC 9(3).
             10 W-SEQ-LECTO-9               PIC 9(5).
          05 W-RYT                          PIC 9(8) COMP.
          05 W-RYT-9                        PIC 9(8).
          05 W-RYT-9-R REDEFINES W-RYT-9.
             10 W-RUTA-9             PIC 9(4).
             10 W-RUTA REDEFINES W-RUTA-9 PIC X(4).
             10 W-TRANSITO-9         PIC 9(4).
             10 W-TRANSITO REDEFINES W-TRANSITO-9 PIC X(4).
          05 W-LIBRES                       PIC X(18) VALUE SPACES.
          05 W-LIBRES-R REDEFINES W-LIBRES.
             10 W-CORASU             PIC X(3).
             10 W-CAJERO             PIC X(1).
             10 W-ESTADO-ANTERI      PIC X(1).
             10 W-IMPORTE-CONF       PIC X(8).
             10 W-IMPORTE-CONF-9  REDEFINES W-IMPORTE-CONF
                                     PIC S9(13)V9(2) COMP-3.
      *@MCH2-I
      *      10 FILLER               PIC X(5).
             10 W-SUBCONCEPTO        PIC X(2).
             10 FILLER               PIC X(3).
      *@MCH2-F

          05 W-IMP-PARCIAL           PIC S9(13)V9(2) COMP-3 VALUE ZEROS.
          05 W-COD-ERROR             PIC X(7) VALUE SPACES.
          05 W-IMPORTE-PAG           PIC S9(13)V9(2) COMP-3 VALUE ZEROS.
          05 W-IMPORTE-PARCIAL       PIC S9(13)V9(2) COMP-3 VALUE ZEROS.
      *@M091-I
          05 W-MOD-CLAVE.
             10 W-MOD-ENTIDAD               PIC X(4)  VALUE SPACES.
             10 W-MOD-CENTRO-ALTA           PIC X(4)  VALUE SPACES.
             10 W-MOD-CUENTA                PIC X(10) VALUE SPACES.
             10 W-MOD-CHEQUE                PIC 9(09) VALUE ZEROES.
             10 FILLER                      PIC X(13) VALUE SPACES.
      *@M091-F
      *----------------------------------------------------------------*
      *                         CONSTANTES                             *
      *----------------------------------------------------------------*
       01 C-CONSTANTES.
          05 C-18-BLANCOS                   PIC X(18) VALUE SPACES.
          05 C-NUEVES                       PIC S9(8) VALUE +99999999.
          05 C-EMISION                      PIC X(3)  VALUE '022'.
      **********  IDENTIFICADOR DE FINAL DE WORKING STORAGE  ***********
       01 LT-FINAL-WS.
          05 LT-FINAL-W                     PIC X(41)  VALUE
                   '*** FINAL WORKING STORAGE  (BQ2CCHE0) ***'.
      ******************************************************************
      *                LINKAGE SECTION                                 *
      ******************************************************************
       LINKAGE SECTION.
       01 DFHCOMMAREA.
           EXEC SQL
              INCLUDE BQECCHE
           END-EXEC.
      ******************************************************************
      *                PROCEDURE DIVISION                              *
      ******************************************************************
       PROCEDURE DIVISION.
           PERFORM 100000-INICIO
           PERFORM 200000-PROCESO
           PERFORM 300000-FINAL.
      ******************************************************************
      *                1 0 0 0 0 0 - I N I C I O                       *
      *  - INICIALIZACIONES O PROCESOS PREVIOS AL PRINCIPAL            *
      ******************************************************************
       100000-INICIO.
           MOVE CHE-ENTIDAD               TO   W-ENTIDAD
           MOVE CHE-CENTRO-ALTA           TO   W-CENTRO
           MOVE CHE-CUENTA                TO   W-CUENTA
           MOVE CHE-COD-ERROR             TO   W-COD-ERROR
           MOVE CHE-NUM-CHEQUE-9          TO   W-CHEQUE
           MOVE ZEROS                     TO   WS-CONTA-STP
           MOVE ZEROS                     TO   WS-CONTA-PAG
           MOVE ZEROS                     TO   WS-CONTA-CHQ
           SET CORRECTO                   TO   TRUE
           SET NO-PEDIR-OTRO              TO   TRUE
           MOVE SPACES                    TO CHE-DATOS-SALIDA
           INITIALIZE                     BQECPET.
      ******************************************************************
      *                   2 0 0 0 0 0 - P R O C E S O                  *
      *   -  VALIDAR QUE EL NUMERO DE CHEQUE DE LA COMMAREA ESTA EN LA *
      *      BQDTTLN PARA ESA CUENTA.                                  *
      *   -  REALIZAR LAS ACCIONES OPORTUNAS DEPENDIENDO DEL VALOR DE  *
      *      'CHE-OPCION'.                                             *
      ******************************************************************
       200000-PROCESO.
           IF NOT W-CHEQUE = ZEROES
             PERFORM 210000-ACCEDE-BQDTTLN
             IF CORRECTO
               IF EXISTE-TLN
                 MOVE CHQ-ESTADO-CHEQUE TO CHE-ESTADO-ANT
      *IGS01     IF NOT CHE-88-PONER-OPERA AND
      *IGS01       ((TLN-88-CLTA-NORMAL AND NOT TLN-88-ENTRE-CLIENTE) OR
      *SCTV         (NOT TLN-88-CLTA-NORMAL AND NOT TLN-88-EN-OFICINA))
      *IGS01        (NOT TLN-88-CLTA-NORMAL AND NOT TLN-88-EN-OFICINA
      *IGS01                                AND NOT TLN-88-ANULADO))
      *IGS01       MOVE 'BQE0025'      TO CHE-COD-ERROR
      *IGS01       MOVE SPACES         TO CHE-ESTADO-ANT
                 IF NOT CHE-88-PONER-OPERA AND
                   (((TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
                       AND NOT TLN-88-ENTRE-CLIENTE) OR
                    (NOT(TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
                                                       AND
                     NOT TLN-88-EN-OFICINA             AND
                     NOT TLN-88-ANULADO))
                     MOVE 'BQE0025'      TO CHE-COD-ERROR
                     MOVE SPACES         TO CHE-ESTADO-ANT
      *IGS01-F
                 ELSE
                   IF CHE-88-CONSULTA
                     IF NOT (CHE-OPCION-C EQUAL SPACES OR LOW-VALUES)
                       PERFORM 220000-EVALUAR-OPCION-CONSULTA
                     END-IF
                   ELSE
                     PERFORM 220000-EVALUAR-OPCION-REAL
                   END-IF
                 END-IF
               ELSE
                 SET CHE-88-NO-EMITIDO-OFI TO TRUE
                 MOVE 'BQE0016' TO CHE-COD-ERROR
                 SET NO-CORRECTO TO TRUE
               END-IF
             END-IF
             PERFORM 260000-CIERRA-CURTLN
           END-IF.
      ******************************************************************
      *          2 1 0 0 0 0 - A C C E D E - B Q D T T L N             *
      *   - ACCESO CON CUENTA Y >= <= PRIM-CHEQ Y ULTIM-CHEQ RESPECT.  *
      *    (BLOQUEA LA FILA SELECCIONADA)                              *
      ******************************************************************
       210000-ACCEDE-BQDTTLN.
           EXEC SQL
             DECLARE CURTLN CURSOR FOR
              SELECT TLN_PRIM_CHEQUE,    TLN_NUME_CHEQUES,
                     TLN_CLASE_TALONA,   TLN_PEDIDO_OTRO,
                     TLN_EST_TALONARIO,  TLN_PET_AUT,
                     TLN_FHA_ALTA_TAL,   TLN_FHA_PAG_ULTI,
                     TLN_ULTI_CHEQUE,    TLN_COD_IMPRESO,
                     TLN_NUM_CHE_DISP
                FROM BQDTTLN
               WHERE TLN_ENTIDAD       =  :W-ENTIDAD   AND
                     TLN_CENTRO_ALTA   =  :W-CENTRO    AND
                     TLN_CUENTA        =  :W-CUENTA    AND
                     TLN_PRIM_CHEQUE  <=  :W-CHEQUE    AND
                     TLN_ULTI_CHEQUE  >=  :W-CHEQUE
                 FOR UPDATE OF
                     TLN_PEDIDO_OTRO,    TLN_ENTIDAD_TLN,
                     TLN_EST_TALONARIO,  TLN_FHA_PAG_ULTI,
                     TLN_CENTRO_TLN,     TLN_USERID_TLN,
                     TLN_NETNAME_TLN,    TLN_TIMEST_TLN,
                     TLN_NUM_CHE_DISP
           END-EXEC
           EXEC SQL
             OPEN CURTLN
           END-EXEC
           IF SQLCODE NOT EQUAL ZEROS
             MOVE 'BQDTTLN'     TO ABC-OBJETO-ERROR
             MOVE 'OPEN CURTLN' TO W-ABC-REFERENCIA
             PERFORM 999998-ERROR-DB2
           ELSE
             EXEC SQL
               FETCH CURTLN INTO
                 :TLN-PRIM-CHEQUE,     :TLN-NUME-CHEQUES,
                 :TLN-CLASE-TALONA,    :TLN-PEDIDO-OTRO,
                 :TLN-EST-TALONARIO,   :TLN-PET-AUT,
                 :TLN-FHA-ALTA-TAL,    :TLN-FHA-PAG-ULTI,
                 :TLN-ULTI-CHEQUE,     :TLN-COD-IMPRESO,
                 :TLN-NUM-CHE-DISP
             END-EXEC
             EVALUATE SQLCODE
                WHEN +100
                  SET NO-EXISTE-TLN   TO TRUE
                WHEN ZERO
                  SET EXISTE-TLN      TO TRUE
      *@M099-I
                  PERFORM 22222-ACCEDE-BQDTCTL
      *@M099-F
                  PERFORM 212001-ACCEDE-BQDTCHQ
                WHEN OTHER
                  MOVE 'BQDTTLN'          TO ABC-OBJETO-ERROR
                    MOVE 'FETCH CURTLN'   TO W-ABC-REFERENCIA
                    PERFORM 999998-ERROR-DB2
                END-EVALUATE
           END-IF.
      ******************************************************************
      *           2 2 1 0 0 1 - A C E D E - B Q D T C H Q              *
      ******************************************************************
       212001-ACCEDE-BQDTCHQ.
           EXEC SQL
             SELECT CHQ_ENTIDAD, CHQ_CENTRO, CHQ_CUENTA ,
                    CHQ_CHEQUE, CHQ_CLASE_CHEQUE ,
                    CHQ_IMPORTE_PAG, CHQ_FHA_CONTA_PAGO ,
                    CHQ_FHA_VALOR_PAGO, CHQ_ENTIDAD_PAGO ,
                    CHQ_OFICINA_PAGO, CHQ_ESTADO_CHEQUE ,
                    CHQ_ESTADO_ANTERI, CHQ_IND_DATOS_ADI ,
                    CHQ_LIBRES, CHQ_IND_CORR ,
                    CHQ_ENTIDAD_CORR, CHQ_CENTRO_CORR ,
                    CHQ_CUENTA_CORR, CHQ_CHEQUE_CORR ,
                    CHQ_ENTIDAD_CHE, CHQ_CENTRO_CHE ,
                    CHQ_USERID_CHE, CHQ_NETNAME_CHE ,
                    CHQ_TIMEST_CHE
               INTO :CHQ-ENTIDAD, :CHQ-CENTRO, :CHQ-CUENTA ,
                    :CHQ-CHEQUE, :CHQ-CLASE-CHEQUE ,
                    :CHQ-IMPORTE-PAG, :CHQ-FHA-CONTA-PAGO ,
                    :CHQ-FHA-VALOR-PAGO, :CHQ-ENTIDAD-PAGO ,
                    :CHQ-OFICINA-PAGO, :CHQ-ESTADO-CHEQUE ,
                    :CHQ-ESTADO-ANTERI, :CHQ-IND-DATOS-ADI ,
                    :CHQ-LIBRES, :CHQ-IND-CORR ,
                    :CHQ-ENTIDAD-CORR, :CHQ-CENTRO-CORR ,
                    :CHQ-CUENTA-CORR, :CHQ-CHEQUE-CORR ,
                    :CHQ-ENTIDAD-CHE, :CHQ-CENTRO-CHE ,
                    :CHQ-USERID-CHE, :CHQ-NETNAME-CHE ,
                    :CHQ-TIMEST-CHE
               FROM BQDTCHQ
              WHERE CHQ_ENTIDAD = :W-ENTIDAD AND
                    CHQ_CENTRO  = :W-CENTRO  AND
                    CHQ_CUENTA  = :W-CUENTA  AND
                    CHQ_CHEQUE  = :W-CHEQUE
           END-EXEC
           MOVE SQLCODE            TO W-SQLCODE-CHQ
           IF SQLCODE = +100
      *SCTV  SET CHQ-88-DISPONIBLE TO TRUE
      *SCTV  SET NO-E-CHEQUE-CHQ   TO TRUE
      *SCTV. AQUI ES
             IF TLN-EST-TALONARIO = '1'
                SET NO-CORRECTO TO TRUE
                MOVE 'BGE1383'            TO CHE-COD-ERROR
                MOVE 'TALONARIO ANULADO'  TO CHE-VAR-ERROR
             ELSE
               SET CHQ-88-DISPONIBLE TO TRUE
               SET NO-E-CHEQUE-CHQ   TO TRUE
             END-IF
           ELSE
             IF SQLCODE = 0
               IF NOT (CHQ-88-DISPONIBLE   OR
                       CHQ-88-ANULADO      OR
                       CHQ-88-PERDIDO      OR
                       CHQ-88-PAG-TOT-CPD  OR
                       CHQ-88-PAG-TOT-OFI  OR
                       CHQ-88-CONF-PENDI   OR
                       CHQ-88-REGI-PENDI   OR
                       CHQ-88-CONFORMADO   OR
                       CHQ-88-REGISTRADO     )
                 SET NO-CORRECTO TO TRUE
                 MOVE 'BGE1325'            TO CHE-COD-ERROR
                 MOVE CHQ-ESTADO-CHEQUE    TO CHE-VAR-ERROR
               ELSE
      *@MCHQ-I
                 MOVE CHQ-LIBRES           TO W-LIBRES
      *@MCHQ-F
                 SET E-CHEQUE-CHQ  TO TRUE
                 PERFORM 222002-ACCEDE-BQDTDCC
               END-IF
             ELSE
               MOVE 'BQDTCHQ'      TO ABC-OBJETO-ERROR
               MOVE 'SEL BQDTCHQ'  TO W-ABC-REFERENCIA
               PERFORM 999998-ERROR-DB2
             END-IF
           END-IF.
      ******************************************************************
      *           2 2 2 0 0 2 - A C C E D E - B Q D T D C C            *
      ******************************************************************
       222002-ACCEDE-BQDTDCC.
           EXEC SQL
             SELECT DCC_ENTIDAD_ESPERA, DCC_CENTRO_ESPERA,
                    DCC_CUENTA_ESPERA, DCC_NUMER_RET,
                    DCC_NUMER_MOV
               INTO :DCCR-ENTIDAD-ESPERA, :DCCR-CENTRO-ESPERA,
                    :DCCR-CUENTA-ESPERA,  :DCCR-NUMER-RET,
                    :DCCR-NUMER-MOV
               FROM BQDTDCC
              WHERE DCC_ENTIDAD = :W-ENTIDAD AND
                    DCC_CENTRO  = :W-CENTRO  AND
                    DCC_CUENTA  = :W-CUENTA  AND
                    DCC_CHEQUE  = :W-CHEQUE
           END-EXEC
           MOVE SQLCODE            TO W-SQLCODE-CHQ
           IF SQLCODE = +100
             SET NO-E-CHEQUE-DCC   TO TRUE
           ELSE
             IF SQLCODE = 0
               SET E-CHEQUE-DCC    TO TRUE
               MOVE DCCR-ENTIDAD-ESPERA   TO CHE-ENTIDAD-ESP
               MOVE DCCR-CENTRO-ESPERA    TO CHE-CENTRO-ESP
               MOVE DCCR-CUENTA-ESPERA    TO CHE-CUENTA-ESP
               MOVE DCCR-NUMER-RET        TO CHE-NUMER-RET-ESP
               MOVE DCCR-NUMER-MOV        TO CHE-NUMER-MOV-ESP
             ELSE
               MOVE 'BQDTCHQ'      TO ABC-OBJETO-ERROR
               MOVE 'SEL BQDTDCC'  TO W-ABC-REFERENCIA
               PERFORM 999998-ERROR-DB2
             END-IF
           END-IF.
      ******************************************************************
      *           2 2 0 0 0 0 - E V A L U A R - O P C I O N            *
      *   -  REALIZAR LAS ACCIONES OPORTUNAS DEPENDIENDO DEL VALOR DE  *
      *      'CHE-OPCION'.                                             *
      ******************************************************************
       220000-EVALUAR-OPCION-CONSULTA.
           EVALUATE TRUE
              WHEN CHE-88-C-PAGA-OFIC
              WHEN CHE-88-C-PAGA-CPD
              WHEN CHE-88-C-PONER-CONF-PEN
              WHEN CHE-88-C-PONER-REGI-PEN
              WHEN CHE-88-C-PONER-CONFORMADO
              WHEN CHE-88-C-PONER-REGISTRADO
                   EVALUATE TRUE
                      WHEN TLN-88-ANULADO-PETICION
                      WHEN CHQ-88-ANULADO
                           MOVE 'BQE0021'    TO CHE-COD-ERROR
                      WHEN CHQ-88-PERDIDO
                           MOVE 'BQE0022'    TO CHE-COD-ERROR
                      WHEN CHQ-88-PAG-TOT-CPD
                           MOVE 'BQE0023'       TO CHE-COD-ERROR
                      WHEN CHQ-88-PAG-TOT-OFI
                           MOVE 'BQE0024'       TO CHE-COD-ERROR
      *IGS01-I        WHEN (    TLN-88-CLTA-NORMAL AND
                      WHEN (  ( TLN-88-CLTA-NORMAL OR
                                TLN-CLASE-TALONA  = '5')  AND
      *IGS01-F
                            NOT TLN-88-ENTRE-CLIENTE )
      *IGS01-I        WHEN (NOT TLN-88-CLTA-NORMAL AND
                      WHEN (NOT( TLN-88-CLTA-NORMAL OR
                                 TLN-CLASE-TALONA  = '5') AND
      *IGS01-F
      *SCTV                 NOT TLN-88-EN-OFICINA )
                            NOT TLN-88-EN-OFICINA  AND
                            NOT TLN-88-ANULADO)
                           MOVE 'BQE0029' TO CHE-COD-ERROR
                      WHEN CHQ-88-CONFORMADO
                           MOVE 'BQE0035'       TO CHE-COD-ERROR
                      WHEN CHQ-88-REGISTRADO
                           MOVE 'BQE0036'       TO CHE-COD-ERROR
                      WHEN CHQ-88-DISPONIBLE
                           IF (CHE-88-C-PAGA-OFIC OR CHE-88-C-PAGA-CPD)
                             NEXT SENTENCE
                           ELSE
                             IF (CHE-88-C-PONER-CONF-PEN OR
                                                CHE-88-C-PONER-REGI-PEN)
                               NEXT SENTENCE
                             ELSE
                               MOVE 'BQE0043'          TO CHE-COD-ERROR
                             END-IF
                           END-IF
                      WHEN CHQ-88-CONF-PENDI
                           IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                           OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                             IF CHE-88-C-PONER-CONFORMADO
                               NEXT SENTENCE
                             ELSE
                               MOVE 'BQE0038'          TO CHE-COD-ERROR
                             END-IF
                           ELSE
                             MOVE 'BQE0047'         TO CHE-COD-ERROR
      *@MCAM-I
                             MOVE 'CHEQUE CERTIFICADO' TO CHE-VAR-ERROR
      *@MCAM-F
                           END-IF
                      WHEN CHQ-88-REGI-PENDI
                           IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                           OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                             IF CHE-88-C-PONER-REGISTRADO
                               NEXT SENTENCE
                             ELSE
                               MOVE 'BQE0039'    TO CHE-COD-ERROR
                             END-IF
                           ELSE
                             MOVE 'BQE0047'         TO CHE-COD-ERROR
      *@MCAM-I
                             MOVE 'CHEQUE CERTIFICADO' TO CHE-VAR-ERROR
      *@MCAM-F
                           END-IF
                   END-EVALUATE
              WHEN CHE-88-C-DEVOLVER
                   IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                   OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                     EVALUATE TRUE
                         WHEN CHQ-88-CONFORMADO
                              MOVE 'BGE0798'          TO CHE-COD-ERROR
                         WHEN CHQ-88-REGISTRADO
                              MOVE 'BGE0799'          TO CHE-COD-ERROR
                         WHEN CHQ-88-CONF-PENDI
                         WHEN CHQ-88-REGI-PENDI
                              IF CHQ-88-CONF-PENDI AND NOT
                                W-COD-ERROR = 'BGE0796'
                                MOVE 'BGE0796'        TO CHE-COD-ERROR
                              ELSE
                                IF CHQ-88-REGI-PENDI AND NOT
                                  W-COD-ERROR = 'BGE0797'
                                  MOVE 'BGE0797'      TO CHE-COD-ERROR
                                ELSE
                                  NEXT SENTENCE
                                END-IF
                              END-IF
                         WHEN CHQ-88-PAG-TOT-CPD
                         WHEN CHQ-88-PAG-TOT-OFI
                              IF CHE-IMPORTE =  CHQ-IMPORTE-PAG
                              OR CHE-IMPORTE = - CHQ-IMPORTE-PAG
                                NEXT SENTENCE
                              ELSE
                                MOVE 'BQE0047'   TO CHE-COD-ERROR
                              END-IF
                         WHEN OTHER
                              MOVE 'BQE0019'      TO CHE-COD-ERROR
                              MOVE SPACES         TO CHE-ESTADO-ANT
                     END-EVALUATE
                   ELSE
                     MOVE 'BQE0047'         TO CHE-COD-ERROR
                   END-IF
              WHEN CHE-88-C-DESEMPAREJAR-CONF
                   IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                   OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                     IF CHQ-88-CONFORMADO
                       NEXT SENTENCE
                     ELSE
                       MOVE 'BQE0052'              TO  CHE-COD-ERROR
                     END-IF
                   ELSE
                     MOVE 'BQE0047'         TO CHE-COD-ERROR
                   END-IF
              WHEN CHE-88-C-DESEMPAREJAR-REGI
                   IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                   OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                     IF CHQ-88-REGISTRADO
                       NEXT SENTENCE
                     ELSE
                       MOVE 'BQE0053'             TO  CHE-COD-ERROR
                     END-IF
                   ELSE
                     MOVE 'BQE0047'         TO CHE-COD-ERROR
                   END-IF
              WHEN CHE-88-C-PONER-OPERA
      *IGS01-I     IF (TLN-88-CLTA-NORMAL AND NOT TLN-88-ENTRE-CLIENTE)
                   IF ((TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
                        AND NOT TLN-88-ENTRE-CLIENTE)
      *IGS01-F
      *IGS01-I       OR (NOT TLN-88-CLTA-NORMAL AND
                     OR (NOT (TLN-88-CLTA-NORMAL OR
                         TLN-CLASE-TALONA = '5')  AND
      *IGS01-F
                                                NOT TLN-88-EN-OFICINA)
                     NEXT SENTENCE
                   ELSE
                     MOVE 'BQE0032'            TO CHE-COD-ERROR
                     MOVE SPACES               TO CHE-ESTADO-ANT
                   END-IF
           END-EVALUATE
      *IGS IF (TLN-88-CLTA-NORMAL AND NOT TLN-88-ENTRE-CLIENTE) OR
           IF ((TLN-88-CLTA-NORMAL OR  TLN-CLASE-TALONA = '5')
                               AND NOT TLN-88-ENTRE-CLIENTE) OR
      *SCTV  (NOT TLN-88-CLTA-NORMAL AND NOT TLN-88-EN-OFICINA)
             (NOT (TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
      *IGS01-M
                                     AND NOT TLN-88-EN-OFICINA
      *IGS01-M
                                     AND NOT TLN-88-ANULADO)
              MOVE 'BQE0029'         TO CHE-COD-ERROR
              MOVE SPACES            TO CHE-ESTADO-ANT
           END-IF.
       220000-EVALUAR-OPCION-REAL.
           EVALUATE TRUE
              WHEN CHE-88-PAGA-OFIC
              WHEN CHE-88-PAGA-CPD
              WHEN CHE-88-PONER-CONF-PEN
              WHEN CHE-88-PONER-REGI-PEN
              WHEN CHE-88-PONER-CONFORMADO
              WHEN CHE-88-PONER-REGISTRADO
                   EVALUATE TRUE
                      WHEN TLN-88-ANULADO-PETICION
                      WHEN CHQ-88-ANULADO
                           MOVE 'BQE0021'    TO CHE-COD-ERROR
                      WHEN CHQ-88-PERDIDO
                           MOVE 'BQE0022'    TO CHE-COD-ERROR
                      WHEN CHQ-88-PAG-TOT-CPD
                           MOVE 'BQE0023'       TO CHE-COD-ERROR
                      WHEN CHQ-88-PAG-TOT-OFI
                           MOVE 'BQE0024'       TO CHE-COD-ERROR
      *IGS01-I        WHEN (    TLN-88-CLTA-NORMAL AND
                      WHEN (   (TLN-88-CLTA-NORMAL OR
                                TLN-CLASE-TALONA = '5') AND
                            NOT TLN-88-ENTRE-CLIENTE )
      *IGS01-I        WHEN (NOT TLN-88-CLTA-NORMAL AND
                      WHEN (NOT (TLN-88-CLTA-NORMAL OR
                                TLN-CLASE-TALONA = '5') AND
      *SCTV                 NOT TLN-88-EN-OFICINA )
                            NOT TLN-88-EN-OFICINA  AND
                            NOT TLN-88-ANULADO)
                           MOVE 'BQE0029' TO CHE-COD-ERROR
                      WHEN CHQ-88-CONFORMADO
                           MOVE 'BQE0035'       TO CHE-COD-ERROR
                      WHEN CHQ-88-REGISTRADO
                           MOVE 'BQE0036'       TO CHE-COD-ERROR
                      WHEN CHQ-88-DISPONIBLE
                           IF (CHE-88-PAGA-OFIC OR CHE-88-PAGA-CPD)
                             MOVE CHQ-ESTADO-CHEQUE   TO W-ESTADO-ANTERI
                             EVALUATE TRUE
                                 WHEN CHE-88-PAGA-OFIC
                                      SET CHQ-88-PAG-TOT-OFI   TO TRUE
                                 WHEN CHE-88-PAGA-CPD
                                      SET CHQ-88-PAG-TOT-CPD   TO TRUE
                             END-EVALUATE
                             IF NO-E-CHEQUE-CHQ
                               PERFORM 230000-INSERTA-BQDTCHQ
                             ELSE
      *2006-07-035-INI
      *                        $$$$ACTUALIZAR FECHA
                               MOVE CHE-FECHA-CONTA  TO W-CONTA
                               MOVE CHE-FECHA-VALOR  TO W-VALOR
                               PERFORM 255000-UPDATE-BQDTCHQ-EXT
      *2006-07-035-FIN
                             END-IF
                             PERFORM 240000-COMPROBAR-MINIMO-PET
                             MOVE CHE-FECHA-CONTA    TO TLN-FHA-PAG-ULTI
                             PERFORM 250000-UPDATE-BQDTTLN
                           ELSE
                             IF (CHE-88-PONER-CONF-PEN OR
                                                  CHE-88-PONER-REGI-PEN)
                               IF CHE-88-PONER-CONF-PEN
      *@MCH2-I
                                 MOVE CHE-CORASU            TO W-CORASU
      *@MCH2-F
                                 SET CHQ-88-CONF-PENDI      TO TRUE
                               ELSE
      *@MCH2-I
                                 MOVE CHE-LIBRES-ENT(1:2)
                                                     TO W-SUBCONCEPTO
      *@MCH2-F
                                 SET CHQ-88-REGI-PENDI      TO TRUE
                               END-IF
                               IF NO-E-CHEQUE-CHQ
                                 PERFORM 230000-INSERTA-BQDTCHQ
                               ELSE
      *2006-07-035-INI
      *                          $$$$ACTUALIZAR FECHA
                                 MOVE CHE-FECHA-CONTA  TO W-CONTA
                                 MOVE CHE-FECHA-VALOR  TO W-VALOR
                                 PERFORM 255000-UPDATE-BQDTCHQ-EXT
      *2006-07-035-FIN
                               END-IF
                               PERFORM 240000-COMPROBAR-MINIMO-PET
                               MOVE CHE-FECHA-CONTA TO TLN-FHA-PAG-ULTI
                               PERFORM 250000-UPDATE-BQDTTLN
                             ELSE
                               MOVE 'BQE0043'          TO CHE-COD-ERROR
                             END-IF
                           END-IF
                      WHEN CHQ-88-CONF-PENDI
                           IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                           OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                             IF CHE-88-PONER-CONFORMADO
                               SET CHQ-88-CONFORMADO    TO TRUE
                               PERFORM 250000-UPDATE-BQDTTLN
      *@MCHQ-I  EL CAMPO QUE SE MUEVE NO LLEVA NADA.
      *                        MOVE CHE-LIBRES-ENT      TO W-LIBRES
                               MOVE W-CORASU            TO CHE-CORASU
      *@MCHQ-F
      *                        $$NO
                               PERFORM 255000-UPDATE-BQDTCHQ
                             ELSE
                               MOVE 'BQE0038'          TO CHE-COD-ERROR
                             END-IF
                           ELSE
                             MOVE 'BQE0047'         TO CHE-COD-ERROR
      *@MCAM-I
                             MOVE 'CHEQUE CERTIFICADO' TO CHE-VAR-ERROR
      *@MCAM-F
                           END-IF
                      WHEN CHQ-88-REGI-PENDI
                           IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                           OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                             IF CHE-88-PONER-REGISTRADO
                               SET CHQ-88-REGISTRADO TO TRUE
                               PERFORM 250000-UPDATE-BQDTTLN
      *@MCHQ-I  EL CAMPO QUE SE MUEVE NO LLEVA NADA.
      *                        MOVE CHE-LIBRES-ENT  TO W-LIBRES
      *@MCHQ-F
      *@MCH2-I
                               MOVE W-SUBCONCEPTO   TO CHE-LIBRES-ENT
      *@MCH2-F
      *                        $$NO
                               PERFORM 255000-UPDATE-BQDTCHQ
                             ELSE
                               MOVE 'BQE0039'    TO CHE-COD-ERROR
                             END-IF
                           ELSE
                             MOVE 'BQE0047'         TO CHE-COD-ERROR
      *@MCAM-I
                              MOVE 'CHEQUE CERTIFICADO' TO CHE-VAR-ERROR
      *@MCAM-F
                           END-IF
                   END-EVALUATE
              WHEN CHE-88-DEVOLVER
                   IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                   OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                     EVALUATE TRUE
                         WHEN CHQ-88-CONFORMADO
                              MOVE 'BGE0798'          TO CHE-COD-ERROR
                         WHEN CHQ-88-REGISTRADO
                              MOVE 'BGE0799'          TO CHE-COD-ERROR
      *** I AGR 03/0CT/96
                         WHEN CHQ-88-CONF-PENDI
                              IF CHQ-88-CONF-PENDI AND NOT
                                W-COD-ERROR = 'BGE0796'
                                MOVE 'BGE0796'        TO CHE-COD-ERROR
                              ELSE
                                MOVE SPACES         TO CHE-COD-ERROR
      *@M091-I
      *                         SET CHQ-88-ANULADO    TO TRUE
                                SET CHQ-88-DISPONIBLE TO TRUE
                                PERFORM 259000-DELETE-BQDTDCC
      *@M091-F
                                PERFORM 250000-UPDATE-BQDTTLN
      *2006-07-035-INI
      *                         $$$FECHA 0001-01-01
                                MOVE '0001-01-01'     TO W-CONTA
                                MOVE '0001-01-01'     TO W-VALOR
                                PERFORM 255000-UPDATE-BQDTCHQ-EXT
      *2006-07-035-FIN
                              END-IF
                         WHEN CHQ-88-REGI-PENDI
                              IF CHQ-88-REGI-PENDI AND NOT
                                 W-COD-ERROR = 'BGE0797'
                                 MOVE 'BGE0797'      TO CHE-COD-ERROR
                              ELSE
                                 MOVE SPACES         TO CHE-COD-ERROR
      *@M091-I
      *                          SET CHQ-88-ANULADO    TO TRUE
                                 SET CHQ-88-DISPONIBLE TO TRUE
      *@M091-F
                                 PERFORM 250000-UPDATE-BQDTTLN
      *2006-07-035-INI
      *                          $$$FECHA 0001-01-01
                                 MOVE '0001-01-01'     TO W-CONTA
                                 MOVE '0001-01-01'     TO W-VALOR
                                 PERFORM 255000-UPDATE-BQDTCHQ-EXT
      *2006-07-035-FIN
                              END-IF
      *** F AGR 03/0CT/96
                         WHEN CHQ-88-PAG-TOT-CPD
                         WHEN CHQ-88-PAG-TOT-OFI
                              IF CHE-IMPORTE =  CHQ-IMPORTE-PAG
                              OR CHE-IMPORTE = - CHQ-IMPORTE-PAG
                                MOVE SPACES         TO CHE-COD-ERROR
                                SET CHQ-88-DISPONIBLE TO TRUE
                                PERFORM 250000-UPDATE-BQDTTLN
      *2006-07-035-INI
      *                         $$$FECHA 0001-01-01
                                MOVE '0001-01-01'     TO W-CONTA
                                MOVE '0001-01-01'     TO W-VALOR
                                PERFORM 255000-UPDATE-BQDTCHQ-EXT
      *2006-07-035-FIN
                              ELSE
                                MOVE 'BQE0047'   TO CHE-COD-ERROR
                              END-IF
                         WHEN OTHER
                              MOVE 'BQE0019'      TO CHE-COD-ERROR
                              MOVE SPACES         TO CHE-ESTADO-ANT
                     END-EVALUATE
                   ELSE
                     MOVE 'BQE0047'         TO CHE-COD-ERROR
                   END-IF
              WHEN CHE-88-DESEMPAREJAR-CONF
                   IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                   OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                     IF CHQ-88-CONFORMADO
                       SET CHQ-88-CONF-PENDI       TO  TRUE
                       PERFORM 250000-UPDATE-BQDTTLN
      *@MCHQ-I  EL CAMPO QUE SE MUEVE NO LLEVA NADA.
      *                MOVE CHE-LIBRES-ENT         TO  W-LIBRES
      *@MCHQ-F
      *                $$$NO
      * 201303026-INI
                       COMPUTE CHE-IMPORTE = CHE-IMPORTE * (-1)
      * 201303026-FIN
                       PERFORM 255000-UPDATE-BQDTCHQ
                     ELSE
                       MOVE 'BQE0052'              TO  CHE-COD-ERROR
                     END-IF
                   ELSE
                     MOVE 'BQE0047'         TO CHE-COD-ERROR
                   END-IF
              WHEN CHE-88-DESEMPAREJAR-REGI
                   IF CHE-IMPORTE EQUAL  CHQ-IMPORTE-PAG
                   OR CHE-IMPORTE EQUAL - CHQ-IMPORTE-PAG
                     IF CHQ-88-REGISTRADO
                       SET CHQ-88-REGI-PENDI      TO  TRUE
                       PERFORM 250000-UPDATE-BQDTTLN
      *@MCHQ-I  EL CAMPO QUE SE MUEVE NO LLEVA NADA.
      *                MOVE CHE-LIBRES-ENT        TO  W-LIBRES
      *@MCHQ-F
      *                $$$NO
                       PERFORM 255000-UPDATE-BQDTCHQ
                     ELSE
                       MOVE 'BQE0053'             TO  CHE-COD-ERROR
                     END-IF
                   ELSE
                     MOVE 'BQE0047'         TO CHE-COD-ERROR
                   END-IF
              WHEN CHE-88-PONER-OPERA
      *IGS01-I     IF (TLN-88-CLTA-NORMAL AND NOT TLN-88-ENTRE-CLIENTE)
      *IGS           OR (NOT TLN-88-CLTA-NORMAL AND
      *IGS                                      NOT TLN-88-EN-OFICINA)
      *IGS           PERFORM 241000-ACCEDE-BQDTCTL
      *IGS           IF CORRECTO
      *IGS             IF TLN-88-CLTA-NORMAL
      *IGS               SET TLN-88-ENTRE-CLIENTE TO  TRUE
      *IGS             ELSE
      *IGS               SET TLN-88-EN-OFICINA    TO  TRUE
      *IGS             END-IF
                   IF ((TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
                                          AND NOT TLN-88-ENTRE-CLIENTE)
                     OR (NOT (TLN-88-CLTA-NORMAL OR
                              TLN-CLASE-TALONA = '5')
                                         AND    NOT TLN-88-EN-OFICINA)
                     PERFORM 241000-ACCEDE-BQDTCTL
                     IF CORRECTO
      *IGS01-I         IF TLN-88-CLTA-NORMAL
                       IF TLN-88-CLTA-NORMAL OR
                          TLN-CLASE-TALONA = '5'
      *IGS01-F
                         SET TLN-88-ENTRE-CLIENTE TO  TRUE
                       ELSE
                         SET TLN-88-EN-OFICINA    TO  TRUE
                       END-IF
      **** I   AGR INICIO  CUANDO SE PONENE DISPO LOS CHQ SE ACTUALIZ
                       MOVE TLN-NUME-CHEQUES   TO TLN-NUM-CHE-DISP
      **** F   AGR INICIO  CUANDO SE PONENE DISPO LOS CHQ SE ACTUALIZ
                       PERFORM 250000-UPDATE-BQDTTLN
                     END-IF
                   ELSE
                     MOVE 'BQE0032'            TO CHE-COD-ERROR
                     MOVE SPACES               TO CHE-ESTADO-ANT
                   END-IF
           END-EVALUATE
      *IGS IF (TLN-88-CLTA-NORMAL AND NOT TLN-88-ENTRE-CLIENTE) OR
           IF ((TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
                                  AND NOT TLN-88-ENTRE-CLIENTE) OR
      *      (NOT TLN-88-CLTA-NORMAL AND NOT TLN-88-EN-OFICINA)
      *IGS   (NOT TLN-88-CLTA-NORMAL AND NOT TLN-88-EN-OFICINA
             (NOT (TLN-88-CLTA-NORMAL OR TLN-CLASE-TALONA = '5')
                                     AND NOT TLN-88-EN-OFICINA
                                     AND NOT TLN-88-ANULADO)
              MOVE 'BQE0029'         TO CHE-COD-ERROR
              MOVE SPACES            TO CHE-ESTADO-ANT
           END-IF.
      ******************************************************************
      *           2 3 0 0 0 0 - I N S E R T A - B Q D T C H Q          *
      *   - INSERTA FILA EN LA TABLA DE CHEQUES PAGADOS                *
      ******************************************************************
       230000-INSERTA-BQDTCHQ.
           MOVE CHQ-ESTADO-CHEQUE   TO   W-ESTADO-CHEQUE
      *@MCH2-I
      *    IF CHE-88-PONER-CONF-PEN   OR
      *       CHE-88-PONER-REGI-PEN
      *        MOVE CHE-CORASU         TO   W-CORASU
      *    END-IF
           IF CHE-88-PONER-CONF-PEN
               MOVE CHE-CORASU         TO   W-CORASU
           END-IF
           IF CHE-88-PONER-REGI-PEN
               MOVE CHE-LIBRES-ENT(1:2) TO   W-SUBCONCEPTO
           END-IF
      *@MCH2-F
           MOVE CHE-IMPORTE                  TO W-IMPORTE-AUX
           EXEC SQL
                INSERT
                INTO    BQDTCHQ
                       (CHQ_ENTIDAD,        CHQ_CENTRO,
                        CHQ_CUENTA,         CHQ_CHEQUE,
                        CHQ_CLASE_CHEQUE,   CHQ_IMPORTE_PAG,
                        CHQ_FHA_CONTA_PAGO, CHQ_FHA_VALOR_PAGO,
                        CHQ_ENTIDAD_PAGO,   CHQ_OFICINA_PAGO,
                        CHQ_ESTADO_CHEQUE,  CHQ_ESTADO_ANTERI,
                        CHQ_IND_DATOS_ADI,  CHQ_LIBRES,
                        CHQ_IND_CORR,       CHQ_ENTIDAD_CORR,
                        CHQ_CENTRO_CORR,    CHQ_CUENTA_CORR,
                        CHQ_CHEQUE_CORR,    CHQ_ENTIDAD_CHE,
                        CHQ_CENTRO_CHE,     CHQ_USERID_CHE,
                        CHQ_NETNAME_CHE,    CHQ_TIMEST_CHE)
                VALUES (:W-ENTIDAD,         :W-CENTRO,
                        :W-CUENTA,          :W-CHEQUE,
                        :TLN-CLASE-TALONA,  :W-IMPORTE-AUX,
                        :CHE-FECHA-CONTA,   :CHE-FECHA-VALOR,
                        :CHE-ENTIDAD-PAG,   :CHE-CENTRO-PAG,
                        :W-ESTADO-CHEQUE,   :CHE-ESTADO-ANT,
                         ' ',               :W-LIBRES,
                         ' ',                '    ',
                         '    ',             '0000000000',
                         0,                 :CHE-ENTIDAD-PAG,
                        :CHE-CENTRO-PAG,    :CHE-USERID,
                        :CHE-NETNAME,        CURRENT TIMESTAMP)
           END-EXEC
           IF SQLCODE  NOT EQUAL  ZEROS
              MOVE 'BQDTCHQ'           TO   ABC-OBJETO-ERROR
              MOVE 'INSERT BQDTCHQ'    TO   W-ABC-REFERENCIA
              PERFORM 999998-ERROR-DB2
           END-IF.
      ******************************************************************
      *     2 4 0 0 0 0 - C O M P R O B A R - M I N I M O - P E T      *
      *   - VEREMOS SI EL CHEQUE CUMPLE LA CONDICION DE PETICION       *
      *     AUTOMATICA ( MIN-PEDIR-OTRO > NUM-CHEQUES-DISPONIBLES AND  *
      *     NO-PEDIDO-YA-OTRO  ).                                      *
      ******************************************************************
       240000-COMPROBAR-MINIMO-PET.
      **** INICIO AGR SOLO SE DISMINUIRAN LOS DISPONIBLES
           IF TLN-NUM-CHE-DISP > 0
              SUBTRACT  1                 FROM TLN-NUM-CHE-DISP
           END-IF.
      *    COMPUTE W-CHEQUES-DISPONIBLES = TLN-ULTI-CHEQUE - W-CHEQUE
      *    PERFORM 241000-ACCEDE-BQDTCTL
      *    IF CORRECTO
      *       IF ( CTLR-MIN-PET-OTRO >= W-CHEQUES-DISPONIBLES ) AND
      *          ( TLN-PEDIDO-OTRO NOT EQUAL 'S' ) AND
      *          ( TLN-PET-AUT NOT EQUAL 'S' )      AND
      *          ( CTLR-MIN-PET-OTRO NOT EQUAL ZERO )
      *          SET SI-PEDIR-OTRO       TO TRUE
      *          INITIALIZE BQECPET
      *          MOVE W-ENTIDAD          TO PET-ENTIDAD
      *          MOVE W-CENTRO           TO PET-CENTRO-ALTA
      *          MOVE W-CUENTA           TO PET-CUENTA
      *          MOVE SPACES             TO PET-MODELO-CAJERO
      *                                     PET-OFICINA-CAJERO
      *          MOVE 'N'                TO PET-IND-CANCELAC
      *                                     PET-IND-TARJ-LIB
      *          MOVE CHE-TIPO-CUENTA    TO PET-IND-CTA-MANC
      *          MOVE CHE-FECHA-CONTA    TO PET-FHA-PETICION
      *          MOVE TLN-CLASE-TALONA   TO PET-CLASE-TALONA
      ***************I AGR
      *          MOVE CTLR-COD-IMPRESO   TO PET-COD-IMPRESO
      *          MOVE CTLR-NUME-CHEQUES  TO PET-NUME-CHEQUES-9
      ***************F AGR
      *          MOVE SPACES             TO PET-NUM-CHE-DISP
      *          MOVE 'S'                TO PET-IND-CHE-PERS
      *          MOVE CHE-FECHA-CONTA    TO PET-FECHA-ALTA
      *          MOVE CHE-ENTIDAD-PAG    TO PET-ENTIDAD-UMO
      *          MOVE CHE-CENTRO-PAG     TO PET-CENTRO-UMO
      *          MOVE CHE-USERID         TO PET-USERID-UMO
      *          MOVE CHE-NETNAME        TO PET-NETNAME-UMO
      *          EXEC CICS
      *             LINK
      *             PROGRAM  ('BQ2CPET0')
      *             COMMAREA (BQECPET)
      *             NOHANDLE
      *          END-EXEC
      *          IF EIBRESP NOT EQUAL DFHRESP(NORMAL)
      *             PERFORM 999999-ERROR-CICS
      *          ELSE
      *             IF PET-COD-ERROR NOT EQUAL SPACES
      *                MOVE 'BQA0007'          TO CHE-COD-AVISO
      *                MOVE PET-COD-ERROR      TO CHE-VAR-AVISO
      *             ELSE
      *                IF CORRECTO
      *                   MOVE 'S'             TO CHE-PEDI-OTRO
      *                   MOVE 'S'             TO TLN-PEDIDO-OTRO
      *                END-IF
      *             END-IF
      *          END-IF
      *       END-IF
      *    END-IF.
      **** INICIO AGR SOLO SE DISMINUIRAN LOS DISPONIBLES
      ******************************************************************
      *          2 4 1 0 0 0 - A C C E D E - B Q D T C T L
      *   - ACCEDE A LA TABLA DE TIPOS DE TALONARIOS POR EL CODIGO     *
      *     DEL IMPRESOR.                                              *
      ******************************************************************
       241000-ACCEDE-BQDTCTL.
           MOVE ZEROS        TO CTLR-MIN-PET-OTRO.
           EXEC SQL
               SELECT  CTL_MIN_PET_OTRO , CTL_EFECTOS , CTL_COD_IMPRESO,
                       CTL_NUME_CHEQUES
               INTO :CTLR-MIN-PET-OTRO,:CTLR-EFECTOS,:CTLR-COD-IMPRESO,
                    :CTLR-NUME-CHEQUES
                FROM BQDTCTL
               WHERE CTL_COD_IMPRESO = :TLN-COD-IMPRESO
           END-EXEC
           EVALUATE SQLCODE
              WHEN ZERO CONTINUE
              WHEN +100
                 MOVE 'BQA0006'           TO CHE-COD-AVISO
                 SET NO-CORRECTO TO TRUE
              WHEN OTHER
                 MOVE 'BQDTCTL'           TO ABC-OBJETO-ERROR
                 MOVE 'ACCEDE-BQDTCTL'    TO W-ABC-REFERENCIA
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.
      ******************************************************************
      *           2 5 0 0 0 0 - U P D A T E - B Q D T T L N            *
      *   - MOFIFICA EL ESTADO DEL CHEQUE O EL CAMPO PEDIDO-OTRO       *
      ******************************************************************
       250000-UPDATE-BQDTTLN.
           MOVE CHE-ENTIDAD-PAG           TO TLN-ENTIDAD-TLN
           MOVE CHE-CENTRO-PAG            TO TLN-CENTRO-TLN
           MOVE CHE-USERID                TO TLN-USERID-TLN
           MOVE CHE-NETNAME               TO TLN-NETNAME-TLN
           EXEC SQL
              UPDATE BQDTTLN
                 SET TLN_PEDIDO_OTRO    = :TLN-PEDIDO-OTRO,
                     TLN_EST_TALONARIO  = :TLN-EST-TALONARIO,
                     TLN_FHA_PAG_ULTI   = :TLN-FHA-PAG-ULTI,
                     TLN_ENTIDAD_TLN    = :TLN-ENTIDAD-TLN,
                     TLN_CENTRO_TLN     = :TLN-CENTRO-TLN,
                     TLN_USERID_TLN     = :TLN-USERID-TLN,
                     TLN_NETNAME_TLN    = :TLN-NETNAME-TLN,
                     TLN_TIMEST_TLN     = CURRENT TIMESTAMP,
                     TLN_NUM_CHE_DISP   = :TLN-NUM-CHE-DISP
               WHERE CURRENT OF CURTLN
           END-EXEC
           IF SQLCODE NOT EQUAL ZEROS
              MOVE 'BQDTTLN'            TO ABC-OBJETO-ERROR
              MOVE 'UPDATE BQDTTLN'     TO W-ABC-REFERENCIA
              PERFORM 999998-ERROR-DB2
           END-IF.
      ******************************************************************
      *         2 5 5 0 0 0 - U P D A T E - B Q D T C H Q              *
      *   - MOFIFICA EL ESTADO DEL CHEQUE                              *
      ******************************************************************
       255000-UPDATE-BQDTCHQ.
           MOVE CHQ-ESTADO-CHEQUE         TO W-ESTADO-CHEQUE
           MOVE CHE-ENTIDAD-PAG           TO CHQ-ENTIDAD-CHE
           MOVE CHE-CENTRO-PAG            TO CHQ-CENTRO-CHE
           MOVE CHE-USERID                TO CHQ-USERID-CHE
           MOVE CHE-NETNAME               TO CHQ-NETNAME-CHE
      *@MCHQ-I
      *****SE MUEVE LA TRANSACCION, PARA SABER QUIEN MODIFICA.
           MOVE EIBTRNID                  TO CHQ-NETNAME-CHE(5:4)
      *****SI SE VA A PONER EL CHEQUE DISPONIBLE, SE PONE IMPORTE 0
           IF CHQ-88-DISPONIBLE
              MOVE 0                      TO CHE-IMPORTE
           END-IF
      *@MCHQ-F
           EXEC SQL
              UPDATE BQDTCHQ
                 SET CHQ_ESTADO_CHEQUE  = :W-ESTADO-CHEQUE,
      *@MCHQ-I
                     CHQ_ESTADO_ANTERI  = :CHE-ESTADO-ANT,
      *@MCHQ-F
                     CHQ_IMPORTE_PAG    = :CHE-IMPORTE,
                     CHQ_LIBRES         = :W-LIBRES,
                     CHQ_ENTIDAD_CHE    = :CHQ-ENTIDAD-CHE,
                     CHQ_CENTRO_CHE     = :CHQ-CENTRO-CHE ,
                     CHQ_USERID_CHE     = :CHQ-USERID-CHE ,
                     CHQ_NETNAME_CHE    = :CHQ-NETNAME-CHE,
                     CHQ_TIMEST_CHE     = CURRENT TIMESTAMP
               WHERE CHQ_ENTIDAD = :W-ENTIDAD  AND
                     CHQ_CENTRO  = :W-CENTRO   AND
                     CHQ_CUENTA  = :W-CUENTA   AND
                     CHQ_CHEQUE  = :W-CHEQUE   AND
                     CHQ_TIMEST_CHE = :CHQ-TIMEST-CHE
           END-EXEC
           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
              WHEN +100
                 SET NO-CORRECTO TO TRUE
                 MOVE 'BQE0064'            TO CHE-COD-ERROR
                 MOVE W-CHEQUE             TO W-CHEQUE-NUM
                 MOVE W-CHEQUE-NUM         TO CHE-VAR-ERROR(1:9)
                 MOVE '/'                  TO CHE-VAR-ERROR(10:1)
                 MOVE W-CUENTA             TO CHE-VAR-ERROR(11:10)
              WHEN OTHER
                 MOVE 'BQDTCHQ'            TO ABC-OBJETO-ERROR
                 MOVE 'UPDATE BQDTCHQ'     TO W-ABC-REFERENCIA
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.
      *
       255000-UPDATE-BQDTCHQ-EXT.
      *-------------------------*
           MOVE CHQ-ESTADO-CHEQUE         TO W-ESTADO-CHEQUE
           MOVE CHE-ENTIDAD-PAG           TO CHQ-ENTIDAD-CHE
           MOVE CHE-CENTRO-PAG            TO CHQ-CENTRO-CHE
           MOVE CHE-USERID                TO CHQ-USERID-CHE
           MOVE CHE-NETNAME               TO CHQ-NETNAME-CHE
      *@MCHQ-I
      *****SE MUEVE LA TRANSACCION, PARA SABER QUIEN MODIFICA.
           MOVE EIBTRNID                  TO CHQ-NETNAME-CHE(5:4)
      *****SI SE VA A PONER EL CHEQUE DISPONIBLE, SE PONE IMPORTE 0
           IF CHQ-88-DISPONIBLE
              MOVE 0                      TO CHE-IMPORTE
           END-IF
      *@MCHQ-F
           EXEC SQL
              UPDATE BQDTCHQ
                 SET CHQ_ESTADO_CHEQUE  = :W-ESTADO-CHEQUE,
      *@MCHQ-I
                     CHQ_ESTADO_ANTERI  = :CHE-ESTADO-ANT,
      *@MCHQ-F
                     CHQ_IMPORTE_PAG    = :CHE-IMPORTE,
      *2006-07-035-INI
                     CHQ_FHA_CONTA_PAGO = :W-CONTA,
                     CHQ_FHA_VALOR_PAGO = :W-VALOR,
      *2006-07-035-FIN
                     CHQ_LIBRES         = :W-LIBRES,
                     CHQ_ENTIDAD_CHE    = :CHQ-ENTIDAD-CHE,
                     CHQ_CENTRO_CHE     = :CHQ-CENTRO-CHE ,
                     CHQ_USERID_CHE     = :CHQ-USERID-CHE ,
                     CHQ_NETNAME_CHE    = :CHQ-NETNAME-CHE,
                     CHQ_TIMEST_CHE     = CURRENT TIMESTAMP
               WHERE CHQ_ENTIDAD = :W-ENTIDAD  AND
                     CHQ_CENTRO  = :W-CENTRO   AND
                     CHQ_CUENTA  = :W-CUENTA   AND
                     CHQ_CHEQUE  = :W-CHEQUE   AND
                     CHQ_TIMEST_CHE = :CHQ-TIMEST-CHE
           END-EXEC
           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
              WHEN +100
                 SET NO-CORRECTO TO TRUE
                 MOVE 'BQE0064'            TO CHE-COD-ERROR
                 MOVE W-CHEQUE             TO W-CHEQUE-NUM
                 MOVE W-CHEQUE-NUM         TO CHE-VAR-ERROR(1:9)
                 MOVE '/'                  TO CHE-VAR-ERROR(10:1)
                 MOVE W-CUENTA             TO CHE-VAR-ERROR(11:10)
              WHEN OTHER
                 MOVE 'BQDTCHQ'            TO ABC-OBJETO-ERROR
                 MOVE 'UPDATE BQDTCHQ'     TO W-ABC-REFERENCIA
                 PERFORM 999998-ERROR-DB2
           END-EVALUATE.
      *
      /*****************************************************************
      *          2 6 0 0 0 0 - C I E R R A - C U R T L N               *
      *   - CIERRA EL CURSOR CURTLN YA ABIERTO, DESBLOQUEANDO LA FILA. *
      ******************************************************************
       260000-CIERRA-CURTLN.
           EXEC SQL
              CLOSE CURTLN
           END-EXEC
           IF SQLCODE NOT EQUAL ZEROS
              MOVE 'BQDTTLN'         TO ABC-OBJETO-ERROR
              MOVE 'CLOSE CURTLN'    TO W-ABC-REFERENCIA
              PERFORM 999998-ERROR-DB2
           END-IF.
      ******************************************************************
      *             9 9 9 9 9 8 - E R R O R - D B 2                    *
      ******************************************************************
       999998-ERROR-DB2.
           MOVE 'S'           TO ABC-ABEND
           MOVE 'BQ2CCHE0'    TO ABC-PROGRAMA
           MOVE SQLCODE       TO ABC-SQLCODE
           MOVE SQLERRM       TO ABC-SQLERRM
           EXEC CICS
                LINK PROGRAM('QG1CABC')
                COMMAREA(QGECABC)
           END-EXEC.
      ******************************************************************
      *              9 9 9 9 9 9 - E R R O R - C I C S                 *
      ******************************************************************
       999999-ERROR-CICS.
           INITIALIZE         QGECABC
           MOVE 'S'           TO ABC-ABEND
           MOVE 'BQ2CCHE0'    TO ABC-PROGRAMA
           MOVE W-ABC-REFERENCIA  TO ABC-REFERENCIA
           MOVE EIBFN         TO ABC-EIBFN
           MOVE EIBRCODE      TO ABC-EIBRCODE
           MOVE EIBRSRCE      TO ABC-EIBRSRCE
           MOVE EIBRESP       TO ABC-EIBRESP1
           MOVE EIBRESP2      TO ABC-EIBRESP2
           EXEC CICS
              LINK PROGRAM('QG1CABC')
              COMMAREA(QGECABC)
           END-EXEC.
      ******************************************************************
      *                  3 0 0 0 0 0 - F I N A L                       *
      ******************************************************************
       300000-FINAL.
           EXEC CICS
              RETURN
           END-EXEC.
      *@M091-I
      ******************************************************************
      *                  259000-DELETE-BQDTDCC                         *
      *                                                                *
      * BORRA LA CUENTA DE ESPERA, RETENCION Y NUMERO DE MOVIMENTO DE  *
      * LA TABLA BQDTDCC                                               *
      ******************************************************************
      *
       259000-DELETE-BQDTDCC.

           EXEC SQL
              DELETE FROM BQDTDCC
              WHERE DCC_ENTIDAD = :W-ENTIDAD AND
                    DCC_CENTRO  = :W-CENTRO  AND
                    DCC_CUENTA  = :W-CUENTA  AND
                    DCC_CHEQUE  = :W-CHEQUE
           END-EXEC
           MOVE SQLCODE            TO W-SQLCODE-CHQ
           IF SQLCODE = +100
             SET NO-E-CHEQUE-DCC   TO TRUE
           ELSE
             IF SQLCODE = 0
               SET E-CHEQUE-DCC    TO TRUE
               PERFORM 259100-INSERT-BGDTMOD
             ELSE
               MOVE 'BQDTDCC'      TO ABC-OBJETO-ERROR
               MOVE 'DEL BQDTDCC'  TO W-ABC-REFERENCIA
               PERFORM 999998-ERROR-DB2
             END-IF
           END-IF.
      ******************************************************************
      *                  259100-INSERT-BGDTMOD                         *
      *                                                                *
      * INSERTO UNA FILA EN LA TABLA DE MODIFICACIONES INFORMANDO LA   *
      * OPERACION REALIZADA SOBRE LA TABLA BQDTDCC                     *
      ******************************************************************
      *
       259100-INSERT-BGDTMOD.

            MOVE CHE-ENTIDAD                    TO MOD-ENTIDAD-UMO
            MOVE CHE-CENTRO-ALTA                TO MOD-CENTRO-UMO
            MOVE CHE-USERID                     TO MOD-USERID-UMO
            MOVE 'BQDTDCC'                      TO MOD-TABLA
      *
            MOVE W-ENTIDAD                      TO W-MOD-ENTIDAD
            MOVE W-CENTRO                       TO W-MOD-CENTRO-ALTA
            MOVE W-CUENTA                       TO W-MOD-CUENTA
            MOVE W-CHEQUE                       TO W-MOD-CHEQUE
            MOVE W-MOD-CLAVE                    TO MOD-CLAVE
            MOVE 'DELETE BQDTDCC'               TO MOD-REFEREN
      *
            MOVE 'BQDTDCC   '                   TO MOD-NOMBRE-CAMPO
            MOVE W-MOD-CLAVE                    TO MOD-VALOR-ANT
            MOVE SPACES                         TO MOD-VALOR-ACT
            EXEC SQL

            INSERT INTO BGDTMOD
                VALUES (CURRENT TIMESTAMP, :MOD-ENTIDAD-UMO,
                   :MOD-CENTRO-UMO, :MOD-USERID-UMO, :MOD-NETNAME-UMO,
                   :MOD-TABLA, :MOD-CLAVE,
                   :MOD-REFEREN,      :MOD-NOMBRE-CAMPO, :MOD-VALOR-ANT,
                   :MOD-VALOR-ACT)
            END-EXEC

            IF SQLCODE NOT EQUAL ZEROS
                MOVE 'BGDTMOD'      TO ABC-OBJETO-ERROR
                MOVE 'INS BGDTMOD'  TO W-ABC-REFERENCIA
                PERFORM 999998-ERROR-DB2
            END-IF.
      *@M099-I
      ******************************************************************
      *           22222-ACCEDE-BQDTCTL                                 *
      *                                                                *
      * ACCEDE A LA TABLA BQDTCTL PARA OBTENER SI EL TALONARIO ES DE   *
      * CONTICHEQUES (CAMPO AUTO6000)                                  *
      ******************************************************************
      *
       22222-ACCEDE-BQDTCTL.

            MOVE TLN-COD-IMPRESO TO CTLR-COD-IMPRESO

            EXEC SQL
             SELECT  CTL_AUTO6000,
                     CTL_LIBRES
               INTO :CTLR-AUTO6000,
                    :CTLR-LIBRES
               FROM BQDTCTL
               WHERE CTL_COD_IMPRESO = :CTLR-COD-IMPRESO
            END-EXEC
            EVALUATE SQLCODE
               WHEN ZERO
                  IF CTLR-AUTO6000 = 'S'
                    MOVE CTLR-AUTO6000       TO CHE-LIBRES-SAL(1:1)
                    MOVE CTLR-LIBRES(4:5)    TO CHE-LIBRES-SAL(2:5)
                  ELSE
                    MOVE 'N'                 TO CHE-LIBRES-SAL(1:1)
                    CONTINUE
                  END-IF
               WHEN +100
                  MOVE 'BQA0006'           TO CHE-COD-AVISO
                  SET NO-CORRECTO TO TRUE
               WHEN OTHER
                  MOVE 'BQDTCTL'           TO ABC-OBJETO-ERROR
                  MOVE 'ACCEDE-BQDTCTL'    TO W-ABC-REFERENCIA
                  PERFORM 999998-ERROR-DB2
            END-EVALUATE.
      *@M099-F
      **************   FIN CODIGO FUENTE DE BQ2CCHE0     ***************
      ******************************************************************
