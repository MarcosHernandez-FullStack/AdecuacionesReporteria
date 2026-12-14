      *  BG4C3060: GENERA EL FICHERO PENDIENTE DE CHEQUES              *00010002
      ******************************************************************00020001
      *                                                                *00030001
      *                    IDENTIFICATION DIVISION                     *00040001
      *                                                                *00050001
      ******************************************************************00060001
      *                                                                 00070001
       IDENTIFICATION DIVISION.                                         00080001
      *                                                                 00090001
       PROGRAM-ID. BG4C3060.                                            00100002
       AUTHOR. BANCO CONTINENTAL.                                       00110001
      *                                                                 00120001
      ******************************************************************00130001
      *                         BG4C3060                               *00140002
      *                         --------                               *00150001
      *                                                                *00160001
      *  OBTIENE LA INFORMACION NECESARIA PARA LA GENERACION DEL       *00170001
      *  ARCHIVO FISICO DE LA PENDIENTE DE CHEQUES.                    *00180002
      *                                                                *00190001
      *  LA INFORMACION ES OBTENIDA A PARTIR DE LA DESCARGA DE LAS     *00200001
      *  TABLAS : BQDTCHQ , BQDTDCC Y BGDTMAE.                         *00210002
      *  ORDENADO POR CUENTA, CHEQUE                                   *00220002
      *                                                                *00230001
      *  OBSERVACIONES:                                                *00240001
      *  --------------                                                *00250001
      *  - SE SELECCIONAN : CHEQUES EN ESTADO 'A' PENDIENTE DE EMPAREJ.*00260002
      *    (CHEQUES DE GERENCIA).                                      *00270002
      *    CHEQUES EN ESTADO '9' OR CHEQUES EN ESTADO '2' QUE SU ESTADO*00280002
      *    ANTERIOR HAYA SIDO '9'  (CHEQUES CERTIFICADOS).             *00290002
      *                                                                *00300001
      *  SUBRUTINAS UTILIZADAS:                                        *00310001
      *  ----------------------                                        *00320001
      *  - BR8CINC0 : TRATA LAS INCIDENCIAS OCURRIDAS EN EL PROCESO    *00330001
      *                                                                *00340001
      *  FICHEROS/TABLAS/AREAS                                         *00350001
      *  ----------------------                                        *00360001
      *                                                                *00370001
      *    E1DQCHQ0        E        DESCARGA DE LA TABLA BQDTCHQ       *00380002
      *    E1DQDCC0        E        DESCARGA DE LA TABLA BQDTDCC       *00390002
      *    S1DQREF0        S        ARCHIVO PARA GENERAR EL REPORTE    *00400002
      *    BRECINC        E/S       AREA DE COM MODULO BR8CINC0        *00410001
      *                                                                *00420001
      *  INCIDENCIAS POSIBLES:                                         *00430001
      *  ---------------------                                         *00440001
      *  - ARCHIVO E1DQCHQ0 ESTE VACIO                                 *00450002
      *                                                                *00460001
      *  CODIGOS DE RETORNO:                                           *00470001
      *  -------------------                                           *00480001
      *  - 00 : NO SE HA PRODUCIDO NINGUNA INCIDENCIA                  *00490001
      *  - 03 : NO EXISTE REGISTROS EN ARCHIVO E1DQCHQ0                *00500002
      *                                                                *00510001
      * 201205071   LCP  MAYO 2012 SE MODIFICA LA OBTENCION DE LA      *00511003
      *                            DIVISA DEL CHEQUE                   *00512003
      ******************************************************************00520001
      ******************************************************************00530001
      *                                                                *00540001
      *                    ENVIRONMENT DIVISION                        *00550001
      *                                                                *00560001
      ******************************************************************00570001
      *                                                                 00580001
       ENVIRONMENT DIVISION.                                            00590001
       CONFIGURATION SECTION.                                           00600001
       INPUT-OUTPUT SECTION.                                            00610001
       FILE-CONTROL.                                                    00620001
           SELECT E1DQCHQ0             ASSIGN TO E1DQCHQ0.              00630002
           SELECT E1DQDCC0             ASSIGN TO E1DQDCC0.              00640002
           SELECT S1DQREF0             ASSIGN TO S1DQREF0.              00650002
      *                                                                 00660001
      ******************************************************************00670001
      *                                                                *00680001
      *                       DATA DIVISION                            *00690001
      *                                                                *00700001
      ******************************************************************00710001
      *                                                                 00720001
       DATA DIVISION.                                                   00730001
       FILE SECTION.                                                    00740001
      *                                                                 00750001
      ******************************************************************00760001
      *                                                                *00770001
      * E1DQCHQ0 ==> FICHERO DE LA DESCARGA DE LA TABLA CHEQUES PAGADOS*00780002
      *                                                                *00790001
      ******************************************************************00800001
      *                                                                 00810001
       FD  E1DQCHQ0                                                     00820002
           RECORDING MODE F                                             00830001
           LABEL RECORDS ARE STANDARD                                   00840001
           BLOCK CONTAINS 0 RECORDS                                     00850001
           DATA RECORD IS REG-E1DQCHQ0.                                 00860002
       01  REG-E1DQCHQ0     PIC X(155).                                 00870002
      *                                                                 00880001
      ******************************************************************00890001
      *                                                                *00900001
      * E1DQDCC0 ==> FICHERO DE LA DESCARGA DE LA TABLA DE DAT-COMP-CHQ*00910002
      *                                                                *00920001
      ******************************************************************00930001
      *                                                                 00940001
       FD  E1DQDCC0                                                     00950002
           RECORDING MODE F                                             00960001
           LABEL RECORDS ARE STANDARD                                   00970001
           BLOCK CONTAINS 0 RECORDS                                     00980001
           DATA RECORD IS REG-E1DQDCC0.                                 00990002
       01  REG-E1DQDCC0     PIC X(360).                                 01000002
      *                                                                 01010001
      ******************************************************************01020001
      *                                                                *01030001
      * S1DQREF0 ==> FICHERO DE DATOS DE LA PENDIENTE DE CHEQUES       *01040002
      *                                                                *01050001
      ******************************************************************01060001
      *                                                                 01070001
       FD  S1DQREF0                                                     01080002
           RECORDING MODE F                                             01090001
           LABEL RECORDS ARE STANDARD                                   01100001
           BLOCK CONTAINS 0 RECORDS                                     01110001
           DATA RECORD IS REG-S1DQREF0.                                 01120002
       01  REG-S1DQREF0     PIC X(150).                                 01130002
      *                                                                 01140001
      ******************************************************************01150001
      *                                                                *01160001
      *               WORKING-STORAGE SECTION                          *01170001
      *                                                                *01180001
      ******************************************************************01190001
      *                                                                 01200001
       WORKING-STORAGE SECTION.                                         01210001
      *                                                                 01220001
      *********  IDENTIFICADOR DE INICIO DE WORKING STORAGE  ***********01230001
      *                                                                 01240001
       01  LT-INICIO-WS.                                                01250001
           05 LT-INICIO-W             PIC X(41)                         01260001
              VALUE '*** INICIO WORKING STORAGE (BG4C3060) ***'.        01270002
      *                                                                 01280001
      **********  DECLARACION DEL AREA DE COMUNICACION DE DB2  *********01290001
      *                                                                 01300001
           EXEC SQL                                                     01310001
             INCLUDE SQLCA                                              01320001
           END-EXEC.                                                    01330001
      *                                                                 01340001
      **********  DECLARACION DE LA TABLA MAESTRA  *********************01350002
      *                                                                 01360001
           EXEC SQL                                                     01370001
             INCLUDE BGGTMAE                                            01380002
           END-EXEC.                                                    01390001
      *                                                                 01400001
      **********   COPY COBOL DE LA TABLA MAESTRA  *********************01410002
      *                                                                 01420001
           EXEC SQL                                                     01430001
             INCLUDE BGTCMAE                                            01440001
           END-EXEC.                                                    01450001
      *201205071-INI                                                    01460003
      *    TABLA TALONARIOS                                             01461003
           EXEC SQL                                                     01462003
              INCLUDE BQGTTLN                                           01463003
           END-EXEC.                                                    01464003
                                                                        01465003
           EXEC SQL                                                     01466003
              INCLUDE BQTCTLN                                           01467003
           END-EXEC.                                                    01468003
                                                                        01469003
      *    TABLA DE TIPOS DE TAL.                                       01469103
           EXEC SQL                                                     01469203
              INCLUDE BQGTCTL                                           01469303
           END-EXEC.                                                    01469403
      *201205071-FIN                                                    01469503
      **********  COPY COBOL DE LA TABLA DE CHEQUES BQDTCHQ  ***********01470001
      *                                                                 01480001
           COPY BQTCCHQ.                                                01490001
      *                                                                 01500001
      **********  COPY COBOL DE LA TABLA DE DATOS COMPLEM DE CHQ  ******01510001
      *                                                                 01520001
           COPY BQTCDCC.                                                01530001
      *                                                                 01540002
      **********  COPY COBOL DEL ARCHIVO DE LA PENDIENTE DE CHEQUES ****01550002
      *                                                                 01560002
           COPY BQECPDT.                                                01570002
      *                                                                 01580001
      **********  COPY AREA DE COMUN-MODULO BR8CINC0 INCIDENCIAS  ******01590001
      *                                                                 01600001
           COPY BRECINC.                                                01610001
      *                                                                 01620001
      ***************  VARIABLES DE TRABAJO  ***************************01630001
      *                                                                 01640001
       01  VARIABLES.                                                   01650001
           05 W-CHEQUE-TLN        PIC S9(08) COMP-3 VALUE ZEROS.        01660003
           05 W-SQLCODE           PIC -ZZ9.                             01660103
           05 W-RETURN-CODE       PIC 9(02)     VALUE ZEROS.            01661003
           05 WS-CENTRO-CONTAB    PIC X(04)     VALUE SPACES.           01670002
           05 WS-DIVISA           PIC X(04)     VALUE SPACES.           01680002
           05 WS-BENEFICIARIO     PIC X(40)     VALUE SPACES.           01690002
           05 WS-COMPRADOR        PIC X(40)     VALUE SPACES.           01700002
           05 WS-ESPERA           PIC X(18)     VALUE SPACES.           01710002
           05 W-CUENTA.                                                 01711003
              10 W-CODISER        PIC X(02).                            01712003
              10 FILLER           PIC X(08).                            01713003
           05 W-FECHA.                                                  01720001
              10 W-ANO            PIC 9(02).                            01730001
              10 W-MES            PIC 9(02).                            01740001
              10 W-DIA            PIC 9(02).                            01750001
           05 W-TIEMPO.                                                 01760001
              10 W-HORA           PIC 9(02).                            01770001
              10 W-MINUTOS        PIC 9(02).                            01780001
              10 W-SEGUNDOS       PIC 9(02).                            01790001
           05 W-FECHA-ACTUAL.                                           01800001
              10 W-ANO-AAAA.                                            01810001
                 15 W-SIGLO-ACTUAL PIC 9(02).                           01820001
                 15 W-ANO-ACTUAL   PIC 9(02).                           01830001
              10 W-FILLER          PIC X(01) VALUE '-'.                 01840001
              10 W-MES-ACTUAL      PIC 9(02).                           01850001
              10 W-FILLER          PIC X(01) VALUE '-'.                 01860001
              10 W-DIA-ACTUAL      PIC 9(02).                           01870001
              10 W-FILLER          PIC X(01) VALUE '-'.                 01880001
              10 W-HOR-ACTUAL      PIC 9(02).                           01890001
              10 W-FILLER          PIC X(01) VALUE '.'.                 01900001
              10 W-MIN-ACTUAL      PIC 9(02).                           01910001
              10 W-FILLER          PIC X(01) VALUE '.'.                 01920001
              10 W-SEG-ACTUAL      PIC 9(02).                           01930001
      *                                                                 01940001
      **********************  CONSTANTES  ******************************01950001
      *                                                                 01960001
       01  CONSTANTES.                                                  01970001
           05 CTE-SIGLOXX         PIC 9(02) VALUE 19.                   01980001
           05 CTE-SIGLOXXI        PIC 9(02) VALUE 20.                   01990001
           05 CTE-COD-RET-03      PIC X(02) VALUE '03'.                 02000001
           05 CTE-COD-RET-05      PIC X(02) VALUE '05'.                 02010001
           05 CTE-COD-RET-06      PIC X(02) VALUE '06'.                 02020001
           05 CTE-PGRNAME         PIC X(08) VALUE 'BG4C3060'.           02030002
           05 CTE-RUTINA-INCIDEN  PIC X(08) VALUE 'BR8CINC0'.           02040001
           05 CTE-RUTINA-ENTIDAD  PIC X(08) VALUE 'TC8C3010'.           02050001
           05 CTE-FECHA           PIC X(20) VALUE SPACES.               02060001
           05 CTE-I               PIC X(01) VALUE 'I'.                  02070001
           05 CTE-F               PIC X(01) VALUE 'F'.                  02080001
           05 CTE-X               PIC X(01) VALUE 'X'.                  02090001
           05 CTE-INICIO          PIC X(85) VALUE                       02100001
              'INICIO DEL REPORTE DE LA PENDTE DE CHEQUES-GERENCIA'.    02110002
           05 CTE-VAR-FIN         PIC X(82) VALUE                       02120001
              'FINAL DEL REPORTE DE LA PENDTE DE CHEQUES-GERENCIA'.     02130002
           05 CTE-MENSAJE         PIC X(69) VALUE                       02140001
              'NO SE ENCONTRARON DATOS EN EL ARCHIVO E1DQCHQ0'.         02150002
           05 CTE-INC-RUTINA.                                           02160001
              10 FILLER           PIC X(05) VALUE 'RTNA='.              02170001
              10 CTE-RUTINA       PIC X(08) VALUE SPACES.               02180001
              10 FILLER           PIC X(07) VALUE '  CONT='.            02190001
              10 CTE-ENTIDAD      PIC X(04) VALUE SPACES.               02200001
              10 CTE-CENTRO-ALTA  PIC X(04) VALUE SPACES.               02210001
              10 CTE-CUENTA       PIC X(10) VALUE SPACES.               02220001
              10 FILLER           PIC X(07) VALUE '  SQLC='.            02230001
              10 CTE-SQLCODE      PIC -ZZZ9 VALUE ZEROS.                02240001
              10 FILLER           PIC X(08) VALUE '  TABLA='.           02250001
              10 CTE-TABLENAME    PIC X(16) VALUE SPACES.               02260001
      *                                                                 02270001
       01  CONSTANTES-DE-ERROR.                                         02280001
           02 CON-ERR-00              PIC X(02)     VALUE '00'.         02290001
      *                                                                 02300001
      *********************+****  SWITCHES  ****************************02310001
      *                                                                 02320001
       01  SW-SWITCHES.                                                 02330001
           02 SW-FIN-E1DQCHQ0     PIC X(01)  VALUE 'N'.                 02340002
              88 FIN-E1DQCHQ0                VALUE 'S'.                 02350002
           02 SW-FIN-E1DQDCC0     PIC X(01)  VALUE 'N'.                 02360002
              88 FIN-E1DQDCC0                VALUE 'S'.                 02370002
      *                                                                 02380001
      *********  IDENTIFICADOR DE FINAL DE WORKING STORAGE  ************02390001
      *                                                                 02400001
       01  LT-FINAL-WS.                                                 02410001
           05 LT-FINAL-W             PIC X(41)                          02420001
              VALUE '*** FINAL  WORKING STORAGE (BG4C3060) ***'.        02430002
      *                                                                 02440001
      ******************************************************************02450001
      *                                                                *02460001
      *                       LINKAGE SECTION                          *02470001
      *                                                                *02480001
      ******************************************************************02490001
      *                                                                 02500001
      * 20121018-FIN                                                    02501003
      *LINKAGE SECTION.                                                 02510003
      *01  REG-PARM.                                                    02520003
      *    05  PARM-LONG      PIC X(02).                                02530003
      *    05  PARM-TAREA     PIC X(04).                                02540003
      *20121018-FIN                                                     02541003
      *                                                                 02550001
      ******************************************************************02560001
      *                                                                *02570001
      *                      PROCEDURE DIVISION                        *02580001
      *                                                                *02590001
      ******************************************************************02600001
      *                                                                 02610001
      *20121018-INI                                                     02611003
      *PROCEDURE DIVISION  USING REG-PARM.                              02620003
       PROCEDURE DIVISION.                                              02621003
      *20121018-FIN                                                     02622003
      *----------------------------------*                              02630001
      *                                                                 02640001
           PERFORM 1000-INICIO.                                         02650001
      *                                                                 02660001
           PERFORM 2000-PROCESO UNTIL CHQ-CLAVE = HIGH-VALUES           02670002
                                  AND DCC-CLAVE = HIGH-VALUES.          02680002
      *                                                                 02690001
           PERFORM 3000-FINAL.                                          02700001
      *                                                                 02710001
           STOP RUN.                                                    02720001
      *                                                                 02730001
      ******************************************************************02740001
      *                       1000-INICIO                              *02750001
      *                                                                *02760001
      * - LLAMA A LA RUTINA DE INCIDENCIAS.                            *02770001
      * - ABRE LOS ARCHIVOS.                                           *02780001
      * - LEE EL ARCHIVO E1DQCHQ0 Y E1DQDCC0                           *02790002
      * - SI NO ENCUENTRA REGISTROS EN EL ARCHIVO DE ENTRADA GRABA     *02800001
      *   INCIDENCIAS Y TERMINA EL PROGRAMA.                           *02810001
      ******************************************************************02820001
      *                                                                 02830001
       1000-INICIO.                                                     02840001
      *-----------*                                                     02850001
           INITIALIZE BRECINC.                                          02860001
      *                                                                 02870001
           MOVE CTE-PGRNAME      TO INC-NOM-PROG.                       02880001
           MOVE CTE-I            TO INC-PROCESO.                        02890001
           MOVE CTE-INICIO       TO INC-DAT-INICIO.                     02900001
           PERFORM 9000-INCIDENCIAS.                                    02910001
      *                                                                 02920001
           OPEN  INPUT E1DQCHQ0                                         02930002
                       E1DQDCC0                                         02940002
                OUTPUT S1DQREF0.                                        02950002
      *                                                                 02960001
           PERFORM 9000-CARGA-FECHAS.                                   02970001
           DISPLAY 'LEE CHQ0'                                           02971003
           PERFORM 1100-LEER-ARCHIVO-E1DQCHQ0.                          02980002
           DISPLAY 'LEE-DCC'                                            02981003
           PERFORM 1100-LEER-ARCHIVO-E1DQDCC0.                          02990002
      *                                                                 03000001
           IF FIN-E1DQCHQ0 OR FIN-E1DQDCC0                              03010002
              MOVE CTE-X              TO INC-PROCESO                    03020001
              MOVE CTE-COD-RET-03     TO INC-COD-ERROR                  03030001
              MOVE CTE-COD-RET-03     TO W-RETURN-CODE                  03040001
              MOVE CTE-MENSAJE        TO INC-VAR-INCIDENCIA             03050001
              PERFORM 9000-INCIDENCIAS                                  03060001
           END-IF.                                                      03070001
      *                                                                 03080001
      ******************************************************************03090001
      *                1100-LEER-ARCHIVO-E1DQCHQ0                      *03100002
      *                                                                *03110001
      * LECTURA DE LA TABLA DE CHEQUES PAGADOS                         *03120002
      ******************************************************************03130001
      *                                                                 03140001
       1100-LEER-ARCHIVO-E1DQCHQ0.                                      03150002
      *--------------------------*                                      03160001
           READ E1DQCHQ0 INTO BQTCCHQ                                   03170002
             AT END                                                     03180001
                SET FIN-E1DQCHQ0 TO TRUE                                03190002
                MOVE HIGH-VALUES TO CHQ-CLAVE                           03200002
                DISPLAY 'HIGH-VALUE CHQ'                                03201003
           END-READ.                                                    03210001
      *                                                                 03220001
      ******************************************************************03230001
      *                1100-LEER-ARCHIVO-E1DQDCC0                      *03240002
      *                                                                *03250001
      * LECTURA DE LA DESCARGA DE LA TABLA DE DATOS COMPLEMENTARIOS CHQ*03260002
      ******************************************************************03270001
      *                                                                 03280001
       1100-LEER-ARCHIVO-E1DQDCC0.                                      03290002
      *--------------------------*                                      03300001
           READ E1DQDCC0 INTO BQTCDCC                                   03310002
             AT END                                                     03320001
                SET FIN-E1DQDCC0 TO TRUE                                03330002
                MOVE HIGH-VALUES TO DCC-CLAVE                           03340002
                DISPLAY 'HIGH-VALUE DCC'                                03341003
           END-READ.                                                    03350001
      *                                                                 03360001
      ******************************************************************03370001
      *                       2000-PROCESO                             *03380001
      *                                                                *03390001
      ******************************************************************03400001
      *                                                                 03410001
       2000-PROCESO.                                                    03420001
      *------------*                                                    03430001
           IF CHQ-CLAVE < DCC-CLAVE                                     03440002
              PERFORM 2100-GRABAR-DATOS                                 03450002
              PERFORM 1100-LEER-ARCHIVO-E1DQCHQ0                        03460002
           ELSE                                                         03470001
              IF CHQ-CLAVE > DCC-CLAVE                                  03480002
                 PERFORM 1100-LEER-ARCHIVO-E1DQDCC0                     03490002
              ELSE                                                      03500001
                 MOVE DCC-BENEFICIARIO TO WS-BENEFICIARIO               03510002
                 MOVE DCC-COMPRADOR    TO WS-COMPRADOR                  03520002
                 MOVE DCC-ESPERA       TO WS-ESPERA                     03530002
                 PERFORM 1100-LEER-ARCHIVO-E1DQDCC0                     03540002
              END-IF                                                    03550001
           END-IF.                                                      03560001
      *                                                                 03570001
      ******************************************************************03580001
      *                     2100-GRABAR-DATOS                          *03590001
      *                                                                *03600001
      ******************************************************************03610001
      *                                                                 03620001
       2100-GRABAR-DATOS.                                               03630001
      *-----------------*                                               03640001
           DISPLAY CHQ-CENTRO '-' CHQ-CUENTA                            03641003
           PERFORM 2110-OBTENER-DIVISA.                                 03650002
      *201205071-INI                                                    03660003
           PERFORM 2111-OBTENER-DIVISA-CHEQUE.                          03661003
      *201205071-FIN                                                    03662003
           INITIALIZE BQECPDT.                                          03670002
      *                                                                 03680001
           MOVE CHQ-ENTIDAD        TO PDT-ENTIDAD.                      03690002
           MOVE CHQ-CENTRO         TO PDT-CENTRO.                       03700002
           MOVE CHQ-CUENTA         TO PDT-CUENTA.                       03710002
           MOVE CHQ-CHEQUE         TO PDT-CHEQUE.                       03720002
           MOVE WS-DIVISA          TO PDT-DIVISA.                       03730002
           MOVE WS-CENTRO-CONTAB   TO PDT-CENTRO-CONTAB.                03740002
           MOVE CHQ-LIBRES (14:2)  TO PDT-TIPO.                         03750002
           MOVE CHQ-LIBRES (1:3)   TO PDT-CORASU.                       03760002
           MOVE CHQ-IMPORTE-PAG    TO PDT-IMPORTE-PAG.                  03770002
           MOVE CHQ-FHA-CONTA-PAGO TO PDT-FHA-CONTA-PAGO.               03780002
           MOVE CHQ-USERID-CHE     TO PDT-USERID-CHE.                   03790002
           MOVE CHQ-CLASE-CHEQUE   TO PDT-CLASE-CHEQUE.                 03800002
           MOVE CHQ-ESTADO-CHEQUE  TO PDT-ESTADO-CHEQUE.                03810002
           MOVE CHQ-ESTADO-ANTERI  TO PDT-ESTADO-ANTERI.                03820002
           MOVE CHQ-OFICINA-PAGO   TO PDT-OFICINA-PAGO.                 03830002
           MOVE WS-ESPERA          TO PDT-ESPERA.                       03840002
           IF CHQ-ESTADO-CHEQUE = 'A'   OR                              03850002
             (CHQ-ESTADO-CHEQUE = '2' AND CHQ-ESTADO-ANTERI = 'A')      03851002
              MOVE '09'               TO PDT-PRODUCTO                   03860002
              MOVE WS-BENEFICIARIO    TO PDT-NOMBRE                     03870002
           ELSE                                                         03880002
              MOVE '18'               TO PDT-PRODUCTO                   03890002
              MOVE WS-COMPRADOR       TO PDT-NOMBRE                     03900002
           END-IF.                                                      03910002
      *                                                                 03920001
           WRITE REG-S1DQREF0 FROM BQECPDT.                             03930002
           MOVE SPACES TO WS-BENEFICIARIO WS-COMPRADOR WS-ESPERA.       03940002
      *                                                                 03950002
      ******************************************************************03960002
      *                     2110-OBTENER-DIVISA                        *03970002
      *                                                                *03980002
      ******************************************************************03990002
      *                                                                 04000002
       2110-OBTENER-DIVISA.                                             04010002
      *-------------------*                                             04020002
           MOVE CHQ-ENTIDAD           TO MAE-ENTIDAD.                   04030002
           MOVE CHQ-CENTRO            TO MAE-CENTRO-ALTA.               04040002
           MOVE CHQ-CUENTA            TO MAE-CUENTA.                    04050002
      *                                                                 04060002
           EXEC SQL                                                     04070002
             SELECT  MAE_DIVISA,  MAE_CENTRO_CONTAB                     04080002
             INTO   :MAE-DIVISA, :MAE-CENTRO-CONTAB                     04090002
             FROM    BGDTMAE                                            04100002
             WHERE   MAE_ENTIDAD      = :MAE-ENTIDAD       AND          04110002
                     MAE_CENTRO_ALTA  = :MAE-CENTRO-ALTA   AND          04120002
                     MAE_CUENTA       = :MAE-CUENTA                     04130002
           END-EXEC.                                                    04140002
      *                                                                 04150002
           EVALUATE SQLCODE                                             04160002
             WHEN ZEROS                                                 04170002
                MOVE MAE-DIVISA        TO  WS-DIVISA                    04180002
                MOVE MAE-CENTRO-CONTAB TO  WS-CENTRO-CONTAB             04190002
             WHEN OTHER                                                 04200002
                MOVE 'XXXX'            TO  WS-DIVISA WS-CENTRO-CONTAB   04210002
                DISPLAY MAE-CCC                                         04220002
           END-EVALUATE.                                                04230002
      *201205071-INI                                                    04240003
      ******************************************************************04241003
      *                     2111-OBTENER-DIVISA-CHEQUE                 *04242003
      *                                                                *04243003
      ******************************************************************04244003
      *                                                                 04245003
       2111-OBTENER-DIVISA-CHEQUE.                                      04246003
      *--------------------------*                                      04247003
      *                                                                 04247103
           MOVE CHQ-ENTIDAD        TO TLN-ENTIDAD                       04247203
           MOVE CHQ-CENTRO         TO TLN-CENTRO-ALTA                   04247303
           MOVE CHQ-CUENTA         TO TLN-CUENTA                        04247403
           MOVE 'E'                TO TLN-EST-TALONARIO                 04247503
           MOVE CHQ-CHEQUE         TO W-CHEQUE-TLN                      04247603
           MOVE PDT-PRODUCTO       TO W-CODISER                         04247703
           IF W-CODISER EQUAL '09'                                      04247803
              MOVE 'O'             TO TLN-EST-TALONARIO                 04247903
           END-IF                                                       04248003
                                                                        04248103
           EXEC SQL                                                     04248203
              SELECT TLN_EST_TALONARIO                                  04248303
                    ,TLN_COD_IMPRESO                                    04248403
                    ,TLN_CLASE_TALONA                                   04248503
              INTO  :TLN-EST-TALONARIO                                  04248603
                   ,:TLN-COD-IMPRESO                                    04248703
                   ,:TLN-CLASE-TALONA                                   04248803
              FROM   BQDTTLN                                            04248903
              WHERE  TLN_ENTIDAD       =  :TLN-ENTIDAD       AND        04249003
                     TLN_CENTRO_ALTA   =  :TLN-CENTRO-ALTA   AND        04249103
                     TLN_CUENTA        =  :TLN-CUENTA        AND        04249203
                     TLN_PRIM_CHEQUE   <= :W-CHEQUE-TLN      AND        04249303
                     TLN_ULTI_CHEQUE   >= :W-CHEQUE-TLN                 04249403
           END-EXEC.                                                    04249503
                                                                        04249603
           EVALUATE SQLCODE                                             04249703
              WHEN ZERO                                                 04249803
                 IF W-CODISER EQUAL '09' AND TLN-EST-TALONARIO NOT = 'O'04249903
                    DISPLAY 'TAL. NO EN OFICINA'                        04250103
                    DISPLAY 'R20'                                       04250303
                 END-IF                                                 04250503
                 IF W-CODISER NOT = '09' AND                            04250703
                    TLN-EST-TALONARIO = 'B'                             04250803
                    DISPLAY 'TAL. DADO DE BAJA '                        04251303
                    DISPLAY 'R10'                                       04251403
                 END-IF                                                 04251503
                 IF W-CODISER NOT = '09' AND                            04251703
                    TLN-EST-TALONARIO NOT = 'E'                         04251803
                    DISPLAY 'TAL. NO ENTREGADO '                        04252303
                    DISPLAY 'R20'                                       04252603
                 END-IF                                                 04252803
                 PERFORM 261000-DIVISA-DEL-CHEQUE                       04252903
              WHEN +100                                                 04253503
                 DISPLAY 'CHQ. NO EXISTE    '                           04254003
                 DISPLAY 'R20: 'CHQ-CENTRO ':' CHQ-CUENTA               04254303
              WHEN (-811)                                               04254603
                 DISPLAY 'NRO.CHQ.DUPLICADO '                           04254803
                 DISPLAY 'R20: 'CHQ-CENTRO ':' CHQ-CUENTA               04254903
              WHEN OTHER                                                04255103
                 MOVE SQLCODE               TO W-SQLCODE                04255303
                 DISPLAY 'TALON ERRADO, SQLCODE= ' W-SQLCODE            04255703
                 DISPLAY 'R20: 'CHQ-CENTRO ':' CHQ-CUENTA               04256003
           END-EVALUATE.                                                04256103
                                                                        04256203
       261000-DIVISA-DEL-CHEQUE.                                        04256303
      *--------------------------*                                      04256403
      *                                                                 04256503
           MOVE TLN-COD-IMPRESO TO CTLR-COD-IMPRESO                     04256603
           EXEC SQL                                                     04256703
             SELECT  CTL_LIBRES                                         04256803
               INTO :CTLR-LIBRES                                        04256903
               FROM  BQDTCTL                                            04257003
               WHERE CTL_COD_IMPRESO = :CTLR-COD-IMPRESO                04257103
           END-EXEC                                                     04257203
           EVALUATE SQLCODE                                             04257303
              WHEN ZERO                                                 04257403
                   MOVE CTLR-LIBRES(1:3) TO WS-DIVISA                   04257503
              WHEN +100                                                 04257603
                   DISPLAY 'IMPRESO NO EXISTE EN BQDTCTL  '             04257703
                   DISPLAY 'R12 ' CHQ-CENTRO ':' CHQ-CUENTA             04257803
              WHEN OTHER                                                04257903
                   DISPLAY 'ERROR, EN TABLA BQDTCTL ' SQLCODE           04258003
                   DISPLAY 'R12 ' CHQ-CENTRO ':' CHQ-CUENTA             04258103
           END-EVALUATE.                                                04258203
      *201205071-FIN                                                    04258303
      ******************************************************************04260501
      *                       3000-FINAL                               *04261001
      *                                                                *04270001
      * - LLAMA A LA RUTINA DE INCIDENCIAS.                            *04280001
      * - CIERRA LOS ARCHIVOS.                                         *04290001
      ******************************************************************04300001
      *                                                                 04310001
       3000-FINAL.                                                      04320001
      *----------*                                                      04330001
           MOVE CTE-PGRNAME      TO INC-NOM-PROG.                       04340001
           MOVE CTE-F            TO INC-PROCESO.                        04350001
           MOVE W-RETURN-CODE    TO INC-RETURNCODE.                     04360001
           MOVE CTE-VAR-FIN      TO INC-VAR-FIN.                        04370001
           MOVE W-RETURN-CODE    TO RETURN-CODE.                        04380001
           PERFORM 9000-INCIDENCIAS.                                    04390001
      *                                                                 04400001
           CLOSE E1DQCHQ0 E1DQDCC0                                      04410002
                 S1DQREF0.                                              04420002
      *                                                                 04430001
      ******************************************************************04440001
      *                    9000-INCIDENCIAS                            *04450001
      *                                                                *04460001
      * LLAMA A LA RUTINA DE INCIDENCIAS                               *04470001
      ******************************************************************04480001
      *                                                                 04490001
       9000-INCIDENCIAS.                                                04500001
      *----------------*                                                04510001
           CALL  CTE-RUTINA-INCIDEN  USING  BRECINC.                    04520001
      *                                                                 04530001
      ******************************************************************04540001
      *                   9000-CARGA-FECHAS                            *04550001
      *                                                                *04560001
      * - LEE LA FECHA Y HORA DE PROCESO Y LA CARGA EN LA LINEA DE     *04570001
      *   IMPRESION.                                                   *04580001
      ******************************************************************04590001
      *                                                                 04600001
       9000-CARGA-FECHAS.                                               04610001
      *-----------------*                                               04620001
           ACCEPT W-TIEMPO     FROM TIME.                               04630001
           MOVE   W-HORA       TO   W-HOR-ACTUAL.                       04640001
           MOVE   W-MINUTOS    TO   W-MIN-ACTUAL.                       04650001
           MOVE   W-SEGUNDOS   TO   W-SEG-ACTUAL.                       04660001
      *                                                                 04670001
           ACCEPT W-FECHA      FROM DATE.                               04680002
           MOVE   W-ANO        TO   W-ANO-ACTUAL.                       04690001
           MOVE   W-DIA        TO   W-DIA-ACTUAL.                       04700001
           MOVE   W-MES        TO   W-MES-ACTUAL.                       04710001
      *                                                                 04720001
           IF W-ANO GREATER 50                                          04730001
              MOVE CTE-SIGLOXX  TO  W-SIGLO-ACTUAL                      04740001
           ELSE                                                         04750001
              MOVE CTE-SIGLOXXI TO  W-SIGLO-ACTUAL                      04760001
           END-IF.                                                      04770001
      *                                                                 04780001
           MOVE W-FECHA-ACTUAL  TO   CTE-FECHA.                         04790002
