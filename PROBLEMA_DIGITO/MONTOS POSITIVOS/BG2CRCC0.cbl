000100*  BG2CRCC0: MODULO DE EMPAREJAMIENTO DE CHEQUES
000200*
000300*
000400*APP ANULACION CON PAGOS PARCIALES
000500*
000600*
000700******************************************************************
000800*                  IDENTIFICATION DIVISION                       *
000900******************************************************************
001000*
001100 IDENTIFICATION DIVISION.
001200 PROGRAM-ID.   BG2CRCC0.
001300 AUTHOR.       ANDERSEN CONSULTING.
001400 DATE-WRITTEN. 14/04/93.
001500*
001600******************************************************************
001700*                                                                *
001800*                        BG2CRCC0                                *
001900*                        -------                                 *
002000*                                                                *
002100*                                                                *
002200*  DESCRIPCION DE LA LINKAGE :                                   *
002300*                                                                *
002400*  NOMBRE              E/S     DESCRIPCION                       *
002500* --------            -----   -------------                      *
002600*                                                                *
002700*                                                                *
      *****************************************************************
      *        L O G    D E   M O D I F I C A C I O N E S             *
      *****************************************************************
      * PETICION    FECHA    PGMADOR        DESCRIPCION
      * --------------------------------------------------------------*
      * 200310078 26-12-2003 M.TORRES  ADECUACION ARQUITECTURA ASTA
      *****************************************************************

003700/*****************************************************************
003800*                     ENVIRIONMENT DIVISION                      *
003900******************************************************************
004000 ENVIRONMENT DIVISION.
004100 CONFIGURATION SECTION.
004200
004300 SOURCE-COMPUTER.
004400     IBM-3090.
004500 OBJECT-COMPUTER.
004600     IBM-3090.
004700 SPECIAL-NAMES.
004710*@IBBV-PR
004800*    DECIMAL-POINT IS COMMA.
004810*@FBBV-PR
004900*
005000/*****************************************************************
005100*                        DATA DIVISION                           *
005200******************************************************************
005300*
005400 DATA DIVISION.
005500*
005600******************************************************************
005700*                  WORKING-STORAGE SECTION                       *
005800******************************************************************
005900*
006000 WORKING-STORAGE SECTION.
006100*
006200**********  IDENTIFICADOR DE INICIO DE WORKING STORAGE  **********
006300*
006400 01 LT-INICIO-WS.
006500    05 LT-INICIO-W                    PIC X(41) VALUE
006600             '*** INICIO WORKING STORAGE (BG2CRCC0) ***'.
006700*
006800********** DECLARACION DEL AREA DE COMUNICACION DE DB2 ***********
006900*
007000     EXEC SQL
007100        INCLUDE SQLCA
007200     END-EXEC.
007300*
007400************ DECLARACION DE LA TABLA DB2 DE CHEQUES  *************
007500*
007600     EXEC SQL
007700        INCLUDE BQGTCHQ
007800     END-EXEC.
007900*
008000******** DECLARACION DE LA COPY DE LA TABLA DE CHEQUES  **********
008100*
008200     EXEC SQL
008300        INCLUDE BQTCCHQ
008400     END-EXEC.
008500*
008600*
008700/****************  COPY PARA VERIFICACION DIGITO CAR   ***********
008800*                                                                *
008900*    COPY TCWC2000.
009000*
009100/****************  COPY PARA VERIFICACION ENTIDAD/CENTRO *********
009200*                                                                *
009300*01 BRECCTA-01.
009400*    COPY BRECCTA.
009500*
009600/****************  COPY PARA TRATAMIENTO DE CHEQUES **************
009700*                                                                *
009800 01 BQECCHE-01.
009900     COPY BQECCHE.
010000/
010100******************************************************************
010200*                                                                *
010300*                          SWITCHES                              *
010400*                                                                *
010500******************************************************************
010600 01 SWITCHES.
010700*
010800    05 SW-CORRECTO                 PIC X VALUE 'S'.
010900       88 CORRECTO                       VALUE 'S'.
011000       88 NO-CORRECTO                    VALUE 'N'.
011100*
011200    05 SW-REG-CONF                 PIC X VALUE ' '.
011300       88 REGISTRO                       VALUE 'R'.
011400       88 CONFORMIDAD                    VALUE 'C'.
011500*
011600    05 SW-EMPAREJ-DESEMPAREJ       PIC X VALUE 'E'.
011700       88 DESEMPAREJAR                   VALUE 'D'.
011800       88 EMPAREJAR                      VALUE 'E'.
011900/
012000******************************************************************
012100*                                                                *
012200*                          VARIABLES                             *
012300*                                                                *
012400******************************************************************
012500 01 VARIABLES.
012600*
012700    05 W-PROGRAMA                  PIC X(8) VALUE SPACES.
012800    05 W-TABLA                     PIC X(8) VALUE SPACES.
012900
013000*   05 W-CUENTA.
013100*      10 W-PRODUCTO               PIC X(2) VALUE SPACES.
013200*      10 W-NUMERO6                PIC X(6) VALUE SPACES.
013300*      10 W-DIGITOS                PIC X(2) VALUE SPACES.
013400
013500    05 W-CHEQUE                    PIC S9(7) VALUE ZEROS.
013600    05 W-MIR-CHEQUE                PIC 9(7) VALUE ZEROS.
013700
013800    05 W-CCCESPERA.
013900       10 W-CTA-CODCTA-ENTCTO.
014000          15 W-ENTIDAD-ESPERA      PIC X(4).
014100          15 W-ENTIDAD-ESPERA-9    REDEFINES W-ENTIDAD-ESPERA
014200                                   PIC 9(04).
014300          15 W-CENTRO-ESPERA       PIC X(4).
014400          15 W-CENTRO-ESPERA-9     REDEFINES W-CENTRO-ESPERA
014500                                   PIC 9(04).
014600       10 W-DIGTO1-ESPERA          PIC X(1).
014700       10 W-DIGTO1-ESPERA-9        REDEFINES W-DIGTO1-ESPERA
014800                                   PIC 9(01).
014900       10 W-DIGTO2-ESPERA          PIC X(1).
015000       10 W-DIGTO2-ESPERA-9        REDEFINES W-DIGTO2-ESPERA
015100                                   PIC 9(01).
015200       10 W-CUENTA-ESPERA          PIC X(10).
015300       10 W-CUENTA-ESPERA-9        REDEFINES W-CUENTA-ESPERA
015400                                   PIC 9(10).
015500
015600    05 W-MIR-ENTIDAD-CONTAB        PIC X(4) VALUE SPACES.
015700    05 W-MIR-CENTRO-CONTAB         PIC X(4) VALUE SPACES.
015800
015900    05 W-IMPORTE-CONF              PIC X(8) VALUE SPACES.
016000    05 W-IMPORTE-CONF-9 REDEFINES W-IMPORTE-CONF
016100                                   PIC S9(13)V9(2) COMP-3.
016200*
016300/
016400****************** COPY PARA EL PROGRAMA DE ABEND ****************
016500*
016600 01 QGECABC-01.
016700     COPY QGECABC.
016800*
016900*
017000**********  IDENTIFICADOR DE FINAL DE WORKING STORAGE  ***********
017100*
017200 01 LT-FINAL-WS.
017300    05 LT-FINAL-W                     PIC X(41) VALUE
017400             '*** FINAL WORKING STORAGE  (BG2CRCC0) ***'.
017500/
017600******************************************************************
017700*                     LINKAGE SECTION                            *
017800******************************************************************
017900  LINKAGE SECTION.
018000*
018100****************** COMMAREA MODULO  ING/REI    *******************
018200 01 DFHCOMMAREA.
          COPY QGECCAA.
018300     EXEC SQL
018400        INCLUDE BGECMIR
018500     END-EXEC.
018600/
018700******************************************************************
018800*                   PROCEDURE DIVISION                           *
018900******************************************************************
019000*
019100 PROCEDURE DIVISION.
019200*
019300     PERFORM 100000-INICIO-PROGRAMA
019400*
019500     PERFORM 200000-PROCESO-PROGRAMA
019600*
019700     PERFORM 300000-FIN-PROGRAMA.
019800/
019900******************************************************************
020000*                                                                *
020100*                    100000-INICIO-PROGRAMA                      *
020200*                                                                *
020300*  INICIALIZAR VARIABLES                                         *
020400*                                                                *
020500******************************************************************
020600*
020700 100000-INICIO-PROGRAMA.
020800*
020900
021000     MOVE 'BG2CRCC0'        TO W-PROGRAMA.
021100*
021200/
021300******************************************************************
021400*                                                                *
021500*                    200000-PROCESO-PROGRAMA                     *
021600*                                                                *
021700*   - ESTE MODULO PERMITE TANTO EL EMPAREJAMIENTO COMO SU        *
021800*     ANULACION. EN CADA CASO REALIZAMOS:                        *
021900*                                                                *
022000*     EMPAREJAMIENTO                                             *
022100*    -----------------                                           *
022200*   - VALIDA QUE EL IMPORTE QUE NOS PASAN SEA IGUAL AL DEL       *
022300*     CHEQUE PENDIENTE DE REGISTRO O CONFIRMACION.               *
022400*   - CONSTRUYE LA CTA DE ESPERA SOBRE LA QUE SE HARA EL CARGO   *
022500*     POR EMPAREJAMIENTO DEL CHEQUE A PARTIR DEL CCC CONTABLE    *
022600*     DE LA CUENTA DEL CLIENTE.                                  *
022700*   - LLAMADA AL MIR PARA EFECTUAR EL CARGO SOBRE LA CUENTA      *
022800*     DE ESPERA                                                  *
022900*   - LLAMADA AL MODULO DE TRATAMIENTO DE CHEQUES PARA ACTUALI-  *
023000*     ZAR EL ESTADO DEL MISMO DE PENDIENTE EMPAREJAR A EMPAREJADO*
023100*   - AVISO POR PANTALLA DE CHEQUE CONFORMADO/REGISTRADO EMPAREJ.*
023200*                                                                *
023300*     DESEMPAREJAMIENTO                                          *
023400*    -------------------                                         *
023500*   - CONSTRUYE LA CTA DE ESPERA SOBRE LA QUE SE HARA LA ANULA-  *
023600*     CION DEL CARGO POR EMPAREJ.   A PARTIR DEL CCC CONTABLE    *
023700*     DE LA CUENTA DEL CLIENTE.                                  *
023800*   - LLAMADA AL MIR PARA EFECTUAR LA ANULACION DEL CARGO SOBRE  *
023900*     LA CUENTA DE ESPERA.                                       *
024000*   - LLAMADA AL MODULO DE TRATAMIENTO DE CHEQUES PARA ACTUALI-  *
024100*     ZAR EL ESTADO DEL MISMO DE EMPAREJADO A PENDIENTE DE       *
024200*     EMPAREJAR                                                  *
024300*                                                                *
024400******************************************************************
024500*
024600 200000-PROCESO-PROGRAMA.
024700*
024800     PERFORM 210000-VALIDAR-ENTRADA
024900     IF CORRECTO
025000        PERFORM 220000-VALIDAR-CHEQUE
025100        IF CORRECTO
025200*          PERFORM 230000-COMPONER-CTA-ESPERA
025300*          IF CORRECTO
025400              PERFORM 235000-RELLENA-COMM-BQECCHE
025500              IF CORRECTO
025600                 PERFORM 240000-LLAMADA-BG2CMIR0
025700                 IF CORRECTO
025800                    PERFORM 250000-ACTUALIZA-ESTADO-CHEQUE
025900                    IF CORRECTO AND EMPAREJAR
026000                       IF REGISTRO
026100                         MOVE 'CHEQUE'           TO MIR-VAR1-AVIS1
026200                         MOVE 'REGISTR. EMPAREJADO'
026300                                                 TO MIR-VAR2-AVIS1
026400                         MOVE 'BQA0003'      TO MIR-COD-AVIS1-DEV
026500                       ELSE
026600                         MOVE 'CHEQUE'           TO MIR-VAR1-AVIS1
026700                         MOVE 'CONFIRM. EMPAREJADO'
026800                                                 TO MIR-VAR2-AVIS1
026900                         MOVE 'BQA0003'      TO MIR-COD-AVIS1-DEV
027000                       END-IF
027100                    END-IF
027200                 END-IF
027300              END-IF
027400*          END-IF
027500        END-IF
027600     END-IF.
027700
027800
027900
028000/
028100******************************************************************
028200*                                                                *
028300*                    210000-VALIDAR-ENTRADA                      *
028400*                                                                *
028500*  - SEGUN EL CODIGO DE ERROR QUE TOMAMOS DE LA COMMAREA DEL MIR *
028600*    SE DETERMINA LA ACTUACION QUE DEBE TOMAR EL MODULO.         *
028700*      ERROR BQE0038: EMPAREJAR CHEQUE CONFORMADO                *
028800*      ERROR BQE0039: EMPAREJAR CHEQUE REGISTRADO                *
028900*      ERROR BQE0799: ANULAR EMPAREJ. CHEQUE CONFORMADO          *
029000*      ERROR BQE0799: ANULAR EMPAREJ. CHEQUE REGISTRADO          *
029100*                                                                *
029200*  - NOS GUARDAMOS LA ENTIDAD/CENTRO CONTABLES DE LA CCC CLIENTE *
029300*    PARA CALCULAR LA CUENTA DE ESPERA.                          *
029400*                                                                *
029500******************************************************************
029600*
029700 210000-VALIDAR-ENTRADA.
029800*
029900     IF MIR-COD-ERROR-DEV EQUAL 'BQE0038'
030000        SET CONFORMIDAD TO TRUE
030100     ELSE
030200        IF MIR-COD-ERROR-DEV EQUAL 'BQE0039'
030300           SET REGISTRO TO TRUE
030400        ELSE
030500           IF MIR-COD-ERROR-DEV EQUAL 'BGE0798'
030600              SET DESEMPAREJAR TO TRUE
030700              SET CONFORMIDAD  TO TRUE
030800           ELSE
030900              IF MIR-COD-ERROR-DEV EQUAL 'BGE0799'
031000                 SET DESEMPAREJAR TO TRUE
031100                 SET REGISTRO     TO TRUE
031200              END-IF
031300           END-IF
031400        END-IF
031500     END-IF
031600
031700     MOVE MIR-ENTIDAD-CONTAB        TO W-MIR-ENTIDAD-CONTAB
031800     MOVE MIR-CENTRO-CONTAB         TO W-MIR-CENTRO-CONTAB
031900
032000     INITIALIZE  MIR-DATOS-SALIDA.
032100
032200
032300/
032400******************************************************************
032500*                                                                *
032600*                    220000-VALIDAR-CHEQUE                       *
032700*                                                                *
032800*    - VALIDACION IMPORTE                                        *
032900*      SI EL IMPORTE DE LA TABLA DE CHEQUES NO COINCIDE CON EL   *
033000*      IMPORTE QUE NOS PASAN POR COMMAREA SE DA ERROR.           *
033100*      (SI ANTES HABIA ESTADO PAGADO PARCIAL SE COMPARA CON EL   *
033200*       IMPORTE DE LA CONFORMIDAD GUARDADO EN CHQ-LIBRES)        *
033300*                                                                *
033400******************************************************************
033500*
033600 220000-VALIDAR-CHEQUE.
033700*
033800     MOVE MIR-ENTIDAD      TO CHQ-ENTIDAD
033900     MOVE MIR-CENTRO-ALTA  TO CHQ-CENTRO
034000     MOVE MIR-CUENTA       TO CHQ-CUENTA
034100     MOVE MIR-CHEQUE       TO CHQ-CHEQUE
034200
034300     EXEC SQL
034400        SELECT CHQ_IMPORTE_PAG,   CHQ_LIBRES
034500        INTO  :CHQ-IMPORTE-PAG,  :CHQ-LIBRES
034600        FROM BQDTCHQ
034700        WHERE CHQ_ENTIDAD     = :CHQ-ENTIDAD
034800         AND  CHQ_CENTRO      = :CHQ-CENTRO
034900         AND  CHQ_CUENTA      = :CHQ-CUENTA
035000         AND  CHQ_CHEQUE      = :CHQ-CHEQUE
035100     END-EXEC
035200
035300     EVALUATE SQLCODE
035400        WHEN ZEROS
035500           IF EMPAREJAR
035600*APP
035700              IF CHQ-LIBRES(5:1) = '5' OR '6'
035800                 MOVE CHQ-LIBRES(6:8)       TO W-IMPORTE-CONF
035900                 IF MIR-IMPORTE NOT EQUAL W-IMPORTE-CONF-9
036000                    SET NO-CORRECTO TO TRUE
036100                    MOVE 'BQE0047'          TO MIR-COD-ERROR-DEV
036200                 END-IF
036300              ELSE
036400                 IF MIR-IMPORTE NOT EQUAL CHQ-IMPORTE-PAG
036500                    SET NO-CORRECTO TO TRUE
036600                    MOVE 'BQE0047'          TO MIR-COD-ERROR-DEV
036700                 END-IF
036800              END-IF
036900           ELSE
037000              IF CHQ-LIBRES(5:1) = '5' OR '6'
037100                 MOVE CHQ-LIBRES(6:8)       TO W-IMPORTE-CONF
037200                 IF MIR-IMPORTE NOT EQUAL - W-IMPORTE-CONF-9
037300                    SET NO-CORRECTO TO TRUE
037400                    MOVE 'BQE0047'          TO MIR-COD-ERROR-DEV
037500                 END-IF
037600*             ELSE
037700*                IF MIR-IMPORTE NOT EQUAL - CHQ-IMPORTE-PAG
037800*                   SET NO-CORRECTO TO TRUE
037900*                   MOVE 'BQE0047'          TO MIR-COD-ERROR-DEV
038000*                END-IF
038100              END-IF
038200           END-IF
038300        WHEN +100
038400           IF EMPAREJAR
038500              SET NO-CORRECTO TO TRUE
038600              MOVE 'BQE0001'                TO MIR-COD-ERROR-DEV
038700           ELSE
038800              MOVE SPACES                   TO CHQ-LIBRES
038900           END-IF
039000        WHEN OTHER
039100           MOVE 'BQDTCHQ'                   TO W-TABLA
039200           PERFORM 999999-ABEND-DB2
039300     END-EVALUATE.
039400
039500/
039600******************************************************************
039700*                                                                *
039800*                    230000-COMPONER-CTA-ESPERA                  *
039900*                                                                *
040000*   - SE RECUPERAN LA ENTIDAD/CENTRO CONTABLES DEL PRIMER ACCESO *
040100*     AL MIR PARA LA CUENTA DEL CLIENTE QUE NOS VIENE POR        *
040200*     COMMAREA AUNQUE EN ESTA SEA UN CAMPO DE SALIDA.            *
040300*   - SE MONTA LA CUENTA DE ESPERA:                              *
040400*     EEEEOOOO D1 D2 990000 2 NN     SI REGISTRO                 *
040500*                           3 NN     SI CONFORMIDAD              *
040600*     EEEEOOOO   ENTIDAD/CENTRO CONTABLES CCC CLIENTE            *
040700*     NN         DIGITOS CAR                                     *
040800*                                                                *
040900******************************************************************
041000*
041100*230000-COMPONER-CTA-ESPERA.
041200*
041300*    MOVE 99                              TO W-PRODUCTO
041400*    IF REGISTRO
041500*       MOVE '000002'                     TO W-NUMERO6
041600*    ELSE
041700*       MOVE '000003'                     TO W-NUMERO6
041800*    END-IF
041900*    PERFORM 231000-DIGITO-CAR
042000*    IF CORRECTO
042100*       MOVE W-CUENTA                     TO W-CUENTA-ESPERA
042200*
042300*       INITIALIZE BRECCTA
042400*       MOVE W-MIR-ENTIDAD-CONTAB         TO CTA-ENTCTO-ENT
042500*                                            W-ENTIDAD-ESPERA
042600*       MOVE W-MIR-CENTRO-CONTAB          TO CTA-ENTCTO-CTO
042700*                                            W-CENTRO-ESPERA
042800*       MOVE '0'                          TO CTA-ENTCTO-DIG1
042900*       MOVE '0'                          TO CTA-N-NUMCTA-DIG2
043000*       MOVE W-CUENTA                     TO CTA-N-NUMCTA-CTA
043100*       MOVE MIR-ENTIDAD-ORI              TO CTA-ENTARQ
043200*       MOVE MIR-CENTRO-ORI               TO CTA-CTOARQ
043300*       MOVE LOW-VALUES                   TO CTA-A-NUMCTA
043400*       EXEC CICS
043500*          LINK
043600*          PROGRAM ('BR2CCTA0')
043700*          COMMAREA (BRECCTA-01)
043800*          NOHANDLE
043900*       END-EXEC
044000*       IF EIBRESP NOT EQUAL DFHRESP(NORMAL)
044100*          PERFORM 999999-ABEND-CICS
044200*       ELSE
044300*          IF CTA-CODERR EQUAL 'BRE0005' OR
044400*             CTA-CODERR EQUAL 'BRE0006' OR
044500*             CTA-CODERR EQUAL SPACES
044600*             MOVE CTA-CODCTA-DIG1        TO W-DIGTO1-ESPERA
044700*             MOVE CTA-CODCTA-DIG2        TO W-DIGTO2-ESPERA
044800*          ELSE
044900*             MOVE CTA-CODERR             TO MIR-COD-ERROR-DEV
045000*             SET NO-CORRECTO             TO TRUE
045100*          END-IF
045200*       END-IF
045300*    END-IF.
045400/
045500******************************************************************
045600*                                                                *
045700*                    231000-DIGITO-CAR                           *
045800*                                                                *
045900*   - ACCEDE A CALCULAR LOS DOS ULTIMOS DIGITOS DE LA CUENTA     *
046000*                                                                *
046100******************************************************************
046200*
046300*231000-DIGITO-CAR.
046400*
046500*    MOVE W-MIR-CENTRO-CONTAB       TO W200-TCCOFICI
046600*                                   OF W200-TCNCNCTE-R
046700*    MOVE W-PRODUCTO                TO W200-TCTCNCTE
046800*                                   OF W200-TCNCNCTE-R
046900*    MOVE W-NUMERO6                 TO W200-TCNCNCT6
047000*    MOVE ZEROS                     TO W200-TCNDIGI2
047100*    MOVE 1                         TO W200-TCTOPCIO
047200*
047300*    CALL 'TC8C2000' USING TCWC2000
047400*
047500*    IF W200-TCCESRET EQUAL 0
047600*       MOVE W200-TCNDIGI2          TO W-DIGITOS
047700*    ELSE
047800*       SET NO-CORRECTO             TO TRUE
047900*       MOVE 'BRE0044'              TO MIR-COD-ERROR-DEV
048000*    END-IF.
048100*
048200/
048300******************************************************************
048400*                                                                *
048500*                    235000-RELLENA-COMM-BQECCHE                 *
048600*                                                                *
048700*   - RELLENAMOS LA COMMAREA DEL MODULO DE TRATAMIENTO DE CHEQUE *
048800*                                                                *
048900*   - CUANDO EMPAREJAMOS SE GUARDA EL CAJERO A/B EN EL CAMPO     *
049000*     CHQ-LIBRES(4:1) DE LA TABLA BQDTCHQ PARA PODERLO RECUPERAR *
049100*     CUANDO HAGAMOS LA ANULACION DEL EMPAREJAMIENTO.            *
049200*                                                                *
049300******************************************************************
049400*
049500 235000-RELLENA-COMM-BQECCHE.
049600*
049700     INITIALIZE                           BQECCHE
049800     MOVE MIR-ENTIDAD                     TO CHE-ENTIDAD
049900     MOVE MIR-CENTRO-ALTA                 TO CHE-CENTRO-ALTA
050000     MOVE MIR-CUENTA                      TO CHE-CUENTA
050100     MOVE MIR-CHEQUE                      TO W-CHEQUE
050200     MOVE W-CHEQUE                        TO CHE-NUM-CHEQUE-9
050300     IF REGISTRO
050400        IF DESEMPAREJAR
050500           SET CHE-88-DESEMPAREJAR-REGI   TO TRUE
050600        ELSE
050700           SET CHE-88-PONER-REGISTRADO    TO TRUE
050800        END-IF
050900     ELSE
051000        IF DESEMPAREJAR
051100           SET CHE-88-DESEMPAREJAR-CONF   TO TRUE
051200        ELSE
051300           SET CHE-88-PONER-CONFORMADO    TO TRUE
051400        END-IF
051500     END-IF
051600     MOVE MIR-IMPORTE                     TO CHE-IMPORTE
051700     MOVE MIR-FECHA-CONTA                 TO CHE-FECHA-CONTA
051800     MOVE MIR-FECHA-VALOR                 TO CHE-FECHA-VALOR
051900     MOVE MIR-ENTIDAD-ORI                 TO CHE-ENTIDAD-PAG
052000     MOVE MIR-CENTRO-ORI                  TO CHE-CENTRO-PAG
052100     MOVE SPACES                          TO CHE-TIPO-CUENTA
052200     MOVE SPACES                          TO CHE-IND-APER-DIA
052300     MOVE MIR-USERID-ORI                  TO CHE-USERID
052400     MOVE MIR-NETNAME-ORI                 TO CHE-NETNAME
052500     MOVE SPACES                          TO CHE-LIBRES-ENT
052600     IF DESEMPAREJAR
052700        MOVE CHQ-LIBRES                   TO CHE-LIBRES-ENT
052800     ELSE
052900*APP
053000        STRING CHQ-LIBRES(1:3) MIR-CAJERO-ORI CHQ-LIBRES(5:14)
053100                      DELIMITED BY SIZE INTO CHE-LIBRES-ENT
053200     END-IF.
053300
053400/
053500******************************************************************
053600*                                                                *
053700*                    240000-LLAMADA-BG2CMIR0                     *
053800*                                                                *
053900*   - SE RECUPERAN LA ENTIDAD/CENTRO CONTABLES DEL PRIMER ACCESO *
054000*     AL MIR PARA LA CUENTA DEL CLIENTE QUE NOS VIENE POR        *
054100*     COMMAREA AUNQUE EN ESTA SEA UN CAMPO DE SALIDA.            *
054200*   - SE MONTA LA CUENTA DE ESPERA:                              *
054300*     EEEEOOOO D1 D2 990000 2 NN     SI REGISTRO                 *
054400*                           3 NN     SI CONFORMIDAD              *
054500*     EEEEOOOO   ENTIDAD/CENTRO CONTABLES CCC CLIENTE            *
054600*     NN         SE PONEN A CEROS                                *
054700*     D1 , D2    SE PONEN A ESPACIOS                             *
054800*                                                                *
054900*   - EN LAS OBSERVACIONES DEL MOVIMIENTO SOBRE LA CUENTA DE     *
055000*     ESPERA SE GUARDA EL CCC DE LA CUENTA DEL CLIENTE Y EL      *
055100*     NUMERO DE CHEQUE.                                          *
055200*                                                                *
055300*   - SE MODIFICA LA PARTE DE LA COMMAREA QUE NO COINCIDE ENTRE  *
055400*     LA CUENTA DE CARGO Y LA CUENTA DE ESPERA.                  *
055500*                                                                *
055600******************************************************************
055700*
055800 240000-LLAMADA-BG2CMIR0.
055900*
056000     MOVE SPACES                         TO MIR-OBSERVA
056100     MOVE MIR-CHEQUE                     TO W-CHEQUE
056200     MOVE W-CHEQUE                       TO W-MIR-CHEQUE
056300     STRING W-MIR-CHEQUE '/' MIR-ENTIDAD MIR-CENTRO-ALTA
056400            MIR-CUENTA
056500            DELIMITED BY SIZE          INTO MIR-OBSERVA
056600     MOVE ZEROS                          TO MIR-CHEQUE
056700
056800     MOVE W-MIR-ENTIDAD-CONTAB           TO W-ENTIDAD-ESPERA
056900                                            MIR-ENTIDAD
057000     MOVE W-MIR-CENTRO-CONTAB            TO W-CENTRO-ESPERA
057100                                            MIR-CENTRO-ALTA
057200     IF REGISTRO
057300        MOVE '9900000200'                TO W-CUENTA-ESPERA
057400                                            MIR-CUENTA
057500     ELSE
057600        MOVE '9900000300'                TO W-CUENTA-ESPERA
057700                                            MIR-CUENTA
057800     END-IF
057900     MOVE SPACES                         TO W-DIGTO1-ESPERA
058000                                            MIR-DIGICCC1
058100     MOVE SPACES                         TO W-DIGTO2-ESPERA
058200                                            MIR-DIGICCC2
058300     IF DESEMPAREJAR
058400        MOVE '651'                       TO MIR-CODIGO
      *200310078-INI
      *       IF EIBTRNID = 'B731'
              IF CAA-CODTRAN = 'B731'
      *200310078-FIN
058600           MOVE CHQ-LIBRES(4:1)          TO MIR-CAJERO-ORI
058700        END-IF
058800     ELSE
058900        MOVE '199'                       TO MIR-CODIGO
059000     END-IF
059100
059200     MOVE CHQ-LIBRES(1:3)                TO MIR-REF-INTERNA
059300
059400     SET MIR-88-IND-NO-RET TO TRUE
059500     MOVE SPACES                         TO MIR-CODIG-RET
059600                                            MIR-DIASVAL-RET
059700     MOVE ZEROS                          TO MIR-IMP-MINIMO
059800                                            MIR-NUMER-MOV-ANUL
059900     MOVE SPACES                         TO MIR-IND-CARGO-DISP
060000                                            MIR-IND-MOD-SRF
060100                                            MIR-DATOS-FONDO
060200     MOVE ZEROS                          TO MIR-PARTI-FONDO
060300     MOVE ZEROS                          TO MIR-NUMER-RET
060400                                            MIR-IMP-RET
060500     MOVE SPACES                         TO MIR-IND-IMPAGOS
060600     MOVE SPACES                         TO MIR-IND-CARTA
060700     MOVE SPACES                         TO MIR-TS-AVISOS
060800                                            MIR-IND-ACT
060900                                            MIR-IND-OPER-LBTA
061000                                            MIR-PONER-CONF-REGI
061100                                            MIR-LIBRES-ENT
061200     MOVE SPACES                         TO MIR-COD-PAIS
061300                                            MIR-COD-ESTADISTICO
061400
061500     EXEC CICS
061600        LINK PROGRAM('BG2CMIR0')
061700        COMMAREA(BGECMIR)
061800     END-EXEC
061900
062000     IF EIBRESP EQUAL DFHRESP(NORMAL)
062100        MOVE '0'                          TO MIR-DIGICCC1
062200                                             MIR-DIGICCC2
062300        IF MIR-COD-ERROR-DEV  NOT EQUAL SPACES AND
062400           MIR-COD-ERROR-DEV  NOT EQUAL LOW-VALUES
062500           IF MIR-COD-ERROR-DEV EQUAL 'BGE0002'
062600              MOVE 'CTA. ESPERA REG/CONF' TO MIR-VAR1-ERROR
062700              MOVE 'MAESTRA'              TO MIR-VAR2-ERROR
062800              MOVE 'BGE0038'              TO MIR-COD-ERROR-DEV
062900           END-IF
063000           SET NO-CORRECTO             TO TRUE
063100        END-IF
063200     ELSE
063300        PERFORM 999999-ABEND-CICS
063400     END-IF.
063500
063600/
063700******************************************************************
063800*                                                                *
063900*                    250000-ACTUALIZA-ESTADO-CHEQUE              *
064000*                                                                *
064100*  - SE REALIZA LA ACTUALIZACION DEL ESTADO DEL CHEQUE EL LAS    *
064200*    TABLAS BQDTTLN Y BQDTCHQ MEDIANTE EL MODULO DE CHEQUES.     *
064300*                                                                *
064400******************************************************************
064500*
064600 250000-ACTUALIZA-ESTADO-CHEQUE.
064700*
064800     EXEC CICS
064900        LINK PROGRAM('BQ2CCHE0')
065000        COMMAREA(BQECCHE)
065100        NOHANDLE
065200     END-EXEC
065300
065400     IF CHE-COD-AVISO NOT = SPACES
065500        MOVE CHE-COD-AVISO  TO  MIR-COD-AVIS1-DEV
065600        MOVE SPACES         TO  MIR-VAR1-AVIS1
065700                                MIR-VAR2-AVIS1
065800     END-IF
065900
066000     IF EIBRESP EQUAL DFHRESP(NORMAL)
066100        IF CHE-COD-ERROR NOT = SPACES
066200           MOVE CHE-COD-ERROR   TO MIR-COD-ERROR-DEV
066300           MOVE SPACES          TO MIR-VAR1-ERROR
066400                                   MIR-VAR2-ERROR
066500        END-IF
066600     ELSE
066700        PERFORM 999999-ABEND-CICS
066800     END-IF.
066900/
067000/*****************************************************************
067100*                                                                *
067200*                 999999-ABEND-DB2                               *
067300*                                                                *
067400*  SE ABENDA LA TAREA CUANDO SE PRODUCE UN ERROR DB2 NO DESEADO  *
067500*                                                                *
067600******************************************************************
067700 999999-ABEND-DB2.
067800
067900     INITIALIZE            QGECABC
068000     MOVE W-TABLA          TO ABC-OBJETO-ERROR
068100     MOVE 'S'              TO ABC-ABEND
068200     MOVE W-PROGRAMA       TO ABC-PROGRAMA
068300     MOVE SQLCODE          TO ABC-SQLCODE
068400     MOVE SQLERRM          TO ABC-SQLERRM
068500
068600     EXEC CICS
068700        LINK PROGRAM ('QG1CABC')
068800        COMMAREA (QGECABC)
068900     END-EXEC.
069000*
069100/*****************************************************************
069200*                                                                *
069300*                 999999-ABEND-CICS                              *
069400*                                                                *
069500*    SE ABENDA LA TAREA CUANDO SE PRODUCE UN ERROR CICS NO       *
069600*    DESEABLE                                                    *
069700*                                                                *
069800******************************************************************
069900*
070000 999999-ABEND-CICS.
070100
070200     INITIALIZE            QGECABC
070300     MOVE 'S'              TO ABC-ABEND
070400     MOVE W-PROGRAMA       TO ABC-PROGRAMA
070500     MOVE EIBFN            TO ABC-EIBFN
070600     MOVE EIBRSRCE         TO ABC-EIBRSRCE
070700     MOVE EIBRCODE         TO ABC-EIBRCODE
070800     MOVE EIBRESP          TO ABC-EIBRESP1
070900     MOVE EIBRESP2         TO ABC-EIBRESP2
071000
071100     EXEC CICS
071200        LINK PROGRAM ('QG1CABC')
071300        COMMAREA (QGECABC)
071400     END-EXEC.
071500*
071600
071700/
071800******************************************************************
071900*                                                                *
072000*                    300000-FIN-PROGRAMA                         *
072100*                                                                *
072200******************************************************************
072300*
072400 300000-FIN-PROGRAMA.
072500*
072600     EXEC CICS
072700        RETURN
072800     END-EXEC.
072900
