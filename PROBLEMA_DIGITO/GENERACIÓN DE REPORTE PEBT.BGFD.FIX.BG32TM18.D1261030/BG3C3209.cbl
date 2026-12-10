      ******************************************************************00000100
      * BG3C3209  : F.S.D. ADICIONA DATOS DE CLIENTES A CONTRATOS      *00000200
      ******************************************************************00000300
      *                                                                *00000400
      *                    IDENTIFICATION DIVISION                     *00000500
      *                                                                *00000600
      ******************************************************************00000700
       IDENTIFICATION DIVISION.                                         00000800
      *=======================*                                         00000900
       PROGRAM-ID.    BG3C3209.                                         00001000
       AUTHOR.        ANTONIO CASTILLO.                                 00001100
       INSTALLATION.  BBVA BANCO CONTINENTAL                            00001200
       DATE-WRITTEN.  DICIEMBRE, 2008.                                  00001300
      *----------------------------------------------------------------*00001400
      *                                                                *00001500
      *               FONDO DE SEGURO DE DEPOSITOS                     *00001600
      *                                                                *00001700
      *  ADICIONA DATOS DE CLIENTES A CONTRATOS                        *00001800
      *                                                                *00001900
      *                                                                *00002000
      *----------------------------------------------------------------*00002100
      *                                                                *00002200
      * INPUT : -BGECSLD,  SECUENCIAL DE CONTRATOS MENSUALES           *00002300
      *         -CLIEFSD,  SECUENCIAL DE CLIENTES TRIMESTRALES         *00002400
      * OUTPUT: -SALIDA,   SECUENCIAL DE CONTRATOS TRIMESTRAL          *00002500
      *                                                                *00002600
      ******************************************************************00002700
      *                     LOG DE MODIFICACIONES                      *00002800
      ******************************************************************00002900
      * NRO PETICION  AAMMDD USUARI DESCRIPCION                        *00003000
      *-------------- ------ ------ -----------------------------------*00003100
      * 200808071     080926 P007446 SE VALIDA QUE EL CAMPO DIVISA VEN-*00003200
      *                              GA INFORMADO Y SE DETERMINA LA SE-*00003300
      *                              CUENCIA DE CADA REGISTRO.         *00003400
      *----------------------------------------------------------------*00003500
      * IFRS9-170913  170913 P024168 SE AGREGA CORASU CON FIN DE LUCRO *00003600
      *                              M52, M53.                         *00003700
      *----------------------------------------------------------------*00003800
      * IGH001        111119 XP94134 SE INCORPORA LA LECTURA DE ARCHIVO*00003900
      *                              PARA LA OBTENCION DE LA CLASIFICA-*00004000
      *                              CION DEL CLIENTE                  *00004100
      *                              SE CAMBIA EL NOMBRE A BBVA        *00004200
      *                              EN EL REPORTE                     *00004300
      ******************************************************************00004400
      *                                                                *00004500
      *                      ENVIRONMENT DIVISION                      *00004600
      *                                                                *00004700
      ******************************************************************00004800
       ENVIRONMENT DIVISION.                                            00004900
      *===================*                                             00005000
                                                                        00005100
       CONFIGURATION SECTION.                                           00005200
       INPUT-OUTPUT SECTION.                                            00005300
       FILE-CONTROL.                                                    00005400
                                                                        00005500
      *IGH001 --> I                                                     00005600
           SELECT E1CORASU          ASSIGN E1CORASU                     00005700
                                    FILE STATUS   IS FILE-STATUS.       00005800
      *IGH001 <-- F                                                     00005900
           SELECT FILE-CONTRATOS    ASSIGN        TO UT-S-E1DQF122      00006000
                                    FILE STATUS   IS FS-CONTRATOS.      00006100
                                                                        00006200
           SELECT FILE-CLIENTES     ASSIGN        TO UT-S-E2DQF122      00006300
                                    FILE STATUS   IS FS-CLIENTES.       00006400
                                                                        00006500
           SELECT FILE-SALIDA       ASSIGN        TO UT-S-S1DQF122      00006600
                                    FILE STATUS   IS FS-SALIDA.         00006700
                                                                        00006800
      ******************************************************************00006900
      *                                                                *00007000
      *                         DATA DIVISION                          *00007100
      *                                                                *00007200
      ******************************************************************00007300
       DATA DIVISION.                                                   00007400
      *=============*                                                   00007500
       FILE SECTION.                                                    00007600
                                                                        00007700
       FD  FILE-CONTRATOS                                               00007800
           RECORDING MODE IS  F                                         00007900
           LABEL RECORDS  ARE STANDARD                                  00008000
           BLOCK CONTAINS 0   RECORDS.                                  00008100
       01  REG-CONTRATOS          PIC X(280).                           00008200
      *    05  ANX-CENTRAL        PIC X(08).                            00008300
      *    05  ANX-IND-FILE       PIC X.                                00008400
      *    05  ANX-LIBRE          PIC X.                                00008500
      *    05  ANX-DATA.                                                00008600
      *        10  ANX-CCC        PIC X(18).                            00008700
      *        10  ANX-DAT        PIC X(252).                           00008800
      *                                                                 00008900
      *        10  SLD-ENTIDAD           PIC X(04).                     00009000
      *        10  SLD-CENTRO-ALTA       PIC X(04).                     00009100
      *        10  SLD-CUENTA            PIC X(10).                     00009200
      *        10  SLD-SECUENCIA         PIC S9(13)  COMP-3.            00009300
      *        10  SLD-DIGICCC1          PIC X(01).                     00009400
      *        10  SLD-DIGICCC2          PIC X(01).                     00009500
      *        10  SLD-TERRITO           PIC X(04).                     00009600
      *        10  SLD-CENTRO-CONTAB     PIC X(04).                     00009700
      *        10  SLD-PRODUCTO          PIC X(02).                     00009800
      *        10  SLD-SUBPRODU          PIC X(04).                     00009900
      *        10  SLD-DIVISA            PIC X(04).                     00010000
      *        10  SLD-UNIGEST           PIC X(06).                     00010100
      *        10  SLD-CORASU            PIC X(03).                     00010200
      *        10  SLD-SECTOR            PIC X(11).                     00010300
      *        10  SLD-TARIFA            PIC X(04).                     00010400
      *        10  SLD-PERIODO-LIQ       PIC X(01).                     00010500
      *        10  SLD-VENCIMIENTO       PIC X(04).                     00010600
      *        10  SLD-FECHA-APE         PIC X(10).                     00010700
      *        10  SLD-FECHA-PROVEN      PIC X(10).                     00010800
      *        10  SLD-INDESTA           PIC X(01).                     00010900
      *        10  SLD-INDSITU-IN        PIC X(01).                     00011000
      *        10  SLD-INDSITU-SU        PIC X(01).                     00011100
      *        10  SLD-REFEPOLI          PIC X(01).                     00011200
      *        10  SLD-INDINMOV          PIC X(01).                     00011300
      *        10  SLD-SOBRETASA         PIC S9(3)V9(4) USAGE COMP-3.   00011400
      *        10  SLD-SALDO-DISPUE      PIC S9(13)V9(02)  COMP-3.      00011500
      *        10  SLD-LIMITE            PIC S9(13)V9(2) COMP-3.        00011600
      *        10  SLD-SALDO-ADEUDOS     PIC S9(13)V9(2) COMP-3.        00011700
      *        10  SLD-SALDO-INICIAL     PIC S9(13)V9(2) COMP-3.        00011800
      *        10  SLD-SALPRO-DEU        PIC S9(13)V9(2) COMP-3.        00011900
      *        10  SLD-SALPRO-ACR        PIC S9(13)V9(2) COMP-3.        00012000
      *        10  SLD-DIAS-DEU          PIC 9(03).                     00012100
      *        10  SLD-DIAS-ACR          PIC 9(03).                     00012200
      *        10  SLD-TOTAL-CARGO       PIC S9(13)V9(2) COMP-3.        00012300
      *        10  SLD-TOTAL-ABONO       PIC S9(13)V9(2) COMP-3.        00012400
      *        10  SLD-FECHA-ULTOPI      PIC X(10).                     00012500
      *        10  SLD-FECHA-ULTREN      PIC X(10).                     00012600
      *        10  SLD-FECHA-PROLIQ      PIC X(10).                     00012700
      *        10  SLD-FECHA-ULTLIQ      PIC X(10).                     00012800
      *        10  SLD-IND-LIBRE2        PIC X(01).                     00012900
      *        10  FILLER                PIC X(06).                     00013000
      *        10  SLD-FECHA-UMOD        PIC X(10).                     00013100
                                                                        00013200
       FD  FILE-CLIENTES                                                00013300
           RECORDING MODE IS  F                                         00013400
           LABEL RECORDS  ARE STANDARD                                  00013500
           BLOCK CONTAINS 0   RECORDS.                                  00013600
       01  REG-CLIENTES   PIC X(127).                                   00013700
                                                                        00013800
       FD  FILE-SALIDA                                                  00013900
           RECORDING MODE IS  F                                         00014000
           LABEL RECORD   ARE STANDARD                                  00014100
           BLOCK CONTAINS 000 RECORDS.                                  00014200
      *01  REG-SALIDA     PIC X(280).                                   00014300
       01  REG-SALIDA.                                                  00014400
           05  ANX1-CENTRAL        PIC X(08).                           00014500
           05  ANX1-IND-FILE       PIC X.                               00014600
           05  ANX1-LIBRE          PIC X.                               00014700
           05  ANX1-DATA.                                               00014800
               10  ANX1-CCC        PIC X(18).                           00014900
               10  ANX1-DAT        PIC X(252).                          00015000
                                                                        00015100
      *IGH001 --> I                                                     00015200
       FD  E1CORASU                                                     00015300
           LABEL RECORD STANDARD                                        00015400
           RECORDING MODE IS F                                          00015500
           BLOCK CONTAINS 0 RECORDS.                                    00015600
                                                                        00015700
       01  REG-E1CORASU           PIC X(290).                           00015800
      *IGH001 <-- F                                                     00015900
      *                                                                 00016000
       WORKING-STORAGE SECTION.                                         00016100
      *-----------------------*                                         00016200
       77  WK-ZERO                   PIC  9(01) VALUE 0.                00016300
                                                                        00016400
      *----------------------------------------------------------------*00016500
      *    VARIABLES DE FILE-STATUS Y SWITCHES DE CONTROL              *00016600
      *----------------------------------------------------------------*00016700
      *IGH001 --> I                                                     00016800
      *01 W-CORASU  PIC X(03).                                          00016900
      *   88 NAT  VALUE   'F00', 'F01', 'F02'.                          00017000
      *   88 SFL  VALUE   'M01', 'M12', 'M32', 'M35'.                   00017100
      *   88 CFL  VALUE   'M02', 'M10', 'M13', 'M14', 'M15', 'M16',     00017200
      *                   'M17', 'M20', 'M26', 'M27', 'M29', 'M30',     00017300
      *                   'M31', 'M34', 'M37', 'M38', 'M39', 'M40',     00017400
      *IFRS9-170913-INI                                                 00017500
      *                   'M41', 'M42', 'M44'.                          00017600
      *                   'M41', 'M42', 'M44','M53'.                    00017700
      *IFRS9-170913-FIN                                                 00017800
      *   88 CFL-2 VALUE  'M03', 'M04', 'M05', 'M06', 'M07', 'M08',     00017900
      *                   'M18', 'M19', 'M21', 'M22', 'M23', 'M24',     00018000
      *                   'M25', 'M28', 'M33', 'M36', 'M43', 'M45',     00018100
      *IFRS9-170913-INI                                                 00018200
      *                   'M46', 'M47', 'M48'.                          00018300
      *                   'M46', 'M47', 'M48','M52'.                    00018400
      *IFRS9-170913-FIN                                                 00018500
       01 W-CORASU  PIC X(05).                                          00018600
          88 NAT    VALUE   '00001'.                                    00018700
          88 SFL    VALUE   '00002'.                                    00018800
          88 CFL    VALUE   '00003'.                                    00018900
          88 CFL-2  VALUE   '00004'.                                    00019000
          88 NO-REG VALUE   '99999'.                                    00019100
      *IGH001 <-- F                                                     00019200
      *                                                                 00019300
       01  FS-STATUS.                                                   00019400
           03 FS-CONTRATOS           PIC  X(02) VALUE '00'.             00019500
           03 FS-CLIENTES            PIC  X(02) VALUE '00'.             00019600
           03 FS-SALIDA              PIC  X(02) VALUE '00'.             00019700
      *                                                                 00019800
      *IGH001 --> I                                                     00019900
       01  WSS-E1CORASU-FIN              PIC X(01) VALUE 'S'.           00020000
           88 WSS-E1CORASU-FIN-SI                  VALUE 'S'.           00020100
           88 WSS-E1CORASU-FIN-NO                  VALUE 'N'.           00020200
                                                                        00020300
       01  SW-E1CORASU-STATUS               PIC X(01) VALUE 'N'.        00020400
           88  FIN-E1CORASU                           VALUE 'S'.        00020500
      *IGH001 <-- F                                                     00020600
                                                                        00020700
      *                                                                 00020800
       01  SW-SWITCHES.                                                 00020900
           03 SW-REG-SEL             PIC X      VALUE 'N'.              00021000
              88 SI-REG-SEL                     VALUE 'S'.              00021100
              88 NO-REG-SEL                     VALUE 'N'.              00021200
           03 SW-CONTRATOS           PIC  X(01) VALUE 'N'.              00021300
              88 FIN-CONTRATOS                  VALUE 'S'.              00021400
           03 SW-CLIENTES            PIC  X(01) VALUE 'N'.              00021500
              88 FIN-CLIENTES                   VALUE 'S'.              00021600
           03 SW-SALIDA              PIC  X(01) VALUE 'N'.              00021700
              88 FIN-SALIDA                     VALUE 'S'.              00021800
           03 SW-SALTALIN            PIC  X(01) VALUE ' '.              00021900
              88 SW-SALTALIN1                   VALUE ' '.              00022000
              88 SW-SALTALIN2                   VALUE '0'.              00022100
           03 SW-GRABAR              PIC  X(01) VALUE 'S'.              00022200
              88 SW-GRABAR-SI                   VALUE 'S'.              00022300
              88 SW-GRABAR-NO                   VALUE 'N'.              00022400
                                                                        00022500
      *----------------------------------------------------------------*00022600
      *    VARIABLES NUMERICAS Y ALFANUMERICAS                         *00022700
      *----------------------------------------------------------------*00022800
      *                                                                 00022900
       01  WS-NUMERICOS.                                                00023000
           03 W9-CONPAG              PIC  9(07) VALUE 0.                00023100
           03 W9-ENT-LEIDOS          PIC  9(07) VALUE 0.                00023200
           03 W9-ENT-SIN-CLIEN       PIC  9(07) VALUE 0.                00023300
           03 W9-ENT-CON-CLIEN       PIC  9(07) VALUE 0.                00023400
           03 W9-ENT-REPETIDOS       PIC  9(07) VALUE 0.                00023500
           03 W9-ENT-CON-ERROR       PIC  9(07) VALUE 0.                00023600
           03 W9-ENT-CON-INCID       PIC  9(07) VALUE 0.                00023700
           03 W9-ENT-LISTADOS        PIC  9(07) VALUE 0.                00023800
           03 W9-CLI-LEIDOS          PIC  9(07) VALUE 0.                00023900
           03 W9-SAL-GRABADOS        PIC  9(07) VALUE 0.                00024000
           03 W9-SAL-CON-ERROR       PIC  9(07) VALUE 0.                00024100
           03 W9-SAL-CON-INCID       PIC  9(07) VALUE 0.                00024200
      *200808071-INI                                                    00024300
           03 W9-ERR-MONEDA          PIC  9(07) VALUE 0.                00024400
      *200808071-FIN                                                    00024500
      *                                                                 00024600
       01  WX-ALFANUMERICOS.                                            00024700
           03 WX-FECPRO              PIC  X(10) VALUE '0001-01-01'.     00024800
           03 FILLER REDEFINES WX-FECPRO.                               00024900
              05 WX-FECPRO-A         PIC  9(04).                        00025000
              05 FILLER              PIC  X(01).                        00025100
              05 WX-FECPRO-M         PIC  9(02).                        00025200
              05 FILLER              PIC  X(01).                        00025300
              05 WX-FECPRO-D         PIC  9(02).                        00025400
      *                                                                 00025500
           03 WX-FEINAC              PIC  X(10) VALUE '0001-01-01'.     00025600
           03 FILLER REDEFINES WX-FEINAC.                               00025700
              05 WX-FEINAC-A         PIC  9(04).                        00025800
              05 FILLER              PIC  X(01).                        00025900
              05 WX-FEINAC-M         PIC  9(02).                        00026000
              05 FILLER              PIC  X(01).                        00026100
              05 WX-FEINAC-D         PIC  9(02).                        00026200
      *                                                                 00026300
           03 WX-DATE                PIC  9(08) VALUE  ZEROES.          00026400
           03 FILLER REDEFINES WX-DATE.                                 00026500
              05 WX-DATE-A           PIC  9(04).                        00026600
              05 WX-DATE-M           PIC  9(02).                        00026700
              05 WX-DATE-D           PIC  9(02).                        00026800
      *                                                                 00026900
           03 WX-TIME                PIC  9(08) VALUE  ZEROES.          00027000
           03 FILLER   REDEFINES  WX-TIME.                              00027100
              05 WX-TIME-H           PIC  9(02).                        00027200
              05 WX-TIME-M           PIC  9(02).                        00027300
              05 WX-TIME-S           PIC  9(02).                        00027400
              05 WX-TIME-D           PIC  9(02).                        00027500
      *                                                                 00027600
           03 WX-TIMESTAMP           PIC  X(26) VALUE                   00027700
                                    '0001-01-01-00.00.00.000001'.       00027800
           03 FILLER REDEFINES WX-TIMESTAMP.                            00027900
              05 WX-TMS-FECHA.                                          00028000
                 07 WX-TMS-ANO       PIC  9(04).                        00028100
                 07 FILLER           PIC  X(01).                        00028200
                 07 WX-TMS-MES       PIC  9(02).                        00028300
                 07 FILLER           PIC  X(01).                        00028400
                 07 WX-TMS-DIA       PIC  X(02).                        00028500
              05 FILLER              PIC  9(01).                        00028600
              05 WX-TMS-HORA.                                           00028700
                 07 WX-TMS-HOR       PIC  9(02).                        00028800
                 07 FILLER           PIC  X(01).                        00028900
                 07 WX-TMS-MIN       PIC  9(02).                        00029000
                 07 FILLER           PIC  X(01).                        00029100
                 07 WX-TMS-SEG       PIC  9(02).                        00029200
                 07 FILLER           PIC  X(01).                        00029300
                 07 WX-TMS-DEC       PIC  9(06).                        00029400
      *IGH001 --> I                                                     00029500
           03 WSA-LEIDOS-E1CORASU    PIC 9(06)     VALUE 0.             00029600
           03 I-CORA                 PIC 9(05)     VALUE 0.             00029700
           03 I-CORULT               PIC 9(05)     VALUE 0.             00029800
           03 FILE-STATUS            PIC X(02)     VALUE SPACES.        00029900
           03 WSV-ARCHIVO            PIC X(08)     VALUE SPACES.        00030000
           03 WSV-STATUS             PIC X(02)     VALUE SPACES.        00030100
           03 WSV-OPERACION          PIC X(12)     VALUE SPACES.        00030200
           03 WSV-TEMPO-CORASU       PIC X(3)      VALUE SPACES.        00030300
      *                                                                 00030400
       01 TABLA-CORASUS.                                                00030500
          05 TAB-CORASUS OCCURS 20000 TIMES.                            00030600
             10 WSV-CLASIFIC   PIC X(05).                               00030700
             10 WSV-CORASU     PIC X(03).                               00030800
      *IGH001 <-- F                                                     00030900
                                                                        00031000
      *----------------------------------------------------------------*00031100
      *    VARIABLES PARA IMPRESION DE REPORTES                        *00031200
      *----------------------------------------------------------------*00031300
      *                                                                 00031400
           COPY  M001IMPR.                                              00031500
           COPY  BQECPDT.                                               00031600
      *                                                                 00031700
       01  BQECPDT0.                                                    00031800
           02  PDT0-ENTIDAD           PIC X(04).                        00031900
           02  PDT0-CENTRO            PIC X(04).                        00032000
           02  PDT0-CUENTA            PIC X(10).                        00032100
           02  PDT0-CHEQUE            PIC 9(09).                        00032200
           02  PDT0-DIVISA            PIC X(04).                        00032300
           02  PDT0-TIPO              PIC X(02).                        00032400
           02  PDT0-CENTRO-CONTAB     PIC X(04).                        00032500
           02  PDT0-PRODUCTO          PIC X(02).                        00032600
           02  PDT0-SUBPRODU          PIC X(04).                        00032700
           02  PDT0-CORASU            PIC X(03).                        00032800
           02  PDT0-IMPORTE-PAG       PIC S9(13)V9(2) COMP-3.           00032900
           02  PDT0-NOMBRE            PIC X(40).                        00033000
           02  PDT0-FHA-CONTA-PAGO    PIC X(10).                        00033100
           02  PDT0-CLASE-CHEQUE      PIC X(01).                        00033200
           02  PDT0-ESTADO-CHEQUE     PIC X(01).                        00033300
           02  PDT0-ESTADO-ANTERI     PIC X(01).                        00033400
           02  PDT0-OFICINA-PAGO      PIC X(04).                        00033500
           02  PDT0-USERID-CHE        PIC X(08).                        00033600
           02  PDT0-ESPERA.                                             00033700
               03 PDT0-ENTIDAD-ESPERA PIC X(04).                        00033800
               03 PDT0-CENTRO-ESPERA  PIC X(04).                        00033900
               03 PDT0-CUENTA-ESPERA  PIC X(10).                        00034000
           02  FILLER                 PIC X(13).                        00034100
      *                                                                 00034200
       01  TITULO1.                                                     00034300
           03 FILLER          PIC X(01) VALUE  SPACES.                  00034400
           03 T1-DESENT.                                                00034500
              05 T1-CODENT    PIC X(05) VALUE 'BANCO'.                  00034600
      *IGH001 --> I                                                     00034700
      *       05 T1-NOMENT    PIC X(30) VALUE ' BBVA PERU       '.      00034800
              05 T1-NOMENT    PIC X(30) VALUE ' BBVA            '.      00034900
      *IGH001 --> I                                                     00035000
           03 FILLER          PIC X(10) VALUE  SPACES.                  00035100
           03 T1-TITULO       PIC X(40) VALUE                           00035200
             '**** FONDO DE SEGURO DE DEPOSITOS   ****'.                00035300
           03 FILLER          PIC X(15) VALUE  SPACES.                  00035400
           03 FILLER          PIC X(20) VALUE '***** CUENTAS PERSON'.   00035500
           03 T1-FECPRO       PIC X(10) VALUE 'ALES *****'.             00035600
      *                                                                 00035700
       01  TITULO1-ANT.                                                 00035800
           03 FILLER          PIC X(20) VALUE 'EMISION C/DATOS AL: '.   00035900
           03 T1-FECPRO-ANT   PIC X(10) VALUE  SPACES.                  00036000
      *                                                                 00036100
       01  TITULO2.                                                     00036200
           03 FILLER          PIC X(01) VALUE SPACES.                   00036300
           03 T2-CODGAT       PIC X(05) VALUE '0011'.                   00036400
           03 T2-NOMGAT       PIC X(30) VALUE 'CONSOLIDADO BANCO'.      00036500
           03 FILLER          PIC X(10) VALUE SPACES.                   00036600
           03 T2-TITULO       PIC X(40) VALUE                           00036700
             '     ADICIONA DATOS DE CLIENTES         '.                00036800
           03 FILLER          PIC X(15) VALUE  SPACES.                  00036900
           03 FILLER          PIC X(06) VALUE 'PROG: '.                 00037000
           03 T2-PRGNOM       PIC X(10) VALUE 'BG3C3209 '.              00037100
           03 FILLER          PIC X(04) VALUE ' * '.                    00037200
           03 FILLER          PIC X(04) VALUE 'PAG:'.                   00037300
           03 T2-NUMPAG       PIC Z(06).                                00037400
      *                                                                 00037500
       01  TITULO3.                                                     00037600
           03 FILLER          PIC X(01) VALUE  SPACES.                  00037700
           03 T3-CODOFI       PIC X(05) VALUE '0011'.                   00037800
           03 T3-NOMOFI       PIC X(25) VALUE 'CONSOLIDADO BANCO'.      00037900
           03 T3-DIVISA       PIC X(15) VALUE  SPACES.                  00038000
           03 T3-TITULO       PIC X(40) VALUE  SPACES.                  00038100
           03 FILLER          PIC X(15) VALUE  SPACES.                  00038200
           03 FILLER          PIC X(20) VALUE 'FECHA DE PROCESO :  '.   00038300
           03 T3-FECPRO       PIC X(10) VALUE  SPACES.                  00038400
      *                                                                 00038500
       01  TITULO3-ANT.                                                 00038600
           03 FILLER          PIC X(05) VALUE 'HOY: '.                  00038700
           03 T3-FECDIA-ANT   PIC ZZZZ/ZZ/ZZ.                           00038800
           03 FILLER          PIC X(03) VALUE ' * '.                    00038900
           03 FILLER          PIC X(05) VALUE 'HOR: '.                  00039000
           03 T3-HORDIA-ANT   PIC X(07).                                00039100
      *                                                                 00039200
       01  TITURAYA.                                                    00039300
           03 FILLER          PIC X(01) VALUE SPACES.                   00039400
           03 TR-UNO          PIC X(80) VALUE ALL '-'.                  00039500
           03 TR-DOS          PIC X(50) VALUE ALL '-'.                  00039600
      *                                                                 00039700
       01  TITULO9.                                                     00039800
           03 FILLER          PIC X(01) VALUE SPACES.                   00039900
           03 FILLER          PIC X(54) VALUE SPACES.                   00040000
           03 FILLER          PIC X(24) VALUE '*** SIN INFORMACION ***'.00040100
      *                                                                 00040200
       01  STIT-01A.                                                    00040300
           03 FILLER   PIC X(01) VALUE ' '.                             00040400
           03 FILLER   PIC X(30) VALUE 'Cliente   Contrato            '.00040500
           03 FILLER   PIC X(30) VALUE '  Cantidad  Inci  Descripcion '.00040600
           03 FILLER   PIC X(30) VALUE '                            Da'.00040700
           03 FILLER   PIC X(30) VALUE 'to-1                Dato-2    '.00040800
           03 FILLER   PIC X(10) VALUE '          '.                    00040900
      *                                                                 00041000
       01  STIT-01B.                                                    00041100
           03 FILLER   PIC X(01) VALUE ' '.                             00041200
           03 FILLER   PIC X(30) VALUE '--------  --------------------'.00041300
           03 FILLER   PIC X(30) VALUE '  --------  ----  ------------'.00041400
           03 FILLER   PIC X(30) VALUE '--------------------------  --'.00041500
           03 FILLER   PIC X(30) VALUE '------------------  ----------'.00041600
           03 FILLER   PIC X(10) VALUE '----------'.                    00041700
      *                                                                 00041800
       01  LINEA1.                                                      00041900
           03 FILLER                 PIC  X(01).                        00042000
           03 L1-DESCRIPCION.                                           00042100
              05 L1-CLI-CODIGO       PIC  X(08)BB.                      00042200
              05 L1-CONTRATO.                                           00042300
                 07 L1-CCC-ENTIDAD   PIC  X(04)B.                       00042400
                 07 L1-CCC-CENTRO    PIC  X(04)B.                       00042500
                 07 L1-CCC-CUENTA    PIC  X(10)BB.                      00042600
           03 L1-CANTIDAD            PIC  ZZZZ,ZZZBB.                   00042700
           03 L1-INCIDENCIA.                                            00042800
              05 L1-ERR-CODIGO       PIC  X(01)B.                       00042900
              05 L1-ERR-NUMERO       PIC  X(02)BB.                      00043000
              05 L1-ERR-DESCRI       PIC  X(38)BB.                      00043100
              05 L1-ERR-DATOS1       PIC  X(20)BB.                      00043200
              05 L1-ERR-DATOS2       PIC  X(20).                        00043300
                                                                        00043400
      *----------------------------------------------------------------*00043500
      *    COPIES DE ARCHIVOS DE ENTRADA Y SALIDA                      *00043600
      *----------------------------------------------------------------*00043700
      *                                                                 00043800
           COPY  BGECSLD.                                               00043900
           COPY  BGECSLD0.                                              00044000
           COPY  BGECSLD1.                                              00044100
      *                                                                 00044200
      *    ARCHIVO DE CLIENTES PREPARADO PARA EL FSD                   *00044300
       01  REG-CONTRATO2.                                               00044400
           05  ANX-CENTRAL        PIC X(08).                            00044500
           05  ANX-IND-FILE       PIC X.                                00044600
           05  ANX-LIBRE          PIC X.                                00044700
           05  ANX-DATA.                                                00044800
               10  ANX-CCC        PIC X(18).                            00044900
               10  ANX-DAT        PIC X(252).                           00045000
      *                                                                 00045100
       01  REG-CLIEFSD.                                                 00045200
           03 CLI-NUMCLIEN           PIC  X(08).                        00045300
           03 CLI-DOCUMENTO.                                            00045400
              05 CLI-CODIDENT        PIC  X(01).                        00045500
              05 CLI-CLAIDENT        PIC  X(10).                        00045600
              05 CLI-DIGIDENT        PIC  X(01).                        00045700
           03 CLI-NOMBRE             PIC  X(60).                        00045800
           03 CLI-TIPO-CLIEN         PIC  X(01).                        00045900
           03 CLI-CODISER-PRO        PIC  X(02).                        00046000
           03 CLI-CONTRATO.                                             00046100
              05 CLI-PECENTID        PIC  X(04).                        00046200
              05 CLI-OFIAPE          PIC  X(04).                        00046300
              05 CLI-CODISER         PIC  X(02).                        00046400
              05 CLI-NUMECTA         PIC  X(08).                        00046500
           03 CLI-MENOR              PIC  X(01).                        00046600
           03 CLI-CORASU.                                               00046700
              05 CLI-SUJGRUP         PIC  X(01).                        00046800
              05 CLI-SUJSUBG1        PIC  X(02).                        00046900
           03 CLI-FENACIMI           PIC  X(10).                        00047000
           03 CLI-FEALTCLI           PIC  X(10).                        00047100
           03 CLI-RELGRUP            PIC  X(01).                        00047200
           03 CLI-CLAINTER           PIC  X(01).                        00047300
                                                                        00047400
      *----------------------------------------------------------------*00047500
      *    REGISTROS DE ENTRADA Y SALIDA TEMPORALES                    *00047600
      *----------------------------------------------------------------*00047700
      *                                                                 00047800
      *    TABLA DE REGISTRO BGECSLD                                    00047900
       01  TABLA-BGECSLD.                                               00048000
           03 IX1                    PIC S9(05)  VALUE  0 COMP.         00048100
           03 IX2                    PIC S9(05)  VALUE  0 COMP.         00048200
           03 SW-TABLA-BGECSLD       PIC  X(01)  VALUE 'N'.             00048300
              88 TABLA-CARGADA       VALUE 'S'.                         00048400
           03 TAB-BGECSLD            PIC  X(280) OCCURS 100.            00048500
      *                                                                 00048600
      *----------------------------------------------------------------*00048700
      *    WORKING TEMPORAL DE TRABAJO                                 *00048800
      *----------------------------------------------------------------*00048900
      *                                                                 00049000
           COPY  BGWCFSD.                                               00049100
      *                                                                 00049200
       01  WOR-VARIABLES.                                               00049300
      *                                                                 00049400
           03 WOR-INCIDENCIA.                                           00049500
              05 WOR-ERR-CODIGO      PIC  X(01) VALUE SPACES.           00049600
              05 WOR-ERR-NUMERO      PIC  9(02) VALUE ZEROES.           00049700
              05 WOR-ERR-DATOS1      PIC  X(20) VALUE SPACES.           00049800
              05 WOR-ERR-DATOS2      PIC  X(20) VALUE SPACES.           00049900
      *                                                                 00050000
           03 WOR-DATOS.                                                00050100
              05 WOR-DIVISA          PIC  X(01) VALUE SPACES.           00050200
              05 WOR-SITUACION       PIC  X(01) VALUE SPACES.           00050300
              05 WOR-TITULARES       PIC  9(03) VALUE ZEROES.           00050400
              05 WOR-TIT             PIC  9(03) VALUE ZEROES.           00050500
              05 WOR-CLI-IND-DATOS   PIC  X(01) VALUE SPACES.           00050600
              05 WOR-SECUENCIA       PIC  9(02) VALUE ZEROES.           00050700
              05 WOR-CCC-CONTAR      PIC  9(01) VALUE ZEROES.           00050800
              05 WOR-IMP-SALDCTA     PIC S9(15)V99 COMP-3 VALUE 0.      00050900
              05 WOR-IMP-PROMCCC     PIC S9(15)V99 COMP-3 VALUE 0.      00051000
              05 WOR-IMP-PROMCLI     PIC S9(15)V99 COMP-3 VALUE 0.      00051100
              05 WOR-IMP-SUJECOB     PIC S9(15)V99 COMP-3 VALUE 0.      00051200
              05 WOR-IMP-PROVCCC     PIC S9(10)V9(8) COMP-3 VALUE 0.    00051300
              05 WOR-IMP-PROMAFE     PIC S9(10)V9(8) COMP-3 VALUE 0.    00051400
      *                                                                 00051500
           03 WOR-CLIENTE.                                              00051600
              05 WOR-CLIENTE-E       PIC  X(01) VALUE 'E'.              00051700
              05 WOR-CLIENTE-N       PIC  9(07) VALUE ZEROES.           00051800
      *                                                                 00051900
      *----------------------------------------------------------------*00052000
      *    LINKAGE SECTION                                             *00052100
      *----------------------------------------------------------------*00052200
      *                                                                 00052300
           COPY 'LKP$R'.                                                00052400
      *                                                                 00052500
      ******************************************************************00052600
      *                                                                *00052700
      *                       PROCEDURE DIVISION                       *00052800
      *                                                                *00052900
      ******************************************************************00053000
       PROCEDURE DIVISION USING LK-PARAMETROS.                          00053100
      *==================*                                              00053200
       001-RUT-PRINCIPAL.                                               00053300
      *-----------------*                                               00053400
           PERFORM  100-RUT-INICIAL.                                    00053500
           PERFORM  200-RUT-PROCESO.                                    00053600
           PERFORM  300-RUT-FINAL.                                      00053700
           STOP RUN.                                                    00053800
                                                                        00053900
       100-RUT-INICIAL.                                                 00054000
      *---------------*                                                 00054100
           INITIALIZE TABLA-BGECSLD                                     00054200
                      BGECSLD1.                                         00054300
      *--- FECHA DE PROCESO (CTRL-M O JCL)                              00054400
      *    COPY VAL$LKP.                                                00054500
           COPY WRL04VAL.                                               00054600
           MOVE  CR-ANO             TO  WX-FECPRO-A                     00054700
           MOVE  CR-MES             TO  WX-FECPRO-M                     00054800
           MOVE  CR-DIA             TO  WX-FECPRO-D                     00054900
           MOVE  WX-FECPRO          TO  T3-FECPRO                       00055000
      *--- FECHA PARA CUENTAS INACTIVAS                                 00055100
           MOVE  WX-FECPRO          TO  WX-FEINAC                       00055200
           SUBTRACT  1  FROM  WX-FEINAC-A                               00055300
      *--- FECHA Y HORA DE EMISION DEL REPORTE                          00055400
           ACCEPT WX-DATE FROM DATE                                     00055500
           IF     WX-DATE > 500000                                      00055600
              ADD    19000000       TO  WX-DATE                         00055700
           ELSE                                                         00055800
              ADD    20000000       TO  WX-DATE                         00055900
           END-IF.                                                      00056000
           MOVE   WX-DATE-A         TO  WX-TMS-ANO                      00056100
           MOVE   WX-DATE-M         TO  WX-TMS-MES                      00056200
           MOVE   WX-DATE-D         TO  WX-TMS-DIA                      00056300
           MOVE   WX-TMS-FECHA      TO  T3-FECDIA-ANT                   00056400
      *                                                                 00056500
           ACCEPT WX-TIME  FROM TIME.                                   00056600
           MOVE   WX-TIME-H         TO  WX-TMS-HOR                      00056700
           MOVE   WX-TIME-M         TO  WX-TMS-MIN                      00056800
           MOVE   WX-TIME-S         TO  WX-TMS-SEG                      00056900
           COMPUTE WX-TMS-DEC = WX-TIME-D * 10000                       00057000
           MOVE   WX-TMS-HORA (1:5) TO  T3-HORDIA-ANT                   00057100
      *                                                                 00057200
      *IGH001 --> I                                                     00057300
           SET WSS-E1CORASU-FIN-NO           TO TRUE                    00057400
           OPEN INPUT  E1CORASU.                                        00057500
           IF FILE-STATUS NOT = ZEROES                                  00057600
              MOVE 'E1CORASU'                TO WSV-ARCHIVO             00057700
              MOVE FILE-STATUS               TO WSV-STATUS              00057800
              MOVE 'OPEN'                    TO WSV-OPERACION           00057900
              PERFORM 900900-ERROR-ARCHIVO                              00058000
           END-IF                                                       00058100
           READ E1CORASU                                                00058200
           AT END                                                       00058300
              SET WSS-E1CORASU-FIN-SI   TO TRUE                         00058400
              IF WSA-LEIDOS-E1CORASU = ZEROES                           00058500
                 MOVE '16'              TO RETURN-CODE                  00058600
                 DISPLAY 'ARCHIVO DE CORASUS VACIO'                     00058700
                 MOVE 'E1CORASU'        TO WSV-ARCHIVO                  00058800
                 MOVE FILE-STATUS       TO WSV-STATUS                   00058900
                 MOVE 'READ'            TO WSV-OPERACION                00059000
                 PERFORM 900900-ERROR-ARCHIVO                           00059100
              END-IF                                                    00059200
           NOT AT END                                                   00059300
              IF FILE-STATUS = ZEROES                                   00059400
                 ADD 1                    TO WSA-LEIDOS-E1CORASU        00059500
              ELSE                                                      00059600
                 MOVE '16'                 TO RETURN-CODE               00059700
                 MOVE 'E1CORASU'           TO WSV-ARCHIVO               00059800
                 MOVE FILE-STATUS          TO WSV-STATUS                00059900
                 MOVE 'READ'               TO WSV-OPERACION             00060000
                 SET WSS-E1CORASU-FIN-SI   TO TRUE                      00060100
                 PERFORM 900900-ERROR-ARCHIVO                           00060200
              END-IF                                                    00060300
           END-READ.                                                    00060400
      *                                                                 00060500
           MOVE   1                          TO I-CORA                  00060600
           PERFORM UNTIL I-CORA > 20000                                 00060700
              MOVE SPACES                    TO WSV-CLASIFIC(I-CORA)    00060800
                                                WSV-CORASU(I-CORA)      00060900
              ADD 1                          TO I-CORA                  00061000
           END-PERFORM                                                  00061100
      *                                                                 00061200
           MOVE   1                          TO I-CORA                  00061300
           MOVE   0                          to I-CORULT                00061400
           PERFORM UNTIL I-CORA > 10000 OR WSS-E1CORASU-FIN-SI          00061500
              MOVE REG-E1CORASU(101:05)      TO WSV-CLASIFIC(I-CORA)    00061600
              MOVE REG-E1CORASU(071:03)      TO WSV-CORASU(I-CORA)      00061700
              ADD 1                          TO I-CORA                  00061800
                                                I-CORULT                00061900
              READ E1CORASU                                             00062000
              AT END                                                    00062100
                 SET WSS-E1CORASU-FIN-SI   TO TRUE                      00062200
              NOT AT END                                                00062300
                 IF FILE-STATUS = ZEROES                                00062400
                    ADD 1                    TO WSA-LEIDOS-E1CORASU     00062500
                 ELSE                                                   00062600
                    MOVE '16'                 TO RETURN-CODE            00062700
                    MOVE 'E1CORASU'           TO WSV-ARCHIVO            00062800
                    MOVE FILE-STATUS          TO WSV-STATUS             00062900
                    MOVE 'READ'               TO WSV-OPERACION          00063000
                    SET WSS-E1CORASU-FIN-SI   TO TRUE                   00063100
                    PERFORM 900900-ERROR-ARCHIVO                        00063200
                 END-IF                                                 00063300
              END-READ                                                  00063400
           END-PERFORM.                                                 00063500
      *IGH001 <-- F                                                     00063600
      *                                                                 00063700
           DISPLAY '* BG3C3209: SELECCIONA CTAS.PERSONALES*'            00063800
           DISPLAY '* F-INACTI: ' WX-FEINAC                             00063900
           DISPLAY '* F-TSTAMP: ' WX-TIMESTAMP                          00064000
           DISPLAY TR-UNO.                                              00064100
      *                                                                 00064200
       200-RUT-PROCESO.                                                 00064300
      *---------------*                                                 00064400
           PERFORM  900-RUT-ABRIR.                                      00064500
           PERFORM  210-LEE-BGECSLD.                                    00064600
           PERFORM  220-LEE-CLIEFSD.                                    00064700
           PERFORM  UNTIL  FIN-CONTRATOS                                00064800
                PERFORM 00220-SELECCIONA-REGISTRO                       00064900
                IF SI-REG-SEL                                           00065000
                   IF ANX-CCC GREATER CLI-CONTRATO                      00065100
                      IF TABLA-CARGADA                                  00065200
                         PERFORM 282-DESCARGAR-TABLA                    00065300
                      END-IF                                            00065400
                      PERFORM 220-LEE-CLIEFSD                           00065500
                   ELSE                                                 00065600
                      IF ANX-CCC LESS CLI-CONTRATO                      00065700
                         IF TABLA-CARGADA                               00065800
                            PERFORM 282-DESCARGAR-TABLA                 00065900
                         ELSE                                           00066000
                            PERFORM 230-MOV-BGECSLD                     00066100
                         END-IF                                         00066200
                         PERFORM 210-LEE-BGECSLD                        00066300
                       ELSE                                             00066400
                          PERFORM 240-MOV-CLIEFSD                       00066500
                          PERFORM 220-LEE-CLIEFSD                       00066600
                       END-IF                                           00066700
                   END-IF                                               00066800
                ELSE                                                    00066900
                   PERFORM 210-LEE-BGECSLD                              00067000
                END-IF                                                  00067100
           END-PERFORM.                                                 00067200
      *                                                                 00067300
       00220-SELECCIONA-REGISTRO.                                       00067400
      *-------------------------*                                       00067500
           SET SI-REG-SEL        TO TRUE.                               00067600
                                                                        00067700
           EVALUATE ANX-IND-FILE                                        00067800
              WHEN '1'                                                  00067900
                  PERFORM 00221-VALIDA-FILE1                            00068000
              WHEN '2'                                                  00068100
                  PERFORM 00222-VALIDA-FILE2                            00068200
              WHEN OTHER                                                00068300
                  SET NO-REG-SEL   TO TRUE                              00068400
           END-EVALUATE.                                                00068500
      *                                                                 00068600
060300 00221-VALIDA-FILE1.                                              00068700
060400*------------------*                                              00068800
060500     MOVE ANX-DATA   TO BGECSLD.                                  00068900
060600                                                                  00069000
      *IGH001 --> I                                                     00069100
060700*    MOVE SLD-CORASU TO W-CORASU                                  00069200
           MOVE SLD-CORASU TO WSV-TEMPO-CORASU                          00069300
           PERFORM 900000-BUSCA-CORASU                                  00069400
           MOVE WSV-CLASIFIC(I-CORA)   TO W-CORASU                      00069500
      *IGH001 <-- F                                                     00069600
060800                                                                  00069700
060900     IF (NAT OR CFL OR SFL) AND SLD-INDESTA NOT EQUAL 'C' AND     00069800
061000        SLD-SALDO-DISPUE >= 0                                     00069900
061100        IF SLD-PRODUCTO EQUAL '08'                                00070000
061200           IF SLD-FECHA-PROVEN > WX-FECPRO                        00070100
061300              CONTINUE                                            00070200
061400           ELSE                                                   00070300
061500              SET NO-REG-SEL       TO TRUE                        00070400
061600           END-IF                                                 00070500
061700        END-IF                                                    00070600
061800     ELSE                                                         00070700
061900        IF CFL-2 AND SLD-INDESTA NOT EQUAL 'C' AND                00070800
062000           SLD-SALDO-DISPUE >= 0                                  00070900
062100           CONTINUE                                               00071000
062200        ELSE                                                      00071100
062300           SET NO-REG-SEL       TO TRUE                           00071200
062400        END-IF                                                    00071300
062500     END-IF.                                                      00071400
062600                                                                  00071500
062700 00222-VALIDA-FILE2.                                              00071600
062800*------------------*                                              00071700
062900     MOVE ANX-DATA           TO BQECPDT.                          00071800
      *IGH001 --> I                                                     00071900
063000*    MOVE PDT-CORASU         TO W-CORASU.                         00072000
           MOVE PDT-CORASU TO WSV-TEMPO-CORASU                          00072100
           PERFORM 900000-BUSCA-CORASU                                  00072200
           MOVE WSV-CLASIFIC(I-CORA)   TO W-CORASU                      00072300
      *IGH001 <-- F                                                     00072400
063100     IF (NAT OR CFL OR SFL OR CFL-2) AND                          00072500
              PDT-PRODUCTO NOT EQUAL '09'                               00072600
063200        SET SI-REG-SEL       TO TRUE                              00072700
063300     ELSE                                                         00072800
063400        SET NO-REG-SEL       TO TRUE                              00072900
063500     END-IF.                                                      00073000
      *                                                                 00073100
       210-LEE-BGECSLD.                                                 00073200
      *---------------*                                                 00073300
           READ FILE-CONTRATOS INTO REG-CONTRATO2 AT END                00073400
                SET FIN-CONTRATOS TO TRUE                               00073500
                MOVE HIGH-VALUES  TO ANX-CCC                            00073600
           END-READ                                                     00073700
                                                                        00073800
           IF   NOT FIN-CONTRATOS                                       00073900
                ADD      1        TO W9-ENT-LEIDOS                      00074000
           END-IF.                                                      00074100
      *                                                                 00074200
       220-LEE-CLIEFSD.                                                 00074300
      *----------------*                                                00074400
           READ FILE-CLIENTES INTO REG-CLIEFSD AT END                   00074500
                SET FIN-CLIENTES  TO TRUE                               00074600
                MOVE HIGH-VALUES  TO CLI-CONTRATO                       00074700
           END-READ                                                     00074800
                                                                        00074900
           IF   NOT FIN-CLIENTES                                        00075000
                ADD      1        TO W9-CLI-LEIDOS                      00075100
           END-IF.                                                      00075200
      *                                                                 00075300
       230-MOV-BGECSLD.                                                 00075400
      *----------------*                                                00075500
      *                                                                 00075600
           INITIALIZE WOR-INCIDENCIA                                    00075700
           IF ANX-CENTRAL NOT GREATER ZEROES                            00075800
              MOVE ANX-CENTRAL       TO ANX-CENTRAL                     00075900
              MOVE 'I'               TO WOR-ERR-CODIGO                  00076000
              MOVE  24               TO WOR-ERR-NUMERO                  00076100
              MOVE ANX-CCC           TO WOR-ERR-DATOS1                  00076200
              MOVE ANX-CENTRAL       TO WOR-ERR-DATOS2                  00076300
      *       DISPLAY 'CODIGO: 'WOR-ERR-CODIGO '-' WOR-ERR-DATOS1       00076400
      *       DISPLAY '        'WOR-ERR-CODIGO '-' WOR-ERR-DATOS2       00076500
              PERFORM 272-LIS-INCIDENCIA                                00076600
           END-IF.                                                      00076700
      *                                                                 00076800
      *                                                                 00076900
           IF ANX-CCC EQUAL SPACES                                      00077000
              MOVE 'I'                  TO WOR-ERR-CODIGO               00077100
              MOVE  21                  TO WOR-ERR-NUMERO               00077200
              MOVE ANX-CCC              TO WOR-ERR-DATOS1               00077300
              MOVE SPACES               TO WOR-ERR-DATOS2               00077400
      *       DISPLAY 'CODIGO: 'WOR-ERR-CODIGO '-' WOR-ERR-DATOS1       00077500
      *       DISPLAY '        'WOR-ERR-CODIGO '-' WOR-ERR-DATOS2       00077600
              PERFORM 272-LIS-INCIDENCIA                                00077700
           END-IF.                                                      00077800
      *                                                                 00077900
      *    MOVE BGECSLD0             TO BGECSLD1                        00078000
           MOVE REG-CONTRATO2        TO REG-SALIDA                      00078100
           MOVE  1                   TO WOR-TITULARES                   00078200
           PERFORM 280-ARM-SALIDA THRU 290-WRI-SALIDA                   00078300
      *                                                                 00078400
           ADD         1             TO W9-ENT-SIN-CLIEN.               00078500
      *                                                                 00078600
       240-MOV-CLIEFSD.                                                 00078700
      *---------------*                                                 00078800
      *    Datos del cliente                                            00078900
           MOVE CLI-NUMCLIEN         TO ANX1-CENTRAL                    00079000
      *    Cargar tabla                                                 00079100
           IF IX1 EQUAL ZEROES                                          00079200
              ADD         1          TO W9-ENT-CON-CLIEN                00079300
           ELSE                                                         00079400
              ADD         1          TO W9-ENT-REPETIDOS                00079500
           END-IF                                                       00079600
           ADD  1                    TO IX1.                            00079700
           IF IX1 > 100                                                 00079800
              DISPLAY '=> CUENTA CON MAS DE 100 TIT: ' ANX-CCC          00079900
              PERFORM 910-RUT-CERRAR                                    00080000
              PERFORM 999-RUT-ABORTAR                                   00080100
              STOP RUN                                                  00080200
           ELSE                                                         00080300
              SET  TABLA-CARGADA     TO TRUE                            00080400
      *PRUEBA-INI                                                       00080500
              MOVE CLI-NUMCLIEN      TO ANX-CENTRAL                     00080600
      *PRUEBA-FIN                                                       00080700
      *       MOVE BGECSLD0          TO TAB-BGECSLD (IX1)               00080800
      *       MOVE REG-CONTRATOS     TO TAB-BGECSLD (IX1)               00080900
              MOVE REG-CONTRATO2     TO TAB-BGECSLD (IX1)               00081000
           END-IF.                                                      00081100
       272-LIS-INCIDENCIA.                                              00081200
      *------------------*                                              00081300
           INITIALIZE                   LINEA1                          00081400
           MOVE ANX-CENTRAL          TO L1-CLI-CODIGO                   00081500
           MOVE ANX-CCC(1:4)         TO L1-CCC-ENTIDAD                  00081600
           MOVE ANX-CCC(5:4)         TO L1-CCC-CENTRO                   00081700
           MOVE ANX-CCC(9:10)        TO L1-CCC-CUENTA                   00081800
           MOVE WOR-ERR-CODIGO       TO L1-ERR-CODIGO                   00081900
           MOVE WOR-ERR-NUMERO       TO L1-ERR-NUMERO                   00082000
           MOVE WTI-DESCRI (WOR-ERR-NUMERO)                             00082100
                                     TO L1-ERR-DESCRI                   00082200
           MOVE WOR-ERR-DATOS1       TO L1-ERR-DATOS1                   00082300
           MOVE WOR-ERR-DATOS2       TO L1-ERR-DATOS2                   00082400
      *                                                                 00082500
           SET SW-SALTALIN1          TO TRUE                            00082600
           PERFORM 710-LIS-DETALLE.                                     00082700
           ADD         1             TO W9-ENT-LISTADOS.                00082800
      *                                                                 00082900
       282-DESCARGAR-TABLA.                                             00083000
      *-------------------*                                             00083100
           PERFORM VARYING IX2 FROM 1 BY 1 UNTIL IX2 > IX1              00083200
              MOVE TAB-BGECSLD (IX2) TO REG-SALIDA                      00083300
      *       MOVE TAB-BGECSLD (IX2) TO BGECSLD1                        00083400
                                                                        00083500
              IF IX2 EQUAL 1                                            00083600
                 MOVE 1              TO WOR-CCC-CONTAR                  00083700
              ELSE                                                      00083800
                 MOVE 0              TO WOR-CCC-CONTAR                  00083900
              END-IF                                                    00084000
                                                                        00084100
              MOVE IX1               TO WOR-TITULARES                   00084200
              PERFORM 280-ARM-SALIDA THRU 290-WRI-SALIDA                00084300
           END-PERFORM.                                                 00084400
           INITIALIZE TABLA-BGECSLD.                                    00084500
      *                                                                 00084600
       280-ARM-SALIDA.                                                  00084700
      *--------------*                                                  00084800
      *                                                                 00084900
      *CAMBIO PARA PROBAR-INI                                           00085000
      *    MOVE CLI-NUMCLIEN         TO SLD1-CENTRAL.                   00085100
      *CAMBIO PARA PROBAR-FIN                                           00085200
      *    MOVE WOR-TITULARES        TO SLD1-DIAS-DEU.                  00085300
           IF WOR-TITULARES EQUAL ZEROS                                 00085400
              DISPLAY 'CLIENTE: ' ANX1-CCC                              00085500
              MOVE 1                 TO WOR-TITULARES                   00085600
           END-IF                                                       00085700
           EVALUATE ANX1-IND-FILE                                       00085800
             WHEN '1'                                                   00085900
                  MOVE ANX1-DATA            TO BGECSLD0                 00086000
                  MOVE WOR-TITULARES        TO WOR-TIT                  00086100
                  COMPUTE WOR-IMP-SALDCTA = SLD0-SALDO-DISPUE / WOR-TIT 00086200
      *SALDO ENTRE NUMERO DE TITULARES                                  00086300
                  MOVE WOR-IMP-SALDCTA      TO SLD0-SALDO-DISPUE        00086400
      *NUMERO DE TITULARES                                              00086500
                  MOVE WOR-TITULARES        TO SLD0-DIAS-DEU            00086600
                  MOVE BGECSLD0             TO ANX1-DATA                00086700
             WHEN '2'                                                   00086800
                  MOVE ANX1-DATA            TO BQECPDT0                 00086900
                  MOVE WOR-TITULARES        TO WOR-TIT                  00087000
                  COMPUTE WOR-IMP-SALDCTA = PDT0-IMPORTE-PAG / WOR-TIT  00087100
      *SALDO ENTRE NUMERO DE TITULARES                                  00087200
                  MOVE WOR-IMP-SALDCTA      TO PDT0-IMPORTE-PAG         00087300
      *NUMERO DE TITULARES                                              00087400
                  MOVE WOR-TITULARES        TO PDT0-USERID-CHE          00087500
                  MOVE BQECPDT0             TO ANX1-DATA                00087600
           END-EVALUATE.                                                00087700
      *    MOVE WOR-TITULARES        TO WOR-TIT                         00087800
      *    COMPUTE WOR-IMP-SALDCTA = SLD0-SALDO-DISPUE / WOR-TIT        00087900
      *    MOVE WOR-IMP-SALDCTA      TO SLD1-SALDO-DISPUE               00088000
      *    MOVE WOR-TITULARES        TO SLD1-DIAS-DEU.                  00088100
      *                                                                 00088200
       290-WRI-SALIDA.                                                  00088300
      *--------------*                                                  00088400
      *                                                                 00088500
           MOVE  ZEROS   TO   FS-SALIDA.                                00088600
      *VERIFICAR ESTE DATO PARA GRABAR EL REGISTRO                      00088700
      *    WRITE REG-SALIDA FROM BGECSLD1                               00088800
           WRITE REG-SALIDA                                             00088900
           IF FS-SALIDA NOT = '00'                                      00089000
              DISPLAY 'ERROR EN WRITE   : SALIDA     ' FS-SALIDA        00089100
              PERFORM 910-RUT-CERRAR                                    00089200
              PERFORM 999-RUT-ABORTAR                                   00089300
              STOP RUN                                                  00089400
           END-IF.                                                      00089500
           ADD      1    TO W9-SAL-GRABADOS.                            00089600
      *                                                                 00089700
       300-RUT-FINAL.                                                   00089800
      *-------------*                                                   00089900
           PERFORM 310-LIS-TOTALES.                                     00090000
           PERFORM 910-RUT-CERRAR.                                      00090100
           DISPLAY TR-UNO                                               00090200
           DISPLAY '* FIN NORMAL'                                       00090300
           MOVE 0 TO RETURN-CODE.                                       00090400
      *                                                                 00090500
       310-LIS-TOTALES.                                                 00090600
      *---------------*                                                 00090700
           PERFORM 700-LIS-TITULOS.                                     00090800
           SET SW-SALTALIN2 TO TRUE                                     00090900
           INITIALIZE          LINEA1.                                  00091000
      *                                                                 00091100
           MOVE '<<<<<<< T O T A L E S >>>>>>>>'  TO L1-DESCRIPCION.    00091200
           PERFORM 710-LIS-DETALLE.                                     00091300
           DISPLAY LINEA1.                                              00091400
      *                                                                 00091500
           MOVE 'ENTRADA, LEIDOS       ' TO L1-DESCRIPCION.             00091600
           MOVE W9-ENT-LEIDOS            TO L1-CANTIDAD.                00091700
           PERFORM 710-LIS-DETALLE.                                     00091800
           DISPLAY LINEA1.                                              00091900
      *                                                                 00092000
           MOVE 'ENTRADA, SIN CLIENTE  ' TO L1-DESCRIPCION.             00092100
           MOVE W9-ENT-SIN-CLIEN         TO L1-CANTIDAD.                00092200
           PERFORM 710-LIS-DETALLE.                                     00092300
           DISPLAY LINEA1.                                              00092400
      *                                                                 00092500
           MOVE 'ENTRADA, CON CLIENTE  ' TO L1-DESCRIPCION.             00092600
           MOVE W9-ENT-CON-CLIEN         TO L1-CANTIDAD.                00092700
           PERFORM 710-LIS-DETALLE.                                     00092800
           DISPLAY LINEA1.                                              00092900
      *                                                                 00093000
           MOVE 'ENTRADA, REPETIDOS    ' TO L1-DESCRIPCION.             00093100
           MOVE W9-ENT-REPETIDOS         TO L1-CANTIDAD.                00093200
           PERFORM 710-LIS-DETALLE.                                     00093300
           DISPLAY LINEA1.                                              00093400
      *                                                                 00093500
           MOVE 'ENTRADA, CON ERROR    ' TO L1-DESCRIPCION.             00093600
           MOVE W9-ENT-CON-ERROR         TO L1-CANTIDAD.                00093700
           PERFORM 710-LIS-DETALLE.                                     00093800
           DISPLAY LINEA1.                                              00093900
      *                                                                 00094000
      *200808071-INI                                                    00094100
           MOVE 'ENTRADA, ERROR MONEDA ' TO L1-DESCRIPCION.             00094200
           MOVE W9-ERR-MONEDA            TO L1-CANTIDAD.                00094300
           PERFORM 710-LIS-DETALLE.                                     00094400
           DISPLAY LINEA1.                                              00094500
      *200808071-FIN                                                    00094600
      *                                                                 00094700
           MOVE 'ENTRADA, CON INCIDEN  ' TO L1-DESCRIPCION.             00094800
           MOVE W9-ENT-CON-INCID         TO L1-CANTIDAD.                00094900
           PERFORM 710-LIS-DETALLE.                                     00095000
           DISPLAY LINEA1.                                              00095100
      *                                                                 00095200
           MOVE 'REPORTE, LISTADOS     ' TO L1-DESCRIPCION.             00095300
           MOVE W9-ENT-LISTADOS          TO L1-CANTIDAD.                00095400
           PERFORM 710-LIS-DETALLE.                                     00095500
           DISPLAY LINEA1.                                              00095600
      *                                                                 00095700
           MOVE 'SALIDA,  GRABADOS     ' TO L1-DESCRIPCION.             00095800
           MOVE W9-SAL-GRABADOS          TO L1-CANTIDAD.                00095900
           PERFORM 710-LIS-DETALLE.                                     00096000
           DISPLAY LINEA1.                                              00096100
      *                                                                 00096200
           MOVE 'SALIDA,  CON ERROR    ' TO L1-DESCRIPCION.             00096300
           MOVE W9-SAL-CON-ERROR         TO L1-CANTIDAD.                00096400
           PERFORM 710-LIS-DETALLE.                                     00096500
           DISPLAY LINEA1.                                              00096600
      *                                                                 00096700
           MOVE 'SALIDA,  CON INCIDEN  ' TO L1-DESCRIPCION.             00096800
           MOVE W9-SAL-CON-INCID         TO L1-CANTIDAD.                00096900
           PERFORM 710-LIS-DETALLE.                                     00097000
           DISPLAY LINEA1.                                              00097100
      *                                                                 00097200
      *                                                                 00097300
      *===============       RUTINAS DE IMPRESION       ===============*00097400
       700-LIS-TITULOS.                                                 00097500
      *---------------*                                                 00097600
           ADD     1       TO  W9-CONPAG                                00097700
           MOVE W9-CONPAG  TO  T2-NUMPAG.                               00097800
           MOVE TITULO1    TO  LINEA.                                   00097900
           MOVE '1'        TO  WCONTROL. PERFORM 800-LLAMAR-IMP         00098000
           MOVE TITULO2    TO  LINEA.                                   00098100
           MOVE ' '        TO  WCONTROL. PERFORM 800-LLAMAR-IMP         00098200
           MOVE TITULO3    TO  LINEA.                                   00098300
           MOVE ' '        TO  WCONTROL. PERFORM 800-LLAMAR-IMP         00098400
           MOVE TITURAYA   TO  LINEA.                                   00098500
           MOVE ' '        TO  WCONTROL. PERFORM 800-LLAMAR-IMP         00098600
           MOVE STIT-01A   TO  LINEA                                    00098700
           MOVE ' '        TO  WCONTROL  PERFORM 800-LLAMAR-IMP         00098800
           MOVE STIT-01B   TO  LINEA                                    00098900
           MOVE ' '        TO  WCONTROL  PERFORM 800-LLAMAR-IMP.        00099000
      *                                                                 00099100
       710-LIS-DETALLE.                                                 00099200
      *---------------*                                                 00099300
           IF CANAL-12                                                  00099400
              PERFORM 700-LIS-TITULOS                                   00099500
           END-IF                                                       00099600
           MOVE  LINEA1    TO  LINEA                                    00099700
           MOVE  SW-SALTALIN TO WCONTROL PERFORM 800-LLAMAR-IMP.        00099800
      *                                                                 00099900
      *===============   LLAMADAS A RUTINAS EXTERNAS  = ===============*00100000
       800-LLAMAR-IMP.                                                  00100100
      *--------------*                                                  00100200
           CALL 'IMPREASF'  USING  DATOS-IMPRIMIR.                      00100300
      *                                                                 00100400
      *===============  RUTINAS DE OPEN Y CLOSE DE ARCHIVOS ===========*00100500
       900-RUT-ABRIR.                                                   00100600
      *-------------*                                                   00100700
           MOVE 'I'        TO  WCONTROL  PERFORM 800-LLAMAR-IMP.        00100800
           MOVE '1'        TO  WCONTROL                                 00100900
           OPEN INPUT  FILE-CONTRATOS                                   00101000
                       FILE-CLIENTES                                    00101100
                OUTPUT FILE-SALIDA.                                     00101200
      *                                                                 00101300
      *--- VERIFICA OPEN                                                00101400
           IF FS-CONTRATOS NOT = '00' AND NOT = '97'                    00101500
              DISPLAY 'ERROR AL ABRIR   : ENTRADA     ' FS-CONTRATOS    00101600
              PERFORM 910-RUT-CERRAR                                    00101700
              PERFORM 999-RUT-ABORTAR                                   00101800
              STOP RUN.                                                 00101900
           IF FS-CLIENTES NOT = '00' AND NOT = '97'                     00102000
              DISPLAY 'ERROR AL ABRIR   : ENTRADA     ' FS-CLIENTES     00102100
              PERFORM 910-RUT-CERRAR                                    00102200
              PERFORM 999-RUT-ABORTAR                                   00102300
              STOP RUN.                                                 00102400
      *                                                                 00102500
       910-RUT-CERRAR.                                                  00102600
      *--------------*                                                  00102700
           CLOSE FILE-CONTRATOS                                         00102800
                 FILE-CLIENTES                                          00102900
                 FILE-SALIDA                                            00103000
      *IGH001 --> I                                                     00103100
                 E1CORASU                                               00103200
      *IGH001 <-- F                                                     00103300
           MOVE 'F'        TO  WCONTROL  PERFORM 800-LLAMAR-IMP.        00103400
      *                                                                 00103500
      *===============  LLAMADAS A ABORTAR EL PROGRAMA ================*00103600
       999-RUT-ABORTAR.                                                 00103700
      *---------------*                                                 00103800
           DISPLAY '**********************************************'     00103900
           DISPLAY '*      !!!!!  PROCESO  ABORTADO   !!!!!      *'     00104000
           DISPLAY '*--------------------------------------------*'     00104100
           DISPLAY '*          LEA EL MENSAJE DEL SYSOUT         *'     00104200
           DISPLAY '**********************************************'     00104300
           DISPLAY '*  SOLUCIONE EL PROBLEMA O LLAME AL ANALISTA *'     00104400
           DISPLAY '**********************************************'     00104500
           MOVE   16   TO   RETURN-CODE.                                00104600
      *                                                                 00104700
      *IGH001 --> I                                                     00104800
       900000-BUSCA-CORASU.                                             00104900
      *-------------------*                                             00105000
           MOVE 1                      TO I-CORA                        00105100
           PERFORM UNTIL WSV-TEMPO-CORASU = WSV-CORASU(I-CORA)          00105200
                   OR I-CORA > I-CORULT                                 00105300
              ADD 1                    TO I-CORA                        00105400
           END-PERFORM                                                  00105500
                                                                        00105600
           IF I-CORA > I-CORULT                                         00105700
              DISPLAY '**** ERROR EN EL PROGRAMA BG3C3209 ****'         00105800
              DISPLAY 'CORASU NO ENCONTRADO: ' WSV-TEMPO-CORASU         00105900
              DISPLAY 'RETORNO DE CANCELACION: ' RETURN-CODE            00106000
              DISPLAY 'CUENTA                : ' ANX-CCC                00106100
              DISPLAY '***************************************'         00106200
              MOVE WSV-TEMPO-CORASU TO WSV-CORASU(I-CORA)               00106300
              MOVE '99999'          TO WSV-CLASIFIC(I-CORA)             00106400
              MOVE I-CORA           TO I-CORULT                         00106500
      *       PERFORM 999999-STOP-RUN                                   00106600
           END-IF.                                                      00106700
      *                                                                 00106800
       900900-ERROR-ARCHIVO.                                            00106900
      *--------------------*                                            00107000
                                                                        00107100
           DISPLAY '**** ERROR EN EL PROGRAMA BG3C3209 ****'            00107200
           DISPLAY 'ARCHIVO:     ' WSV-ARCHIVO                          00107300
           DISPLAY 'FILE STATUS: ' WSV-STATUS                           00107400
           DISPLAY 'OPERACION:   ' WSV-OPERACION                        00107500
           DISPLAY 'COD RETORNO: ' RETURN-CODE                          00107600
           DISPLAY '***************************************'            00107700
           PERFORM 999999-STOP-RUN.                                     00107800
      *                                                                 00107900
       999999-STOP-RUN.                                                 00108000
      *---------------*                                                 00108100
           STOP RUN.                                                    00108200
      *IGH001 <-- F                                                     00108300
      *                                                                 00108400
      ******************************************************************00108500
      *                                                                *00108600
      *                      F I N     P R O G R A M A                 *00108700
      *                                                                *00108800
      ******************************************************************00108900
