       IDENTIFICATION DIVISION.
      *************************

       PROGRAM-ID.    BG4C3282.
       AUTHOR.        EDDY CAMPOS NIEVES.
       DATE-COMPILED.
       REMARKS.
      ******************************************************************
      * 1.- CAMBIO DE CENTRO DE CHEQUES DE GERENCIA, SOLAMENTE AQUELLOS
      *     CHEQUES QUE FALTAN EMPAREJAR
      ******************************************************************
      * PETICION  USUARIO   FECHA      DESCRIPCION                     *
      * --------- ------- ---------- --------------------------------- *
      *INC0493362  CDA     15/06/2017 SE MODIFICA INDICADOR DE CARGO Y *
      *                              ABONO, EN APUNTE CAMBIO DE CENTRO *
      ******************************************************************

       ENVIRONMENT DIVISION.
      **********************

       CONFIGURATION SECTION.
      *=====================

       INPUT-OUTPUT SECTION.
      *=====================

       FILE-CONTROL.
      *------------
           SELECT E1MAEAUX ASSIGN TO E1MAEAUX.
           SELECT BGDWCEN  ASSIGN TO S1DQCEN0.

       DATA DIVISION.
      ***************

       FILE SECTION.
      *=============
      *
       FD E1MAEAUX                     DATA RECORD      IS REG-E1MAEAUX
                                       RECORDING MODE   IS F
                                       LABEL RECORD     ARE STANDARD
                                       BLOCK CONTAINS   0 RECORDS
                                       RECORD CONTAINS 1395 CHARACTERS.
      *
       01 REG-E1MAEAUX                 PIC X(1395).
      *

       FD BGDWCEN
                     RECORDING MODE IS F
                     LABEL RECORDS ARE STANDARD
                     BLOCK CONTAINS 0 RECORDS
                     DATA RECORD IS REG-BGDWCEN.
       01  REG-BGDWCEN.
           02 BG-CCC-ORIGEN       PIC X(18).
           02 BG-CHEQUE           PIC S9(9)      COMP-3.
           02 BG-IMPORTE-PAG      PIC S9(13)V99  COMP-3.
           02 BG-DIVISA           PIC X(03).
           02 BG-OFI-ANT          PIC X(04).
           02 BG-OFI-NUE          PIC X(04).
      *
       WORKING-STORAGE SECTION.
      *=========================

       01  W-VARIABLES.
           02  WCLAVE              PIC X(10)       VALUE SPACES.
           02  WESTADO             PIC X(02)       VALUE SPACES.
           02  WFILES              PIC X(08)       VALUE SPACES.
           02  WMENS               PIC X(30)       VALUE SPACES.

      *
      **********  DECLARACIO DEL AREA DE COMUNICACIO DE DB2 ************

            EXEC SQL
              INCLUDE SQLCA
            END-EXEC.
      *
      ****    DCLGEN DE LAS TABLAS DB2          ************************
      ****
      *
            EXEC SQL
              INCLUDE BGGTCNT
            END-EXEC.
      *
            EXEC SQL
              INCLUDE BGGTCON
            END-EXEC.
      *
            EXEC SQL
              INCLUDE BGGTMAE
            END-EXEC.

            EXEC SQL
              INCLUDE BGGTMOD
            END-EXEC.

            EXEC SQL
              INCLUDE BGTCMAE
            END-EXEC
      *
            EXEC SQL
              INCLUDE BQGTCHQ
            END-EXEC.
      *

      ****  COPYS COBOL DE TABLAS DB2           ************************
      ****
      *
            EXEC SQL
              INCLUDE BGTCCNT
            END-EXEC.
      *
            EXEC SQL
              INCLUDE BGTCCON
            END-EXEC.
      *
            EXEC SQL
              INCLUDE BGTCMOD
            END-EXEC.
      *
            EXEC SQL
              INCLUDE BQTCCHQ
            END-EXEC.
      *

      *     COPY DEL ARCHIVO E1MAEAUX.
            COPY BGECMAX.
      ****
      ****  COPY COBOL DE LA RUTINA DE ERRORES DE DB2 ******************

       COPY QRECDB2.

       01 W-VARIABLES.
            10 WDC-DATOS.
               15 WDC-ENTIDAD               PIC X(4)   VALUE SPACES.
               15 WDC-CENTRO-ALTA           PIC X(4)   VALUE SPACES.
               15 WDC-CUENTA                PIC X(10)  VALUE SPACES.
               15 WDC-DIVISA                PIC X(04)  VALUE SPACES.
               15 WDC-PRODUCTO              PIC X(02)  VALUE SPACES.
               15 WDC-SUBPRODU              PIC X(04)  VALUE SPACES.
               15 WDC-CORASU                PIC X(03)  VALUE SPACES.
               15 WDC-INDSITU-SU            PIC X      VALUE SPACES.

            10 W-CODIGO-RETORNO             PIC 9(02)  VALUE ZEROS.
            10 W-CHEQUE                     PIC 9(09)  VALUE ZEROS.
            10 W-CHEQUE-X  REDEFINES W-CHEQUE  PIC X(09).
            10 W-REFEREN-AUX              PIC X(20)  VALUE SPACES.
            10 W-REFEREN.
               15 FILLER                  PIC X(6)
                            VALUE 'C@C@C@'.
               15 W-FECHACIERRE           PIC X(10)  VALUE SPACES.
               15 FILLER                  PIC X(4)   VALUE SPACES.
            10 WS-REFERENCIA.
               15 WS-USERID-REF           PIC X(8)   VALUE SPACES.
               15 WS-TIMEST-REF           PIC X(26)  VALUE SPACES.
               15 WS-NETNAME-REF          PIC X(10)  VALUE SPACES.
            10 WS-FECHA-GIRO              PIC X(10) VALUE SPACES.
            10 WS-IMPORTE                 PIC -------------9.99.
            10 WS-CHEQUE-MIR              PIC ---------9.

            10 SW-ERROR-PROCESO           PIC X VALUE 'N'.
               88 SI-ERROR-PROCESO              VALUE 'S'.
               88 NO-ERROR-PROCESO              VALUE 'N'.

            10 SW-FIN-LECTURA             PIC X VALUE 'N'.
               88 FIN-LECTURA                   VALUE 'S'.

            10 SW-TRATAR                  PIC X VALUE 'S'.
               88 SI-TRATAR                     VALUE 'S'.
               88 NO-TRATAR                     VALUE 'N'.

            10 SW-ACTUALIZA              PIC X VALUE 'S'.
               88 SI-ACTUALIZA                 VALUE 'S'.
               88 NO-ACTUALIZA                 VALUE 'N'.

            10 WS-HORA.
               15 WS-HO                   PIC 99 VALUE ZERO.
               15 WS-MI                   PIC 99 VALUE ZERO.
               15 WS-SE                   PIC 99 VALUE ZERO.
               15 WS-MS                   PIC 99 VALUE ZERO.

            10 W-TIEMPO.
               15 W-HORA                  PIC 99 VALUE ZEROES.
               15 W-MINUTOS               PIC 99 VALUE ZEROES.
               15 W-SEGUNDOS              PIC 99 VALUE ZEROES.

            10 W-CLAVE.
               15 W-ENTIDAD               PIC X(4)    VALUE SPACES.
               15 W-CENTRO-ALTA           PIC X(4)    VALUE SPACES.
               15 W-CUENTA                PIC X(10)   VALUE SPACES.

            10 W-CLAVE-ESPERA-ABONO.
               15 W-ENTIDAD-ESPERA-ABONO  PIC X(4)    VALUE SPACES.
               15 W-CENTRO-ESPERA-ABONO   PIC X(4)    VALUE SPACES.
               15 W-CUENTA-ESPERA-ABONO   PIC X(10)   VALUE SPACES.

            10 W-FECHA-CONTA.
               15 W-ANIO-CONTA            PIC X(4)    VALUE ZEROS.
               15 FILLER                  PIC X(1)    VALUE '-'.
               15 W-MES-CONTA             PIC X(2)    VALUE ZEROS.
               15 FILLER                  PIC X(1)    VALUE '-'.
               15 W-DIA-CONTA             PIC X(2)    VALUE ZEROS.

            10 W-FECHA-CIERRE.
               15 W-ANIO-CIERRE           PIC X(4)    VALUE ZEROS.
               15 FILLER                  PIC X(1)    VALUE '-'.
               15 W-MES-CIERRE            PIC X(2)    VALUE ZEROS.
               15 FILLER                  PIC X(1)    VALUE '-'.
               15 W-DIA-CIERRE            PIC X(2)    VALUE ZEROS.

            10 W-MOD-CLAVE.
               15 W-MOD-ENTIDAD           PIC X(04)  VALUE SPACES.
               15 W-MOD-CENTRO-ALTA       PIC X(04)  VALUE SPACES.
               15 W-MOD-CUENTA            PIC X(10)  VALUE SPACES.
               15 FILLER                  PIC X(22)  VALUE SPACES.

            10 W-REFERENCIA.
               15 FILLER                  PIC X(06)  VALUE 'C@C@C@'.
               15 W-MOD-FECHA-CONTA       PIC X(10)  VALUE SPACES.
               15 FILLER                  PIC X(04)  VALUE SPACES.

            10 W-VALOR-ANT.
               15 W-CENTRO-ANT            PIC X(4)   VALUE SPACES.

            10 W-VALOR-NUE.
               15 W-CENTRO-NUE            PIC X(4)   VALUE SPACES.

            10 W-ENTIDAD-PROC             PIC X(4)   VALUE SPACES.
            10 W-CENTRO-PROC              PIC X(4)   VALUE SPACES.
            10 W-NETNAME-BATCH            PIC X(4)   VALUE 'T427'.
            10 W-DCC-ENTIDAD              PIC X(4)   VALUE SPACES.
            10 W-DCC-CENTRO               PIC X(4)   VALUE SPACES.
            10 W-DCC-CUENTA               PIC X(10)  VALUE SPACES.
            10 W-DCC-CHEQUE               PIC S9(9)V USAGE COMP-3.
      *PLBD-01-I
            10 W-NUMER-RET                PIC S9(05)V USAGE COMP-3.
      *PLBD-01-F

            10 W-CODI-RETORN              PIC 99     VALUE ZEROS.
               88 BENFET            VALUES 0 1 2 3 4 5 6 7.
               88 ER-TC8C3010       VALUE  18.
               88 ER-TC9C1000       VALUE  19.
               88 ER-TC9C1200       VALUE  20.
               88 ERROR-DB2         VALUE  33.

            10 CT-ALFA-BG                 PIC X(2)   VALUE 'BG'.
            10 CT-BGDTMOD                 PIC X(8)   VALUE 'BGDTMOD '.
            10 CT-BGDTCON                 PIC X(8)   VALUE 'BGDTCON '.
            10 CT-BGDTCNT                 PIC X(8)   VALUE 'BGDTCNT '.
            10 CT-BQDTCHQ                 PIC X(8)   VALUE 'BGDTCHQ '.
            10 CT-BQDTDCC                 PIC X(8)   VALUE 'BQDTDCC '.
            10 CT-SELECT                  PIC X(8)   VALUE 'SELECT  '.
            10 CT-CLOSE                   PIC X(8)   VALUE 'CLOSE   '.
            10 CT-INSERT                  PIC X(8)   VALUE 'INSERT  '.
            10 CT-DELETE                  PIC X(8)   VALUE 'DELETE  '.
            10 CT-UPDATE                  PIC X(8)   VALUE 'UPDATE  '.
            10 CT-OPEN                    PIC X(8)   VALUE 'OPEN    '.
            10 CT-FETCH                   PIC X(8)   VALUE 'FETCH   '.

            10 CT-TC8C3010                PIC X(8)   VALUE 'TC8C3010'.
            10 CT-QR4CDB0                 PIC X(8)   VALUE 'QR4CDB0 '.
            10 CT-BG4C3282                PIC X(8)   VALUE 'BG4C3282'.
            10 CT-BR8CINC0                PIC X(8)   VALUE 'BR8CINC0'.
            10 CT-BG9CMIR0                PIC X(8)   VALUE 'BG9CMIR0'.
            10 CT-BR8CCDE0                PIC X(8)   VALUE 'BR8CCDE0'.
            10 CT-BG9CMDC0                PIC X(8)   VALUE 'BG9CMDC0'.
            10 CT-BG9CMRT0                PIC X(8)   VALUE 'BG9CMRT0'.

            10 CT-4                       PIC 9      VALUE 4.
            10 CT-33                      PIC X(2)   VALUE '33'.

            10 CT-A                       PIC X      VALUE 'A'.
            10 CT-D                       PIC X      VALUE 'D'.
            10 CT-I                       PIC X      VALUE 'I'.
            10 CT-N                       PIC X      VALUE 'N'.
            10 CT-S                       PIC X      VALUE 'S'.
            10 CT-X                       PIC X      VALUE 'X'.
            10 CT-ABONO-CHEQUE-CERTI      PIC X(03)  VALUE '121'.
            10 CT-CARGO-INT-CHEQUE-CERTI  PIC X(03)  VALUE '124'.
            10 CT-CINCO                   PIC X      VALUE '5'.
            10 CT-CTP                     PIC X(3)   VALUE 'CTP'.
            10 CT-CODE-02                 PIC 9(2)   VALUE  02.
            10 CT-LINEAS-PAGINA           PIC 99     VALUE 52.
            10 CT-MENOS-1                 PIC S9(2)  VALUE -1.
            10 CT-REAL                    PIC X      VALUE 'R'.
            10 CT-RCL                     PIC X(3)   VALUE 'RCL'.
            10 CT-T428                    PIC X(4)   VALUE 'T428'.

            10 CT-OBS-CENTRO              PIC X(14)
                   VALUE 'RCL CAMBIO CEN'.

            10 CT-ABONO-CHEQUE-CTA-CLI.
               15 FILLER                     PIC X(25) VALUE
               'ABONO CHEQUE CERTIFICADO '.
               15 CT-ABONO-CHEQUE            PIC ---------9
                                                      VALUE ZEROES.
            10 CT-CARGO-CHEQUE-CTA-CNT.
               15 FILLER                     PIC X(15) VALUE
               'CAR. CHQ. CERT.'.
               15 CT-CARGO-CHEQUE            PIC ---------9
                                                      VALUE ZEROES.
               15 FILLER                     PIC X(01) VALUE SPACES.
               15 CT-CARGO-CENTRO            PIC X(04) VALUE SPACES.
               15 CT-CARGO-CUENTA            PIC X(10) VALUE SPACES.

            10 CT-DESHACER-CHQ-CERT          PIC X(15) VALUE
               'DES. CHQ. CERT.'.

            10 CT-ERROR-DB2.
               15 FILLER                     PIC X(22) VALUE
               'ERROR DB2 EN LA TABLA '.
               15 CT-OBJETO                  PIC X(08) VALUE SPACES.
               15 FILLER                     PIC X(09) VALUE
               ' SQLCODE '.
               15 CT-SQLCODE                 PIC -Z,ZZ9 VALUE ZERO.
               15 FILLER                     PIC X(11) VALUE
               ' SENTENCIA '.
               15 CT-SENTENCIA               PIC X(08) VALUE SPACES.

            10 CT-INC-RUT-ENTPROC.
               15 FILLER                      PIC X(25) VALUE
                  'PROBLEMAS EN LA RUTINA : '.
               15 CT-RUTINA-ENTPRO            PIC X(08) VALUE SPACES.
               15 FILLER                      PIC X(20) VALUE
                  ' CON CODIGO RETORNO '.
               15 CT-RETORN-ENTPRO            PIC X(02) VALUE SPACES.

            10 SW-MOVO-STATUS                 PIC X      VALUE 'N'.
               88 SW-FIN-E1DQMOVO                        VALUE 'S'.

            10 SW-CHEQUE-PENDIENTE            PIC X      VALUE 'N'.
               88 SI-CHEQUE-PENDIENTE                    VALUE 'S'.
               88 NO-CHEQUE-PENDIENTE                    VALUE 'N'.

            10 WSC-P                         PIC X(01) VALUE 'P'.
            10 CTE-A                         PIC X(01) VALUE 'A'.
            10 WSC-INI                       PIC X(03) VALUE 'INI'.
            10 WSC-COM                       PIC X(03) VALUE 'COM'.
            10 WSC-COMMIT                    PIC 9(04) VALUE 50.
            10 WSC-ERR-COMMIT                PIC X(06) VALUE 'COMMIT'.
            10 WSC-RUT-RELANZAMIENTO         PIC X(08) VALUE 'JZ9C0050'.
            10 WSC-E-RUTINA-RELANZE          PIC X(44) VALUE
                    'ERROR EN LA RUTINA DE RELANZAMIENTO JZ9C0050'.

      *----------------------------------------------------------------*
      *           A C U M U L A D O R E S                              *
      *----------------------------------------------------------------*

       01 WSA-ACUMULADORES.
           05 WSA-CONT-LEIDOS               PIC 9(08) VALUE 0.
           05 WSA-CONT-INSERT               PIC 9(08) VALUE 0.
           05 WSA-CONT-COMMIT               PIC 9(08) VALUE 0.
           05 WSA-CONT-NRCOMM               PIC 9(08) VALUE 0.
           05 WSA-CONT-PROCES               PIC 9(08) VALUE 0.

           05 WSV-HORA-PROCESO               PIC X(08) VALUE SPACES.
           05 WSV-HORA-FORMATO.
              10 WSV-HH                      PIC X(02).
              10 FILLER                      PIC X(01) VALUE ':'.
              10 WSV-MM                      PIC X(02).
              10 FILLER                      PIC X(01) VALUE ':'.
              10 WSV-SS                      PIC X(02).
      *ORDINAL DEL ULTIMO REGISTRO DONDE SE REALIZO EL COMMIT
           05 WSV-ULT-CCC                    PIC X(18) VALUE ZEROS.
           05 WSV-ULT-NROCHQ                 PIC 9(09) VALUE ZEROS.
           05 WSV-ULT-REGISTRO               PIC 9(08) VALUE ZEROS.
           05 WSV-ULT-INSERT                 PIC 9(08) VALUE ZEROS.
           05 WSV-TEMPORAL                   PIC 9(08) VALUE ZEROS.

      *
      ******************************************************************
      *              COPY PARA LA RUTINA DE RELANZAMIENTO JZ9C0050     *
      ******************************************************************
       COPY JZWC005.
      *
      ********    COPY DE LA COPY DE DATOS PARA LA RUTINA BGRECINC  ****
      *
       COPY BRECINC.
       COPY TCWC3010.
       COPY TCTC0260.
      *
      ******************************************************************
       COPY M001IMPR.
      ******************************************************************
      *                                                                *
      *     COPY DE LA RUTINA PARA GENERAR RETENCIONES                 *
      *                                                                *
      ******************************************************************
      *
       COPY BGECMRT.
      *
049200******************************************************************
049300*                                                                *
049400*                LINEAS DE INCIDENCIA O ERRORES                  *
049500*                                                                *
049600******************************************************************
049700 01 LINEAS-INCIDENCIA.
049800
049900    05 LIN-INCIDEN-MIR.
050000       10 FILLER                      PIC X(24) VALUE
050100          'ERROR LLAMADA BR9CMIR0: '.
050200       10 LIN-CODIGO-INCIDEN          PIC X(47) VALUE SPACES.
050300
050400    05 LIN-INC-MIR2.
050500       10 FILLER                      PIC X(11) VALUE
050600          'EN CUENTA: '.
050700       10 LIN-INC-MIR2-C              PIC X(10) VALUE SPACES.
050800       10 FILLER                      PIC X(23) VALUE
050900          ' -- IMPORTE OPERACION: '.
051000       10 LIN-INC-MIR2-IMP            PIC Z,ZZZ,ZZZ,ZZZ,ZZ9.99-.
051100
054300    05 LIN-INCIDEN-PROLIQ.
054400       10 FILLER                      PIC X(27) VALUE
054500       'ERROR EN RUTINA BR8CPRL0: '.
054600       10 LIN-INCIDEN-PROLIQ-ERR      PIC X(42) VALUE SPACES.
054700
054800    05 LIN-INCIDEN-PROLIQ2.
054900       10 FILLER                      PIC X(09) VALUE
055000       ' CUENTA: '.
055100       10 LIN-INCIDEN-PROLIQ2-C       PIC X(10) VALUE SPACES.
055200
055300    05 LIN-INC-TC8C1220.
055400       10 FILLER                      PIC X(33) VALUE
055500          'ERROR EN TC8C1220, ERROR-DEV = '.
055600       10 LIN-INC-TC8C-ERROR          PIC X(36) VALUE SPACES.
055700       10 FILLER                      PIC X(19) VALUE
055800          ' DATOS DE ENTRADA: '.
055900
056000    05 LIN-INC-TC9C1200.
056100       10 FILLER                      PIC X(31) VALUE
056200          'ERROR EN TC9C1200, ERROR-DEV = '.
056300       10 LIN-INC-TC9C-ERROR          PIC X(02) VALUE SPACES.
056400       10 FILLER                      PIC X(19) VALUE
056500          ' DATOS DE ENTRADA: '.
056600
056700    05 LIN-INC-RRF0.
056800       10 FILLER                      PIC X(27) VALUE
056900          'ERROR EN BR9CRRF0, CUENTA: '.
057000       10 LIN-INC-RRF0-C              PIC X(10) VALUE SPACES.
057100
057200    05 LIN-INC-RRF02.
057300       10 FILLER                      PIC X(11) VALUE
057400          'DAT. ENT.: '.
057500       10 LIN-INC-RRF02-DE            PIC X(26) VALUE SPACES.
057600       10 FILLER                      PIC X(11) VALUE
057700          'DAT. SAL.: '.
057800       10 LIN-INC-RRF02-DS            PIC X(21) VALUE SPACES.
057900
058000    05 LIN-INC-DATOS.
058100       10 FILLER                      PIC X(22) VALUE
058200          'INVERSION CON CUENTA: '.
058300       10 LIN-INC-DATOS-C             PIC X(10) VALUE SPACES.
058400       10 FILLER                      PIC X(37) VALUE
058500          ' NO RENUEVA, NO DEBE ESTAR EN ARCHIVO'.
058600
058700    05 LIN-INC-NRENOV.
058800       10 FILLER                      PIC X(22) VALUE
058900          'INVERSION CON CUENTA: '.
059000       10 LIN-INC-NRENOV-C            PIC X(10) VALUE SPACES.
059100       10 FILLER                      PIC X(29) VALUE
059200          ' YA NO RENUEVA, NUM-RENOVA = '.
059300       10 LIN-INC-NRENOV-NUM          PIC ZZZZ9-.
059400
059500    05 LIN-INC-NRENOV2.
059600       10 FILLER                      PIC X(41) VALUE
059700          '  O NO TIENE INSTRUCCIONES DE RENOVACION'.
059800       10 FILLER                      PIC X(12) VALUE
059900          '  DE CAPITAL'.
060000
060100    05 LIN-INC-NRENOV3.
060200       10 FILLER                      PIC X(22) VALUE
060300          'INVERSION CON CUENTA: '.
060400       10 LIN-INC-NRENOV3-C           PIC X(10) VALUE SPACES.
060500       10 FILLER                      PIC X(27) VALUE
060600          ' NO RENUEVA HOY, F PROVEN: '.
060700       10 LIN-INC-NRENOV3-VENC        PIC X(10) VALUE SPACES.
060800
060900    05 LIN-INC-NRENOV4.
061000       10 FILLER                      PIC X(28) VALUE
061100          'IPF-IND-INSTRUCC INVALIDO: '.
061200       10 LIN-INC-NRENOV4-IND         PIC X(10) VALUE SPACES.
061300       10 FILLER                      PIC X(13) VALUE
061400          '  EN CUENTA: '.
061500       10 LIN-INC-NRENOV4-C           PIC X(10) VALUE SPACES.
061600
061700    05 LIN-INC-CAPIT.
061800       10 FILLER                      PIC X(39) VALUE
061900          'SUMA DE INTER. CALCULADOS, NO ES IGUAL '.
062000       10 FILLER                      PIC X(32) VALUE
062100          'A SUMA DE CAPITALIZ. + APLICADOS'.
062200
062300    05 LIN-INC-CAPIT2.
062400       10 FILLER                      PIC X(08) VALUE
062500          'CUENTA: '.
062600       10 LIN-INC-CAPIT2-C            PIC X(10) VALUE SPACES.
062700
062800    05 LIN-INC-NOCAPIT.
062900       10 FILLER                      PIC X(47) VALUE
063000          'EXISTEN INTERESES PEND. DE CAPITALIZAR PARA LA'.
063100       10 FILLER                      PIC X(09) VALUE
063200          ' CUENTA: '.
063300       10 LIN-INC-NOCAPIT-C           PIC X(10) VALUE SPACES.
063400
063500    05 LIN-INC-NOCAPIT2.
063600       10 FILLER                      PIC X(30) VALUE
063700          ' PERO LA INVER. YA NO RENUEVA'.
063800       10 FILLER                      PIC X(31) VALUE
063900          '  O LOS INTERESES NO RENUEVAN'.
064000
065000    05 LIN-INC-UPDATE.
065100       10 FILLER                      PIC X(40) VALUE
065200          'ERROR ACTUALIZAR TABLA BGDTMAE, CUENTA: '.
065300       10 LIN-INC-UPDATE-CUENTA       PIC X(18) VALUE SPACES.
065400       10 FILLER                      PIC X(10) VALUE
065500          ' SQLCODE: '.
065600       10 LIN-INC-UPDATE-SQLCODE      PIC ---------9
065700                                                VALUE ZEROES.
065800
065900    05 LIN-INC-UPDATE2.
066000       10 FILLER                      PIC X(47) VALUE
066100          'ERROR AL ACTUALIZAR LA TABLA BGDTLIF, CUENTA: '.
066200       10 LIN-INC-UPDATE2-C           PIC X(10) VALUE SPACES.
066300
066400    05 LIN-INC-COMMIT.
066500       10 FILLER                      PIC X(36) VALUE
066600          'ERROR AL HACER COMMIT EN LA CUENTA: '.
066700       10 LIN-INC-COMMIT-CUENTA       PIC X(10) VALUE SPACES.
066800       10 FILLER                      PIC X(09) VALUE
066900          ' CHEQUE: '.
067000       10 LIN-INC-COMMIT-CHEQUE       PIC ---------9
067100                                                VALUE ZEROES.
067200
067300    05 LIN-INC-ROLLBACK.
067400       10 FILLER                      PIC X(38) VALUE
067500          'ERROR AL HACER ROLLBACK EN LA CUENTA: '.
067600       10 LIN-INC-ROLLBACK-CUENTA     PIC X(10) VALUE SPACES.
067700       10 FILLER                      PIC X(09) VALUE
067800          ' CHEQUE: '.
067900       10 LIN-INC-ROLLBACK-CHEQUE     PIC ---------9
068000                                                VALUE ZEROES.
068100
068200    05 LIN-INC-SQLCODE.
068300       10 FILLER                      PIC X(27) VALUE
068400          'EL ERROR TIENE UN SQLCODE= '.
068500       10 LIN-INC-SQLCODE-SQLCODE     PIC ---------9
068600                                                VALUE ZEROES.
068700
068800    05 LIN-INC-AUX.
068900       10 FILLER                      PIC X(47) VALUE
069000          'ERROR AL ACTUALIZAR LA TABLA BGDTAUX, CUENTA: '.
069100       10 LIN-INC-AUX-C               PIC X(10) VALUE SPACES.
069200
069300    05 LIN-INC-MAE.
069400       10 FILLER                      PIC X(40) VALUE
069500          'ERROR BGDTMAE DIVISA/CENT. CONT. CUENTA '.
069600       10 LIN-INC-MAE-CUENTA          PIC X(10) VALUE SPACES.
069700       10 FILLER                      PIC X(09) VALUE ' CHEQUE: '.
069800       10 LIN-INC-MAE-CHEQUE          PIC ---------9
069900                                                VALUE ZEROES.
070000
070100    05 LIN-INC-MAE2.
070200       10 FILLER                      PIC X(19) VALUE
070300          'ERROR CON SQLCODE= '.
070400       10 LIN-INC-MAE2-SQLCODE        PIC ---------9
070500                                                VALUE ZEROES.
070600       10 FILLER                      PIC X(01) VALUE '.'.
070700       10 FILLER                      PIC X(32) VALUE
070800          ' EL CHEQUE NO HA SIDO PROCESADO.'.
070900
071000    05 LIN-INC-CURSOR.
071100       10 FILLER                      PIC X(35) VALUE
071200          'ERROR ABRIR CURSOR BGDTHLI, CLAVE: '.
071300       10 LIN-INC-CURSOR-D            PIC X(34) VALUE SPACES.
071400
071500    05 LIN-INC-FETCH.
071600       10 FILLER                      PIC X(35) VALUE
071700          'ERROR EN EL FETCH  BGDTHLI, CLAVE: '.
071800       10 LIN-INC-FETCH-D             PIC X(34) VALUE SPACES.
071900
072000    05 LIN-INC-INEX.
072100       10 FILLER                      PIC X(28) VALUE
072200          'CLAVE NO EXISTE EN BGDTHLI: '.
072300       10 LIN-INC-INEX-D              PIC X(38) VALUE SPACES.
072400
072500    05 LIN-INC-CURSOR-CURCHQ.
072600       10 FILLER                      PIC X(41) VALUE
072700          'ERROR ABRIR CURSOR BQDTCHQ, CON SQLCODE: '.
072800       10 LIN-INC-CURSOR-CURCHQ-SQLCD PIC ---------9
072900                                                VALUE ZEROES.
073000
073100    05 LIN-INC-CLOSE.
073200       10 FILLER                      PIC X(48) VALUE
073300          'ERROR AL CERRAR EL CURSOR BQDTCHQ, CON SQLCODE: '.
073400       10 LIN-INC-CERRAR-CURCHQ-SQLCD PIC ---------9
073500                                                VALUE ZEROES.
073600
073700    05 LIN-INC-FETCH-CURCHQ-1.
073800       10 FILLER                      PIC X(58) VALUE
073900     'ERROR FETCH BQDTCHQ. ULTIMO REGISTRO CORRECTAMENTE LEIDO: '.
074000
074100    05 LIN-INC-FETCH-CURCHQ-2.
074200       10 FILLER                      PIC X(08) VALUE 'CUENTA: '.
074300       10 INC-FETCH-ENTIDAD           PIC X(04) VALUE SPACES.
074400       10 FILLER                      PIC X(01) VALUE '-'.
074500       10 INC-FETCH-CENTRO            PIC X(04) VALUE SPACES.
074600       10 FILLER                      PIC X(01) VALUE '-'.
074700       10 INC-FETCH-CUENTA            PIC X(10) VALUE SPACES.
074800       10 FILLER                      PIC X(09) VALUE ' CHEQUE: '.
074900       10 INC-FETCH-CHEQUE            PIC ---------9
075000                                                VALUE ZEROES.
075100       10 FILLER                      PIC X(09) VALUE ' ESTADO: '.
075200       10 INC-FETCH-ESTADO-CHEQUE     PIC X(01) VALUE SPACES.
075300       10 FILLER                      PIC X(11) VALUE
075400          ' ANTERIOR: '.
075500       10 INC-FETCH-ESTADO-ANTERI     PIC X(01) VALUE SPACES.
075600
075700    05 LIN-INC-SELECT-DCC-1.
075800       10 FILLER                      PIC X(48) VALUE
075900       'ERROR EN SELECT A LA TABLA BQDTDCC CON SQLCODE= '.
076000       10 LIN-INC-SELECT-DCC-SQLCODE  PIC ---------9
076100                                                VALUE ZEROES.
076200       10 FILLER                      PIC X(11) VALUE
076300       '. REGISTRO:'.
076400
076500    05 LIN-INC-SELECT-DCC-2.
076600       10 FILLER                      PIC X(08) VALUE 'CUENTA: '.
076700       10 INC-SELECT-ENTIDAD          PIC X(04) VALUE SPACES.
076800       10 FILLER                      PIC X(01) VALUE '-'.
076900       10 INC-SELECT-CENTRO           PIC X(04) VALUE SPACES.
077000       10 FILLER                      PIC X(01) VALUE '-'.
077100       10 INC-SELECT-CUENTA           PIC X(10) VALUE SPACES.
077200       10 FILLER                      PIC X(09) VALUE ' CHEQUE: '.
077300       10 INC-SELECT-CHEQUE           PIC ---------9
077400                                                VALUE ZEROES.
077500       10 FILLER                      PIC X(09) VALUE ' ESTADO: '.
077600       10 INC-SELECT-ESTADO-CHEQUE    PIC X(01) VALUE SPACES.
077700       10 FILLER                      PIC X(11) VALUE
077800          ' ANTERIOR: '.
077900       10 INC-SELECT-ESTADO-ANTERI    PIC X(01) VALUE SPACES.
078000
076500    05 LIN-INC-SELECT-ESPERA.
076600       10 FILLER                    PIC X(09) VALUE 'ENTIDAD: '.
076700       10 INC-SELECT-ENT-ESPERA     PIC X(04) VALUE SPACES.
076800       10 FILLER                    PIC X(01) VALUE SPACES.
076600       10 FILLER                    PIC X(09) VALUE 'CEN-CTB: '.
076900       10 INC-SELECT-CEN-CTB-ESPERA PIC X(04) VALUE SPACES.
077000       10 FILLER                    PIC X(01) VALUE SPACES.
076600       10 FILLER                    PIC X(09) VALUE 'DIVISA:  '.
077100       10 INC-SELECT-DIV-ESPERA     PIC X(10) VALUE SPACES.

076500    05 LIN-INC-SELECT-MAE.
076600       10 FILLER                      PIC X(08) VALUE 'CUENTA: '.
076700       10 INC-SELECT-ENT-MAE          PIC X(04) VALUE SPACES.
076800       10 FILLER                      PIC X(01) VALUE '-'.
076900       10 INC-SELECT-CEN-MAE          PIC X(04) VALUE SPACES.
077000       10 FILLER                      PIC X(01) VALUE '-'.
077100       10 INC-SELECT-CUENTA-MAE       PIC X(10) VALUE SPACES.

078100    05 LIN-INC-INEX-CURLIF.
078200       10 FILLER                      PIC X(28) VALUE
078300          'CLAVE NO EXISTE EN BGDTLIF: '.
078400       10 LIN-INC-INEX-CLAVE          PIC X(38) VALUE SPACES.
078500
078600    05 LIN-INC-CLOSE-CURLIF.
078700       10 FILLER                      PIC X(35) VALUE
078800          'ERROR AL CERRAR EL CURSOR BGDTLIF '.
078900
079000    05 LIN-INC-INSERT.
079100       10 FILLER                      PIC X(45) VALUE
079200          'ERROR AL INSERTAR UN NUEVO REGISTRO, CUENTA: '.
079300       10 LIN-INC-INSERT-C            PIC X(10) VALUE SPACES.
079400
079500    05 LIN-INC-CNT                    PIC X(36) VALUE
079600       'ERROR AL LEER LA TABLA BGDTCNT'.
079700
079800    05 LIN-INC-CON                    PIC X(45) VALUE
079900       'ERROR AL INSETAR REGISTRO EN LA TABLA BGDTCON'.
080000
080100    05 LIN-INC-LIF                    PIC X(36) VALUE
080200       'ERROR AL LEER LA TABLA BGDTLIF'.
080300
080400    05 LIN-INC-LIF-NOTFND.
080500       10 FILLER                      PIC X(44) VALUE
080600          'NO SE PUDO RENOVAR LA INVERSION CON CUENTA: '.
080700       10 LIN-INC-LIF-NOTFND-C        PIC X(10) VALUE SPACES.
080800
080900    05 LIN-INC-LIF-NOTFND2.
081000       10 FILLER                      PIC X(44) VALUE
081100          'DEBIDO A QUE NO EXISTE EN BGDTLIF '.
081200
081300    05 LIN-INC-TARREN.
081400       10 FILLER                      PIC X(26) VALUE
081500          'LA INVERSION CON CUENTA: '.
081600       10 LIN-INC-TARREN-C            PIC X(10) VALUE SPACES.
081700       10 FILLER                      PIC X(12) VALUE
081800          ' SECUENCIA: '.
081900       10 LIN-INC-TARREN-SEC          PIC ZZZZZZZZZZZZ9.
082000
082100    05 LIN-INC-TARREN2.
082200       10 FILLER                      PIC X(16) VALUE
082300          ' SECUENCIA ANT: '.
082400       10 LIN-INC-TARREN-ANT          PIC ZZZZZZZZZZZZ9.
082500       10 FILLER                      PIC X(43) VALUE
082600          ' NO TIENE INFORMADA LA TARIFA DE RENOVACION'.
082700
082800    05 LIN-INC-TARREN3.
082900       10 FILLER                      PIC X(11) VALUE
083000          ' SEC. ANT: '.
083100       10 LIN-INC-TARREN3-ANT         PIC ZZZZZZZZZZZZ9.
083200       10 FILLER                      PIC X(43) VALUE
083300          ' TIENE INTERES NEGATIVO(HLI):'.
083400       10 LIN-INC-TARREN3-INT         PIC ZZ9.9999-.
083500
083600    05 LIN-INC-OPS-ERR.
083700       10 FILLER                      PIC X(40) VALUE
083800          '  SE MANDO DIRECTAMENTE A INCIDENCIAS'.
083900
084000    05 LIN-INC-INI                    PIC X(85) VALUE
084100       'SE INICIALIZAN VARIABLES Y AREAS DE COMUNICACION'.
084200
084300    05 LIN-VAR-FIN                    PIC X(82) VALUE
084400       'FINAL DEL PROCESO'.
084500
084600    05 LIN-INC-RUT-ENTPROC.
084700       10 FILLER                      PIC X(25) VALUE
084800          'PROBLEMAS EN LA RUTINA : '.
084900       10 LIN-RUTINA-ENTPRO           PIC X(08) VALUE SPACES.
085000       10 FILLER                      PIC X(20) VALUE
085100          ' CON CODIGO RETORNO '.
085200       10 LIN-RETORN-ENTPRO           PIC X(02) VALUE SPACES.
085300
085400    05 CTE-INC-RUT-ENTPROC.
085500       10 FILLER                      PIC X(25) VALUE
085600          'PROBLEMAS EN LA RUTINA : '.
085700       10 CTE-RUTINA-ENTPRO           PIC X(08) VALUE SPACES.
085800       10 FILLER                      PIC X(20) VALUE
085900          ' CON CODIGO RETORNO '.
086000       10 CTE-RETORN-ENTPRO           PIC X(02) VALUE SPACES.
086100/
086200******************************************************************
086300*                                                                *
086400*                      LINEAS DEL INFORME                        *
086500*                                                                *
086600******************************************************************
086700 01 LINEAS-INFORME.
086800    05 P-LINEA-DETALLE.
086900       10 FILLER                      PIC X(05) VALUE SPACES.
087000       10 P-ENTIDAD                   PIC X(04) VALUE SPACES.
087100       10 FILLER                      PIC X(01) VALUE '-'.
087200       10 P-CENTRO                    PIC X(04) VALUE SPACES.
087300       10 FILLER                      PIC X(01) VALUE '-'.
087400       10 P-CUENTA                    PIC X(10) VALUE SPACES.
087500       10 FILLER                      PIC X(06) VALUE SPACES.
087600       10 P-DIVISA                    PIC X(04) VALUE SPACES.
087700       10 FILLER                      PIC X(10) VALUE SPACES.
087800       10 P-CHEQUE                    PIC ---------9
087900                                                VALUE ZEROES.
088000       10 FILLER                      PIC X(06) VALUE SPACES.
088100       10 P-FECHA-GIRO                PIC X(10) VALUE SPACES.
088200       10 FILLER                      PIC X(08) VALUE SPACES.
088300       10 P-IMPORTE-PAG               PIC -Z,ZZZ,ZZZ,ZZ9.99
088400                                                VALUE ZEROES.
088500       10 FILLER                      PIC X(14) VALUE SPACES.
088600       10 P-ESTADO                    PIC X(11) VALUE SPACES.
088700       10 FILLER                      PIC X(11) VALUE SPACES.
088800/
088900******************************************************************
089000*                                                                *
089100*                         ACUMULADORES                           *
089200*                                                                *
089300******************************************************************
089400*
089500 01 ACUMULADORES.
089600
089700    05 A-CHEQUES-LEIDOS               PIC 9(9)   VALUE ZEROES.
089800
089900    05 A-CHEQUES-CORRECTOS            PIC 9(9)   VALUE ZEROES.
090000
090100    05 A-CHEQUES-ERRONEOS             PIC 9(9)   VALUE ZEROES.
090200
090300    05 A-LINEA                        PIC 99     VALUE ZEROES.
090400    05 A-PAGINA                       PIC 9999   VALUE ZEROES.

       01 TITULO-1.
           02 P-CAB1-ENTIDAD                 PIC X(40)  VALUE SPACES.
           02 FILLER                         PIC X(04)  VALUE SPACES.
           02 FILLER                         PIC X(40)  VALUE
              'LISTADO DE ERRORES DEL PROGRAMA BG4C3282'.
           02 FILLER                         PIC X(23)  VALUE SPACES.
           02 FILLER                         PIC X(22)  VALUE
              'INFORME  :    BGLSCG0'.
           02 FILLER                         PIC X(03)  VALUE SPACES.

       01 TITULO-2.
           02 FILLER                         PIC X(25)  VALUE
              '                         '.
           02 FILLER                         PIC X(82)  VALUE SPACES.
           02 FILLER                         PIC X(22)  VALUE
              'PROGRAMA :    BG4C3282'.
           02 FILLER                         PIC X(03)  VALUE SPACES.

       01 TITULO-3.
           02 FILLER                         PIC X(27)  VALUE
              ' ORIGEN : CTAS. PERSONALES '.
           02 FILLER                         PIC X(80)  VALUE SPACES.
           02 FILLER                         PIC X(12)  VALUE
              'FECHA    :  '.
           02 P-CAB3-DD                      PIC X(02)  VALUE SPACES.
           02 FILLER                         PIC X(01)  VALUE '/'.
           02 P-CAB3-MM                      PIC X(02)  VALUE SPACES.
           02 FILLER                         PIC X(01)  VALUE '/'.
           02 P-CAB3-AAAA                    PIC X(04)  VALUE SPACES.
           02 FILLER                         PIC X      VALUE SPACES.

       01 TITULO-4.
           02 FILLER                         PIC X(35)  VALUE
              ' DESTINO: DPT. CUENTAS PERSONALES  '.
           02 FILLER                         PIC X(71)  VALUE SPACES.
           02 FILLER                         PIC X(15)  VALUE
              ' HORA     :    '.
           02 P-CAB4-HOR                     PIC X(02)  VALUE SPACES.
           02 FILLER                         PIC X(01)  VALUE ':'.
           02 P-CAB4-MIN                     PIC X(02)  VALUE SPACES.
           02 FILLER                         PIC X(01)  VALUE ':'.
           02 P-CAB4-SEG                     PIC X(02)  VALUE SPACES.
           02 FILLER                         PIC X      VALUE SPACES.

       01 TITULO-5.
           02 FILLER                         PIC X(107) VALUE SPACES.
           02 FILLER                         PIC X(17)  VALUE
              'PAGINA   :       '.
           02 P-CAB5-PAG                     PIC 9(04)  VALUE ZEROS.
           02 FILLER                         PIC X(03)  VALUE SPACES.

       01 TITULO-6                            PIC X(132) VALUE SPACES.

       01 TITULO-7.
           02 FILLER                         PIC X(01)  VALUE SPACES.
           02 FILLER                         PIC X(07)  VALUE
              'ENTIDAD'.
           02 FILLER                         PIC X(01)  VALUE '-'.
           02 FILLER                         PIC X(06)  VALUE
              'CENTRO'.
           02 FILLER                         PIC X(01)  VALUE '-'.
           02 FILLER                         PIC X(06)  VALUE
              'CUENTA'.
           02 FILLER                         PIC X(01)  VALUE SPACES.
           02 FILLER                         PIC X(06)  VALUE
              'DIVISA'.
           02 FILLER                         PIC X(03)  VALUE SPACES.
           02 FILLER                         PIC X(06)  VALUE
              'CHEQUE'.
           02 FILLER                         PIC X(09)  VALUE SPACES.
           02 FILLER                         PIC X(07)  VALUE
              'IMPORTE'.
           02 FILLER                         PIC X(06)  VALUE SPACES.
           02 FILLER                         PIC X(10)  VALUE
              'FECHA GIRO'.
           02 FILLER                         PIC X(01)  VALUE SPACES.
           02 FILLER                         PIC X(11)  VALUE
              'FECHA VALOR'.
           02 FILLER                         PIC X(01)  VALUE SPACES.
           02 FILLER                         PIC X(15)  VALUE
              'CODIGO DE ERROR'.
           02 FILLER                         PIC X(34)  VALUE SPACES.

       01  DETALLE.
             10 FILLER                         PIC X(01)  VALUE SPACES.
             10 P-DET1.
                15 P-DET1-CCC.
                   20 P-DET1-ENTIDAD           PIC X(04).
                   20 FILLER                   PIC X(01)  VALUE '-'.
                   20 P-DET1-CENTRO            PIC X(04).
                   20 FILLER                   PIC X(01)  VALUE '-'.
                   20 P-DET1-CUENTA            PIC X(10).
                   20 FILLER                   PIC X(03)  VALUE SPACES.
                   20 P-DET1-DIVISA            PIC X(04).

             10 FILLER                         PIC X(02)  VALUE SPACES.
             10 P-DET1-NUM-CHEQUE              PIC ---------9
                                                          VALUE ZEROES.

             10 FILLER                         PIC X(01)  VALUE SPACES.
             10 P-DET1-IMPORTE                 PIC ---,---,---,--9.99
                                                          VALUE ZEROES.

             10 FILLER                         PIC X(01)  VALUE SPACES.
             10 P-DET1-FECHA-GIRO              PIC X(10)  VALUE SPACES.

             10 FILLER                         PIC X(01)  VALUE SPACES.
             10 P-DET1-FECHA-PAGO              PIC X(10)  VALUE SPACES.

             10 FILLER                         PIC X(02)  VALUE SPACES.
             10 P-DET1-COD-ERROR-DEV           PIC X(07)  VALUE SPACES.
             10 FILLER                         PIC X(01)  VALUE SPACES.
             10 P-DET1-VAR1-ERROR              PIC X(20)  VALUE SPACES.
             10 FILLER                         PIC X(01)  VALUE SPACES.
             10 P-DET1-VAR2-ERROR              PIC X(20)  VALUE SPACES.

       01  SUBRAYAR.
           02  FILLER              PIC X VALUE SPACES.
           02  RAYA                PIC X(132) VALUE ALL '-'.

       LINKAGE SECTION.
      *
       01 REG-PARM.
          05 PARM-LONG                  PIC X(02).
          05 PARM-TAREA                 PIC X(04).
          05 FILLER                     PIC X(01).
          05 PARM-ORDERID               PIC X(05).
          05 FILLER                     PIC X(01).
          05 PARM-NROCOMIT              PIC 9(04).
      /
      ******************************************************************
      *                                                                *
      *                       PROCEDURE DIVISION                       *
      *                                                                *
      ******************************************************************
       PROCEDURE DIVISION USING REG-PARM.

      *
           PERFORM 10000-INICIO
           PERFORM 20000-PROCESO
                   UNTIL FIN-LECTURA OR
                         W-CODIGO-RETORNO NOT EQUAL ZEROS.

           PERFORM 30000-FIN.
           STOP RUN.
      *
       10000-INICIO.
           DISPLAY '*** INICIA PROGRAMA BG4C3282 ***'.
           IF PARM-NROCOMIT NOT NUMERIC OR
              PARM-NROCOMIT EQUAL ZEROS
              MOVE 50             TO WSC-COMMIT
           ELSE
              MOVE PARM-NROCOMIT  TO WSC-COMMIT
           END-IF

           DISPLAY 'NRO DE COMMITS : ' WSC-COMMIT

           PERFORM 10000-LEER-TABLA-CONTROL.

           PERFORM 10000-DATOS-ENTIDAD-PROCESO.
           MOVE W-DIA-CIERRE   TO  P-CAB3-DD.
           MOVE W-MES-CIERRE   TO  P-CAB3-MM.
           MOVE W-ANIO-CIERRE  TO  P-CAB3-AAAA.

           ACCEPT WS-HORA FROM TIME.
           MOVE WS-HO     TO P-CAB4-HOR.
           MOVE WS-MI     TO P-CAB4-MIN.
           MOVE WS-SE     TO P-CAB4-SEG.

           OPEN INPUT  E1MAEAUX
                OUTPUT BGDWCEN.

           PERFORM  ABRIR-LIST THRU FIN-LL-IMP.
           PERFORM  TITULOS.

      ****           RELANZAMIENTO
           SET SI-ACTUALIZA               TO  TRUE
           INITIALIZE JZWC005 REPLACING NUMERIC DATA BY ZEROS
                                   ALPHANUMERIC DATA BY SPACES

           MOVE CT-BG4C3282                TO  XXMPRGEX
           MOVE WSC-INI                    TO  XXCFUNEX
           MOVE SPACES                     TO  XXYOPREL
                                               XXWBFREL
           MOVE PARM-ORDERID               TO  XXWORDER
           MOVE ZEROS                      TO  XXCSTAMO
                                               WSV-ULT-CCC
                                               WSV-ULT-NROCHQ
                                               WSV-ULT-REGISTRO
                                               WSV-ULT-INSERT

           CALL WSC-RUT-RELANZAMIENTO      USING  JZWC005

           IF   XXCSTAMO  NOT EQUAL ZERO
                MOVE XXWBFREL(1:18)        TO  WSV-ULT-CCC
                MOVE XXWBFREL(19:9)        TO  WSV-ULT-NROCHQ
                MOVE XXWBFREL(28:8)        TO  WSV-ULT-REGISTRO
                MOVE XXWBFREL(36:8)        TO  WSV-ULT-INSERT

                DISPLAY 'ULTIMO REGISTRO PROCESADO = '
                                               WSV-ULT-CCC
                                         ' - ' WSV-ULT-NROCHQ
                                         ' - ' WSV-ULT-REGISTRO
                SET NO-ACTUALIZA          TO TRUE
           END-IF

           PERFORM 140000-LEE-CUENTAS.

           IF FIN-LECTURA
              MOVE 03                       TO W-CODIGO-RETORNO
           ELSE
              PERFORM 160000-DECLARAR-CURSOR-CHQ
           END-IF.

      ******************************************************************
      *                                                                *
      *               140000-LEE-CUENTAS                               *
      *                                                                *
      * - LECTURA DEL ARCHIVO CON LAS CUENTAS A SEGMENTAR              *
      *                                                                *
      ******************************************************************
      *
       140000-LEE-CUENTAS.
      *
           READ E1MAEAUX  INTO BGECMAX
                AT  END
                   SET FIN-LECTURA  TO TRUE
           END-READ

           IF NOT FIN-LECTURA
               MOVE SPACES                TO WDC-DATOS
               MOVE MAX-CCC               TO W-CLAVE
               MOVE MAX-ENTIDAD-CONTAB    TO W-VALOR-NUE
               MOVE MAX-CENTRO-CONTAB     TO W-VALOR-ANT
               MOVE MAX-DIVISA            TO WDC-DIVISA
               MOVE MAX-PRODUCTO          TO WDC-PRODUCTO
               MOVE MAX-SUBPRODU          TO WDC-SUBPRODU
               MOVE MAX-CORASU            TO WDC-CORASU
               MOVE MAX-INDSITU-SU        TO WDC-INDSITU-SU
               IF MAX-CCC  GREATER  WSV-ULT-CCC
                  SET SI-ACTUALIZA        TO TRUE
               END-IF
           END-IF
           .

      *
       160000-DECLARAR-CURSOR-CHQ.
      *--------------------------*
           EXEC SQL
              DECLARE CURCHQ CURSOR WITH HOLD FOR
                 SELECT CHQ_ESTADO_CHEQUE,
                        CHQ_ENTIDAD,
                        CHQ_CENTRO,
                        CHQ_CUENTA,
                        CHQ_CHEQUE,
                        CHQ_LIBRES,
                        CHQ_ESTADO_ANTERI,
                        CHQ_IMPORTE_PAG
                 FROM BQDTCHQ
                 WHERE  CHQ_ENTIDAD       = :W-ENTIDAD     AND
                        CHQ_CENTRO        = :W-CENTRO-ALTA AND
                        CHQ_CUENTA        = :W-CUENTA      AND
                      ((CHQ_ESTADO_CHEQUE = 'A' )          OR
                       (CHQ_ESTADO_CHEQUE = '2'            AND
                        CHQ_ESTADO_ANTERI = 'A'))
              ORDER BY CHQ_CHEQUE
              FOR FETCH ONLY
           END-EXEC

           EXEC SQL
              OPEN CURCHQ
           END-EXEC

           EVALUATE SQLCODE
              WHEN ZEROS
                 CONTINUE
      *
              WHEN OTHER
                 MOVE CT-BQDTCHQ           TO   DB2-OBJETO
                 MOVE CT-OPEN              TO   DB2-SENTENCIA
                 PERFORM 999-ERROR-DB2
           END-EVALUATE.

      *
       20000-PROCESO.
      *-------------*
           INITIALIZE BQTCCHQ
           SET NO-CHEQUE-PENDIENTE TO TRUE.

           EXEC SQL
                FETCH CURCHQ
                             INTO :CHQ-ESTADO-CHEQUE
                                 ,:CHQ-ENTIDAD
                                 ,:CHQ-CENTRO
                                 ,:CHQ-CUENTA
                                 ,:CHQ-CHEQUE
                                 ,:CHQ-LIBRES
                                 ,:CHQ-ESTADO-ANTERI
                                 ,:CHQ-IMPORTE-PAG
           END-EXEC

           EVALUATE SQLCODE
               WHEN ZEROS
                    ADD  1   TO WSA-CONT-LEIDOS
                    SET SI-CHEQUE-PENDIENTE TO TRUE
                    IF MAX-CCC EQUAL WSV-ULT-CCC AND
                       CHQ-CHEQUE GREATER WSV-ULT-NROCHQ
                       SET SI-ACTUALIZA  TO TRUE
                    END-IF
              WHEN 100
                    IF MAX-CCC EQUAL WSV-ULT-CCC AND
                       CHQ-CHEQUE EQUAL WSV-ULT-NROCHQ
                       SET SI-ACTUALIZA  TO TRUE
                    END-IF
                    SET NO-CHEQUE-PENDIENTE TO TRUE
              WHEN OTHER
                    MOVE CT-BQDTCHQ      TO   DB2-OBJETO
                    MOVE CT-FETCH        TO   DB2-SENTENCIA
                    PERFORM 999-ERROR-DB2
           END-EVALUATE

           IF SI-CHEQUE-PENDIENTE
              PERFORM 20000-ACTUALIZA-CUENTA-CONTROL
           ELSE
              IF SI-ACTUALIZA
                 PERFORM 24200-UPDATE-CUENTA
                 PERFORM 231500-INSERTAR-BGDTMOD
              END-IF
              PERFORM 140000-LEE-CUENTAS
              IF NOT FIN-LECTURA
                 EXEC SQL
                    CLOSE CURCHQ
                 END-EXEC
                 IF SQLCODE NOT EQUAL ZEROS
                    MOVE CT-BQDTCHQ TO DB2-OBJETO
                    MOVE CT-CLOSE   TO DB2-SENTENCIA
                    PERFORM 999-ERROR-DB2
                 ELSE
                    PERFORM 160000-DECLARAR-CURSOR-CHQ
                 END-IF
              END-IF
           END-IF.

      ******************************************************************
      *                                                                *
      *                  10000-LEER-TABLA-CONTROL                     *
      *                                                                *
      * - ACCEDE A LA TABLA DE CONTROL PARA OBTENER LA FECHA DE CIERRE *
      *   LA FECHA CONTABLE Y LA TABLA DE TECLEOS ACTIVA DE LA FILA    *
      *   BATCH.                                                       *
      *                                                                *
      * - TRATA EL CODIGO DEVUELTO EN LA OPERACION DB2.                *
      *                                                                *
      ******************************************************************
      *
       10000-LEER-TABLA-CONTROL.
      *
           EXEC SQL
             SELECT CNT_FECHA_CIERRE,
                    CNT_FECHA_CONTA ,
                    CNT_TECLEOS
             INTO :CNT-FECHA-CIERRE
                 ,:CNT-FECHA-CONTA
                 ,:CNT-TECLEOS
             FROM BGDTCNT
             WHERE CNT_CLAVE = '*****'
           END-EXEC
      *
           IF SQLCODE NOT EQUAL ZEROS
              MOVE CT-BGDTCNT                  TO DB2-OBJETO
              MOVE CT-SELECT                   TO DB2-SENTENCIA
              PERFORM 999-ERROR-DB2
           ELSE
              MOVE CNT-FECHA-CIERRE            TO W-FECHA-CIERRE
                                                  W-FECHACIERRE
              MOVE W-REFEREN                   TO W-REFEREN-AUX
              MOVE CNT-FECHA-CONTA             TO W-FECHA-CONTA
           END-IF.

       10000-DATOS-ENTIDAD-PROCESO.

             INITIALIZE TCWC3010.

             CALL CT-TC8C3010   USING TCWC3010.

             IF W301-CDRETORN NOT EQUAL ZEROES
                MOVE W301-CDRETORN         TO CT-RETORN-ENTPRO
                MOVE CT-TC8C3010           TO CT-RUTINA-ENTPRO
                                              DB2-OBJETO
                MOVE CT-INC-RUT-ENTPROC    TO INC-SQLERRM
                PERFORM 999-ERROR-RUTINA
             END-IF.

             MOVE W301-SALIDA-TC0026       TO T026-DATOS.
             MOVE W301-ENTIDAD             TO W-ENTIDAD-PROC.
             MOVE T026-BGCENBAT            TO W-CENTRO-PROC.

       20000-ACTUALIZA-CUENTA-CONTROL.
      *------------------------------
           MOVE 'N'                TO SW-ERROR-PROCESO.
           MOVE 'S'                TO SW-TRATAR.
           IF SI-TRATAR AND
              NO-ERROR-PROCESO  AND
              SI-ACTUALIZA
              PERFORM 24200-APUNTES-CAMCEN-VIS
           END-IF.

       TRATAR-INCIDENCIA.

           MOVE PARM-TAREA                TO INC-TAREA.
           MOVE CT-BG4C3282               TO INC-NOM-PROG.
           CALL CT-BR8CINC0               USING BRECINC.

      *
      ******************************************************************
      *                                                                *
      *               24200-APUNTES-CAMCEN-VIS                         *
      *                                                                *
      * SE RECLASIFICA EL CHEQUE DE GERENCIA AL NUEVO CENTRO CONTABLE  *
      *                                                                *
      ******************************************************************
      *
       24200-APUNTES-CAMCEN-VIS.

           MOVE W-CLAVE              TO BG-CCC-ORIGEN
           MOVE CHQ-CHEQUE           TO BG-CHEQUE
           MOVE CHQ-IMPORTE-PAG      TO BG-IMPORTE-PAG
           MOVE MAX-DIVISA           TO BG-DIVISA
           MOVE W-VALOR-ANT          TO BG-OFI-ANT
           MOVE W-VALOR-NUE          TO BG-OFI-NUE
           WRITE REG-BGDWCEN.

           EXEC SQL
                SET : WS-TIMEST-REF = CURRENT_TIMESTAMP
           END-EXEC

           PERFORM 999999-DATOS-BGDTCON
      *
      *INC0493362-INI
      *    MOVE CNT-FECHA-CIERRE                 TO CON-FECHA-CONTA
           MOVE CNT-FECHA-CONTA                  TO CON-FECHA-CONTA
      *INC0493362-FIN
           MOVE 'KA'                             TO CON-CONCEPTO
           MOVE 'CTP'                            TO CON-TIPO-CONTAB
      *INC0493362-INI.
      *    MOVE 'H'                              TO CON-IND-CAR-ABO
      *
      *    EL CAMPO CHQ-IMPORTE-PAG VIENE CON SIGNO NEGATIVO
      *    MOVE CHQ-IMPORTE-PAG TO CON-IMPORTE
      *
           MOVE 'D'                              TO CON-IND-CAR-ABO
           MULTIPLY CHQ-IMPORTE-PAG BY CT-MENOS-1 GIVING CON-IMPORTE
      *INC0493362-FIN.
           MOVE CT-OBS-CENTRO                    TO CON-OBSERVACIONES
      *
           MOVE W-CENTRO-ANT                     TO CON-CENTRO-CONT-D
           MOVE WDC-PRODUCTO                     TO CON-PRODUCTO
           MOVE WDC-SUBPRODU                     TO CON-SUBPRODU
           MOVE WDC-CORASU                       TO CON-CORASU
      *
           PERFORM 999999-INSERTA-CONTA
      *
      *INC0493362-INI
      *    MOVE 'D'                              TO CON-IND-CAR-ABO
      *    MULTIPLY CHQ-IMPORTE-PAG BY CT-MENOS-1 GIVING CON-IMPORTE
           MOVE 'H'                              TO CON-IND-CAR-ABO
           MOVE CHQ-IMPORTE-PAG                  TO CON-IMPORTE
      *INC0493362-FIN
           MOVE W-CENTRO-NUE                     TO CON-CENTRO-CONT-D
      *
           PERFORM 999999-INSERTA-CONTA.

           PERFORM 24200-VERIFICA-COMMIT.

       24200-VERIFICA-COMMIT.
      *----------------------
           ADD 1 TO WSA-CONT-COMMIT
           IF WSA-CONT-COMMIT = WSC-COMMIT
               PERFORM 24200-REALIZAR-COMMIT
           END-IF.

       24200-UPDATE-CUENTA.
      *--------------------
           MOVE MAX-ENTIDAD           TO MAE-ENTIDAD
           MOVE MAX-CENTRO-ALTA       TO MAE-CENTRO-ALTA
           MOVE MAX-CUENTA            TO MAE-CUENTA

           MOVE W-CENTRO-NUE          TO MAE-CENTRO-CONTAB
           MOVE MAX-ENTIDAD           TO MAE-ENTIDAD-UMO
           MOVE T026-BGCENBAT         TO MAE-CENTRO-UMO
           MOVE CT-BG4C3282           TO MAE-USERID-UMO
           MOVE CT-T428               TO MAE-NETNAME-UMO

           EXEC SQL
              UPDATE BGDTMAE
              SET
                    MAE_CENTRO_CONTAB  =:MAE-CENTRO-CONTAB,
                    MAE_ENTIDAD_UMO   = :MAE-ENTIDAD-UMO ,
                    MAE_CENTRO_UMO    = :MAE-CENTRO-UMO  ,
                    MAE_USERID_UMO    = :MAE-USERID-UMO  ,
                    MAE_NETNAME_UMO   = :MAE-NETNAME-UMO ,
                    MAE_TIMEST_UMO    =  CURRENT TIMESTAMP
               WHERE MAE_ENTIDAD      = :MAE-ENTIDAD
                 AND MAE_CENTRO_ALTA  = :MAE-CENTRO-ALTA
                 AND MAE_CUENTA       = :MAE-CUENTA
           END-EXEC.

           IF SQLCODE NOT EQUAL ZEROES
              SET NO-TRATAR                TO TRUE
              SET SI-ERROR-PROCESO         TO TRUE
              MOVE MAX-CCC                 TO LIN-INC-UPDATE-CUENTA
              MOVE LIN-INC-UPDATE          TO INC-VAR-INCIDENCIA
              MOVE CT-UPDATE               TO DB2-SENTENCIA
              MOVE 'BGDTMAE'               TO DB2-OBJETO
              PERFORM 999-ERROR-DB2
           END-IF.

       231500-INSERTAR-BGDTMOD.
      *-----------------------*
           MOVE  MAX-ENTIDAD          TO    MOD-ENTIDAD-UMO
           MOVE  '0923'               TO    MOD-CENTRO-UMO
           MOVE  CT-BG4C3282          TO    MOD-USERID-UMO
           MOVE  'T428'               TO    MOD-NETNAME-UMO
           MOVE  'BGDTMAE'            TO    MOD-TABLA
           MOVE  MAX-CCC              TO    MOD-CLAVE
           MOVE  W-REFEREN            TO    MOD-REFEREN
           MOVE  'MAE-CENTRO-CONTAB'  TO    MOD-NOMBRE-CAMPO
           MOVE  W-CENTRO-ANT         TO    MOD-VALOR-ANT
           MOVE  W-CENTRO-NUE         TO    MOD-VALOR-ACT

           EXEC SQL
               INSERT INTO BGDTMOD
                VALUES (CURRENT TIMESTAMP,
                 :MOD-ENTIDAD-UMO,
                 :MOD-CENTRO-UMO,
                 :MOD-USERID-UMO,
                 :MOD-NETNAME-UMO,
                 :MOD-TABLA,
                 :MOD-CLAVE,
                 :MOD-REFEREN,
                 :MOD-NOMBRE-CAMPO,
                 :MOD-VALOR-ANT,
                 :MOD-VALOR-ACT)
           END-EXEC

           IF SQLCODE NOT EQUAL ZEROES
              SET NO-TRATAR                TO TRUE
              SET SI-ERROR-PROCESO         TO TRUE
              MOVE 'BGDTMOD'               TO LIN-INC-UPDATE(24:7)
              MOVE MAX-CCC                 TO LIN-INC-UPDATE-CUENTA
              MOVE SQLCODE                 TO LIN-INC-UPDATE-SQLCODE
              MOVE LIN-INC-UPDATE          TO INC-VAR-INCIDENCIA
              MOVE 'INSERT'                TO DB2-SENTENCIA
              MOVE 'BGDTMOD'               TO DB2-OBJETO
              PERFORM 999-ERROR-DB2
           END-IF
           .

      ******************************************************************
      *                     24200-REALIZAR-COMMIT                      *
      ******************************************************************
       24200-REALIZAR-COMMIT.

           INITIALIZE JZWC005 REPLACING NUMERIC DATA BY ZEROS
                                   ALPHANUMERIC DATA BY SPACES

           MOVE CT-BG4C3282           TO XXMPRGEX
           MOVE WSC-COM               TO XXCFUNEX
           MOVE WSC-P                 TO XXYOPREL
           MOVE ZEROS                 TO XXCSTAMO
           MOVE PARM-ORDERID          TO XXWORDER

           MOVE MAX-CCC               TO XXWBFREL(1:18)
           MOVE CHQ-CHEQUE            TO W-CHEQUE
           MOVE W-CHEQUE-X            TO XXWBFREL(19:9)
           MOVE WSA-CONT-LEIDOS       TO XXWBFREL(28:8)
           MOVE WSA-CONT-INSERT       TO XXWBFREL(36:8)

           CALL WSC-RUT-RELANZAMIENTO     USING  JZWC005

           IF XXCSTAMO NOT EQUAL ZEROS
              MOVE PARM-TAREA           TO INC-TAREA
              MOVE CT-BG4C3282          TO INC-NOM-PROG
              MOVE CTE-A                TO INC-PROCESO
              MOVE SQLWARN              TO INC-SQLWARN
              MOVE SQLCODE              TO INC-SQLCODE
              MOVE SQLERRM              TO INC-SQLERRM
              MOVE WSC-E-RUTINA-RELANZE TO INC-VAR-INCIDENCIA
              PERFORM TRATAR-INCIDENCIA
              PERFORM 999-ERROR-DB2
           END-IF
           PERFORM  9002-OBTENER-HORA-FORMATO

           DISPLAY 'ACTUALIZADO HASTA EL REGISTRO : ' MAX-CCC
                           ' - '          W-CHEQUE
                           ' - '          WSA-CONT-LEIDOS
                           ' - A LAS  : ' WSV-HORA-FORMATO
           MOVE ZEROS                 TO  WSA-CONT-COMMIT
           ADD      1                 TO  WSA-CONT-NRCOMM.

      *---------*
       30000-FIN.
      *---------*
           CLOSE E1MAEAUX BGDWCEN.

           PERFORM 3100-COMMIT-FINAL
           PERFORM 3200-CIFRAS-CONTROL.

           DISPLAY '*** FIN DEL PROGRAMA BG4C3282 ***'.

           IF W-CODIGO-RETORNO EQUAL ZEROS
              EXEC SQL
                   CLOSE CURCHQ
              END-EXEC
              IF SQLCODE NOT EQUAL ZEROS
                 MOVE CT-BQDTCHQ TO DB2-OBJETO
                 MOVE CT-CLOSE   TO DB2-SENTENCIA
                 PERFORM 999-ERROR-DB2
              END-IF
           END-IF.
      *
      ******************************************************************
      *                      3100-COMMIT FINAL                         *
      ******************************************************************
       3100-COMMIT-FINAL.

           INITIALIZE JZWC005 REPLACING NUMERIC DATA BY ZEROS
                                   ALPHANUMERIC DATA BY SPACES

           MOVE CT-BG4C3282             TO     XXMPRGEX
           MOVE PARM-ORDERID            TO     XXWORDER
           MOVE WSC-COM                 TO     XXCFUNEX
           CALL WSC-RUT-RELANZAMIENTO   USING  JZWC005

           IF XXCSTAMO EQUAL ZEROS
      *SI LA APLICACION FINALIZA OK
      *EL TOTAL DE REGISTROS ELIMINADOS SERA EL NUMERO DE REGISTROS
      *LEIDOS MENOS EL TOTAL DE PROCESADOS ANTES DEL RELANZE
               MOVE     WSA-CONT-LEIDOS   TO    WSV-TEMPORAL
               SUBTRACT WSV-ULT-REGISTRO  FROM  WSV-TEMPORAL
               MOVE     WSV-TEMPORAL      TO    WSA-CONT-PROCES
               ADD      1                 TO    WSA-CONT-NRCOMM
           ELSE
               DISPLAY  'ERROR EN COMMIT FINAL'
           END-IF.

      ******************************************************************
      *                      3200-CIFRAS CONTROL                       *
      ******************************************************************
       3200-CIFRAS-CONTROL.

           PERFORM  9002-OBTENER-HORA-FORMATO
           DISPLAY 'HORA FIN EJECUCION : ' WSV-HORA-FORMATO

           DISPLAY '*******************************************'
           DISPLAY '***  C I F R A S   D E   C O N T R O L  ***'
           DISPLAY '***  =================================  ***'
           DISPLAY '*** REGISTROS LEIDOS      = ' WSA-CONT-LEIDOS
                                        '    ***'
           DISPLAY '*** REGISTROS PROCESADOS                ***'
           IF WSV-ULT-REGISTRO NOT EQUAL ZEROES
              DISPLAY '        PROCESO ANTERIOR  = ' WSV-ULT-REGISTRO
           END-IF
           DISPLAY '        PROCESO ACTUAL    = ' WSA-CONT-PROCES
           DISPLAY '*** REGISTROS INSERTADOS                ***'
           IF WSV-ULT-REGISTRO NOT EQUAL ZEROES
              DISPLAY '        PROCESO ANTERIOR  = ' WSV-ULT-INSERT
           END-IF
           DISPLAY '        PROCESO ACTUAL    = ' WSA-CONT-INSERT
           DISPLAY '*** VECES REALIZO COMMIT  = ' WSA-CONT-NRCOMM
                                        '    ***'
           DISPLAY '*******************************************'
           .

       9002-OBTENER-HORA-FORMATO.
      *----------------------------*
           ACCEPT WSV-HORA-PROCESO FROM TIME
           MOVE   WSV-HORA-PROCESO(1:2)   TO  WSV-HH
           MOVE   WSV-HORA-PROCESO(3:2)   TO  WSV-MM
           MOVE   WSV-HORA-PROCESO(5:2)   TO  WSV-SS.

      ******************************************************************
      *                                                                *
      *                  999999-DATOS-BGDTCON.                         *
      *    ARMA LOS CAMPOS COMUNES PARA TODOS LOS MOVIMIENTOS          *
      *                                                                *
      ******************************************************************
       999999-DATOS-BGDTCON.
      *
           INITIALIZE BGTCCON
           MOVE W-ENTIDAD                        TO CON-ENTIDAD
           MOVE CT-BG4C3282                      TO WS-USERID-REF
           MOVE CT-T428                          TO WS-NETNAME-REF
           MOVE WS-REFERENCIA                    TO CON-REFERENCIA
           MOVE CT-RCL                           TO CON-CODIGO
           MOVE CNT-FECHA-CIERRE                 TO CON-FECHA-VALOR
           MOVE CNT-FECHA-CIERRE                 TO CON-FECHA-OPER
           MOVE WS-TIMEST-REF(12:2)              TO W-TIEMPO(1:2)
           MOVE WS-TIMEST-REF(15:2)              TO W-TIEMPO(3:2)
           MOVE WS-TIMEST-REF(18:2)              TO W-TIEMPO(5:2)
           MOVE W-TIEMPO                         TO CON-HORA-OPER
           MOVE MAX-DIVISA                       TO CON-DIVISA
           MOVE MAX-ENTIDAD                      TO CON-CCC-ENTIDAD
           MOVE MAX-CENTRO-ALTA                  TO CON-CENTRO-ALTA
           MOVE MAX-CUENTA                       TO CON-CUENTA
           MOVE W301-ENTIDAD                     TO CON-ENTIDAD-CONT-O
           MOVE T026-BGCENBAT                    TO CON-CENTRO-CONT-O
           MOVE W301-ENTIDAD                     TO CON-ENTIDAD-CONT-D
           MOVE W301-ENTIDAD                     TO CON-ENTIDAD-CONT-A
           MOVE T026-BGCENBAT                    TO CON-CENTRO-CONT-A
           SET CON-IND-AOM-AUT                   TO TRUE
           SET CON-CONTRAP-INTER                 TO TRUE
           MOVE 'N'                              TO CON-IND-MULTIPLE
           MOVE 'N'                              TO CON-IND-MOD
           SET CON-IND-ANU-NO                    TO TRUE
           SET CON-TIP-PROC-BATCH                TO TRUE
           MOVE 'BG'                             TO CON-APLICACION-ORI
           MOVE CT-T428                          TO CON-TRANSAC-ORI
           MOVE SPACES                           TO CON-MOROSIDAD
           MOVE CHQ-LIBRES(14:2)                 TO CON-SUBCONCEPTO
           MOVE SPACES                           TO CON-PLAZO
           MOVE SPACES                           TO CON-TIPO
           MOVE 'BG'                             TO CON-APLICACION-ACT
           MOVE W301-ENTIDAD                     TO CON-ENTIDAD-ACT
           MOVE T026-BGCENBAT                    TO CON-CENTRO-ACT
           MOVE CT-BG4C3282                      TO CON-USERID-ACT
           MOVE 'T428'                           TO CON-NETNAME-ACT.
      *
      ******************************************************************
      *                                                                *
      *                  999999-INSERTA-CONTA.                         *
      *                                                                *
      * INSERTA UN REGISTRO EN LA TABLA BGDTCON, QUE LUEGO SERA PRO-   *
      * CESADO POR LA INTERFASE CONTABLE.                              *
      *                                                                *
      ******************************************************************
       999999-INSERTA-CONTA.
      *
           EXEC SQL
              INSERT INTO BGDTCON
              ( CON_ENTIDAD           , CON_REFERENCIA        ,
                CON_CODIGO            , CON_IMPORTE           ,
                CON_FECHA_CONTA       , CON_FECHA_OPER        ,
                CON_HORA_OPER         , CON_FECHA_VALOR       ,
                CON_DIVISA            , CON_CHEQUE            ,
                CON_CCC_ENTIDAD       , CON_CENTRO_ALTA       ,
                CON_CUENTA            , CON_NUMER_MOV         ,
                CON_REF_INTERNA       , CON_TIPO_CONTAB       ,
                CON_OBSERVACIONES     , CON_ENTIDAD_CONT_O    ,
                CON_CENTRO_CONT_O     , CON_ENTIDAD_CONT_D    ,
                CON_CENTRO_CONT_D     , CON_ENTIDAD_CONT_A    ,
                CON_CENTRO_CONT_A     , CON_PRODUCTO          ,
                CON_SUBPRODU          , CON_IND_AOM           ,
                CON_CONTRAPARTIDA     , CON_IND_MULTIPLE      ,
                CON_IND_MOD           , CON_IND_ANU           ,
                CON_IND_CAR_ABO       , CON_TIP_PROC_ORI      ,
                CON_APLICACION_ORI    , CON_TRANSAC_ORI       ,
                CON_CORASU            , CON_PLAZO             ,
                CON_IND_IVA           , CON_CONCEPTO          ,
                CON_SUBCONCEPTO       , CON_MOROSIDAD         ,
                CON_TIPO              , CON_DIVISA_ASOC       ,
                CON_TIPO_CAMBIO       , CON_CENTRO_EMISOR     ,
                CON_NUMER_ENVIO       , CON_LIBRES            ,
                CON_APLICACION_ACT    , CON_ENTIDAD_ACT       ,
                CON_CENTRO_ACT        , CON_USERID_ACT        ,
                CON_NETNAME_ACT       , CON_TIMEST_ACT         )
              VALUES
              (:CON-ENTIDAD           , :CON-REFERENCIA        ,
               :CON-CODIGO            , :CON-IMPORTE           ,
               :CON-FECHA-CONTA       , :CON-FECHA-OPER        ,
               :CON-HORA-OPER         , :CON-FECHA-VALOR       ,
               :CON-DIVISA            , :CON-CHEQUE            ,
               :CON-CCC-ENTIDAD       , :CON-CENTRO-ALTA       ,
               :CON-CUENTA            , :CON-NUMER-MOV         ,
               :CON-REF-INTERNA       , :CON-TIPO-CONTAB       ,
               :CON-OBSERVACIONES     , :CON-ENTIDAD-CONT-O    ,
               :CON-CENTRO-CONT-O     , :CON-ENTIDAD-CONT-D    ,
               :CON-CENTRO-CONT-D     , :CON-ENTIDAD-CONT-A    ,
               :CON-CENTRO-CONT-A     , :CON-PRODUCTO          ,
               :CON-SUBPRODU          , :CON-IND-AOM           ,
               :CON-CONTRAPARTIDA     , :CON-IND-MULTIPLE      ,
               :CON-IND-MOD           , :CON-IND-ANU           ,
               :CON-IND-CAR-ABO       , :CON-TIP-PROC-ORI      ,
               :CON-APLICACION-ORI    , :CON-TRANSAC-ORI       ,
               :CON-CORASU            , :CON-PLAZO             ,
               :CON-IND-IVA           , :CON-CONCEPTO          ,
               :CON-SUBCONCEPTO       , :CON-MOROSIDAD         ,
               :CON-TIPO              , :CON-DIVISA-ASOC       ,
               :CON-TIPO-CAMBIO       , :CON-CENTRO-EMISOR     ,
               :CON-NUMER-ENVIO       , :CON-LIBRES            ,
               :CON-APLICACION-ACT    , :CON-ENTIDAD-ACT       ,
               :CON-CENTRO-ACT        , :CON-USERID-ACT        ,
                   :CON-NETNAME-ACT       ,  CURRENT TIMESTAMP      )
               END-EXEC

               IF SQLCODE NOT EQUAL ZERO
                  MOVE CT-BGDTCON               TO DB2-OBJETO
                  MOVE CT-INSERT                TO DB2-SENTENCIA
                  PERFORM 999-ERROR-RUTINA
               ELSE
                  ADD 1 TO WSA-CONT-INSERT
               END-IF.

      *
       9999-D-A-ERROR.
      *---------*
           DISPLAY '*-----------------------------------------------*'
           UPON CONSOLE.
           DISPLAY WMENS
           UPON CONSOLE.
           DISPLAY 'ARCHIVO:' WFILES ' ESTADO: ' WESTADO 'KEY: ' WCLAVE.
           DISPLAY 'ANOTE Y DE AVISO A MANTENIMIENTO DE SISTEMAS'
           UPON CONSOLE.
           DISPLAY 'LUEGO PULSE LA TECLA "ENTER"' UPON CONSOLE.
           DISPLAY '*-----------------------------------------------*'
           UPON CONSOLE.
           DISPLAY '**PGM=BG4C3282 SE CANCELA ****'
           MOVE 16 TO RETURN-CODE.
           STOP RUN.

       TITULOS.
      *--------*
           ADD 1 TO P-CAB5-PAG.
           MOVE TITULO-1 TO LINEA.
           MOVE '1' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE TITULO-2 TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE TITULO-3 TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE TITULO-4 TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE TITULO-5 TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE TITULO-6 TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE SUBRAYAR TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE TITULO-7 TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE SUBRAYAR TO LINEA.
           MOVE ' ' TO WCONTROL. PERFORM LLAMAR-IMP.
           MOVE SPACES   TO WLINEA.
           MOVE '0' TO WCONTROL. PERFORM LLAMAR-IMP.

       ABRIR-LIST.
      *----------*
           COPY M002IMPF.
      ******************************************************************
      *                         999-ERROR-DB2                          *
      ******************************************************************
       999-ERROR-DB2.

           SET INC-PRO-ABEND            TO TRUE
           MOVE SQLWARN                 TO INC-SQLWARN
           MOVE SQLCODE                 TO INC-SQLCODE CT-SQLCODE
           MOVE CT-ERROR-DB2            TO INC-SQLERRM
           CALL CT-BR8CINC0             USING BRECINC

           MOVE CT-33                   TO RETURN-CODE
           MOVE CT-BG4C3282             TO DB2-PGRNAME
           MOVE CT-S                    TO DB2-ABEND
           MOVE CT-D                    TO DB2-ABEND-DB2
           MOVE SQLCA                   TO DB2-SQLCA
           CALL CT-QR4CDB0              USING QRECDB2.
      /
      ******************************************************************
      *                         999-ERROR-RUTINA                       *
      ******************************************************************
       999-ERROR-RUTINA.

           SET INC-PRO-INCIDENCIA       TO TRUE
           CALL CT-BR8CINC0             USING BRECINC

           MOVE CT-33                   TO RETURN-CODE
           MOVE CT-BG4C3282             TO DB2-PGRNAME
           MOVE CT-S                    TO DB2-ABEND
           MOVE CT-D                    TO DB2-ABEND-DB2
           MOVE SQLCA                   TO DB2-SQLCA
           CALL CT-QR4CDB0              USING QRECDB2.
      ******************************************************************
      ******************************************************************
      *                    FINAL DEL PROGRAMA                          *
      ******************************************************************
