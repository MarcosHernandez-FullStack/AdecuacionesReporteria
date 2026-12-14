000001*  BG2C7210: MODIFICACION DE UN CHEQUE                            00000100
000002******************************************************************00000201
000003*                                                                *00000301
000004*                  IDENTIFICATION DIVISION                       *00000401
000005*                                                                *00000501
000006******************************************************************00000601
000007 IDENTIFICATION DIVISION.                                         00000701
000009 PROGRAM-ID. BG2C7210.                                            00000958
000010 AUTHOR. JUAN CARLOS VILLERO SALAS.                               00001201
000011 DATE-WRITTEN. 12/03/91.                                          00001301
000012*                                                                 00001401
000013******************************************************************00001501
000014*                                                                *00001601
000015*                  BG2C7210          TRANS.'B721'                *00001701
000016*                  --------          ------------                *00001801
000017*                                                                *00001901
000018*       A PARTIR DE UNA CLAVE DE CTA. Y UN NUMERO DE TALONARIO,  *00002001
000019*   ACCEDE A LA TABLA DE TALONARIOS BQDTTLN Y DEPENDIENDO DEL    *00002101
000020*   VALOR DEL CAMPO OPCION, SE HARA UNA MODIFICACION DISTINTA:   *00002201
000021*                                                                *00002301
000022*    - VALOR  1   : MARCAR UN CHEQUE COMO PERDIDO , SI ESTA      *00002401
000023*                   COMO DISPONIBLE.                             *00002501
000024*    - VALOR  2   : MARCAR UN CHEQUE COMO ANULADO , SI ESTA      *00002601
000025*                   COMO DISPONIBLE.                             *00002701
000026*    - VALOR  3   : MARCAR UN CHEQUE COMO OPERATIVO, SI ESTA     *00002801
000027*                   COMO ANULADO O PERDIDO.                      *00002901
000028*    - VALOR  4   : MARCAR UN CHEQUE COMO PAGADO POR OFICINA,    *00003001
000029*                   SI ESTA COMO DISPONIBLE.                     *00003101
000030** IPROB-01 **SE ELIMINA LA FUNCION 5 ****************************00003201
000031*    - VALOR  5   : MARCAR UN CHEQUE COMO PAGADO EN PARTE POR    *00003301
000033*                   LA OFICINA, SI ESTA PAGADO POR LA OFICINA.   *00003401
000034** FPROB-01 ******************************************************00003501
000035*    - VALOR  6   : MARCAR UN CHEQUE COMO REG/CONF PENDIENTE O   *00003601
000036*                   PAGADO PARCIAL                               *00003701
000037** IPROB-01 ** SE ELIMINAN LAS OPCIONES 7 Y 8 ********************00003801
000038*    - VALOR  7   : MARCAR UNO O VARIOS CHEQUES COMO INOPERATIVOS*00003901
000039*                   POR SU IMPORTE O IMPORTE + CHEQUE (STOP PAY.)*00004001
000040*    - VALOR  8   : MARCAR UNO O VARIOS CHEQUES COMO OPERATIVOS  *00004101
000041*                   POR SU IMPORTE O IMPORTE + CHEQUE (STOP PAY.)*00004201
000042** FPROB-01 ******************************************************00004301
000043*                                                                *00004401
000044*                                                                *00004501
000045*  FICHEROS / TABLAS / AREAS                                     *00004601
000046*  -------------------------                                     *00004701
000047*                                                                *00004801
000048*    NOMBRE         E/S             DESCRIPCION                  *00004901
000049*   ---------      -----  -----------------------------------    *00005001
000050*    BQTCTLN        E/S    TABLA DE TALONARIOS.                  *00005101
000051*    BQGTTLN        E/S    COPY DEL DECLARE TABLA TALONARIOS     *00005201
000052*    BQTCTLN        E/S    COPY COBOL DE LA TABLA TALONARIOS     *00005301
000053*    BGGTMOD        E/S    DECLARE TABLA MODIFICACIONES USUARIO  *00005401
000054*    BGTCMOD        E/S    COPY COBOL TABLA MODIFIC. USUARIO     *00005501
000055*    BGTCMAE         E     TABLA MAESTRA                         *00005601
000057*    BGGTMAE         E     COPY DEL DECLARE TABLA MAESTRA        *00005701
000059*                                                                *00005901
000060******************************************************************00006001
000061*        L O G    D E   M O D I F I C A C I O N E S              *00006101
000062******************************************************************00006201
000063*  AUTOR   FECHA          DESCRIPCION                            *00006301
000064* ------- ------- ---------------------------------------------- *00006401
000081******************************************************************00008101
000082******************************************************************00008201
000083*  JUAN M. SALDA A IPROB-01    25-06-96                          *00008301
000084*  ------------------------                                      *00008401
000085*  SE ADAPTA EL PROGRAMA A LAS NECESIDADES DE PROBURSA           *00008501
      ******************************************************************00008701
      *  PETICION   FECHA    AUTOR            DESCRIPCION              *00008801
      * --------- ---------- -----  ---------------------------------- *00008901
      * 200310078 07-11-2003 C552A  ARQUITECTURA ASTA                  *00009001
      * 200710126 10-12-2007 P020691 VALIDACION DE TARIFAS PREFEREN--  *00009101
      *                              CIALES PARA COMISIONES DE ANULACIN*00009201
      *                              DE CHEQUES Y ANUL DE TALONARIO    *00009301
      ******************************************************************00009407
      * 200808072 30-10-2008 P060415 SE CAMBIA CALL ESTATICO POR CALL  *00009507
      *                              DINAMICO QC2CSQ1                  *00009607
      * 201009063 10-02-2011 P005560 CONTABILIZA CHEQUE DE GERENCIA    *00009708
      *                              ANULADO                           *00009808
      ******************************************************************00009908
      * 201502025 03-08-2015 XP87048 MODIFICACION PARA TRATAMIENTO DE  *00010008
      *                              CARTAS DE INSTRUCCION             *00010108
      ******************************************************************00010308
      ******************************************************************00010442
      * 20220917  15-09-2022 XP65512 PRB0042704- DESCUADRE A NIVEL DE  *00010543
      *                              INVENTARIO DE CUENTAS 8119090303  *00010643
      *                              Y 8119090304 - CHEQUE DE GERENCIA *00010743
      ******************************************************************00010842
000088*                                                                *00010908
000089*              ENVIRONMENT DIVISION                              *00011008
000090*                                                                *00011108
000091******************************************************************00011208
000092 ENVIRONMENT DIVISION.                                            00011308
000093                                                                  00011408
000094 CONFIGURATION SECTION.                                           00011508
000095                                                                  00011608
000096 SOURCE-COMPUTER.                                                 00011708
000097     IBM-3090.                                                    00011808
000098 OBJECT-COMPUTER.                                                 00011908
000099     IBM-3090.                                                    00012008
000100 SPECIAL-NAMES.                                                   00012108
000101** IPROB-01 ******************************************************00012208
000102*    DECIMAL-POINT IS COMMA.                                      00012308
000103** FPROB-01 ******************************************************00012408
000104/                                                                 00012508
000105******************************************************************00012608
000106*                                                                *00012708
000107*                  DATA DIVISION                                 *00012808
000108*                                                                *00012908
000109******************************************************************00013008
000110 DATA DIVISION.                                                   00013108
000111/                                                                 00013208
000112******************************************************************00013308
000113*                                                                *00013408
000114*                  WORKING-STORAGE SECTION                       *00013508
000115*                                                                *00013608
000116******************************************************************00013708
000117                                                                  00013808
000118 WORKING-STORAGE SECTION.                                         00013908
000119                                                                  00014008
000120**********  IDENTIFICADOR DE INICIO DE WORKING STORAGE  **********00014108
000121                                                                  00014208
000122 01 LT-INICIO-WS.                                                 00014308
000123                                                                  00014408
000124    05 LT-INICIO-W                    PIC X(41) VALUE             00014508
000125             '*** INICIO WORKING STORAGE (BG2C7210) ***'.         00014608
000126/                                                                 00014708
000127*********************  SQLCA  ************************************00014808
000128                                                                  00014908
000129     EXEC SQL                                                     00015008
000130        INCLUDE SQLCA                                             00015108
000131     END-EXEC.                                                    00015208
000132/                                                                 00015308
000133**********  DECLARE  DE TABLA  MAESTRA  **************************00015408
000134                                                                  00015508
000135     EXEC SQL                                                     00015608
000136        INCLUDE BGGTMAE                                           00015708
000137     END-EXEC.                                                    00015808
000138                                                                  00015908
000139**********  DECLARE  DE TABLA  TALONARIOS  ***********************00016008
000140                                                                  00016108
000141     EXEC SQL                                                     00016208
000142        INCLUDE BQGTTLN                                           00016308
000143     END-EXEC.                                                    00016408
000144                                                                  00016508
000145**********  COPY COBOL DE LA TABLA DE TALONARIOS *****************00016608
000146                                                                  00016708
000147     EXEC SQL                                                     00016808
000148        INCLUDE BQTCTLN                                           00016908
000149     END-EXEC.                                                    00017008
      *201502025-INI                                                    00017108
      *-----------DECLARE TABLA TALONARIOS CARTAS POR CLIENTE           00017208
           EXEC SQL                                                     00017308
              INCLUDE BQGTTLC                                           00017408
           END-EXEC.                                                    00017508
      *-----------COPY COBOL TABLA TALONARIOS CARTAS POR CLIENTE        00017608
           EXEC SQL                                                     00017708
              INCLUDE BQTCTLC                                           00017808
           END-EXEC.                                                    00017908
      *-----------DECLARE TABLA CARTAS DE INSTRUCION                    00018008
           EXEC SQL                                                     00018108
              INCLUDE BQGTCDI                                           00018208
           END-EXEC.                                                    00018308
      *-----------COPY COBOL TABLA CARTAS DE INSTRUCCION                00018408
           EXEC SQL                                                     00018508
              INCLUDE BQTCCDI                                           00018608
           END-EXEC.                                                    00018708
      *-----------COPY PARA OBTENER DATOS DE CLIENTE                    00018808
       01  PEWC5200-01.                                                 00018908
           COPY PEWC5200.                                               00019008
      *                                                                 00019108
       01 QGEC0010-01.                                                  00019208
          COPY QGEC0010.                                                00019308
      *                                                                 00019408
       01  QCECAUTF-01.                                                 00019508
          COPY QCECAUTF.                                                00019608
      *                                                                 00019708
      *201502025-FIN                                                    00019808
      *2007-10-126-INI                                                  00019908
      *-----------DECLARE TABLA COMISONES PREFERENCIALES---------------*00020008
           EXEC SQL                                                     00020108
              INCLUDE BGTCTAP                                           00020208
           END-EXEC.                                                    00020308
      *-----------COPY COBOL DE COMISIONES PREFERENCIALES------------*  00020408
           EXEC SQL                                                     00020508
              INCLUDE BGGTTAP                                           00020608
           END-EXEC.                                                    00020708
      *2007-10-126-FIN                                                  00020808
000166*---------  DECLARE  DE LA TABLA DE MODIFICACIONES DE USUARIO ****00020902
000167                                                                  00021002
000168     EXEC SQL                                                     00021102
000169        INCLUDE BGGTMOD                                           00021202
000170     END-EXEC.                                                    00021302
000171                                                                  00021402
000172*---------  COPY COBOL DE LA TABLA DE MODIFICACIONES DE USUARIO **00021502
000173                                                                  00021602
000174     EXEC SQL                                                     00021702
000175        INCLUDE BGTCMOD                                           00021802
000176     END-EXEC.                                                    00021902
000177*---------  DECLARE  DE TABLA  AUXILIAR **************************00022002
000177                                                                  00022102
000177     EXEC SQL                                                     00022202
000177        INCLUDE BGGTAUX                                           00022302
000177     END-EXEC.                                                    00022402
000177                                                                  00022502
000178*---------  COPY COBOL DE LA TABLA MAESTRA                        00022602
000179                                                                  00022702
000180     EXEC SQL                                                     00022802
000181        INCLUDE BGTCMAE                                           00022902
000182     END-EXEC.                                                    00023002
000182*                                                                 00023105
000183*----------- COPY PARA ACCESO A BG2CMIR0                          00023205
000183 01 BG2CMIR0.                                                     00023302
000183    COPY BGECMIR.                                                 00023402
000183*200710126-ini                                                    00023505
000183    COPY BRECTPF.                                                 00023605
      *200710126-fin                                                    00023705
000183                                                                  00023802
000184*---------- DECLARE  DE LA TABLA DE CHEQUES                       00023902
000185                                                                  00024002
000186     EXEC SQL                                                     00024102
000187        INCLUDE BQGTCHQ                                           00024202
000188     END-EXEC.                                                    00024302
000189                                                                  00024402
000190**********  OTRAS COPYS COBOL    *********************************00024502
000191                                                                  00024602
      **  COPY RUTINA DE CONTABILIZACION*                               00024708
       01 BGECCOT-01.                                                   00024808
          COPY BGECCOT.                                                 00024908
      *2010XXXX                                                         00025008
000192*****************  COPY SALIDA PAPEL LINEA VALIDACION ************00025102
000193                                                                  00025202
000194     COPY BGWCVAL3.                                               00025302
000195                                                                  00025402
000196 01 QGECABC-01.                                                   00025502
000197     COPY QGECABC.                                                00025602
000198**IPROB-01 *******************************************************00025702
000199***************  TABLAS CORPORATIVAS  ****************************00025802
000200*                                                                 00025902
000201*01 TCWC0000-01.                                                  00026002
000202*    COPY TCWC0000.                                               00026102
000203*                                                                 00026202
000204***************  MODULO INGRESO/REINTEGRO  ***********************00026302
000205*                                                                 00026402
000206*01 COPY-BGECMIR.                                                 00026502
000207*    COPY BGECMIR.                                                00026602
000208*                                                                 00026702
000210***************  SEGURIDAD ***************************************00026802
000211                                                                  00026902
000212*01 QGECSEG-01.                                                   00027002
000213*    COPY QGECSEG.                                                00027102
000214*                                                                 00027202
000215*    COPY TCTC2090.                                               00027302
000216*                                                                 00027402
000217*    COPY BGWCSDO2.                                               00027502
000218                                                                  00027602
000218*****************  COPY PARA ACCESO A BR7CCGR0 *******************00027702
000218*2007-10-126-ini                                                 *00027805
000218*01 BRECCGR-01.                                                   00027905
000218*   COPY BRECCGR.                                                 00028005
000218*2007-10-126-fin                                                  00028105
000219*****************  COPY PARA ACCESO A RUTINA QC2CSQ1 *************00028202
000220                                                                  00028302
000221 COPY DFHAID.                                                     00028402
000222                                                                  00028502
000223 COPY QCECSQ1.                                                    00028602
000224                                                                  00028702
000227** FPROB-01 ******************************************************00028802
000228***************  ACUMULADORES / CONTADORES  **********************00028902
000229                                                                  00029002
000230 01 A-CONTADORES.                                                 00029102
000231    05 A-CONT                         PIC S9(4) COMP VALUE 0.     00029202
000232    05 A-CONT-2                       PIC S9(4) COMP VALUE 0.     00029302
000233                                                                  00029402
000234****************  SWITCHES  **************************************00029502
000235                                                                  00029602
000236 01 SW-SWITCHES.                                                  00029702
      *2007-10-126-INI                                                  00029802
          05 SW-TARIFA-PREF                 PIC X(1) VALUE 'S'.         00029902
             88 NO-TARIFA-PREF                       VALUE 'N'.         00030002
             88 SI-TARIFA-PREF                       VALUE 'S'.         00030102
      *2007-10-126-FIN                                                  00030202
000238    05 SW-CORRECTO                    PIC X(1) VALUE 'S'.         00030302
000239       88 CORRECTO                    VALUE 'S'.                  00030402
000240       88 NO-CORRECTO                 VALUE 'N'.                  00030502
000241                                                                  00030602
000242    05 SW-MODIFICAR                   PIC X(1) VALUE 'N'.         00030702
000243       88 MODIFICADO                  VALUE 'S'.                  00030802
000244       88 NO-MODIFICADO               VALUE 'N'.                  00030902
000245                                                                  00031002
000246    05 SW-AUTORIZAR                   PIC X(1) VALUE 'S'.         00031102
000247       88 SI-AUTORIZADO               VALUE 'S'.                  00031202
000248       88 NO-AUTORIZADO               VALUE 'N'.                  00031302
000249                                                                  00031402
      *201502025-INI                                                    00031508
          05 SW-ES-CARTA                    PIC X(1) VALUE 'N'.         00031608
             88 SI-ES-CARTA                 VALUE 'S'.                  00031708
             88 NO-ES-CARTA                 VALUE 'N'.                  00031808
          05 SW-EXISTE-CDI                  PIC X(1) VALUE 'N'.         00031908
             88 SI-EXISTE-CDI               VALUE 'S'.                  00032008
             88 NO-EXISTE-CDI               VALUE 'N'.                  00032108
          05 SW-EXISTE-TLC                  PIC X(1) VALUE 'N'.         00032247
             88 SI-EXISTE-TLC               VALUE 'S'.                  00032308
             88 NO-EXISTE-TLC               VALUE 'N'.                  00032408
          05 SW-PROCEDE-ANU                 PIC X(1) VALUE 'N'.         00032531
             88 SI-PROCEDE-ANU              VALUE 'S'.                  00032631
             88 NO-PROCEDE-ANU              VALUE 'N'.                  00032731
      *201502025-FIN                                                    00033108
      *20220917-INI                                                     00033247
          05 SW-ACCEDE-TLN                  PIC X(1) VALUE 'N'.         00033347
             88 SI-ACCEDE-TLN               VALUE 'S'.                  00033448
             88 NO-ACCEDE-TLN               VALUE 'N'.                  00033548
          05 WS-CHQ-ANU                     PIC X(2) VALUE SPACES.      00033657
      *20220917-FIN                                                     00033747
000250**********  OTRAS AREAS DE LA WORKING STORAGE SECTION  ***********00033802
000251** IPROB-01 ******************************************************00033902
000252********************* CONSTANTES ******************************** 00034002
000253    05 CON-CERO                       PIC S9(1) COMP-3 VALUE ZERO.00034102
000260    05 CON-VACIO                      PIC X(1) VALUE SPACES.      00034202
000261    05 CON-ERR-ACCESO-MODULO          PIC X(07)   VALUE 'BGE0603'.00034302
000264    05 CON-DISPONIBLE                 PIC X(1) VALUE '0'.         00034402
000265    05 CON-ANULADO                    PIC X(1) VALUE '1'.         00034502
000266    05 CON-PERDIDO                    PIC X(1) VALUE '2'.         00034602
000267    05 CON-PAG-TOT-CPD                PIC X(1) VALUE '3'.         00034702
000268    05 CON-PAG-TOT-OFI                PIC X(1) VALUE '4'.         00034802
000269    05 CON-INOPERATIVO                PIC X(1) VALUE ' '.         00034902
000270    05 CON-CONF-PENDI                 PIC X(1) VALUE '9'.         00035002
000271    05 CON-REGI-PENDI                 PIC X(1) VALUE 'A'.         00035102
000272    05 CON-CONFORMADO                 PIC X(1) VALUE 'B'.         00035202
000273    05 CON-REGISTRADO                 PIC X(1) VALUE 'C'.         00035302
000274    05 CON-PAGADOS                    PIC X(1) VALUE 'P'.         00035402
000275    05 CON-TODOS                      PIC X(1) VALUE 'T'.         00035502
000276    05 CON-ERR-NO-EXISTE              PIC X(7) VALUE 'BGE0002'.   00035602
000277    05 CON-ENTRE-CLIENTE              PIC X(1) VALUE 'E'.         00035702
000278                                                                  00035802
000279    05 C-TABLA-SWA                    PIC X(3) VALUE 'SWA'.       00035902
      *200808072-INI                                                    00036007
          05 CON-PROG-QC2CSQ1               PIC X(7) VALUE 'QC2CSQ1'.   00036107
      *200808072-FIN                                                    00036207
000280** FPROB-01 ******************************************************00036302
000281** IPROB-01 ******************************************************00036402
      *201502025-INI                                                    00036508
          05 WSC-49                        PIC  X(02) VALUE '49'.       00036608
          05 WSC-0046                      PIC  X(04) VALUE '0046'.     00036724
OBS       05 WSC-FUNC-AUTORI               PIC  X(4)  VALUE '0123'.     00036812
          05 WSC-OK                        PIC  X(1)  VALUE '1'.        00036908
          05 WSC-NO-FACULTADO              PIC  X(1)  VALUE '2'.        00037008
          05 WSC-PROG-DEBE-PEDIR-AUT       PIC  X(1)  VALUE '3'.        00037108
          05 WSC-ENT-DATOS-ERRONEA         PIC  X(1)  VALUE '4'.        00037208
          05 WSC-ERR-RUTINA-DB2            PIC  X(1)  VALUE '5'.        00037308
          05 WSC-9-CEROS                   PIC  X(9)  VALUE ALL '0'.    00037409
          05 WSC-11-CEROS                  PIC  X(11) VALUE ALL '0'.    00037509
      *201502025-FIN                                                    00037609
      *201007116-INI                                                    00037709
          05 WSC-DEBE                      PIC  X(01) VALUE 'D'.        00037809
          05 WSC-HABER                     PIC  X(01) VALUE 'H'.        00037909
          05 WSC-IND-CAR-ABO               PIC  X(01) VALUE 'D'.        00038009
          05 WSC-I                         PIC  X(01) VALUE 'I'.        00038109
          05 WSC-N                         PIC  X(01) VALUE 'N'.        00038209
          05 WSC-09                        PIC  X(02) VALUE '09'.       00038309
          05 WSC-BG                        PIC  X(02) VALUE 'BG'.       00038409
          05 WSC-CG                        PIC  X(02) VALUE 'CG'.       00038509
          05 WSC-CO                        PIC  X(02) VALUE 'CO'.       00038609
          05 WSC-ORD                       PIC  X(03) VALUE 'ORD'.      00038709
          05 WSC-PEN                       PIC  X(03) VALUE 'PEN'.      00038809
          05 WSC-N00                       PIC  X(03) VALUE 'N00'.      00038909
          05 WSC-VAL                       PIC  X(03) VALUE 'VAL'.      00039009
          05 WSC-DES-CHEQUE                PIC  X(30) VALUE             00039109
                                       'VALORADOS CHEQUES DE GERENCIA'. 00039209
      *201007116-FIN                                                    00039309
000282                                                                  00039409
000283 01 W-VARIABLES.                                                  00039509
      *2007-10-126-INI                                                  00039609
          05 W-COMISION-OP          PIC S9(13)V99 COMP-3 VALUE ZEROS.   00039709
          05 W-IMPORTE-CARGO        PIC S9(13)V99 COMP-3 VALUE ZEROS.   00039809
          05 W-FECHA-OPER           PIC X(10) VALUE SPACES.             00039909
      *2007-10-126-FIN                                                  00040009
000285    05 W-NUEVO-ESTADO         PIC X(1).                           00040109
000286    05 W-EST-ANTE             PIC X(1).                           00040209
000287    05 W-TABLA                PIC X(8) VALUE SPACES.              00040309
          05 W-MIR-IMPORTE          PIC S9(13)V99 COMP-3 VALUE 0.       00040409
000287    05 W-REFERENCIA           PIC X(20) VALUE SPACES.             00040509
000287    05 W-VAR-COMISON.                                             00040609
000287       10 W-CGR-IMP-COMI      PIC 9(13)V9(2).                     00040709
000288    05 W-MODIFICACION         PIC X(12) VALUE SPACES.             00040809
0002      05 W-ERRORES.                                                 00040909
000291       10 W-NUMERO-ERROR      PIC X(8).                           00041009
0002         10 W-MENSAJE-ERROR     PIC X(20).                          00041109
      *200710126-INI                                                    00041209
          05 W-CLV-COMIS.                                               00041309
             10 W-CLV-COMIS-IND     PIC X(01).                          00041409
             10 W-CLV-COMIS-DIV     PIC X(01).                          00041509
             10 W-CLV-COMIS-TIP     PIC X(02).                          00041609
          05 W-COD-COMISION.                                            00041709
             10 W-COD-COMIS-TIPO    PIC X(01).                          00041809
             10 W-COD-COMIS-PLAZA   PIC X(03).                          00041909
             10 W-COD-COMIS-CAMREC  PIC X(01).                          00042009
             10 FILLER              PIC X(15).                          00042109
          05 WS-CAMARA.                                                 00042209
             10 WS-PLAZA-4.                                             00042309
                15 FILLER              PIC X(01).                       00042409
                15 WS-PLAZA            PIC X(03).                       00042509
             10 FILLER                 PIC X(05).                       00042609
      *200710126-FIN                                                    00042709
0002      05 W-ENTCTO.                                                  00042809
000295       10 W-ENTIDAD           PIC 9(4).                           00042909
000296       10 W-CENTRO            PIC 9(4).                           00043009
000297       10 W-DIGITO1           PIC 9(1).                           00043109
      *201502025-INI                                                    00043209
             10 W-CONTROL           PIC X(1).                           00043309
             10 W-NUMCAR            PIC 9(9).                           00043431
             10 W-PRIMERA-CARTA     PIC 9(9).                           00043531
             10 W-ULTIMA-CARTA      PIC 9(9).                           00043631
             10 W-NUMERO-CARTA      PIC 9(9).                           00043731
             10 W-NUMCLIEN          PIC X(8).                           00043831
             10 W-RAZON             PIC X(60).                          00043931
             10 W-CLVFUNC           PIC X(05) VALUE SPACES.             00044031
          05 W-NUMERO-CARTA-A       PIC X(12).                          00044131
          05 W-NUMERO-CARTA-N REDEFINES W-NUMERO-CARTA-A.               00044231
             10 W-NUMCAR-OFI        PIC 9(4).                           00044331
             10 W-NUMCAR-NRO        PIC 9(8).                           00044431
      *201502025-FIN                                                    00044531
000298    05 W-IMPORTE-AST          PIC --,---,---,---,--9.             00044631
000299    05 W-COMISION-CAR-CON     PIC S9(13)V99 COMP-3 VALUE ZEROS.   00044731
000301    05 W-LIMITE-AUT           PIC 9(8) VALUE ZEROES.              00044831
000301    05 W-LIMITE-AUT-9  REDEFINES  W-LIMITE-AUT                    00044931
000301                              PIC S9(13)V9(2) COMP-3.             00045031
000304    05 W-IMPEDI-SIG.                                              00045131
000305       10 W-IMPEDI-ENT-SIG    PIC *,***,***,***,**9-.             00045231
000306       10 W-IMPEDI-DEC-SIG REDEFINES W-IMPEDI-ENT-SIG             00045331
000307                              PIC ******,***,**9.99-.             00045431
000309    05 W-CCC-ESPERA.                                              00045531
000310       10 W-ENTIDAD-ESPERA    PIC X(04).                          00045631
000311       10 W-CENTRO-ESPERA     PIC X(04).                          00045731
000312       10 W-CUENTA-ESPERA     PIC X(04).                          00045831
000313                                                                  00045931
000314    05 W-CCC.                                                     00046031
000315       10 W-ENTIDAD-CCC       PIC X(04).                          00046131
000316       10 W-CENTRO-CCC        PIC X(04).                          00046231
000317       10 W-DIGITO1-CCC       PIC X(01).                          00046331
000318       10 W-DIGITO2-CCC       PIC X(01).                          00046431
000319       10 W-CUENTA-CCC        PIC X(10).                          00046531
000320                                                                  00046631
000321    05 W-MOD-CLAVE.                                               00046731
000322       10 W-MOD-ENTIDAD       PIC 9(04).                          00046831
000323       10 W-MOD-CENTRO-ALTA   PIC 9(04).                          00046931
000324       10 W-MOD-CUENTA        PIC 9(10).                          00047031
000325** IPROB-01 ******************************************************00047131
000327       10 FILLER              PIC X(01)     VALUE SPACES.         00047231
000329       10 W-MOD-CHEQUE        PIC Z(09).                          00047331
000331       10 FILLER              PIC X(12)  VALUE SPACES.            00047431
000332** FPROB-01 ******************************************************00047531
000334    05 W-CHEQUE-ENT.                                              00047631
000335** IPROB-01 ******************************************************00047731
000336*      10 W-CHEQUE            PIC 9(7).                           00047831
000337       10 W-CHEQUE            PIC 9(9).                           00047931
000338*      10 W-DIGCHEQ           PIC 9(1).                           00048031
000339                                                                  00048131
000340*   05 W-CHEQUE-C             PIC S9(7)  COMP-3.                  00048231
000341    05 W-CHEQUE-C             PIC S9(9)  COMP-3.                  00048331
000342    05 WS-CHEQUE-STP          PIC S9(8)  COMP-3                   00048431
000343                                                     VALUE ZEROS. 00048531
000344    05 WS-EDIT                PIC ZZZ,ZZZ,ZZZ.99.                 00048631
000345*   05 WS-EDIT-CHEQUE         PIC 99999999.                       00048731
000346    05 WS-EDIT-CHEQUE         PIC 999999999.                      00048831
000347    05 WS-IMPORTE-ABS         PIC 9(13)V9(2) COMP-3               00048931
000348                                                     VALUE ZEROS. 00049031
000349** FPROB-01 ******************************************************00049131
000350    05 WS-MARCA-STP           PIC X          VALUE SPACES.        00049231
000351    05 WS-CONTA-STP           PIC S9(5) COMP VALUE +0.            00049331
000352    05 WS-CONTA-TOT           PIC S9(5) COMP VALUE +0.            00049431
000353** IPROB-01 ******************************************************00049531
000354*   05 W-ESTADO               PIC X(10).                          00049631
000355    05 W-ESTADO               PIC X(20).                          00049731
000356** FPROB-01 ******************************************************00049831
000357                                                                  00049931
000358    05 W-AAAA-MM-DD.                                              00050031
000359       10 W-CC                PIC X(2).                           00050131
000360       10 W-AA                PIC X(2).                           00050231
000361       10 FILLER              PIC X(1).                           00050331
000362       10 W-MM                PIC X(2).                           00050431
000363       10 FILLER              PIC X(1).                           00050531
000364       10 W-DD                PIC X(2).                           00050631
000365                                                                  00050731
000366    05 W1-DD-MM-AA.                                               00050831
000367       10 W1-DD               PIC X(2).                           00050931
000368       10 FILLER              PIC X(1) VALUE '-'.                 00051031
000369       10 W1-MM               PIC X(2).                           00051131
000370       10 FILLER              PIC X(1) VALUE '-'.                 00051231
000371       10 W1-AA               PIC X(2).                           00051331
000372                                                                  00051431
000373    05 W-IMPX100              PIC S9(15).                         00051531
000374    05 W-IMPX100R   REDEFINES  W-IMPX100.                         00051631
000375       10 W-IMPX100-13        PIC S9(13).                         00051731
000376       10 W-IMPX100-2         PIC 9(2).                           00051831
000377                                                                  00051931
000378                                                                  00052031
000379    05 W-LONG-TS                      PIC S9(4) COMP VALUE +0.    00052131
000380                                                                  00052231
000381    05 W-TS.                                                      00052331
000382       10 W-DC                        PIC X(4) VALUE SPACES.      00052431
000383       10 W-SUFIJO-TS                 PIC X(4) VALUE SPACES.      00052531
000384                                                                  00052631
000385    05 W-LITERAL-TS.                                              00052731
000386       10 W-LIT-NOMBRE                PIC X(8)  VALUE SPACES.     00052831
000387       10 W-LIT-COPY                  PIC X(150) VALUE SPACES.    00052931
000388                                                                  00053031
000389    05 W-CONTENIDO-TS.                                            00053131
000390       10 W-NOMBRE-FORMATO            PIC X(8) VALUE SPACES.      00053231
000391       10 W-CONT-FORMATO              PIC X(550) VALUE SPACES.    00053331
000392                                                                  00053431
000393    05 W-ITEM                         PIC S9(4) COMP VALUE +0.    00053531
000394                                                                  00053631
000395    05 W-CAA-DATOS-APLIC.                                         00053731
000396       10 W-CAA-CHEQUE                PIC X(8) VALUE SPACES.      00053831
000397       10 FILLER                      PIC X(5) VALUE ' OPC:'.     00053931
000398       10 W-CAA-OPCION                PIC X(1).                   00054031
000399       10 FILLER                      PIC X(6) VALUE SPACES.      00054131
000400                                                                  00054231
000401    05 W-LIBRES                       PIC X(18) VALUE SPACES.     00054331
000402                                                                  00054431
000403    05 W-LIBRES-R  REDEFINES  W-LIBRES.                           00054531
000404       10 W-CORASU             PIC X(3).                          00054631
000405       10 W-CAJERO             PIC X(1).                          00054731
000406       10 W-ESTADO-ANT         PIC X(1).                          00054831
000407       10 W-IMPORTE-CONF       PIC X(8).                          00054931
000408       10 W-IMPORTE-CONF-9  REDEFINES W-IMPORTE-CONF              00055031
000409                               PIC S9(13)V9(2) COMP-3.            00055131
000410       10 FILLER               PIC X(5).                          00055231
000411                                                                  00055331
000412**********  IDENTIFICADOR DE FINAL DE WORKING STORAGE  ***********00055431
000413                                                                  00055531
000414 01 LT-FINAL-WS.                                                  00055631
000415    05 LT-FINAL-W                     PIC X(41)  VALUE            00055731
000416             '*** FINAL WORKING STORAGE  (BG2C7210) ***'.         00055831
000417                                                                  00055931
000418******************************************************************00056031
000419*                                                                *00056131
000420*                LINKAGE SECTION                                 *00056231
000421*                                                                *00056331
000422******************************************************************00056431
000423                                                                  00056531
000424 LINKAGE SECTION.                                                 00056631
000425                                                                  00056731
000426 01 DFHCOMMAREA.                                                  00056831
000427    COPY QGECCAA.                                                 00056931
000428 01 QGECCUA-01.                                                   00057031
000429    COPY QGECCUA.                                                 00057131
000430    COPY BGNC721.                                                 00057231
000431    COPY QGECSWAM.                                                00057331
000432                                                                  00057431
000433******************************************************************00057531
000434*                                                                *00057631
000435*                PROCEDURE DIVISION                              *00057731
000436*                                                                *00057831
000437******************************************************************00057931
000438                                                                  00058031
000439 PROCEDURE DIVISION.                                              00058131
000440                                                                  00058231
000441     PERFORM 100000-INICIO                                        00058331
000442                                                                  00058431
000443     PERFORM 200000-PROCESO                                       00058531
000444                                                                  00058631
000445     PERFORM 300000-FINAL.                                        00058731
000446                                                                  00058831
000447/                                                                 00058931
000448******************************************************************00059031
000449*                                                                *00059131
000450*                    100000-INICIO                               *00059231
000451*                                                                *00059331
000452*    EN ESTE PARRAFO SE DIRECCIONA LA PANTALLA DE ENTRADA, Y     *00059431
000453*    SE INICIALIZAN LAS VARIABLES DE LA COMMAREA CON LA ARQUI-   *00059531
000454*    TECTURA (CAA) CON LOS VALORES POR DEFECTO.                  *00059631
000455*                                                                *00059731
000456******************************************************************00059831
000457                                                                  00059931
000458 100000-INICIO.                                                   00060031
000459                                                                  00060131
000460     SET ADDRESS OF BGNC721         TO CAA-PTR-COPYIN             00060231
000461                                                                  00060331
000462     MOVE SPACES                    TO CAA-CODTRAN-SIG            00060431
000463** IPROB-01 ******************************************************00060531
000464*    MOVE SPACES                    TO MIR-PTR-CUAX               00060631
000465     SET ADDRESS OF QGECCUA-01      TO CAA-PTR-CUA                00060731
000466*    SET MIR-PTR-CUA                TO CAA-PTR-CUA                00060831
000467*    INITIALIZE                     BGECMIR                       00060931
000468** FPROB-01 ******************************************************00061031
000469     INITIALIZE                     W-MOD-CLAVE                   00061131
000470                                                                  00061231
000471     SET CORRECTO                   TO TRUE                       00061331
000472     SET CAA-88-ACCION-TERMINAL     TO TRUE                       00061431
000473     SET CAA-88-CONTABLE-NO         TO TRUE                       00061531
000474     SET CAA-88-TIOPER-CONSULTA     TO TRUE                       00061631
000475                                                                  00061731
000476     INSPECT N721-CHEQUE   REPLACING ALL LOW-VALUES BY ZEROS      00061831
000477     INSPECT N721-CHEQUE   REPLACING ALL SPACES     BY ZEROS      00061931
000478** IPROB-01 ******************************************************00062031
000479*    INSPECT N721-IMPORTE  REPLACING ALL LOW-VALUES BY ZEROS      00062131
000480*    INSPECT N721-IMPORTE  REPLACING ALL SPACES     BY ZEROS      00062231
000481*    INSPECT N721-IMPCOMI  REPLACING ALL LOW-VALUES BY ZEROS      00062331
000482*    INSPECT N721-IMPCOMI  REPLACING ALL SPACES     BY ZEROS      00062431
000483** FPROB-01 ******************************************************00062531
000484                                                                  00062631
000485     INITIALIZE                        QGECABC                    00062731
000486                                                                  00062831
000487     MOVE 'BG2C7210'                TO ABC-PROGRAMA.              00062931
000488                                                                  00063031
000489/                                                                 00063131
000490******************************************************************00063231
000491*                                                                *00063331
000492*                    200000-PROCESO                              *00063431
000493*                                                                *00063531
000494*  - VALIDAR LOS CAMPOS QUE NO VALIDE ARQUITECTURA               *00063631
000495*  - ACCEDER A LA TABLA DE CHEQUES Y A LA DE TALONARIOS, DEPEN-  *00063731
000496*    DIENDO DE LA OPCION, ESTADOS Y DE SI EL CHEQUE ESTA EN LA   *00063831
000497*    TABLA DE TALONARIOS O NO.                                   *00063931
000498*  - OBSERVAR EL CAMPO OPCION PARA MODIFICAR UNOS CAMPOS U OTROS *00064031
000499*                                                                *00064131
000500******************************************************************00064231
000501                                                                  00064331
000502 200000-PROCESO.                                                  00064431
000503** IPROB-01 ******************************************************00064531
000504     PERFORM 210000-COMPROBAR-CICS                                00064631
000505** FPROB-01 ******************************************************00064731
000506     PERFORM 210000-VALIDAR-ENTRADA                               00064831
      *201502025-INI                                                    00064931
           IF SI-ES-CARTA                                               00065031
              PERFORM 215000-PROCESO-CARTAS                             00065131
           ELSE                                                         00065231
      *201502025-FIN                                                    00065331
000507                                                                  00065431
000508     IF CORRECTO                                                  00065531
000509        EVALUATE N721-OPCION                                      00065631
000510           WHEN '1'                                               00065731
000511                PERFORM 220000-OPCION-1                           00065831
000512           WHEN '2'                                               00065931
000513                PERFORM 230000-OPCION-2                           00066031
000514           WHEN '3'                                               00066131
000515                PERFORM 240000-OPCION-3                           00066231
000516           WHEN '4'                                               00066331
000517                PERFORM 250000-OPCION-4                           00066431
000518** IPROB-01 ******************************************************00066531
000519           WHEN '5'                                               00066631
000520*               PERFORM 260000-OPCION-5                           00066731
000521*          WHEN '6'                                               00066831
000522                PERFORM 270000-OPCION-6                           00066931
000523** IPROB-01 ******************************************************00067031
000524*          WHEN '7'                                               00067131
000525*               PERFORM 280000-OPCION-7                           00067231
000526*          WHEN '8'                                               00067331
000527*               PERFORM 290000-OPCION-8                           00067431
000528           WHEN OTHER                                             00067531
000529                MOVE 'BQE0003'           TO CAA-COD-ERROR         00067631
000530                MOVE 'OPCION '           TO CAA-VAR1-ERROR        00067731
000531*               MOVE 'ENTRE 1 Y 8'       TO CAA-VAR2-ERROR        00067831
000532                MOVE 'ENTRE 1 Y 5'       TO CAA-VAR2-ERROR        00067931
000533                SET NO-CORRECTO          TO TRUE                  00068031
000534        END-EVALUATE                                              00068131
      *201502025-INI                                                    00068231
           END-IF                                                       00068331
      *201502025-FIN                                                    00068431
000535     END-IF.                                                      00068531
000536** FPROB-01 ******************************************************00068631
000537*                                                                 00068731
000538/                                                                 00068831
           IF CORRECTO AND CAA-COD-ERROR = SPACES                       00068931
              EXEC CICS                                                 00069031
                 SYNCPOINT                                              00069131
              END-EXEC                                                  00069231
              IF EIBRESP NOT EQUAL DFHRESP(NORMAL)                      00069331
                 PERFORM 999999-ERROR-CICS                              00069431
              END-IF                                                    00069531
           END-IF                                                       00069631
           .                                                            00069731
      *201502025-INI                                                    00069831
      ******************************************************************00069931
      *                                                                *00070031
      *                    215000-PROCESO-CARTAS                       *00070131
      *                                                                *00070231
      ******************************************************************00070331
       215000-PROCESO-CARTAS.                                           00070431
                                                                        00070531
           IF CORRECTO                                                  00070631
              EVALUATE N721-OPCION                                      00070731
                 WHEN '2'                                               00070831
                      CONTINUE                                          00070931
                 WHEN OTHER                                             00071031
                      MOVE 'BQE0094'              TO CAA-COD-ERROR      00071131
                      MOVE 'PARA CARTAS SOLO SE ' TO CAA-VAR1-ERROR     00071231
                      MOVE 'ACEPTA OPCION 2'      TO CAA-VAR2-ERROR     00071331
                      SET NO-CORRECTO             TO TRUE               00071431
              END-EVALUATE                                              00071531
           END-IF.                                                      00071631
      *                                                                 00071731
           IF CORRECTO                                                  00071831
              IF N721-NUMRUC(1:11)  NOT NUMERIC OR                      00071931
                 N721-NUMRUC(1:11) EQUAL WSC-11-CEROS                   00072031
                 MOVE 'BQE0094'                    TO CAA-COD-ERROR     00072131
                 MOVE 'INGRESAR UN NUMERO  '       TO CAA-VAR1-ERROR    00072231
                 MOVE 'DE RUC VALIDO       '       TO CAA-VAR2-ERROR    00072331
                 SET NO-CORRECTO                   TO TRUE              00072431
              END-IF                                                    00072531
           END-IF                                                       00072631
      *                                                                 00072708
           IF CORRECTO                                                  00072808
              IF N721-PRIMCAR EQUAL SPACES OR LOW-VALUES OR WSC-9-CEROS 00072908
                 MOVE 'BQE0094'                    TO CAA-COD-ERROR     00073008
                 MOVE 'INGRESAR PRIMERA    '       TO CAA-VAR1-ERROR    00073108
                 MOVE 'CARTA A ANULAR      '       TO CAA-VAR2-ERROR    00073208
                 SET NO-CORRECTO                   TO TRUE              00073308
              END-IF                                                    00073408
           END-IF                                                       00073508
      *                                                                 00073608
           IF CORRECTO                                                  00073708
              IF N721-ULTICAR EQUAL SPACES OR LOW-VALUES OR WSC-9-CEROS 00073808
                 MOVE 'BQE0094'                    TO CAA-COD-ERROR     00073908
                 MOVE 'INGRESAR ULTIMA     '       TO CAA-VAR1-ERROR    00074008
                 MOVE 'CARTA A ANULAR      '       TO CAA-VAR2-ERROR    00074108
                 SET NO-CORRECTO                   TO TRUE              00074208
              END-IF                                                    00074308
           END-IF                                                       00074408
      *                                                                 00074508
           IF CORRECTO                                                  00074631
              PERFORM 230000-NUMERO-CLIENTE                             00074731
           END-IF                                                       00074831
      *                                                                 00074908
           IF CORRECTO                                                  00075008
              PERFORM 230000-ANULAR-CARTA                               00075108
           END-IF.                                                      00075208
      *                                                                 00075308
      *201502025-FIN                                                    00075408
000539******************************************************************00075508
000540*                                                                *00075608
000541*                    210000-VALIDAR-ENTRADA                      *00075708
000542*                                                                *00075808
000543*   - VALIDAR LOS CAMPOS QUE NO VALIDE ARQUITECTURA:             *00075908
000544*                                                                *00076008
000545*       -  CUENTA EXISTENTE EN LA MAESTRA                        *00076108
000546*                                                                *00076208
000547******************************************************************00076308
000548                                                                  00076408
000549 210000-VALIDAR-ENTRADA.                                          00076508
000550                                                                  00076608
000551     MOVE N721-CCC                        TO W-CCC                00076708
000552                                                                  00076808
000553     MOVE W-ENTIDAD-CCC                TO TLN-ENTIDAD             00076908
000554     MOVE W-CENTRO-CCC                 TO TLN-CENTRO-ALTA         00077008
000555     MOVE W-CUENTA-CCC                 TO TLN-CUENTA              00077108
000556                                                                  00077208
000557     EXEC SQL                                                     00077308
000558        SELECT  MAE_ENTIDAD         ,  MAE_CENTRO_ALTA ,          00077408
000559                MAE_CUENTA          ,  MAE_SUBPRODU    ,          00077508
      *201502025-INI                                                    00077608
                      MAE_PRODUCTO        ,                             00077708
      *201502025-FIN                                                    00077808
000559                MAE_DIGICCC1        ,  MAE_DIGICCC2    ,          00077908
000560                MAE_ENTIDAD_CONTAB  ,  MAE_CENTRO_CONTAB,         00078008
000560                MAE_DIVISA,                                       00078108
000560*2007-10-126-INI                                                  00078208
000560                MAE_SALDO_DISPUE                                  00078308
000560*2007-10-126-FIN                                                  00078408
000561          INTO :MAE-ENTIDAD         , :MAE-CENTRO-ALTA,           00078508
000562               :MAE-CUENTA          , :MAE-SUBPRODU,              00078608
      *201502025-INI                                                    00078708
                     :MAE-PRODUCTO        ,                             00078808
      *201502025-FIN                                                    00078908
000559               :MAE-DIGICCC1        , :MAE-DIGICCC2    ,          00079008
000563               :MAE-ENTIDAD-CONTAB  , :MAE-CENTRO-CONTAB,         00079108
000563               :MAE-DIVISA,                                       00079208
000560*2007-10-126-INI                                                  00079308
000563               :MAE-SALDO-DISPUE                                  00079408
000560*2007-10-126-FIN                                                  00079508
000564          FROM  BGDTMAE                                           00079608
000565         WHERE  MAE_ENTIDAD     = :TLN-ENTIDAD       AND          00079708
000566                MAE_CENTRO_ALTA = :TLN-CENTRO-ALTA   AND          00079808
000567                MAE_CUENTA      = :TLN-CUENTA                     00079908
000568     END-EXEC                                                     00080008
000569                                                                  00080108
000570     EVALUATE SQLCODE                                             00080208
000571        WHEN ZEROS                                                00080308
000572**AMP        IF MAE-ENTIDAD-CONTAB   NOT EQUAL  CAA-ENTIDAD   OR  00080408
000573**AMP           MAE-CENTRO-CONTAB    NOT EQUAL  CAA-CENTRO-CONT   00080508
000574**AMP            SET NO-CORRECTO           TO  TRUE               00080608
000575**AMP            MOVE 'BGE0746'            TO  CAA-COD-ERROR      00080708
000576**AMP        ELSE                                                 00080808
000577                MOVE N721-CHEQUE           TO  WS-CHEQUE-STP      00080908
000578                MOVE N721-CHEQUE           TO  W-CHEQUE-ENT       00081008
000579                MOVE W-CHEQUE              TO  W-CHEQUE-C         00081108
000580                                                                  00081208
000581** IPROB-01 ******************************************************00081308
000582*               IF N721-OPCION   EQUAL   '7'   OR                 00081408
000583*                  N721-OPCION   EQUAL   '8'                      00081508
000584*                   IF N721-IMPORTE  EQUAL   ZEROS                00081608
000585*                      MOVE 'BQE0064'       TO  CAA-COD-ERROR     00081708
000586*                      MOVE '7 Y 8'         TO  CAA-VAR1-ERROR    00081808
000587*                      SET NO-CORRECTO      TO  TRUE              00081908
000588*                   END-IF                                        00082008
000589*                                                                 00082108
000590*               ELSE                                              00082208
000591*                   IF N721-CHEQUE   EQUAL   ZEROS                00082308
000592*                      MOVE 'BQE0002'       TO  CAA-COD-ERROR     00082408
000593*                      SET NO-CORRECTO      TO  TRUE              00082508
000594*                   END-IF                                        00082608
000595*               END-IF                                            00082708
000596** FPROB-01 ******************************************************00082808
000597**AMP        END-IF                                               00082908
      *201502025-INI                                                    00083008
                   IF MAE-PRODUCTO    = WSC-49   AND                    00083108
                      MAE-SUBPRODU    = WSC-0046                        00083223
                      SET SI-ES-CARTA            TO TRUE                00083323
                   ELSE                                                 00083423
                      SET NO-ES-CARTA            TO TRUE                00083523
                   END-IF                                               00083623
      *201502025-FIN                                                    00083723
000598        WHEN +100                                                 00083823
000599             SET NO-CORRECTO               TO  TRUE               00083923
000600             MOVE 'BGE0002'                TO  CAA-COD-ERROR      00084023
000601             MOVE 'CUENTA'                 TO  CAA-VAR1-ERROR     00084123
000602        WHEN OTHER                                                00084223
000603             MOVE 'BGDTMAE'                TO  ABC-OBJETO-ERROR   00084323
000604             PERFORM 999998-ERROR-DB2                             00084423
000605     END-EVALUATE.                                                00084523
000606                                                                  00084623
000607** IPROB-01 ******************************************************00084723
000608*                                                                 00084823
000609*    IF (N721-OPCION = '7' OR                                     00084923
000610*        N721-OPCION = '8') AND                                   00085023
000611*       (N721-INDCOMI EQUAL 'N' OR                                00085123
000612*       (N721-IMPCOMI NUMERIC AND                                 00085223
000613*        N721-IMPCOMI GREATER ZEROS))                             00085323
000614*        MOVE '0209'                     TO W000-CDTABLA          00085423
000615*        MOVE CAA-ENTIDAD                TO W000-STBANCO          00085523
000616*        MOVE 'E'                        TO W000-TCCIDIOM         00085623
000617*        MOVE '213000'                   TO W000-CLAVTG           00085723
000618*        MOVE 1                          TO W000-NUCLAVE          00085823
000619*                                                                 00085923
000620*        EXEC CICS                                                00086023
000621*           LINK PROGRAM ('TC2C1000')                             00086123
000622*           COMMAREA (TCWC0000)                                   00086223
000623*        END-EXEC                                                 00086323
000624*                                                                 00086423
000625*        EVALUATE W000-CDRETORN                                   00086523
000626*          WHEN '00'                                              00086623
000627*             MOVE W000-CONTOCUR        TO T209-DATOS             00086723
000628*             MOVE T209-IMPCOMI         TO W-COMISION-CAR-CON     00086823
000629*             MOVE T209-CCC-DESG        TO W-CCC-ESPERA           00086923
000630*             IF N721-IMPCOMI LESS W-COMISION-CAR-CON             00087023
000631*                PERFORM 940000-SEGURIDAD                         00087123
000632*                IF NO-AUTORIZADO                                 00087223
000633*                   MOVE 'BGE1128'        TO CAA-COD-ERROR        00087323
000634*                   SET NO-CORRECTO       TO TRUE                 00087423
000635*                END-IF                                           00087523
000636*             END-IF                                              00087623
000637*          WHEN '10'                                              00087723
000638*             MOVE 'BGE0002'            TO CAA-COD-ERROR          00087823
000639*             MOVE 'COD.COMISION'       TO CAA-VAR1-ERROR         00087923
000640*             SET NO-CORRECTO           TO TRUE                   00088023
000641*          WHEN '20'                                              00088123
000642*          WHEN '30'                                              00088223
000643*          WHEN '40'                                              00088323
000644*          WHEN '50'                                              00088423
000645*          WHEN '60'                                              00088523
000646*          WHEN '70'                                              00088623
000647*             MOVE 'BGE0625'            TO CAA-COD-ERROR          00088723
000648*             MOVE 'TC2C1000'           TO CAA-VAR1-ERROR         00088823
000649*             STRING 'RC: ' W000-CDRETORN                         00088923
000650*                DELIMITED BY SIZE                                00089023
000651*                INTO CAA-VAR2-ERROR                              00089123
000652*                SET NO-CORRECTO        TO TRUE                   00089223
000653*          WHEN '80'                                              00089323
000654*             MOVE W000-SQLCODE         TO SQLCODE                00089423
000655*             MOVE W000-SQLERRM         TO SQLERRM                00089523
000656*             MOVE W000-TABLENAME       TO ABC-OBJETO-ERROR       00089623
000657*             MOVE 'LINK TC2C1000'      TO ABC-REFERENCIA         00089723
000658*             PERFORM 999998-ERROR-DB2                            00089823
000659*          WHEN '99'                                              00089923
000660*             MOVE W000-EIBRCODE        TO EIBRCODE               00090023
000661*             MOVE W000-EIBFN           TO EIBFN                  00090123
000662*             MOVE W000-EIBRSRCE        TO EIBRSRCE               00090223
000663*             MOVE 'TC2C1000'           TO ABC-OBJETO-ERROR       00090323
000664*             PERFORM 999999-ERROR-CICS                           00090423
000665*          WHEN OTHER                                             00090523
000666*             MOVE 'BGE1092'            TO CAA-COD-ERROR          00090623
000667*             PERFORM 999999-ERROR-CICS                           00090723
000668*       END-EVALUATE                                              00090823
000669*    END-IF.                                                      00090923
000670*                                                                 00091023
000671******************************************************************00091123
000672*                                                                *00091223
000673*                   940000-SEGURIDAD                             *00091323
000674*                                                                *00091423
000675*    LLAMADA AL MODULO DE SEGURIDAD DE ARQUITECTURA CON LA FUN-  *00091523
000676*    CION WS-RECURSO.                                            *00091623
000677*                                                                *00091723
000678******************************************************************00091823
000679*                                                                 00091923
000680*940000-SEGURIDAD.                                                00092023
000681*                                                                 00092123
000682*    INITIALIZE QGECSEG                                           00092223
000683*                                                                 00092323
000684*    MOVE 'BGCOM1'                   TO SEG-REC-FICTICIO          00092423
000685*                                                                 00092523
000686*    EXEC CICS                                                    00092623
000687*       LINK PROGRAM ('QG1CSEG')                                  00092723
000688*       COMMAREA (QGECSEG)                                        00092823
000689*    END-EXEC                                                     00092923
000690*                                                                 00093023
000691*    IF EIBRESP NOT EQUAL DFHRESP(NORMAL)                         00093123
000692*       MOVE 'LINK QG1CSEG'          TO ABC-REFERENCIA            00093223
000693*       PERFORM 999999-ERROR-CICS                                 00093323
000694*    END-IF                                                       00093423
000695*                                                                 00093523
000696*    IF SEG-IND-AUTORIZA EQUAL 'N'                                00093623
000697*       SET NO-AUTORIZADO            TO TRUE                      00093723
000698*    END-IF.                                                      00093823
000699*                                                                 00093923
000700** FPROB-01 ******************************************************00094023
000701******************************************************************00094123
000702*                                                                *00094223
000703*               220000--PCION-1                                  *00094323
000704*                                                                *00094423
000705* - MARCAR UN CHEQUE COMO PERDIDO.SI EL CHEQUE NO ESTA EN LA TA- *00094523
000706* BLA DE CHEQUES Y PERTENECE A UN TALONARIO ENTREGADO A CLIENTE  *00094623
000707* SE AüADE UNA FILA A LA TABLA DE CHEQUES.                       *00094723
000708* - SOLO CAMBIARAN AQUELLOS CHEQUES QUE ESTEN DISPONIBLES O RE-  *00094823
000709* GISTRADOS/CONFORMADOS PENDIENTES DE EMPAREJAR.                 *00094923
000710******************************************************************00095023
000711** IPROB-01 ******************************************************00095123
000712*                                                                 00095223
000713*220000-OPCION-1.                                                 00095323
000714*                                                                 00095423
000715*    PERFORM 221000-ACCEDE-BQDTTLN                                00095523
000716*                                                                 00095623
000717*    IF CORRECTO                                                  00095723
000718*       COMPUTE A-CONT = W-CHEQUE-C - TLN-PRIM-CHEQUE + 1         00095823
000719*       MOVE TLN-ESTADO-CHEQUES        TO TLNR-ESTADO-CHEQUES     00095923
000720*       EVALUATE TRUE                                             00096023
000721*          WHEN TLN-88-DISPONIBLE(A-CONT)                         00096123
000722*               MOVE '2'                  TO TLNR-ESTADO(A-CONT)  00096223
000723*               MOVE 'BQA0002'            TO W-NUMERO-ERROR       00096323
000724*               MOVE 'PERDIDO'            TO W-MENSAJE-ERROR      00096423
000725*                                            W-ESTADO             00096523
000726*               PERFORM 222000-UPDATE-FILA                        00096623
000727*               PERFORM 223000-GRABA-VALI                         00096723
000728*          WHEN TLN-88-CONF-PENDI(A-CONT)                         00096823
000729*          WHEN TLN-88-REGI-PENDI(A-CONT)                         00096923
000730*          WHEN TLN-88-PAG-PAR-OFI(A-CONT)                        00097023
000731*          WHEN TLN-88-PAG-PAR-CPD(A-CONT)                        00097123
000732*               MOVE '2'                  TO TLNR-ESTADO(A-CONT)  00097223
000733*               MOVE 'BQA0002'            TO W-NUMERO-ERROR       00097323
000734*               MOVE 'PERDIDO'            TO W-MENSAJE-ERROR      00097423
000735*                                            W-ESTADO             00097523
000736*               PERFORM 224000-ACCEDE-BQDTCHQ                     00097623
000737*               IF CORRECTO                                       00097723
000738*                  PERFORM 222000-UPDATE-FILA                     00097823
000739*                  PERFORM 223000-GRABA-VALI                      00097923
000740*               END-IF                                            00098023
000741*          WHEN OTHER                                             00098123
000742*               SET NO-CORRECTO           TO TRUE                 00098223
000743*               MOVE 'BQE0014'            TO CAA-COD-ERROR        00098323
000744*               MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR       00098423
000745*       END-EVALUATE                                              00098523
000746*    END-IF.                                                      00098623
      *---------------*                                                 00098740
000747 220000-OPCION-1.                                                 00098840
      *---------------*                                                 00098940
000748      PERFORM 224000-ACCEDE-BQDTCHQ                               00099040
000749      EVALUATE SQLCODE                                            00099140
000750         WHEN ZEROS                                               00099240
000751             IF CHQR-ESTADO-CHEQUE = CON-DISPONIBLE OR            00099340
000752                CHQR-ESTADO-CHEQUE = CON-REGI-PENDI OR            00099440
000753                CHQR-ESTADO-CHEQUE = CON-CONF-PENDI               00099540
000754                                                                  00099640
000755                MOVE CON-PERDIDO          TO W-NUEVO-ESTADO       00099740
000756                MOVE 'BQA0002'            TO W-NUMERO-ERROR       00099840
000757                MOVE 'PERDIDO'            TO W-MENSAJE-ERROR      00099940
000758                                             W-ESTADO             00100040
000759                PERFORM 224100-UPDATE-BQDTCHQ                     00100140
000760                MOVE 'MODIFICACION'       TO W-MODIFICACION       00100240
000761                PERFORM 222000-UPDATE-FILA                        00100340
000762*               PERFORM 223000-GRABA-VALI                         00100440
000763             ELSE                                                 00100540
000764                SET NO-CORRECTO           TO TRUE                 00100640
000765                MOVE 'BQE0014'            TO CAA-COD-ERROR        00100740
000766                MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR       00100840
000767             END-IF                                               00100940
000768         WHEN +100                                                00101040
000769             PERFORM 221000-ACCEDE-BQDTTLN                        00101140
000770             EVALUATE SQLCODE                                     00101240
000771                 WHEN ZEROS                                       00101340
000772                     IF TLNR-EST-TALONARIO = CON-ENTRE-CLIENTE    00101440
000773                        MOVE CON-PERDIDO       TO W-NUEVO-ESTADO  00101540
000774                        MOVE CON-DISPONIBLE    TO W-EST-ANTE      00101640
000775                        MOVE 'BQA0002'         TO W-NUMERO-ERROR  00101740
000776                        MOVE 'PERDIDO'         TO W-MENSAJE-ERROR 00101840
000777                                                  W-ESTADO        00101940
000778                        PERFORM 225000-INSERT-BQDTCHQ             00102040
000779                        MOVE 'INSERCION'       TO W-MODIFICACION  00102140
000780                        PERFORM 222000-UPDATE-FILA                00102240
000781*                       PERFORM 223000-GRABA-VALI                 00102340
000782                     ELSE                                         00102440
000783                     SET NO-CORRECTO           TO TRUE            00102540
000784                     MOVE 'BQE0014'            TO CAA-COD-ERROR   00102640
000785                     MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR  00102740
000786                     END-IF                                       00102840
000787                 WHEN +100                                        00102940
000788                     SET NO-CORRECTO TO TRUE                      00103040
000789                     MOVE 'BQE0016'            TO CAA-COD-ERROR   00103140
000790                 WHEN OTHER                                       00103240
000791                     MOVE 'BQDTTLN'            TO ABC-OBJETO-ERROR00103340
000792                     PERFORM 999998-ERROR-DB2                     00103440
000793             END-EVALUATE                                         00103540
000794         WHEN OTHER                                               00103640
000795            MOVE 'SELECT BQDTCHQ'              TO ABC-REFERENCIA  00103740
000796            MOVE 'BQDTCHQ'                     TO ABC-OBJETO-ERROR00103840
000797            PERFORM 999998-ERROR-DB2                              00103940
000798      END-EVALUATE.                                               00104040
000799                                                                  00104140
000800                                                                  00104240
000801/                                                                 00104340
000802******************************************************************00104440
000803*                                                                *00104540
000804*               221000-ACCEDE-BQDTTLN                            *00104640
000805*                                                                *00104740
000806* - SE ACCEDE A LA TABLA DE TALONARIOS PARA RECUPERAR UN TALON   *00104840
000807*   DE UNA CUENTA. ASI MISMO, SE RECOGE EL TIMESTAMP PARA LA     *00104940
000808*   MODIFICACION.                                                *00105040
000809*                                                                *00105140
000810******************************************************************00105240
000811*                                                                 00105340
000812 221000-ACCEDE-BQDTTLN.                                           00105440
000813** IPROB-01 ******************************************************00105540
000814*    EXEC SQL                                                     00105640
000815*       DECLARE CURTLN CURSOR FOR                                 00105740
000816*          SELECT TLN_PRIM_CHEQUE    , TLN_NUME_CHEQUES ,         00105840
000817*                 TLN_ESTADO_CHEQUES , TLN_TIMEST_TLN,            00105940
000818*            FROM BQDTTLN                                         00106040
000819*              WHERE TLN_ENTIDAD      = :TLN-ENTIDAD              00106140
000820*                AND TLN_CENTRO_ALTA  = :TLN-CENTRO-ALTA          00106240
000821*                AND TLN_CUENTA       = :TLN-CUENTA               00106340
000822*                AND TLN_PRIM_CHEQUE <= :W-CHEQUE-C               00106440
000823*                AND TLN_ULTI_CHEQUE >= :W-CHEQUE-C               00106540
000824*    END-EXEC                                                     00106640
000825*    EXEC SQL                                                     00106740
000826*       OPEN CURTLN                                               00106840
000827*    END-EXEC                                                     00106940
000828*    IF SQLCODE EQUAL ZEROS                                       00107040
000829*       EXEC SQL                                                  00107140
000830*          FETCH CURTLN INTO                                      00107240
000831*              :TLN-PRIM-CHEQUE    , :TLN-NUME-CHEQUES  ,         00107340
000832*              :TLN-ESTADO-CHEQUES , :TLN-TIMEST-TLN              00107440
000833*       END-EXEC                                                  00107540
000835                                                                  00107640
000836     EXEC SQL                                                     00107740
000838           SELECT TLN_PRIM_CHEQUE    , TLN_NUME_CHEQUES ,         00107840
000839*                 TLN_ESTADO_CHEQUES , TLN_TIMEST_TLN,            00107940
000840                  TLN_TIMEST_TLN, TLN_EST_TALONARIO,              00108040
      *20220917-INI                                                     00108143
                        TLN_CLASE_TALONA, TLN_NUM_CHE_DISP              00108243
      *                 TLN_CLASE_TALONA                                00108343
      *20220917-FIN                                                     00108443
000842             INTO :TLNR-PRIM-CHEQUE   ,:TLNR-NUME-CHEQUES,        00108540
000843*                 :TLNR-ESTADO-CHEQUES,:TLNR-TIMEST-TLN           00108640
000844                  :TLNR-TIMEST-TLN, :TLNR-EST-TALONARIO,          00108740
      *20220917-INI                                                     00108843
                        :TLNR-CLASE-TALONA, :TLNR-NUM-CHE-DISP          00108943
      *                 :TLNR-CLASE-TALONA                              00109043
      *20220917-FIN                                                     00109143
000846             FROM BQDTTLN                                         00109240
000847               WHERE TLN_ENTIDAD      = :W-ENTIDAD-CCC            00109340
000848                 AND TLN_CENTRO_ALTA  = :W-CENTRO-CCC             00109440
000849                 AND TLN_CUENTA       = :W-CUENTA-CCC             00109540
000850                 AND TLN_PRIM_CHEQUE <= :W-CHEQUE-C               00109640
000851                 AND TLN_ULTI_CHEQUE >= :W-CHEQUE-C               00109740
000852     END-EXEC.                                                    00109840
000853*       EVALUATE SQLCODE                                          00109940
000854*          WHEN ZEROS                                             00110040
000855*             EXEC SQL                                            00110140
000856*             CLOSE CURTLN                                        00110240
000857*             END-EXEC                                            00110340
000858*          WHEN +100                                              00110440
000859*             MOVE 'BQE0001'                TO CAA-COD-ERROR      00110540
000860*             SET NO-CORRECTO               TO TRUE               00110640
000861*          WHEN OTHER                                             00110740
000862*             MOVE 'BQDTTLN'                TO ABC-OBJETO-ERROR   00110840
000863*             PERFORM 999998-ERROR-DB2                            00110940
000864*       END-EVALUATE                                              00111040
000865*    ELSE                                                         00111140
000866*       MOVE 'BQDTTLN'                      TO ABC-OBJETO-ERROR   00111240
000867*       PERFORM 999998-ERROR-DB2                                  00111340
000868*    END-IF.                                                      00111440
000869** FPROB-01 ******************************************************00111540
000870/                                                                 00111640
000871******************************************************************00111740
000872*                                                                *00111840
000873*                    222000-UPDATE-FILA                          *00111940
000874*                                                                *00112040
000875*   - SE ACTUALIZA UNA FILA DE LA TABLA DE TALONARIOS, Y SE      *00112140
000876*     INSERTA UNA FILA EN LA TABLA DE MODIFICACIONES DE USUARIO. *00112240
000877*                                                                *00112340
000878******************************************************************00112440
000879*                                                                 00112540
000880 222000-UPDATE-FILA.                                              00112640
000881** IPROB-01 ******************************************************00112740
000882*    PERFORM 222100-UPDATE-BQDTTLN                                00112840
000883** FPROB-01 ******************************************************00112940
000884     IF CORRECTO                                                  00113040
000885        SET CAA-88-TIOPER-MODIF          TO TRUE                  00113140
000886        MOVE CAA-ENTIDAD                 TO MOD-ENTIDAD-UMO       00113240
000887        MOVE CAA-CENTRO-CONT             TO MOD-CENTRO-UMO        00113340
000888        MOVE CAA-USERID                  TO MOD-USERID-UMO        00113440
      *200310078-INI                                                    00113540
000889*       MOVE CAA-NETNAME-CONT            TO MOD-NETNAME-UMO       00113640
              MOVE CAA-TERMINAL-CONT           TO MOD-NETNAME-UMO       00113740
      *200310078-FIN                                                    00113840
000890** IPROB-01 ******************************************************00113940
000891*       MOVE 'BQDTTLN'                   TO MOD-TABLA             00114040
000892*       MOVE TLN-ENTIDAD                 TO W-MOD-ENTIDAD         00114140
000893*       MOVE TLN-CENTRO-ALTA             TO W-MOD-CENTRO-ALTA     00114240
000894*       MOVE TLN-CUENTA                  TO W-MOD-CUENTA          00114340
000895*       MOVE W-CHEQUE-C                  TO W-MOD-CHEQUE          00114440
000896*       MOVE W-MOD-CLAVE                 TO MOD-CLAVE             00114540
000897*       MOVE 'MODIFICACION'              TO MOD-REFEREN           00114640
000898*       MOVE 'TLN-ESTADO-CHEQUE'         TO MOD-NOMBRE-CAMPO      00114740
000899*       MOVE TLN-ESTADO-CHEQUES          TO MOD-VALOR-ANT         00114840
000900*       MOVE TLNR-ESTADO-CHEQUES         TO MOD-VALOR-ACT         00114940
000901        MOVE 'BQDTCHQ'                   TO MOD-TABLA             00115040
000902        MOVE W-ENTIDAD-CCC               TO W-MOD-ENTIDAD         00115140
000903        MOVE W-CENTRO-CCC                TO W-MOD-CENTRO-ALTA     00115240
000904        MOVE W-CUENTA-CCC                TO W-MOD-CUENTA          00115340
000905        MOVE W-CHEQUE-C                  TO W-MOD-CHEQUE          00115440
000906        MOVE SPACES                      TO MOD-CLAVE             00115540
000907        MOVE W-MOD-CLAVE                 TO MOD-CLAVE             00115640
000908        MOVE W-MODIFICACION              TO MOD-REFEREN           00115740
000909        MOVE 'CHQ-ESTADO-CHEQUE'         TO MOD-NOMBRE-CAMPO      00115840
000910        MOVE CHQR-ESTADO-ANTERI          TO MOD-VALOR-ANT         00115940
000911        MOVE CHQR-ESTADO-CHEQUE          TO MOD-VALOR-ACT         00116040
000912** FPROB-01 ******************************************************00116140
000913                                                                  00116240
      *201502025-INI                                                    00116340
              IF SI-ES-CARTA                                            00116440
                 MOVE 'BQDTTLN'               TO MOD-TABLA              00116540
                 MOVE 'TLN-ESTADO-CARTAS '    TO MOD-NOMBRE-CAMPO       00116640
                 MOVE W-EST-ANTE              TO MOD-VALOR-ANT          00116740
                 MOVE CDIR-ESTADO-ACT         TO MOD-VALOR-ACT          00116840
              END-IF                                                    00116940
      *201502025-FIN                                                    00117040
000914        PERFORM 222200-INSERT-BGDTMOD                             00117140
000915                                                                  00117240
000916        MOVE W-NUMERO-ERROR              TO CAA-COD-AVISO1        00117340
000917        MOVE 'CHEQUE'                    TO CAA-VAR1-AVISO1       00117440
000918        MOVE W-MENSAJE-ERROR             TO CAA-VAR2-AVISO1       00117540
      *201502025-INI                                                    00117640
              IF SI-ES-CARTA                                            00117740
      *          MOVE 'CARTA DE INSTRUCCION'   TO CAA-VAR1-AVISO1       00117840
                 MOVE W-NUMERO-ERROR           TO CAA-COD-AVISO1        00117940
                 IF W-NUMERO-ERROR = 'BQA0018'                          00118040
                    MOVE SPACES                TO CAA-VAR1-AVISO1       00118140
                    MOVE SPACES                TO CAA-VAR2-AVISO1       00118240
                 ELSE                                                   00118340
                    MOVE 'CARTA '              TO CAA-VAR1-AVISO1       00118440
                    MOVE W-MENSAJE-ERROR       TO CAA-VAR2-AVISO1       00118540
                 END-IF                                                 00118640
              END-IF                                                    00118740
      *201502025-FIN                                                    00118840
000919     END-IF.                                                      00118940
000920** IPROB-01 ******************************************************00119040
000921/                                                                 00119140
000922******************************************************************00119240
000923*                                                                *00119340
000924*                    222100-UPDATE-BQDTTLN                       *00119440
000925*                                                                *00119540
000926*   - ACTUALIZA UNA FILA EN LA TABLA DE TALONARIOS.              *00119640
000927*                                                                *00119740
000928*                                                                *00119840
000929******************************************************************00119940
000930*                                                                 00120040
000931*222100-UPDATE-BQDTTLN.                                           00120140
000932*                                                                 00120240
000933*    MOVE CAA-ENTIDAD                  TO TLNR-ENTIDAD-TLN        00120340
000934*    MOVE CAA-CENTRO-CONT              TO TLNR-CENTRO-TLN         00120440
000935*    MOVE CAA-USERID                   TO TLNR-USERID-TLN         00120540
000936*    MOVE CAA-NETNAME-CONT             TO TLNR-NETNAME-TLN        00120640
000937*                                                                 00120740
000938*    EXEC SQL                                                     00120840
000939*       UPDATE BQDTTLN                                            00120940
000940*          SET   TLN_ESTADO_CHEQUES  = :TLNR-ESTADO-CHEQUES ,     00121040
000941*                TLN_ENTIDAD_TLN     = :TLNR-ENTIDAD-TLN    ,     00121140
000942*                TLN_CENTRO_TLN      = :TLNR-CENTRO-TLN     ,     00121240
000943*                TLN_USERID_TLN      = :TLNR-USERID-TLN     ,     00121340
000944*                TLN_NETNAME_TLN     = :TLNR-NETNAME-TLN    ,     00121440
000945*                TLN_TIMEST_TLN      = CURRENT TIMESTAMP          00121540
000946*          WHERE TLN_ENTIDAD         = :TLN-ENTIDAD      AND      00121640
000947*                TLN_CENTRO_ALTA     = :TLN-CENTRO-ALTA  AND      00121740
000948*                TLN_CUENTA          = :TLN-CUENTA       AND      00121840
000949*                TLN_PRIM_CHEQUE    <= :W-CHEQUE-C       AND      00121940
000950*                TLN_ULTI_CHEQUE    >= :W-CHEQUE-C                00122040
000951*    END-EXEC                                                     00122140
000952*                                                                 00122240
000953*    IF SQLCODE NOT EQUAL ZEROS                                   00122340
000954*       MOVE 'BQDTTLN'                    TO ABC-OBJETO-ERROR     00122440
000955*       PERFORM 999998-ERROR-DB2                                  00122540
000956*    END-IF.                                                      00122640
000957** FPROB-01 ******************************************************00122740
000958/                                                                 00122840
000959******************************************************************00122940
000960*                                                                *00123040
000961*                    222200-INSERT-BGDTMOD                       *00123140
000962*                                                                *00123240
000963*   - INSERCION EN LA TABLA DE MODIFICACIONES DE USUARIO.        *00123340
000964*                                                                *00123440
000965*                                                                *00123540
000966******************************************************************00123640
000967*                                                                 00123740
000968 222200-INSERT-BGDTMOD.                                           00123840
000969*                                                                 00123940
000970     EXEC SQL                                                     00124040
000971        INSERT                                                    00124140
000972          INTO  BGDTMOD                                           00124240
000973        VALUES (CURRENT TIMESTAMP,                                00124340
000974               :MOD-ENTIDAD-UMO, :MOD-CENTRO-UMO,                 00124440
000975               :MOD-USERID-UMO,  :MOD-NETNAME-UMO,                00124540
000976               :MOD-TABLA,       :MOD-CLAVE,                      00124640
000977               :MOD-REFEREN,     :MOD-NOMBRE-CAMPO,               00124740
000978               :MOD-VALOR-ANT,   :MOD-VALOR-ACT)                  00124840
000979     END-EXEC                                                     00124940
000980*                                                                 00125040
000981     IF SQLCODE NOT EQUAL ZEROS                                   00125140
000982        MOVE 'BGDTMOD'            TO ABC-OBJETO-ERROR             00125240
000983        PERFORM 999998-ERROR-DB2                                  00125340
000984     END-IF.                                                      00125440
000985*                                                                 00125540
000986/                                                                 00125640
000987******************************************************************00125740
000988*                                                                *00125840
000989*                    224000-ACCEDE-BQDTCHQ                       *00125940
000990*                                                                *00126040
000991*   - SE ACTUALIZA UNA FILA DE LA TABLA DE CHEQUES, NOS GUARDAMOS*00126140
000992*     EL ESTADO ANTERIOR DEL CHEQUE EN EL CAMPO LIBRES.          *00126240
000993*                                                                *00126340
000994******************************************************************00126440
000995                                                                  00126540
000996 224000-ACCEDE-BQDTCHQ.                                           00126640
000997** IPROB-01 ******************************************************00126740
000998*    EXEC SQL                                                     00126840
000999*       SELECT  CHQ_LIBRES                                        00126940
001000*         INTO :CHQR-LIBRES                                       00127040
001001*         FROM BQDTCHQ                                            00127140
001002*        WHERE CHQ_ENTIDAD = :TLN-ENTIDAD     AND                 00127240
001003*              CHQ_CENTRO  = :TLN-CENTRO-ALTA AND                 00127340
001004*              CHQ_CUENTA  = :TLN-CUENTA      AND                 00127440
001005*              CHQ_CHEQUE  = :W-CHEQUE-C                          00127540
001006*    END-EXEC                                                     00127640
001007     EXEC SQL                                                     00127740
001008        SELECT  CHQ_ESTADO_CHEQUE, CHQ_ESTADO_ANTERI,             00127840
                      CHQ_CLASE_CHEQUE                                  00127940
001009          INTO :CHQR-ESTADO-CHEQUE, :CHQR-ESTADO-ANTERI,          00128040
                     :CHQR-CLASE-CHEQUE                                 00128140
001010          FROM BQDTCHQ                                            00128240
001011         WHERE CHQ_ENTIDAD = :W-ENTIDAD-CCC   AND                 00128340
001012               CHQ_CENTRO  = :W-CENTRO-CCC    AND                 00128440
001013               CHQ_CUENTA  = :W-CUENTA-CCC    AND                 00128540
001014               CHQ_CHEQUE  = :W-CHEQUE-C                          00128640
001015     END-EXEC.                                                    00128740
001016*    EVALUATE SQLCODE                                             00128840
001017*       WHEN ZEROS                                                00128940
001018*          MOVE TLN-ESTADO(A-CONT)     TO W-ESTADO-ANT            00129040
001019*          PERFORM 224100-UPDATE-BQDTCHQ                          00129140
001020*       WHEN +100                                                 00129240
001021*          SET NO-CORRECTO TO TRUE                                00129340
001022*          MOVE 'BQE0001'              TO CAA-COD-ERROR           00129440
001023*       WHEN OTHER                                                00129540
001024*          MOVE 'SELECT BQDTCHQ'       TO ABC-REFERENCIA          00129640
001025*          MOVE 'BQDTCHQ'              TO ABC-OBJETO-ERROR        00129740
001026*          PERFORM 999998-ERROR-DB2                               00129840
001027*    END-EVALUATE.                                                00129940
001028** FPROB-01 ******************************************************00130040
001029/                                                                 00130140
001030/*****************************************************************00130240
001031*                                                                *00130340
001032*                    224100-UPDATE-BQDTCHQ                       *00130440
001033*                                                                *00130540
001034*   - UPDATE DE LA TABLA BQDTCHQ                                 *00130640
001035*                                                                *00130740
001036******************************************************************00130840
001037*                                                                 00130940
001038 224100-UPDATE-BQDTCHQ.                                           00131040
001039** IPROB-01 ******************************************************00131140
001040*    MOVE TLNR-ESTADO(A-CONT)       TO CHQR-ESTADO-CHEQUE         00131240
001041     MOVE CHQR-ESTADO-CHEQUE        TO CHQR-ESTADO-ANTERI         00131340
001042     MOVE W-NUEVO-ESTADO            TO CHQR-ESTADO-CHEQUE         00131440
001043     MOVE CAA-ENTIDAD               TO CHQR-ENTIDAD-CHE           00131540
001044     MOVE CAA-CENTRO-CONT           TO CHQR-CENTRO-CHE            00131640
001045     MOVE CAA-USERID                TO CHQR-USERID-CHE            00131740
      *200310078-INI                                                    00131840
001046*    MOVE CAA-NETNAME-CONT          TO CHQR-NETNAME-CHE           00131940
           MOVE CAA-TERMINAL-CONT         TO CHQR-NETNAME-CHE           00132040
      *200310078-FIN                                                    00132140
001047                                                                  00132240
001048     EXEC SQL                                                     00132340
001049        UPDATE BQDTCHQ                                            00132440
001050           SET CHQ_ESTADO_CHEQUE = :CHQR-ESTADO-CHEQUE,           00132540
001051*              CHQ_LIBRES        = :W-LIBRES,                     00132640
001052               CHQ_ESTADO_ANTERI = :CHQR-ESTADO-ANTERI,           00132740
001053               CHQ_ENTIDAD_CHE   = :CHQR-ENTIDAD-CHE,             00132840
001054               CHQ_CENTRO_CHE    = :CHQR-CENTRO-CHE ,             00132940
001055               CHQ_USERID_CHE    = :CHQR-USERID-CHE ,             00133040
001056               CHQ_NETNAME_CHE   = :CHQR-NETNAME-CHE,             00133140
001057               CHQ_TIMEST_CHE    = CURRENT TIMESTAMP              00133240
001058*        WHERE CHQ_ENTIDAD = :TLN-ENTIDAD      AND                00133340
001059*              CHQ_CENTRO  = :TLN-CENTRO-ALTA  AND                00133440
001060*              CHQ_CUENTA  = :TLN-CUENTA       AND                00133540
001061*              CHQ_CHEQUE  = :W-CHEQUE-C                          00133640
001062         WHERE CHQ_ENTIDAD = :W-ENTIDAD-CCC    AND                00133740
001063               CHQ_CENTRO  = :W-CENTRO-CCC     AND                00133840
001064               CHQ_CUENTA  = :W-CUENTA-CCC     AND                00133940
001065               CHQ_CHEQUE  = :W-CHEQUE-C                          00134040
001066     END-EXEC                                                     00134140
001067     EVALUATE SQLCODE                                             00134240
001068        WHEN ZEROS                                                00134340
001069           CONTINUE                                               00134440
001070        WHEN +100                                                 00134540
001071           SET NO-CORRECTO TO TRUE                                00134640
001072           MOVE 'BQE0001'        TO CAA-COD-ERROR                 00134740
001073        WHEN OTHER                                                00134840
001074           MOVE 'BQDTCHQ'        TO ABC-OBJETO-ERROR              00134940
001075           MOVE 'UPDATE BQDTCHQ' TO ABC-REFERENCIA                00135040
001076           PERFORM 999998-ERROR-DB2                               00135140
001077     END-EVALUATE.                                                00135240
001078** IPROB-01 ******************************************************00135340
001079/                                                                 00135440
001080/*****************************************************************00135540
001081*                                                                *00135640
001082*                    223000-GRABA-VALI                           *00135740
001083*                                                                *00135840
001084*   - SE ESCRIBE LA FILA DE VALIDACION QUE SE MANDA A DOCUMENTO  *00135940
001085** IPROB-01 ******************************************************00136040
001086*SE DEJA DE ESCRIBIR LA VALIDACION                               *00136140
001087*                                                                *00136240
001088******************************************************************00136340
001089*                                                                 00136440
001090*223000-GRABA-VALI.                                               00136540
001091*                                                                 00136640
001092*    MOVE CAA-FECHA-OPER2            TO W-AAAA-MM-DD              00136740
001093*    MOVE W-AA                       TO W1-AA                     00136840
001094*    MOVE W-MM                       TO W1-MM                     00136940
001095*    MOVE W-DD                       TO W1-DD                     00137040
001096*    MOVE W1-DD-MM-AA                TO NVAL3-FECHOPE             00137140
001097*                                                                 00137240
001098*    MOVE W-CENTRO-CCC               TO NVAL3-CENTRO              00137340
001099*    MOVE W-CUENTA-CCC               TO NVAL3-CUENTA              00137440
001100*    MOVE W-CHEQUE-C                 TO NVAL3-CHEQUE              00137540
001102*    MOVE W-DIGCHEQ                  TO NVAL3-DIGCHEQ             00137640
001103*    MOVE CAA-CODTRAN                TO NVAL3-CODTRAN             00137740
001104*    MOVE W-ESTADO                   TO NVAL3-COMENTA             00137840
001106*    MOVE '+DC1'                     TO W-DC                      00137940
001107*    MOVE EIBTRMID                   TO W-SUFIJO-TS               00138040
001108*    MOVE 'D'                        TO CAA-IND-PANDOC(1)         00138140
001109*    MOVE '1'                        TO CAA-NUM-DOCUM(1)          00138240
001111*    IF N721-OPCION = '3' OR '6'                                  00138340
001112*    IF N721-OPCION = '3'                                         00138440
001113*       MOVE '53'                    TO CAA-PRILIN-DOCUM(1)       00138540
001114*    ELSE                                                         00138640
001115*       MOVE '52'                    TO CAA-PRILIN-DOCUM(1)       00138740
001116*    END-IF                                                       00138840
001117*                                                                 00138940
001118*    MOVE 'BGMVAL3'                  TO W-LIT-NOMBRE              00139040
001119*    MOVE BGWCVAL3                   TO W-LIT-COPY                00139140
001120*    MOVE LENGTH OF BGWCVAL3         TO W-LONG-TS                 00139240
001121*                                                                 00139340
001122*    ADD +8                          TO W-LONG-TS                 00139440
001123*                                                                 00139540
001124*    MOVE 1                          TO W-ITEM                    00139640
001125*                                                                 00139740
001126*    EXEC CICS                                                    00139840
001127*       WRITEQ TS QUEUE(W-TS)                                     00139940
001128*       FROM(W-LITERAL-TS)                                        00140040
001129*       LENGTH(W-LONG-TS)                                         00140140
001130*       ITEM(W-ITEM)                                              00140240
001131*    END-EXEC                                                     00140340
001132*                                                                 00140440
001133*    IF EIBRESP NOT EQUAL DFHRESP(NORMAL)                         00140540
001134*       PERFORM 999999-ERROR-CICS                                 00140640
001135*    ELSE                                                         00140740
001136*       MOVE '+DC1'                  TO CAA-DESTINO(1)            00140840
001137*    END-IF.                                                      00140940
001138** FPROB-01 ******************************************************00141040
001139******************************************************************00141140
001140*                                                                *00141240
001141*               225000-INSERT-BQDTCHQ                            *00141340
001142*                                                                *00141440
001143* - INSERTA UNA FILA EN LA TABLA DE CHEQUES PAGADOS.             *00141540
001144*                                                                *00141640
001145******************************************************************00141740
001146 225000-INSERT-BQDTCHQ.                                           00141840
001147     MOVE W-NUEVO-ESTADO            TO CHQR-ESTADO-CHEQUE         00141940
001148     MOVE W-EST-ANTE                TO CHQR-ESTADO-ANTERI         00142040
001149     MOVE CAA-ENTIDAD               TO CHQR-ENTIDAD-CHE           00142140
001150     MOVE CAA-CENTRO-CONT           TO CHQR-CENTRO-CHE            00142240
001151     MOVE CAA-USERID                TO CHQR-USERID-CHE            00142340
      *200310078-INI                                                    00142440
001152*    MOVE CAA-NETNAME-CONT          TO CHQR-NETNAME-CHE           00142540
           MOVE CAA-TERMINAL-CONT         TO CHQR-NETNAME-CHE           00142640
      *200310078-FIN                                                    00142740
001153     EXEC SQL                                                     00142840
001154          INSERT                                                  00142940
001155            INTO BQDTCHQ ( CHQ_ENTIDAD ,                          00143040
001156                           CHQ_CENTRO ,                           00143140
001157                           CHQ_CUENTA ,                           00143240
001158                           CHQ_CHEQUE ,                           00143340
001159                           CHQ_CLASE_CHEQUE ,                     00143440
001160                           CHQ_IMPORTE_PAG ,                      00143540
001161                           CHQ_FHA_CONTA_PAGO ,                   00143640
001162                           CHQ_FHA_VALOR_PAGO ,                   00143740
001163                           CHQ_ENTIDAD_PAGO ,                     00143840
001164                           CHQ_OFICINA_PAGO ,                     00143940
001165                           CHQ_ESTADO_CHEQUE ,                    00144040
001166                           CHQ_ESTADO_ANTERI ,                    00144140
001167                           CHQ_IND_DATOS_ADI ,                    00144240
001168                           CHQ_LIBRES ,                           00144340
001169                           CHQ_IND_CORR ,                         00144440
001170                           CHQ_ENTIDAD_CORR ,                     00144540
001171                           CHQ_CENTRO_CORR ,                      00144640
001172                           CHQ_CUENTA_CORR ,                      00144740
001173                           CHQ_CHEQUE_CORR ,                      00144840
001174                           CHQ_ENTIDAD_CHE ,                      00144940
001175                           CHQ_CENTRO_CHE ,                       00145040
001176                           CHQ_USERID_CHE ,                       00145140
001177                           CHQ_NETNAME_CHE ,                      00145240
001178                           CHQ_TIMEST_CHE)                        00145340
001179                                                                  00145440
001180          VALUES (:W-ENTIDAD-CCC    ,  :W-CENTRO-CCC,             00145540
001181                  :W-CUENTA-CCC     ,  :W-CHEQUE-C  ,             00145640
001182                  :TLNR-CLASE-TALONA,  :CON-CERO     ,            00145740
001183                  '0001-01-01'      ,  '0001-01-01' ,             00145840
001184                  :CON-VACIO        ,  :CON-VACIO    ,            00145940
001185                  :W-NUEVO-ESTADO   ,  :W-EST-ANTE  ,             00146040
001186                  :CON-VACIO         , :CON-VACIO    ,            00146140
001187                  :CON-VACIO        ,  :CON-VACIO    ,            00146240
001188                  :CON-VACIO        ,  :CON-VACIO    ,            00146340
001189                  :CON-CERO         ,  :CHQR-ENTIDAD-CHE,         00146440
001190                  :CHQR-CENTRO-CHE  ,  :CHQR-USERID-CHE,          00146540
001191                  :CHQR-NETNAME-CHE ,  CURRENT TIMESTAMP)         00146640
001192     END-EXEC                                                     00146740
001193     IF SQLCODE NOT EQUAL ZEROS                                   00146840
001194        MOVE 'BQDTCHQ'                     TO ABC-OBJETO-ERROR    00146940
001195        PERFORM 999998-ERROR-DB2                                  00147040
001196     END-IF.                                                      00147140
001197** FPROB-01 ******************************************************00147240
001198******************************************************************00147340
001199*                                                                *00147440
001200*               230000-OPCION-2                                  *00147540
001201*                                                                *00147640
001202* - MARCAR UN CHEQUE COMO ANULADO.                               *00147740
001203*                                                                *00147840
001204*     - SOLO CAMBIARAN AQUELLOS CHEQUES QUE ESTEN DISPONIBLES.   *00147940
001205*                                                                *00148040
001206******************************************************************00148140
001207** IPROB-01 ******************************************************00148240
001208*                                                                 00148340
001209*230000-OPCION-2.                                                 00148440
001210*                                                                 00148540
001211*    PERFORM 221000-ACCEDE-BQDTTLN                                00148640
001212*                                                                 00148740
001213*    IF CORRECTO                                                  00148840
001214*       MOVE TLN-ESTADO-CHEQUES        TO TLNR-ESTADO-CHEQUES     00148940
001215*       COMPUTE A-CONT = W-CHEQUE-C - TLN-PRIM-CHEQUE + 1         00149040
001216*       IF TLN-88-DISPONIBLE(A-CONT)                              00149140
001217*          MOVE '1'                    TO TLNR-ESTADO(A-CONT)     00149240
001218*          MOVE 'BQA0002'              TO W-NUMERO-ERROR          00149340
001219*          MOVE 'ANULADO'              TO W-MENSAJE-ERROR         00149440
001220*                                         W-ESTADO                00149540
001221*          PERFORM 222000-UPDATE-FILA                             00149640
001222*          PERFORM 223000-GRABA-VALI                              00149740
001223*       ELSE                                                      00149840
001224*          SET NO-CORRECTO             TO TRUE                    00149940
001225*          MOVE 'BQE0014'              TO CAA-COD-ERROR           00150040
001226*          MOVE 'DISPONIBLE'           TO CAA-VAR1-ERROR          00150140
001227*       END-IF                                                    00150240
001228*    END-IF.                                                      00150340
      *----------------*                                                00150440
001230 230000-OPCION-2.                                                 00150540
      *----------------*                                                00150640
      *----------------------------------------------------------------*00150740
      * SE COBRA COMISION POR ANULACION DE CHEQUE, SALVO PARA EMPLEADOS,00150840
      * O SI SE TRATA DE UN CHEQUE DE GERENCIA.                         00150940
      *----------------------------------------------------------------*00151040
                EXEC SQL                                                00151140
                     SELECT  AUX_IND_EMPLEAD                            00151240
                     INTO    :AUXR-IND-EMPLEAD                          00151340
                FROM BGDTAUX                                            00151440
                                                                        00151540
                WHERE AUX_ENTIDAD     = :TLN-ENTIDAD     AND            00151640
                      AUX_CENTRO_ALTA = :TLN-CENTRO-ALTA AND            00151740
                      AUX_CUENTA      = :TLN-CUENTA                     00151840
                END-EXEC                                                00151940
                EVALUATE SQLCODE                                        00152040
                    WHEN +0                                             00152140
                       CONTINUE                                         00152240
                    WHEN +100                                           00152340
                       SET NO-CORRECTO           TO TRUE                00152440
                       MOVE CON-ERR-NO-EXISTE    TO CAA-COD-ERROR       00152540
                       MOVE 'CUENTA'             TO CAA-VAR1-ERROR      00152640
                    WHEN OTHER                                          00152740
                       MOVE 'BGDTAUX'            TO W-TABLA             00152840
                       MOVE '230000-OPCION-2'    TO W-REFERENCIA        00152940
                       PERFORM 999998-ERROR-DB2                         00153040
                END-EVALUATE                                            00153140
                IF CORRECTO                                             00153240
                   PERFORM 224000-ACCEDE-BQDTCHQ                        00153340
                   EVALUATE SQLCODE                                     00153440
                   WHEN ZEROS                                           00153540
                    IF CHQR-ESTADO-CHEQUE = CON-DISPONIBLE              00153640
                      MOVE CON-ANULADO          TO W-NUEVO-ESTADO       00153740
                      MOVE 'BQA0002'            TO W-NUMERO-ERROR       00153840
                      MOVE 'ANULADO'            TO W-MENSAJE-ERROR      00153940
                                                   W-ESTADO             00154040
      *MSG=BQA0002:EL @@@@@@@@@ HA SIDO MARCADO COMO @@@@@@             00154140
                      PERFORM 224100-UPDATE-BQDTCHQ                     00154240
      *20220917-INI                                                     00154343
                      SET SI-ACCEDE-TLN TO TRUE                         00154448
                      PERFORM 224110-ACTUAL-BQDTTLN                     00154543
                      IF CORRECTO                                       00154843
      *20220917-FIN                                                     00154943
                        MOVE 'MODIFICACION'       TO W-MODIFICACION     00155031
                        PERFORM 222000-UPDATE-FILA                      00155131
                        IF CORRECTO                                     00155231
                          IF ( AUXR-IND-EMPLEAD NOT EQUAL 'S ' AND      00155331
                              CHQR-CLASE-CHEQUE NOT EQUAL '3' )         00155431
                              PERFORM 281-OBTENER-COMISION              00155531
                          END-IF                                        00155631
                        END-IF                                          00155731
      *201009063-INI                                                    00155831
                        IF CORRECTO AND CHQR-CLASE-CHEQUE EQUAL '3'     00155931
                          MOVE WSC-HABER TO WSC-IND-CAR-ABO             00156031
                          PERFORM 259200-PREPARAR-CONTABLE              00156131
                          PERFORM 259300-CONTABILIZAR-VALORADO          00156231
                        END-IF                                          00156331
      *20220917-INI                                                     00156443
                      END-IF                                            00156543
      *20220917-FIN                                                     00156643
      *201009063-FIN                                                    00156731
                    ELSE                                                00156831
                      SET NO-CORRECTO           TO TRUE                 00156931
                      MOVE 'BQE0014'            TO CAA-COD-ERROR        00157031
                      MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR       00157131
      *MSG=BQE0014:EL CHEQUE NO ESTA EN ESTADO @@@@@@@@@@@@@@@@@@@@     00157231
                   END-IF                                               00157331
               WHEN +100                                                00157431
                   PERFORM 221000-ACCEDE-BQDTTLN                        00157531
                   EVALUATE SQLCODE                                     00157631
                       WHEN ZEROS                                       00157731
                       IF (TLNR-EST-TALONARIO = CON-ENTRE-CLIENTE) OR   00157831
                          (TLNR-EST-TALONARIO = 'O'               AND   00157931
                           TLNR-CLASE-TALONA = '3')                     00158031
                           MOVE CON-ANULADO TO W-NUEVO-ESTADO           00158131
                           MOVE CON-DISPONIBLE TO W-EST-ANTE            00158231
                           MOVE 'BQA0002'         TO W-NUMERO-ERROR     00158331
                           MOVE 'ANULADO'         TO W-MENSAJE-ERROR    00158431
                                                        W-ESTADO        00158531
      *MSG=BQA0002:EL @@@@@@@@@ HA SIDO MARCADO COMO @@@@@@             00158631
                           PERFORM 225000-INSERT-BQDTCHQ                00158731
      *20220917-INI                                                     00158845
                           SET NO-ACCEDE-TLN TO TRUE                    00158948
                           PERFORM 224110-ACTUAL-BQDTTLN                00159045
                           IF CORRECTO                                  00159145
      *20220917-FIN                                                     00159245
                             MOVE 'INSERCION'  TO W-MODIFICACION        00159345
                             PERFORM 222000-UPDATE-FILA                 00159445
                             IF CORRECTO                                00159545
                               IF ( AUXR-IND-EMPLEAD NOT EQUAL 'S ' AND 00159631
                                    TLNR-CLASE-TALONA NOT EQUAL '3' )   00159731
                                    PERFORM 281-OBTENER-COMISION        00159831
                               END-IF                                   00159931
      *2010xxxxx                                                        00160031
                               IF CORRECTO AND TLNR-CLASE-TALONA = '3'  00160131
                                  MOVE WSC-HABER TO WSC-IND-CAR-ABO     00160231
                                  PERFORM 259200-PREPARAR-CONTABLE      00160331
                                  PERFORM 259300-CONTABILIZAR-VALORADO  00160431
                               END-IF                                   00160531
      *2010xxxxx                                                        00160631
                             END-IF                                     00160745
      *20220917-INI                                                     00160845
                           END-IF                                       00160945
      *20220917-FIN                                                     00161045
                       ELSE                                             00161131
                           SET NO-CORRECTO           TO TRUE            00161231
                           MOVE 'BQE0014'            TO CAA-COD-ERROR   00161331
                           MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR  00161431
      *MSG=BQE0014:EL CHEQUE NO ESTA EN ESTADO @@@@@@@@@@@@@@@@@@@@     00161531
                       END-IF                                           00161631
                       WHEN +100                                        00161731
                           SET NO-CORRECTO TO TRUE                      00161831
                           MOVE 'BQE0016'            TO CAA-COD-ERROR   00161931
      *MSG=BQE0016:EL CHEQUE NO CORRESPONDE A NINGUN TALONARIO DE LA CTA00162031
                       WHEN OTHER                                       00162131
                           MOVE 'BQDTTLN'            TO ABC-OBJETO-ERROR00162231
                           PERFORM 999998-ERROR-DB2                     00162331
                   END-EVALUATE                                         00162431
               WHEN OTHER                                               00162531
                  MOVE 'SELECT BQDTCHQ'              TO ABC-REFERENCIA  00162631
                  MOVE 'BQDTCHQ'                     TO ABC-OBJETO-ERROR00162731
                  PERFORM 999998-ERROR-DB2                              00162831
            END-EVALUATE                                                00162931
                  END-IF.                                               00163031
                                                                        00163131
001281** FPROB-01 ******************************************************00163231
      *                                                                 00163331
      *201502025-INI                                                    00163431
      ******************************************************************00163531
      *               230000-NUMERO-CLIENTE                            *00163631
      *                                                                *00163731
      * - CON EL NUMERO DE IDENTIFICACION INGRESADO, SE OBTIENE EL     *00163831
      *   NUMERO DE CLIENTE.                                           *00163931
      ******************************************************************00164031
       230000-NUMERO-CLIENTE.                                           00164131
      *---------------------*                                           00164231
           INITIALIZE  PEWC5200-01 W-NUMCLIEN                           00164331
           MOVE 'R'             TO W520-CODIDENT                        00164431
           MOVE '00'            TO W520-SECUIDEN                        00164531
           MOVE N721-NUMRUC     TO W520-CLAIDENT                        00164631
                                                                        00164731
           EXEC CICS LINK PROGRAM  ('PE2C5200')                         00164831
                          COMMAREA (PEWC5200-01)                        00164931
           END-EXEC.                                                    00165031
                                                                        00165131
           EVALUATE W520-PECRETOR                                       00165231
              WHEN  '00'                                                00165331
                    MOVE W520-NUMCLIEN       TO W-NUMCLIEN              00165431
                    IF W520-SUJGRUP EQUAL 'M'                           00165531
                       MOVE  W520-NOMBRE     TO W-RAZON(01:20)          00165631
                       MOVE  W520-PRIAPE     TO W-RAZON(21:20)          00165731
                       MOVE  W520-SEGAPE     TO W-RAZON(41:20)          00165831
                    ELSE                                                00165931
                       STRING W520-NOMBRE    DELIMITED BY '  '          00166031
                              W520-PRIAPE    DELIMITED BY '  '          00166131
                              W520-SEGAPE    DELIMITED BY '  '          00166231
                       INTO   W-RAZON                                   00166331
                    END-IF                                              00166431
              WHEN  '10'                                                00166531
                 MOVE 'BQE0094'              TO CAA-COD-ERROR           00166631
                 MOVE 'CLIENTE NO EXISTE   ' TO CAA-VAR1-ERROR          00166731
                 MOVE 'EN PERSONAS         ' TO CAA-VAR2-ERROR          00166831
                 PERFORM 300000-FINAL                                   00166931
              WHEN  OTHER                                               00167031
                 MOVE SPACES                 TO CAA-COD-AVISO1          00167131
                 MOVE 'RUTINA-PE2C5200'      TO CAA-VAR1-ERROR          00167231
                 MOVE 'RETORNO : '           TO CAA-VAR2-ERROR(01:10)   00167331
                 MOVE W520-PECRETOR          TO CAA-VAR2-ERROR(11:  )   00167431
                 PERFORM 300000-FINAL                                   00167531
           END-EVALUATE.                                                00167631
      *                                                                 00167731
      ******************************************************************00167831
      *               230000-ANULAR-CARTA                              *00167931
      ******************************************************************00168031
      * - MARCAR COMO ANULADA, UNA CARTA QUE ESTA EN LA TABLA TALONARIO*00168131
      *   COMO DISPONIBLE (EN ESTE CASO ESTADO EN OFICINA) PORQUE EL   *00168231
      *   TALONARIO ESTA EN OFICINA, AUN NO HA SIDO ENTREGADO A CLIENTE*00168331
      * - SE VALIDA SI LA CARTA SE ENCUENTRA REGISTRADO O ANULADO EN LA*00168431
      *   TABLA DE CARTAS, SI ESTA REGISTRADO NO PROCEDE LA ANULACION  *00168531
      ******************************************************************00168631
       230000-ANULAR-CARTA.                                             00168731
      *-------------------*                                             00168831
           MOVE N721-PRIMCAR               TO W-NUMERO-CARTA-A          00168931
           MOVE W-NUMCAR-NRO               TO W-PRIMERA-CARTA           00169031
           MOVE N721-ULTICAR               TO W-NUMERO-CARTA-A          00169131
           MOVE W-NUMCAR-NRO               TO W-ULTIMA-CARTA            00169231
           MOVE W-PRIMERA-CARTA            TO W-NUMERO-CARTA            00169331
           MOVE W-PRIMERA-CARTA            TO W-NUMCAR                  00169431
      *                                                                 00169531
           IF CORRECTO                                                  00169631
              PERFORM 231000-SELECT-BQDTTLN                             00169731
           END-IF                                                       00169831
      *                                                                 00169931
           IF CORRECTO                                                  00170031
              PERFORM 232000-SELECT-BQDTTLC                             00170131
           END-IF                                                       00170231
      *                                                                 00170331
           IF CORRECTO                                                  00170431
              IF NO-EXISTE-TLC                                          00170531
                 PERFORM 233000-INSERT-BQDTTLC                          00170631
              END-IF                                                    00170731
           END-IF                                                       00170831
      *                                                                 00170931
           IF CORRECTO                                                  00171031
              PERFORM 233500-VALIDA-CARTA                               00171131
                       UNTIL W-NUMCAR > W-ULTIMA-CARTA                  00171231
           END-IF                                                       00171331
      *                                                                 00171431
           IF CORRECTO                                                  00171531
              IF SI-PROCEDE-ANU                                         00171631
                 PERFORM 900000-AUTORIZACION                            00171731
              ELSE                                                      00171831
                 MOVE 'BQE0094'              TO CAA-COD-ERROR           00171931
                 MOVE 'NO PROCEDE ANULACION' TO CAA-VAR1-ERROR          00172031
                 MOVE 'DE CARTA            ' TO CAA-VAR2-ERROR          00172131
                 PERFORM 300000-FINAL                                   00172231
              END-IF                                                    00172331
           END-IF                                                       00172431
      *                                                                 00172531
           IF CORRECTO                                                  00172631
              PERFORM 234000-SELECT-BQDTCDI                             00172731
                      UNTIL W-NUMERO-CARTA >  W-ULTIMA-CARTA            00172831
           END-IF.                                                      00172931
      *                                                                 00173031
      *---------------------*                                           00173108
       231000-SELECT-BQDTTLN.                                           00173218
      *---------------------*                                           00173308
           MOVE W-ENTIDAD-CCC              TO TLNR-ENTIDAD              00173418
           MOVE W-CENTRO-CCC               TO TLNR-CENTRO-ALTA          00173518
           MOVE W-CUENTA-CCC               TO TLNR-CUENTA               00173618
           MOVE W-PRIMERA-CARTA            TO TLNR-PRIM-CHEQUE          00173718
           MOVE W-ULTIMA-CARTA             TO TLNR-ULTI-CHEQUE          00173818
                                                                        00173908
           EXEC SQL                                                     00174008
              SELECT  TLN_ENTIDAD                                       00174108
                     ,TLN_CENTRO_ALTA                                   00174208
                     ,TLN_CUENTA                                        00174308
                     ,TLN_PRIM_CHEQUE                                   00174408
                     ,TLN_ULTI_CHEQUE                                   00174508
                     ,TLN_FHA_ALTA_TAL                                  00174608
                     ,TLN_COD_IMPRESO                                   00174708
                     ,TLN_EST_TALONARIO                                 00174808
                     ,TLN_NUM_CHE_DISP                                  00174931
                     ,TLN_NETNAME_TLN                                   00175031
                     ,TLN_USERID_TLN                                    00175131
                     ,TLN_CENTRO_TLN                                    00175231
                     ,TLN_TIMEST_TLN                                    00175331
               INTO  :TLNR-ENTIDAD                                      00175431
                    ,:TLNR-CENTRO-ALTA                                  00175531
                    ,:TLNR-CUENTA                                       00175631
                    ,:TLNR-PRIM-CHEQUE                                  00175731
                    ,:TLNR-ULTI-CHEQUE                                  00175831
                    ,:TLNR-FHA-ALTA-TAL                                 00175931
                    ,:TLNR-COD-IMPRESO                                  00176031
                    ,:TLNR-EST-TALONARIO                                00176131
                    ,:TLNR-NUM-CHE-DISP                                 00176231
                    ,:TLNR-NETNAME-TLN                                  00176331
                    ,:TLNR-USERID-TLN                                   00176431
                    ,:TLNR-CENTRO-TLN                                   00176531
                    ,:TLNR-TIMEST-TLN                                   00176631
                FROM BQDTTLN                                            00176731
              WHERE  TLN_ENTIDAD       = :TLNR-ENTIDAD                  00176831
                 AND TLN_CENTRO_ALTA   = :TLNR-CENTRO-ALTA              00176931
                 AND TLN_CUENTA        = :TLNR-CUENTA                   00177031
                 AND TLN_PRIM_CHEQUE  <= :TLNR-PRIM-CHEQUE              00177131
                 AND TLN_ULTI_CHEQUE  >= :TLNR-ULTI-CHEQUE              00177231
              WITH UR                                                   00177331
           END-EXEC                                                     00177431
      *                                                                 00177531
      * APLICA SOLO A TALONARIOS DE CARTAS ENTREGADOS AL CLIENTE        00177631
      *                                                                 00177731
           EVALUATE SQLCODE                                             00177831
              WHEN ZEROS                                                00177931
                 EVALUATE TLNR-EST-TALONARIO                            00178031
                    WHEN 'E'                                            00178131
                    WHEN 'O'                                            00178231
                      CONTINUE                                          00179031
                    WHEN OTHER                                          00179128
                      MOVE 'BQE0087'               TO CAA-COD-ERROR     00179228
                      SET NO-CORRECTO              TO TRUE              00179528
                      PERFORM 300000-FINAL                              00179628
                 END-EVALUATE                                           00179718
              WHEN +100                                                 00179818
                 MOVE 'BQE0088'               TO CAA-COD-ERROR          00180128
                 SET NO-CORRECTO              TO TRUE                   00180318
                 PERFORM 300000-FINAL                                   00180418
              WHEN OTHER                                                00180518
                 MOVE 'SELECT '               TO ABC-REFERENCIA         00180618
                 MOVE 'BQDTTLN'               TO ABC-OBJETO-ERROR       00180718
                 PERFORM 999998-ERROR-DB2                               00180818
           END-EVALUATE.                                                00180918
                                                                        00181018
      *---------------------*                                           00181118
       232000-SELECT-BQDTTLC.                                           00181218
      *--------------------**                                           00181318
           MOVE W-NUMCLIEN                 TO TLCR-CLIENTE              00181418
           MOVE TLNR-ENTIDAD               TO TLCR-ENTIDAD              00181518
           MOVE TLNR-CENTRO-ALTA           TO TLCR-CENTRO-ALTA          00181618
           MOVE TLNR-CUENTA                TO TLCR-CUENTA               00181718
           MOVE TLNR-PRIM-CHEQUE           TO TLCR-PRIM-CHEQUE          00181818
           MOVE TLNR-ULTI-CHEQUE           TO TLCR-ULTIMA-CARTA         00181919
           EXEC SQL                                                     00182018
              SELECT  TLC_ENTIDAD                                       00182118
                     ,TLC_CENTRO_ALTA                                   00182218
                     ,TLC_CUENTA                                        00182318
                     ,TLC_PRIM_CHEQUE                                   00182418
                     ,TLC_ULTIMA_CARTA                                  00182518
                     ,TLC_ESTADO                                        00182618
                     ,TLC_FECHA_ALTA                                    00182718
                     ,TLC_FECHA_ESTADO                                  00182818
                     ,TLC_CENTRO_MOD                                    00182918
                     ,TLC_USERID_MOD                                    00183018
                     ,TLC_TIMEST_MOD                                    00183118
                INTO :TLCR-ENTIDAD                                      00183218
                    ,:TLCR-CENTRO-ALTA                                  00183318
                    ,:TLCR-CUENTA                                       00183418
                    ,:TLCR-PRIM-CHEQUE                                  00183518
                    ,:TLCR-ULTIMA-CARTA                                 00183618
                    ,:TLCR-ESTADO                                       00183718
                    ,:TLCR-FECHA-ALTA                                   00183818
                    ,:TLCR-FECHA-ESTADO                                 00183918
                    ,:TLCR-CENTRO-MOD                                   00184018
                    ,:TLCR-USERID-MOD                                   00184118
                    ,:TLCR-TIMEST-MOD                                   00184218
                FROM BQDTTLC                                            00184318
                WHERE TLC_CLIENTE       = :TLCR-CLIENTE                 00184418
                  AND TLC_ENTIDAD       = :TLCR-ENTIDAD                 00184518
                  AND TLC_CENTRO_ALTA   = :TLCR-CENTRO-ALTA             00184618
                  AND TLC_CUENTA        = :TLCR-CUENTA                  00184718
                  AND TLC_PRIM_CHEQUE  <= :TLCR-PRIM-CHEQUE             00184818
                  AND TLC_ULTIMA_CARTA >= :TLCR-ULTIMA-CARTA            00184918
           END-EXEC.                                                    00185018
           EVALUATE SQLCODE                                             00185118
              WHEN ZEROS                                                00185218
                 SET SI-EXISTE-TLC                 TO TRUE              00185318
              WHEN +100                                                 00185418
                 SET NO-EXISTE-TLC                 TO TRUE              00185518
              WHEN OTHER                                                00185618
                 MOVE 'SELECT'                     TO ABC-REFERENCIA    00185718
                 MOVE 'BQDTTLC'                    TO ABC-OBJETO-ERROR  00185818
                 PERFORM 999998-ERROR-DB2                               00185918
           END-EVALUATE.                                                00186018
      *                                                                 00186118
      *---------------------*                                           00186218
       233000-INSERT-BQDTTLC.                                           00186318
      *--------------------**                                           00186418
           MOVE W-NUMCLIEN                    TO TLCR-CLIENTE           00186518
           MOVE TLNR-ENTIDAD                  TO TLCR-ENTIDAD           00186618
           MOVE TLNR-CENTRO-ALTA              TO TLCR-CENTRO-ALTA       00186718
           MOVE TLNR-CUENTA                   TO TLCR-CUENTA            00186818
           MOVE TLNR-PRIM-CHEQUE              TO TLCR-PRIM-CHEQUE       00186918
           MOVE TLNR-ULTI-CHEQUE              TO TLCR-ULTIMA-CARTA      00187018
           MOVE '1'                           TO TLCR-ESTADO            00187118
           MOVE CAA-FECHA-OPER2               TO TLCR-FECHA-ALTA        00187218
           MOVE CAA-FECHA-OPER2               TO TLCR-FECHA-ESTADO      00187318
           MOVE CAA-CENTRO-CONT               TO TLCR-CENTRO-MOD        00187418
           MOVE CAA-USERID                    TO TLCR-USERID-MOD        00187518
           MOVE CAA-TERMINAL-CONT             TO TLCR-NETNAME-MOD       00187618
                                                                        00187718
           EXEC SQL                                                     00187818
              INSERT INTO BQDTTLC                                       00187918
                     (TLC_CLIENTE        ,                              00188018
                      TLC_ENTIDAD        ,                              00188118
                      TLC_CENTRO_ALTA    ,                              00188218
                      TLC_CUENTA         ,                              00188318
                      TLC_PRIM_CHEQUE    ,                              00188418
                      TLC_ULTIMA_CARTA   ,                              00188518
                      TLC_ESTADO         ,                              00188618
                      TLC_FECHA_ALTA     ,                              00188718
                      TLC_FECHA_ESTADO   ,                              00188818
                      TLC_CENTRO_MOD     ,                              00188918
                      TLC_USERID_MOD     ,                              00189018
                      TLC_NETNAME_MOD    ,                              00189118
                      TLC_TIMEST_MOD)                                   00189218
             VALUES (:TLCR-CLIENTE        ,                             00189318
                     :TLCR-ENTIDAD        ,                             00189418
                     :TLCR-CENTRO-ALTA    ,                             00189518
                     :TLCR-CUENTA         ,                             00189618
                     :TLCR-PRIM-CHEQUE    ,                             00189718
                     :TLCR-ULTIMA-CARTA   ,                             00189818
                     :TLCR-ESTADO         ,                             00189918
                     :TLCR-FECHA-ALTA     ,                             00190018
                     :TLCR-FECHA-ESTADO   ,                             00190118
                     :TLCR-CENTRO-MOD     ,                             00190218
                     :TLCR-USERID-MOD     ,                             00190318
                     :TLCR-NETNAME-MOD    ,                             00190418
                      CURRENT TIMESTAMP)                                00190518
           END-EXEC                                                     00190618
                                                                        00190718
           EVALUATE SQLCODE                                             00190818
              WHEN ZEROS                                                00190918
                    CONTINUE                                            00191018
              WHEN -803                                                 00191118
                    MOVE 'BQE0094'               TO CAA-COD-ERROR       00191218
                    MOVE 'TALONARIO DE CARTAS'   TO CAA-VAR1-ERROR      00191318
                    MOVE 'YA EXISTE EN TLC'      TO CAA-VAR2-ERROR      00191418
                    PERFORM 300000-FINAL                                00191518
             WHEN OTHER                                                 00191618
                    MOVE 'INSERT'                TO ABC-REFERENCIA      00191718
                    MOVE 'BQDTTLC'               TO ABC-OBJETO-ERROR    00191818
                    PERFORM 999998-ERROR-DB2                            00191918
           END-EVALUATE.                                                00192018
      *                                                                 00192118
      *--------------------*                                            00192231
       233500-VALIDA-CARTA.                                             00192331
      *--------------------*                                            00192431
           MOVE W-NUMCLIEN                 TO CDIR-CLIENTE              00192531
           MOVE TLNR-ENTIDAD               TO CDIR-ENTIDAD              00192631
           MOVE TLNR-CENTRO-ALTA           TO CDIR-CENTRO-ALTA          00192731
           MOVE TLNR-CUENTA                TO CDIR-CUENTA               00192831
           MOVE W-NUMERO-CARTA             TO CDIR-CARTA                00192931
           EXEC SQL                                                     00193031
                SELECT CDI_ESTADO_ACT                                   00193131
                      ,CDI_NETNAME_MOD                                  00193231
                      ,CDI_USERID_MOD                                   00193331
                      ,CDI_CENTRO_MOD                                   00193431
                      ,CDI_TIMEST_MOD                                   00193531
                INTO  :CDIR-ESTADO-ACT                                  00193631
                     ,:CDIR-NETNAME-MOD                                 00193731
                     ,:CDIR-USERID-MOD                                  00193831
                     ,:CDIR-CENTRO-MOD                                  00193931
                     ,:CDIR-TIMEST-MOD                                  00194031
                FROM BQDTCDI                                            00194131
               WHERE   CDI_CLIENTE      = :CDIR-CLIENTE                 00194231
                   AND CDI_ENTIDAD      = :CDIR-ENTIDAD                 00194331
                   AND CDI_CENTRO_ALTA  = :CDIR-CENTRO-ALTA             00194431
                   AND CDI_CUENTA       = :CDIR-CUENTA                  00194531
                   AND CDI_CARTA        = :CDIR-CARTA                   00194631
                   WITH UR                                              00194731
           END-EXEC                                                     00194831
                                                                        00194931
           EVALUATE SQLCODE                                             00195031
               WHEN ZEROS                                               00195131
                    ADD  1                     TO W-NUMCAR              00195231
                    IF CDIR-ESTADO-ACT = '2' OR '3'                     00195331
                       IF CDIR-ESTADO-ACT = '3'                         00195431
                          IF NO-PROCEDE-ANU                             00195531
                             CONTINUE                                   00195631
                          ELSE                                          00195731
                             SET SI-PROCEDE-ANU   TO TRUE               00195831
                          END-IF                                        00195931
                       END-IF                                           00196231
                    END-IF                                              00196331
               WHEN +100                                                00196431
                    ADD  1                     TO W-NUMCAR              00196531
                    SET SI-PROCEDE-ANU         TO TRUE                  00196631
               WHEN OTHER                                               00196831
                    MOVE 'SELECT '             TO ABC-REFERENCIA        00196931
                    MOVE 'BQDTCDI'             TO ABC-OBJETO-ERROR      00197031
                    PERFORM 999998-ERROR-DB2                            00197131
            END-EVALUATE.                                               00197231
      *                                                                 00197331
      *---------------------*                                           00197418
       234000-SELECT-BQDTCDI.                                           00197518
      *---------------------*                                           00197618
           MOVE W-NUMCLIEN                 TO CDIR-CLIENTE              00197718
           MOVE TLNR-ENTIDAD               TO CDIR-ENTIDAD              00197818
           MOVE TLNR-CENTRO-ALTA           TO CDIR-CENTRO-ALTA          00197918
           MOVE TLNR-CUENTA                TO CDIR-CUENTA               00198018
           MOVE W-NUMERO-CARTA             TO CDIR-CARTA                00198118
           EXEC SQL                                                     00198218
                SELECT CDI_ESTADO_ACT                                   00198318
                      ,CDI_NETNAME_MOD                                  00198418
                      ,CDI_USERID_MOD                                   00198518
                      ,CDI_CENTRO_MOD                                   00198618
                      ,CDI_TIMEST_MOD                                   00198718
                INTO  :CDIR-ESTADO-ACT                                  00198818
                     ,:CDIR-NETNAME-MOD                                 00198918
                     ,:CDIR-USERID-MOD                                  00199018
                     ,:CDIR-CENTRO-MOD                                  00199118
                     ,:CDIR-TIMEST-MOD                                  00199218
                FROM BQDTCDI                                            00199318
               WHERE   CDI_CLIENTE      = :CDIR-CLIENTE                 00199418
                   AND CDI_ENTIDAD      = :CDIR-ENTIDAD                 00199518
                   AND CDI_CENTRO_ALTA  = :CDIR-CENTRO-ALTA             00199618
                   AND CDI_CUENTA       = :CDIR-CUENTA                  00199718
                   AND CDI_CARTA        = :CDIR-CARTA                   00199818
                   WITH UR                                              00199918
           END-EXEC                                                     00200018
                                                                        00200118
           EVALUATE SQLCODE                                             00200218
               WHEN ZEROS                                               00200318
                    ADD  1                   TO W-NUMERO-CARTA          00200421
               WHEN +100                                                00200718
                    PERFORM 235000-INSERT-BQDTCDI                       00200818
                    ADD  1                   TO W-NUMERO-CARTA          00200918
               WHEN OTHER                                               00201018
                    MOVE 'SELECT '           TO ABC-REFERENCIA          00201118
                    MOVE 'BQDTCDI'           TO ABC-OBJETO-ERROR        00201218
                    PERFORM 999998-ERROR-DB2                            00201318
            END-EVALUATE.                                               00201418
      *                                                                 00201518
      *---------------------*                                           00201618
       235000-INSERT-BQDTCDI.                                           00201718
      *---------------------*                                           00201818
           MOVE TLCR-CLIENTE                 TO CDIR-CLIENTE            00201918
           MOVE TLNR-ENTIDAD                 TO CDIR-ENTIDAD            00202018
           MOVE TLNR-CENTRO-ALTA             TO CDIR-CENTRO-ALTA        00202118
           MOVE TLNR-CUENTA                  TO CDIR-CUENTA             00202218
           MOVE W-NUMERO-CARTA               TO CDIR-CARTA              00202318
           MOVE N721-NUMRUC                  TO CDIR-CLAIDENT           00202418
           MOVE '3'                          TO CDIR-ESTADO-ACT         00202518
           MOVE CAA-FECHA-OPER2              TO CDIR-FECHA-ALTA         00202618
           MOVE CAA-FECHA-OPER2              TO CDIR-FECHA-ESTADO       00202718
           MOVE CAA-CENTRO-CONT              TO CDIR-CENTRO-MOD         00202818
           MOVE CAA-USERID                   TO CDIR-USERID-MOD         00202918
           MOVE CAA-TERMINAL                 TO CDIR-NETNAME-MOD.       00203018
           EXEC SQL                                                     00203118
                INSERT INTO BQDTCDI                                     00203218
                 ( CDI_CLIENTE                                          00203318
                  ,CDI_ENTIDAD                                          00203418
                  ,CDI_CENTRO_ALTA                                      00203518
                  ,CDI_CUENTA                                           00203618
                  ,CDI_CARTA                                            00203718
                  ,CDI_ESTADO_ACT                                       00203818
                  ,CDI_FECHA_ALTA                                       00203918
                  ,CDI_FECHA_ESTADO                                     00204018
                  ,CDI_CLAIDENT                                         00204118
                  ,CDI_CENTRO_MOD                                       00204218
                  ,CDI_USERID_MOD                                       00204318
                  ,CDI_NETNAME_MOD                                      00204418
                  ,CDI_TIMEST_MOD)                                      00204518
          VALUES (:CDIR-CLIENTE                                         00204618
                 ,:CDIR-ENTIDAD                                         00204718
                 ,:CDIR-CENTRO-ALTA                                     00204818
                 ,:CDIR-CUENTA                                          00204918
                 ,:CDIR-CARTA                                           00205018
                 ,:CDIR-ESTADO-ACT                                      00205118
                 ,:CDIR-FECHA-ALTA                                      00205218
                 ,:CDIR-FECHA-ESTADO                                    00205318
                 ,:CDIR-CLAIDENT                                        00205418
                 ,:CDIR-CENTRO-MOD                                      00205518
                 ,:CDIR-USERID-MOD                                      00205618
                 ,:CDIR-NETNAME-MOD                                     00205718
                 , CURRENT TIMESTAMP)                                   00205818
           END-EXEC                                                     00205918
                                                                        00206018
           EVALUATE SQLCODE                                             00206118
               WHEN ZEROS                                               00206218
                    CONTINUE                                            00206318
               WHEN -803                                                00206418
                    MOVE 'BQE0094'              TO CAA-COD-ERROR        00206518
                    MOVE 'CARTA DE INSTRUCCION' TO CAA-VAR1-ERROR       00206618
                    MOVE 'YA EXISTE EN CDI    ' TO CAA-VAR2-ERROR       00206718
                    PERFORM 300000-FINAL                                00206818
               WHEN OTHER                                               00206918
                    MOVE 'INSERT'               TO ABC-REFERENCIA       00207018
                    MOVE 'BQDTCDI'              TO ABC-OBJETO-ERROR     00207118
                    PERFORM 999998-ERROR-DB2                            00207218
           END-EVALUATE.                                                00207318
      *                                                                 00207418
           IF CORRECTO                                                  00207518
              IF TLNR-EST-TALONARIO = 'E' OR 'O'                        00207621
                 MOVE '1'                       TO W-EST-ANTE           00207718
                 MOVE '3'                       TO W-NUEVO-ESTADO       00207818
                 MOVE 'BQA0018'                 TO W-NUMERO-ERROR       00207918
                 MOVE 'ANULADA'                 TO W-MENSAJE-ERROR      00208018
                                                   W-ESTADO             00208118
                 MOVE 'INSERCION'               TO W-MODIFICACION       00208231
      *20220917-INI                                                     00208343
                 COMPUTE TLNR-NUM-CHE-DISP = TLNR-NUM-CHE-DISP - 1      00208443
      *20220917-FIN                                                     00208543
                 PERFORM 236000-UPDATE-BQDTTLN                          00208631
                 PERFORM 222000-UPDATE-FILA                             00208731
              ELSE                                                      00208831
                 SET NO-CORRECTO             TO TRUE                    00208931
                 MOVE 'BQE0094'              TO CAA-COD-ERROR           00209031
                 MOVE 'LA CARTA NO ESTA    ' TO CAA-VAR1-ERROR          00209131
                 MOVE 'DISPONIBLE          ' TO CAA-VAR2-ERROR          00209231
              END-IF                                                    00209318
           END-IF.                                                      00209418
      *                                                                 00209531
      *---------------------*                                           00209631
       236000-UPDATE-BQDTTLN.                                           00209731
      *---------------------*                                           00209831
      *20220917-INI                                                     00209943
      *    COMPUTE TLNR-NUM-CHE-DISP = TLNR-NUM-CHE-DISP - 1            00210043
      *20220917-FIN                                                     00210143
           MOVE CAA-ENTIDAD                     TO TLNR-ENTIDAD-TLN     00210331
           MOVE CAA-CENTRO-CONT                 TO TLNR-CENTRO-TLN      00210431
           MOVE CAA-USERID                      TO TLNR-USERID-TLN      00210531
      *20220917-INI                                                     00210655
      *    MOVE CAA-NETNAME                     TO TLNR-NETNAME-TLN     00210751
           MOVE CAA-TERMINAL-CONT               TO TLNR-NETNAME-TLN     00210853
      *20220917-FIN                                                     00210955
                                                                        00211031
           EXEC SQL                                                     00211131
                UPDATE  BQDTTLN                                         00211231
                  SET TLN_NUM_CHE_DISP  =  :TLNR-NUM-CHE-DISP,          00211331
                      TLN_ENTIDAD_TLN   =  :TLNR-ENTIDAD-TLN,           00211431
                      TLN_CENTRO_TLN    =  :TLNR-CENTRO-TLN,            00211531
                      TLN_USERID_TLN    =  :TLNR-USERID-TLN,            00211631
                      TLN_NETNAME_TLN   =  :TLNR-NETNAME-TLN,           00211731
                      TLN_TIMEST_TLN    =  CURRENT TIMESTAMP            00211831
      *20220917-INI                                                     00211955
      *        WHERE  TLN_ENTIDAD       =  :TLNR-ENTIDAD                00212054
      *          AND  TLN_CENTRO_ALTA   =  :TLNR-CENTRO-ALTA            00212155
      *          AND  TLN_CUENTA        =  :TLNR-CUENTA                 00212255
      *          AND  TLN_PRIM_CHEQUE   =  :TLNR-PRIM-CHEQUE            00212355
      *          AND  TLN_ULTI_CHEQUE   =  :TLNR-ULTI-CHEQUE            00212455
                 WHERE TLN_ENTIDAD         = :TLN-ENTIDAD      AND      00212554
                       TLN_CENTRO_ALTA     = :TLN-CENTRO-ALTA  AND      00212654
                       TLN_CUENTA          = :TLN-CUENTA       AND      00212754
                       TLN_PRIM_CHEQUE    <= :W-CHEQUE-C       AND      00212854
                       TLN_ULTI_CHEQUE    >= :W-CHEQUE-C                00212954
      *20220917-FIN                                                     00213155
           END-EXEC                                                     00213254
                                                                        00213354
           EVALUATE SQLCODE                                             00213454
               WHEN ZERO                                                00213554
                    CONTINUE                                            00213654
               WHEN OTHER                                               00213754
                    MOVE 'UPDATE'               TO ABC-REFERENCIA       00213854
                    MOVE 'BQDTTLN'              TO ABC-OBJETO-ERROR     00213954
                    PERFORM 999998-ERROR-DB2                            00214054
           END-EVALUATE.                                                00214154
      *                                                                 00214254
      *201502025-FIN                                                    00214354
      ******************************************************************00214454
      *                   281-OBTENER-COMISION                         *00214554
      * SE OBTIENE LA COMISION POR ANULACION DE TALONARIO.             *00214654
      ******************************************************************00214754
                                                                        00214854
       281-OBTENER-COMISION.                                            00214954
      *---------------------*                                           00215054
      *200710126-INI                                                    00215154
      *       INITIALIZE                 BRECCGR                        00215254
                                                                        00215354
      *       MOVE '5000'                TO CGR-CODIGO-COMIS            00215454
      *       MOVE CAA-FECHA-OPER2       TO CGR-FECHA-OPER              00215554
      *       MOVE MAER-DIVISA           TO CGR-DIVISA                  00215654
      *       MOVE CAA-CODTRAN           TO CGR-CLAVE-COMIS             00215754
                                                                        00215854
      *       EXEC CICS                                                 00215954
      *           LINK                                                  00216054
      *           PROGRAM ('BR7CCGR0')                                  00216154
      *           COMMAREA (BRECCGR)                                    00216254
      *           NOHANDLE                                              00216354
      *       END-EXEC                                                  00216454
      *------------------------------------------------------------     00216554
              INITIALIZE   BRECTPF.                                     00216654
              PERFORM 281010-LLENA-CAMPOS-COMIS.                        00216754
      *                                                                 00216854
              EXEC CICS LINK                                            00216954
                       PROGRAM  ('BR7CTPF0')                            00217054
                       COMMAREA (BRECTPF)                               00217154
                       NOHANDLE                                         00217254
              END-EXEC.                                                 00217354
                                                                        00217454
              IF EIBRESP EQUAL DFHRESP(NORMAL)                          00217554
                 EVALUATE CGR-COD-RET                                   00217654
                    WHEN '00'                                           00217754
                       MOVE CGR-IMPORTE-COMIS    TO W-CGR-IMP-COMI      00217854
                       IF   CGR-IMPORTE-COMIS >  0                      00217954
                            PERFORM 283-COBRAR-COMISION                 00218054
                       END-IF                                           00218154
                    WHEN '10'                                           00218254
                    WHEN '80'                                           00218354
                       SET NO-CORRECTO     TO TRUE                      00218454
                       MOVE CGR-COD-ERROR  TO CAA-COD-ERROR             00218554
                       MOVE CGR-VAR1-ERROR TO CAA-VAR1-ERROR            00218654
                       MOVE CGR-VAR2-ERROR TO CAA-VAR2-ERROR            00218754
                    WHEN '99'                                           00218854
                        MOVE 'BR7Ctpf0'           TO ABC-PROGRAMA       00218954
                        MOVE CGR-SQLCODE          TO SQLCODE            00219054
                        MOVE CGR-SQLCODE          TO SQLCODE            00219154
                        MOVE CGR-SQLERRM          TO SQLERRM            00219254
                        MOVE CGR-ABC-ABEND        TO ABC-OBJETO-ERROR   00219354
                        PERFORM 999998-ERROR-DB2                        00219454
                    WHEN OTHER                                          00219554
                        SET NO-CORRECTO             TO TRUE             00219654
                        MOVE 'COM. GRAL : BR7ctpf0' TO CAA-VAR1-ERROR   00219754
                        MOVE CON-ERR-ACCESO-MODULO  TO CAA-COD-ERROR    00219854
                  END-EVALUATE                                          00219954
              ELSE                                                      00220054
                  PERFORM 999999-ERROR-CICS                             00220154
              END-IF.                                                   00220254
      *200710126-FIN                                                    00220354
      ******************************************************************00220454
      *                                                                *00220554
      *               283-COBRAR-COMISION                              *00220654
      *                                                                *00220754
      * - SE COBRA COMISION SOLO EN EL CASO DE ANULACION DEL TALONARIO *00220854
      *                                                                *00220954
      ******************************************************************00221054
       283-COBRAR-COMISION.                                             00221154
                                                                        00221254
           IF CORRECTO                                                  00221354
              INITIALIZE                         BGECMIR                00221454
                                                                        00221554
              SET  MIR-PTR-CUA                TO CAA-PTR-CUA            00221654
              MOVE MAE-ENTIDAD                TO MIR-ENTIDAD            00221754
              MOVE MAE-CENTRO-ALTA            TO MIR-CENTRO-ALTA        00221854
              MOVE MAE-CUENTA                 TO MIR-CUENTA             00221954
              MOVE MAE-DIGICCC1               TO MIR-DIGICCC1           00222054
              MOVE MAE-DIGICCC2               TO MIR-DIGICCC2           00222154
              MOVE CAA-ENTIDAD                TO MIR-ENTIDAD-ORI        00222254
              MOVE CAA-CENTRO-CONT            TO MIR-CENTRO-ORI         00222354
              MOVE CAA-USERID                 TO MIR-USERID-ORI         00222454
              MOVE 'I'                        TO MIR-CAJERO-ORI         00222554
      *200310078-INI                                                    00222654
      *       MOVE CAA-NETNAME-CONT           TO MIR-NETNAME-ORI        00222754
              MOVE CAA-TERMINAL-CONT          TO MIR-NETNAME-ORI        00222854
      *200310078-FIN                                                    00222954
              MOVE '049'                      TO MIR-CODIGO             00223054
              MOVE W-CGR-IMP-COMI             TO MIR-IMPORTE            00223154
              MULTIPLY -1 BY MIR-IMPORTE                                00223254
              MOVE MIR-IMPORTE                TO W-MIR-IMPORTE          00223354
              MOVE CAA-FECHA-OPER2            TO MIR-FECHA-OPER         00223454
              MOVE CAA-HORA-TRANS             TO MIR-HORA-OPER          00223554
              MOVE CAA-FECHA-CONT2            TO MIR-FECHA-CONTA        00223654
              MOVE ZEROS                      TO MIR-CHEQUE             00223754
              MOVE SPACES                     TO MIR-REF-INTERNA        00223854
              MOVE 'COM'                      TO MIR-TIPO-CONTAB        00223954
              IF  MAE-DIVISA NOT EQUAL 'PEN'                            00224054
                  MOVE '7'                    TO MIR-IND-ORIGEN-OP      00224154
              ELSE                                                      00224254
                  MOVE '1'                    TO MIR-IND-ORIGEN-OP      00224354
              END-IF                                                    00224454
              MOVE 'AC'                       TO MIR-COD-PAIS           00224554
              MOVE 'N'                        TO MIR-IND-SUM-TOT        00224654
              MOVE 'M'                        TO MIR-IND-AOM            00224754
              MOVE 'R'                        TO MIR-IND-REALPRUE       00224854
              MOVE '0'                        TO MIR-IND-RETENCI        00224954
              MOVE ZEROS                      TO MIR-IMP-RET            00225054
              MOVE '000'                      TO MIR-CODIG-RET          00225154
              MOVE ZEROS                      TO MIR-DIASVAL-RET        00225254
              MOVE ZEROS                      TO MIR-NUMER-RET          00225354
              MOVE ZEROS                      TO MIR-IMP-MINIMO         00225454
              MOVE ZEROS                      TO MIR-NUMER-MOV-ANUL     00225554
              MOVE 'N'                        TO MIR-IND-CARGO-DISP     00225654
              MOVE 'N'                        TO MIR-IND-OPER-INTER     00225754
              MOVE 'N'                        TO MIR-IND-CARTA          00225854
              MOVE CAA-AUTORIZ                TO MIR-ERRORES-AUT        00225954
              MOVE 'BGE0515'                  TO MIR-CODI-ERROR(4)      00226054
              MOVE -9999999999999.99          TO W-LIMITE-AUT-9         00226154
              MOVE W-LIMITE-AUT               TO MIR-SITU-ERROR(4)      00226254
              MOVE 'N'                        TO MIR-IND-NOSEG          00226354
              MOVE 'N'                        TO MIR-IND-OPER-LBTA      00226454
              MOVE MAE-DIVISA                 TO MIR-DIVISA             00226554
              MOVE CAA-FECHA-OPER2            TO MIR-FECHA-VALOR        00226654
              MOVE ZEROS                      TO MIR-CLAVE-LIGAZON      00226754
              MOVE 'N'                        TO MIR-IND-OFFLINE        00226854
              EXEC CICS                                                 00226954
                 LINK PROGRAM('BG2CMIR0')                               00227054
                 COMMAREA(BGECMIR)                                      00227154
                 NOHANDLE                                               00227254
              END-EXEC                                                  00227354
                                                                        00227454
              IF EIBRESP EQUAL DFHRESP(NORMAL)                          00227554
                 IF MIR-COD-ERROR-DEV  NOT EQUAL SPACES AND             00227654
                    MIR-COD-ERROR-DEV  NOT EQUAL LOW-VALUES             00227754
                    EXEC CICS                                           00227854
                      SYNCPOINT ROLLBACK                                00227954
                    END-EXEC                                            00228054
                    IF EIBRESP EQUAL DFHRESP(NORMAL)                    00228154
                       SET NO-CORRECTO             TO TRUE              00228254
                       MOVE MIR-COD-ERROR-DEV      TO CAA-COD-ERROR     00228354
                       IF MIR-VAR1-ERROR NOT EQUAL TO LOW-VALUES        00228454
                          MOVE MIR-VAR1-ERROR      TO CAA-VAR1-ERROR    00228554
                       END-IF                                           00228654
                       IF MIR-VAR2-ERROR NOT EQUAL TO LOW-VALUES        00228754
                          MOVE MIR-VAR2-ERROR      TO CAA-VAR2-ERROR    00228854
                       END-IF                                           00228954
                       MOVE MIR-ERRORES-AUT        TO CAA-AUTORIZ       00229054
                       MOVE MIR-DISPO-AUT          TO W-IMPORTE-AST     00229154
                       MOVE W-IMPORTE-AST          TO CAA-REFER-AUTO    00229254
                       MOVE MIR-AUTORIZ            TO CAA-IND-AUTO      00229354
                       MOVE MIR-IMPORTE            TO CAA-IMPORTE-AUTO  00229454
                    ELSE                                                00229554
                       PERFORM 999999-ERROR-CICS                        00229654
                    END-IF                                              00229754
                 ELSE                                                   00229854
                    MOVE 'BGA0025'               TO CAA-COD-AVISO1      00229954
                    MOVE MIR-SALDO-DES           TO MAER-SALDO-DISPUE   00230054
                    IF MIR-COD-AVIS1-DEV NOT EQUAL SPACES AND           00230154
                       MIR-COD-AVIS1-DEV NOT EQUAL LOW-VALUES           00230254
                       MOVE MIR-COD-AVIS1-DEV    TO CAA-COD-AVISO1      00230354
                       MOVE MIR-VAR1-AVIS1       TO CAA-VAR1-AVISO1     00230454
                       MOVE MIR-VAR1-AVIS1       TO CAA-VAR1-AVISO1     00230554
                       MOVE MIR-VAR2-AVIS1       TO CAA-VAR2-AVISO1     00230654
                    END-IF                                              00230754
                    IF MIR-COD-AVIS2-DEV NOT EQUAL SPACES AND           00230854
                       MIR-COD-AVIS2-DEV NOT EQUAL LOW-VALUES           00230954
                       MOVE MIR-COD-AVIS2-DEV TO CAA-COD-AVISO2         00231054
                       MOVE MIR-VAR1-AVIS1    TO CAA-VAR1-AVISO2        00231154
                       MOVE MIR-VAR2-AVIS1    TO CAA-VAR2-AVISO2        00231254
                    END-IF                                              00231354
                 END-IF                                                 00231454
              ELSE                                                      00231554
                 PERFORM 999998-ERROR-DB2                               00231654
              END-IF                                                    00231754
           END-IF.                                                      00231854
                                                                        00231954
      *200710126-ini                                                    00232054
       281010-LLENA-CAMPOS-COMIS.                                       00232154
      *--------------------------*                                      00232254
              MOVE '5000'                TO CGR-CODIGO-COMIS.           00232354
              MOVE 'B721'                TO CGR-CLAVE-COMIS.            00232454
              MOVE CAA-FECHA-OPER2       TO CGR-FECHA-OPER.             00232554
              MOVE MAE-DIVISA            TO CGR-DIVISA.                 00232654
              MOVE N721-CCC(1:4)         TO CGR-ENTIDAD.                00232754
              MOVE N721-CCC(5:4)         TO CGR-CENTRO.                 00232854
              MOVE N721-CCC(11:10)       TO CGR-CUENTA.                 00232954
      *200710126-fin                                                    00233054
                                                                        00233154
001283******************************************************************00233254
001284*                                                                *00233354
001285*               240000-OPCION-3                                  *00233454
001286*                                                                *00233554
001287* - MARCAR UN CHEQUE COMO DISPONIBLE.                            *00233654
001288*                                                                *00233754
001289*     - SOLO CAMBIARAN AQUELLOS CHEQUES QUE ESTEN ANULADOS O     *00233854
001290*       PERDIDOS(Y CUYO ESTADO ANTERIOR FUERA DISPONIBLE)        *00233954
001291*                                                                *00234054
001292******************************************************************00234154
001293** IPROB-01 ******************************************************00234254
001294*240000-OPCION-3.                                                 00234354
001295*                                                                 00234454
001296*    PERFORM 221000-ACCEDE-BQDTTLN                                00234554
001297*                                                                 00234654
001298*    IF CORRECTO                                                  00234754
001299*       MOVE TLN-ESTADO-CHEQUES        TO TLNR-ESTADO-CHEQUES     00234854
001300*       COMPUTE A-CONT = W-CHEQUE-C - TLN-PRIM-CHEQUE + 1         00234954
001301*       IF TLN-88-ANULADO(A-CONT) OR                              00235054
001302*          TLN-88-PERDIDO(A-CONT)                                 00235154
001303*          EXEC SQL                                               00235254
001304*             SELECT CHQ_LIBRES                                   00235354
001305*               INTO :W-LIBRES                                    00235454
001306*               FROM BQDTCHQ                                      00235554
001307*              WHERE CHQ_ENTIDAD = :TLN-ENTIDAD     AND           00235654
001308*                    CHQ_CENTRO  = :TLN-CENTRO-ALTA AND           00235754
001309*                    CHQ_CUENTA  = :TLN-CUENTA      AND           00235854
001310*                    CHQ_CHEQUE  = :W-CHEQUE-C                    00235954
001311*          END-EXEC                                               00236054
001312*          EVALUATE SQLCODE                                       00236154
001313*             WHEN ZEROS                                          00236254
001314*                SET NO-CORRECTO TO TRUE                          00236354
001315*                MOVE 'BQE0056'              TO CAA-COD-ERROR     00236454
001316*                MOVE 'REG/CONF O PAG.PARC.' TO CAA-VAR1-ERROR    00236554
001317*                MOVE '6'                    TO CAA-VAR2-ERROR    00236654
001318*             WHEN +100                                           00236754
001319*                MOVE '0'                 TO TLNR-ESTADO(A-CONT)  00236854
001320*                MOVE 'BQA0002'           TO W-NUMERO-ERROR       00236954
001321*                MOVE 'DISPONIBLE'        TO W-MENSAJE-ERROR      00237054
001322*                                            W-ESTADO             00237154
001323*                PERFORM 222000-UPDATE-FILA                       00237254
001324*                PERFORM 223000-GRABA-VALI                        00237354
001325*             WHEN OTHER                                          00237454
001326*                MOVE 'SELECT BQDTCHQ'    TO ABC-REFERENCIA       00237554
001327*                MOVE 'BQDTCHQ'           TO ABC-OBJETO-ERROR     00237654
001328*                PERFORM 999998-ERROR-DB2                         00237754
001329*          END-EVALUATE                                           00237854
001330*       ELSE                                                      00237954
001331*          SET NO-CORRECTO                TO TRUE                 00238054
001332*          MOVE 'BQE0014'                 TO CAA-COD-ERROR        00238154
001333*          MOVE 'ANULADO O PERDIDO'       TO CAA-VAR1-ERROR       00238254
001334*       END-IF                                                    00238354
001335*    END-IF.                                                      00238454
001337*---------------*                                                 00238554
001337 240000-OPCION-3.                                                 00238654
001337*---------------*                                                 00238754
001338      PERFORM 224000-ACCEDE-BQDTCHQ                               00238854
001339      EVALUATE SQLCODE                                            00238954
001340         WHEN ZEROS                                               00239054
001341             IF (CHQR-ESTADO-CHEQUE = CON-ANULADO   OR            00239154
001342                CHQR-ESTADO-CHEQUE  = CON-PERDIDO)  AND           00239254
001343                CHQR-ESTADO-ANTERI  = CON-DISPONIBLE              00239354
      *20220917-INI                                                     00239456
                      IF CHQR-ESTADO-CHEQUE = CON-ANULADO               00239556
                         MOVE 'SI' TO WS-CHQ-ANU                        00239656
                      ELSE                                              00239756
                         MOVE 'NO' TO WS-CHQ-ANU                        00239856
                      END-IF                                            00239956
      *20220917-FIN                                                     00240056
001344                                                                  00240156
001345                MOVE CON-DISPONIBLE       TO W-NUEVO-ESTADO       00240256
001346                MOVE 'BQA0002'            TO W-NUMERO-ERROR       00240356
001347                MOVE 'DISPONIBLE'         TO W-MENSAJE-ERROR      00240456
001348                                             W-ESTADO             00240556
001349                PERFORM 224100-UPDATE-BQDTCHQ                     00240656
      *20220917-INI                                                     00240756
                      SET SI-ACCEDE-TLN TO TRUE                         00240856
                      PERFORM 224110-ACTUAL-BQDTTLN                     00240956
                      IF CORRECTO                                       00241056
      *20220917-FIN                                                     00241156
001350                  MOVE 'MODIFICACION'       TO W-MODIFICACION     00241256
001351                  PERFORM 222000-UPDATE-FILA                      00241356
      *201009063-INI                                                    00241456
                        IF  CHQR-ESTADO-ANTERI = CON-ANULADO            00241556
                        AND CHQR-CLASE-CHEQUE = '3'                     00241656
                        AND CORRECTO                                    00241756
                          MOVE WSC-DEBE  TO WSC-IND-CAR-ABO             00241856
                          PERFORM 259200-PREPARAR-CONTABLE              00241956
                          PERFORM 259300-CONTABILIZAR-VALORADO          00242056
                        END-IF                                          00242156
      *201009063-FIN                                                    00242256
001352*               PERFORM 223000-GRABA-VALI                         00242356
      *20220917-INI                                                     00242456
                      END-IF                                            00242556
      *20220917-fin                                                     00242656
001353             ELSE                                                 00242756
001354                SET NO-CORRECTO           TO TRUE                 00242856
001355                MOVE 'BQE0014'            TO CAA-COD-ERROR        00242956
001356                MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR       00243056
001357             END-IF                                               00243156
001358         WHEN +100                                                00243256
001359             SET NO-CORRECTO           TO TRUE                    00243356
001360             MOVE 'BQE0014'            TO CAA-COD-ERROR           00243456
001361             MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR          00243556
001362         WHEN OTHER                                               00243656
001363            MOVE 'SELECT BQDTCHQ'              TO ABC-REFERENCIA  00243756
001364            MOVE 'BQDTCHQ'                     TO ABC-OBJETO-ERROR00243856
001365            PERFORM 999998-ERROR-DB2                              00243956
001366      END-EVALUATE.                                               00244056
001367** FPROB-01 ******************************************************00244156
001368/                                                                 00244256
001369******************************************************************00244356
001370*                                                                *00244456
001371*               250000-OPCION-4                                  *00244556
001372*                                                                *00244656
001373* - MARCAR UN CHEQUE COMO PAGADO POR LA OFICINA.                 *00244756
001374*                                                                *00244856
001375*     - SOLO CAMBIARAN AQUELLOS CHEQUES QUE ESTEN DISPONIBLES.   *00244956
001376*                                                                *00245056
001377******************************************************************00245156
001378** IPROB-01 ******************************************************00245256
001379*250000-OPCION-4.                                                 00245356
001380*                                                                 00245456
001381*    PERFORM 221000-ACCEDE-BQDTTLN                                00245556
001382*                                                                 00245656
001383*    IF CORRECTO                                                  00245756
001384*       MOVE TLN-ESTADO-CHEQUES        TO TLNR-ESTADO-CHEQUES     00245856
001385*       COMPUTE A-CONT = W-CHEQUE-C - TLN-PRIM-CHEQUE + 1         00245956
001386*       IF TLN-88-DISPONIBLE(A-CONT)                              00246056
001387*          MOVE '4'                    TO TLNR-ESTADO(A-CONT)     00246156
001388*          MOVE 'BQA0002'              TO W-NUMERO-ERROR          00246256
001389*          MOVE 'PAGADO POR OFICINA'   TO W-MENSAJE-ERROR         00246356
001390*          PERFORM 222000-UPDATE-FILA                             00246456
001391*       ELSE                                                      00246556
001392*          SET NO-CORRECTO             TO TRUE                    00246656
001393*          MOVE 'BQE0014'              TO CAA-COD-ERROR           00246756
001394*          MOVE 'DISPONIBLE'           TO CAA-VAR1-ERROR          00246856
001395*       END-IF                                                    00246956
001396*    END-IF.                                                      00247056
001397 250000-OPCION-4.                                                 00247156
001398      PERFORM 224000-ACCEDE-BQDTCHQ                               00247256
001399      EVALUATE SQLCODE                                            00247356
001400         WHEN ZEROS                                               00247456
001401             IF CHQR-ESTADO-CHEQUE = CON-DISPONIBLE               00247556
001402                MOVE CON-PAG-TOT-OFI      TO W-NUEVO-ESTADO       00247656
001403                MOVE 'BQA0002'            TO W-NUMERO-ERROR       00247756
001404                MOVE 'PAG. POR OFICINA'   TO W-MENSAJE-ERROR      00247856
001405                                             W-ESTADO             00247956
001406                PERFORM 224100-UPDATE-BQDTCHQ                     00248056
001407                MOVE 'MODIFICACION'       TO W-MODIFICACION       00248156
001408                PERFORM 222000-UPDATE-FILA                        00248256
001409*               PERFORM 223000-GRABA-VALI                         00248356
001410             ELSE                                                 00248456
001411                SET NO-CORRECTO           TO TRUE                 00248556
001412                MOVE 'BQE0014'            TO CAA-COD-ERROR        00248656
001413                MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR       00248756
001414             END-IF                                               00248856
001415         WHEN +100                                                00248956
001416             PERFORM 221000-ACCEDE-BQDTTLN                        00249056
001417             EVALUATE SQLCODE                                     00249156
001418                 WHEN ZEROS                                       00249256
001419                     IF TLNR-EST-TALONARIO = CON-ENTRE-CLIENTE    00249356
001420                        MOVE CON-PAG-TOT-OFI    TO W-NUEVO-ESTADO 00249456
001421                        MOVE CON-DISPONIBLE     TO W-EST-ANTE     00249556
001422                                                                  00249656
001423                        MOVE 'BQA0002'          TO W-NUMERO-ERROR 00249756
001424                        MOVE 'PAG. POR OFICINA' TO W-MENSAJE-ERROR00249856
001425                                                   W-ESTADO       00249956
001426                                                                  00250056
001427                        PERFORM 225000-INSERT-BQDTCHQ             00250156
001428                        MOVE 'INSERCION'  TO W-MODIFICACION       00250256
001429                        PERFORM 222000-UPDATE-FILA                00250356
001430*                       PERFORM 223000-GRABA-VALI                 00250456
001431                     ELSE                                         00250556
001432                     SET NO-CORRECTO           TO TRUE            00250656
001433                     MOVE 'BQE0014'            TO CAA-COD-ERROR   00250756
001434                     MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR  00250856
001435                     END-IF                                       00250956
001436                 WHEN +100                                        00251056
001437                     SET NO-CORRECTO TO TRUE                      00251156
001438                     MOVE 'BQE0016'            TO CAA-COD-ERROR   00251256
001439                 WHEN OTHER                                       00251356
001440                     MOVE 'BQDTTLN'            TO ABC-OBJETO-ERROR00251456
001441                     PERFORM 999998-ERROR-DB2                     00251556
001442             END-EVALUATE                                         00251656
001443         WHEN OTHER                                               00251756
001444            MOVE 'SELECT BQDTCHQ'              TO ABC-REFERENCIA  00251856
001445            MOVE 'BQDTCHQ'                     TO ABC-OBJETO-ERROR00251956
001446            PERFORM 999998-ERROR-DB2                              00252056
001447      END-EVALUATE.                                               00252156
001448** FPROB-01 ******************************************************00252256
001449/                                                                 00252356
001451******************************************************************00252456
001452*                                                                *00252556
001453*               260000-OPCION-5                                  *00252656
001454*                                                                *00252756
001455* - MARCAR UN CHEQUE COMO PAGADO EN PARTE POR LA OFICINA.        *00252856
001456*                                                                *00252956
001457*     - SOLO CAMBIARAN AQUELLOS CHEQUES QUE ESTEN PAGADOS POR    *00253056
001458*       LA OFICINA.                                              *00253156
001459*                                                                *00253256
001460******************************************************************00253356
001461** IPROB-01 ******************************************************00253456
001462*                                                                 00253556
001463*260000-OPCION-5.                                                 00253656
001464*                                                                 00253756
001465*    PERFORM 221000-ACCEDE-BQDTTLN                                00253856
001466*                                                                 00253956
001467*    IF CORRECTO                                                  00254056
001468*       MOVE TLN-ESTADO-CHEQUES        TO TLNR-ESTADO-CHEQUES     00254156
001469*       COMPUTE A-CONT = W-CHEQUE-C - TLN-PRIM-CHEQUE + 1         00254256
001470*       IF TLN-88-PAG-TOT-OFI(A-CONT)                             00254356
001471*          MOVE '6'                       TO TLNR-ESTADO(A-CONT)  00254456
001472*          MOVE 'BQA0002'                 TO W-NUMERO-ERROR       00254556
001473*          MOVE 'PAG. PARTE POR OFIC.'    TO W-MENSAJE-ERROR      00254656
001474*                                                                 00254756
001475*          MOVE SPACES                    TO W-LIBRES             00254856
001476*          PERFORM 224100-UPDATE-BQDTCHQ                          00254956
001477*          IF SQLCODE = +100                                      00255056
001478*             SET CORRECTO                TO TRUE                 00255156
001479*             MOVE SPACES                 TO CAA-COD-ERROR        00255256
001480*          END-IF                                                 00255356
001481*                                                                 00255456
001482*          PERFORM 222000-UPDATE-FILA                             00255556
001483*       ELSE                                                      00255656
001484*          SET NO-CORRECTO                TO TRUE                 00255756
001485*          MOVE 'BQE0014'                 TO CAA-COD-ERROR        00255856
001486*          MOVE 'PAGADO POR OFICINA'      TO CAA-VAR1-ERROR       00255956
001487*       END-IF                                                    00256056
001488*    END-IF.                                                      00256156
001490/                                                                 00256256
001491******************************************************************00256356
001492*                                                                *00256456
001493*               270000-OPCION-6                                  *00256556
001494*                                                                *00256656
001495* - MARCAR UN CHEQUE COMO REG/CONF PENDIENTE                     *00256756
001496*                                                                *00256856
001497*     - SOLO CAMBIARAN AQUELLOS CHEQUES QUE ESTEN PERDIDOS Y     *00256956
001498*       CUYO ESTADO ANTERIOR FUERA REG/CONF PENDI O PAG PARCIAL  *00257056
001499*                                                                *00257156
001500******************************************************************00257256
001501*                                                                 00257356
001502*270000-OPCION-6.                                                 00257456
001503*                                                                 00257556
001504*    PERFORM 221000-ACCEDE-BQDTTLN                                00257656
001505*                                                                 00257756
001506*    IF CORRECTO                                                  00257856
001507*       MOVE TLN-ESTADO-CHEQUES        TO TLNR-ESTADO-CHEQUES     00257956
001508*                                                                 00258056
001509*       COMPUTE A-CONT = W-CHEQUE-C - TLN-PRIM-CHEQUE + 1         00258156
001510*                                                                 00258256
001511*       IF TLN-88-PERDIDO(A-CONT)                                 00258356
001512*          EXEC SQL                                               00258456
001513*               SELECT  CHQ_LIBRES                                00258556
001514*                 INTO :W-LIBRES                                  00258656
001515*                 FROM  BQDTCHQ                                   00258756
001516*                WHERE  CHQ_ENTIDAD = :TLN-ENTIDAD     AND        00258856
001517*                       CHQ_CENTRO  = :TLN-CENTRO-ALTA AND        00258956
001518*                       CHQ_CUENTA  = :TLN-CUENTA      AND        00259056
001519*                       CHQ_CHEQUE  = :W-CHEQUE-C                 00259156
001520*          END-EXEC                                               00259256
001521*                                                                 00259356
001522*          EVALUATE SQLCODE                                       00259456
001523*             WHEN ZEROS                                          00259556
001524*                  MOVE W-ESTADO-ANT        TO TLNR-ESTADO(A-CONT)00259656
001525*                  MOVE 'BQA0002'           TO W-NUMERO-ERROR     00259756
001526*                                                                 00259856
001527*                  EVALUATE W-ESTADO-ANT                          00259956
001528*                     WHEN '9'                                    00260056
001529*                        MOVE 'CONF. PENDI.'   TO  W-MENSAJE-ERROR00260156
001530*                                                  W-ESTADO       00260256
001531*                     WHEN 'A'                                    00260356
001532*                        MOVE 'REGI. PENDI.'   TO  W-MENSAJE-ERROR00260456
001533*                                                  W-ESTADO       00260556
001534*                     WHEN '5'                                    00260656
001535*                        MOVE 'PAG. PAR. CPD'  TO  W-MENSAJE-ERROR00260756
001536*                                                  W-ESTADO       00260856
001537*                     WHEN '6'                                    00260956
001538*                        MOVE 'PAG. PAR. OFI'  TO  W-MENSAJE-ERROR00261056
001539*                                                  W-ESTADO       00261156
001540*                  END-EVALUATE                                   00261256
001541*                                                                 00261356
001542*                  MOVE SPACES                 TO  W-ESTADO-ANT   00261456
001543*                  PERFORM 224100-UPDATE-BQDTCHQ                  00261556
001544*                                                                 00261656
001545*                  IF CORRECTO                                    00261756
001546*                     PERFORM 222000-UPDATE-FILA                  00261856
001547*                     PERFORM 223000-GRABA-VALI                   00261956
001548*                  END-IF                                         00262056
001549*             WHEN +100                                           00262156
001550*                  SET NO-CORRECTO TO TRUE                        00262256
001551*                  MOVE 'BQE0056'              TO CAA-COD-ERROR   00262356
001552*                  MOVE 'DISPONIBLE'           TO CAA-VAR1-ERROR  00262456
001553*                  MOVE '3'                    TO CAA-VAR2-ERROR  00262556
001554*             WHEN OTHER                                          00262656
001555*                  MOVE 'SELECT BQDTCHQ' TO ABC-REFERENCIA        00262756
001556*                  MOVE 'BQDTCHQ'        TO ABC-OBJETO-ERROR      00262856
001557*                  PERFORM 999998-ERROR-DB2                       00262956
001558*          END-EVALUATE                                           00263056
001559*       ELSE                                                      00263156
001560*          SET NO-CORRECTO             TO TRUE                    00263256
001561*          MOVE 'BQE0014'              TO CAA-COD-ERROR           00263356
001562*          MOVE 'PERDIDO'              TO CAA-VAR1-ERROR          00263456
001563*       END-IF                                                    00263556
001564*    END-IF.                                                      00263656
001565*                                                                 00263756
001566 270000-OPCION-6.                                                 00263856
001567      PERFORM 224000-ACCEDE-BQDTCHQ                               00263956
001568      EVALUATE SQLCODE                                            00264056
001569         WHEN ZEROS                                               00264156
001570             IF CHQR-ESTADO-CHEQUE   = CON-PERDIDO    AND         00264256
001571                (CHQR-ESTADO-ANTERI  = CON-REGI-PENDI OR          00264356
001572                CHQR-ESTADO-ANTERI   = CON-CONF-PENDI)            00264456
001573                                                                  00264556
001574                MOVE 'BQA0002'            TO W-NUMERO-ERROR       00264656
001575                IF CHQR-ESTADO-ANTERI = CON-REGI-PENDI            00264756
001576                    MOVE 'REGI. PENDI'        TO W-MENSAJE-ERROR  00264856
001577                                                 W-ESTADO         00264956
001578                    MOVE CON-REGI-PENDI       TO W-NUEVO-ESTADO   00265056
001579                ELSE                                              00265156
001580                    MOVE 'CONF. PENDI'        TO W-MENSAJE-ERROR  00265256
001581                                                 W-ESTADO         00265356
001582                    MOVE CON-CONF-PENDI       TO W-NUEVO-ESTADO   00265456
001583                END-IF                                            00265556
001584                PERFORM 224100-UPDATE-BQDTCHQ                     00265656
001585                MOVE 'MODIFICACION'       TO W-MODIFICACION       00265756
001586                PERFORM 222000-UPDATE-FILA                        00265856
001587*               PERFORM 223000-GRABA-VALI                         00265956
001588             ELSE                                                 00266056
001589                SET NO-CORRECTO           TO TRUE                 00266156
001590                MOVE 'BQE0014'            TO CAA-COD-ERROR        00266256
001591                MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR       00266356
001592             END-IF                                               00266456
001593         WHEN +100                                                00266556
001594             SET NO-CORRECTO           TO TRUE                    00266656
001595             MOVE 'BQE0014'            TO CAA-COD-ERROR           00266756
001596             MOVE 'QUE PERMITA OPCION' TO CAA-VAR1-ERROR          00266856
001597         WHEN OTHER                                               00266956
001598            MOVE 'SELECT BQDTCHQ'              TO ABC-REFERENCIA  00267056
001599            MOVE 'BQDTCHQ'                     TO ABC-OBJETO-ERROR00267156
001600            PERFORM 999998-ERROR-DB2                              00267256
001601      END-EVALUATE.                                               00267356
001602** FPROB-01 ******************************************************00267456
001603/                                                                 00267556
001604******************************************************************00267656
001605*                                                                *00267756
001606*               280000-OPCION-7                                  *00267856
001607*                                                                *00267956
001608* - MARCAR UN CHEQUE COMO INOPERATIVO POR SU IMPORTE O POR SU    *00268056
001609*   IMPORTE + NUMERO DE CHEQUE. ESTA OPCION NO BUSCA EN LA TABLA *00268156
001610*   DE TALONARIOS PUES PUEDEN VENIR CHEQUES QUE NO EXISTAN EN    *00268256
001611*   DICHA TABLA.                                                 *00268356
001612*                                                                *00268456
001613******************************************************************00268556
001614** IPROB-01 ******************************************************00268656
001615*                                                                 00268756
001616*280000-OPCION-7.                                                 00268856
001617*                                                                 00268956
001618*    PERFORM 281000-ACCEDE-BQDTSTP                                00269056
001619*                                                                 00269156
001620*    IF CORRECTO   AND   WS-CONTA-STP  >  ZEROS                   00269256
001621*       MOVE 'BQE0062'   TO   CAA-COD-ERROR                       00269356
001622*       SET NO-CORRECTO  TO   TRUE                                00269456
001623*    END-IF                                                       00269556
001624*                                                                 00269656
001625*    IF CORRECTO                                                  00269756
001626*       PERFORM 282000-INSERTA-BQDTSTP                            00269856
001627*    END-IF                                                       00269956
001628*                                                                 00270056
001629*    IF CORRECTO                                                  00270156
001630*       MOVE 'S'       TO   WS-MARCA-STP                          00270256
001631*       PERFORM 283000-UPDATE-BGDTMAE                             00270356
001632*    END-IF                                                       00270456
001633*                                                                 00270556
001634*    IF CORRECTO                                                  00270656
001635*       PERFORM 284000-INSERT-MODIFI                              00270756
001636*    END-IF                                                       00270856
001637*                                                                 00270956
001638*    IF CORRECTO AND                                              00271056
001639*       N721-IMPCOMI NUMERIC AND                                  00271156
001640*       N721-IMPCOMI GREATER ZEROS                                00271256
001641*       PERFORM 285000-ABONO-CTA-ESPERA                           00271356
001642*    END-IF.                                                      00271456
001643*                                                                 00271556
001644******************************************************************00271656
001645*                                                                *00271756
001646*                    285000-ABONO-CTA-ESPERA                     *00271856
001647*                                                                *00271956
001648*                                                                *00272056
001649******************************************************************00272156
001650*                                                                 00272256
001651*285000-ABONO-CTA-ESPERA.                                         00272356
001652*                                                                 00272456
001653*    MOVE '007'                     TO MIR-CODIGO                 00272556
001654*    MOVE SPACES                    TO MIR-CODI-ERROR(9)          00272656
001655*    MOVE SPACES                    TO MIR-OBSERVA                00272756
001656*    MOVE N721-IMPCOMI              TO MIR-IMPORTE                00272856
001657*    MOVE T209-ENTICOMI             TO MIR-ENTIDAD                00272956
001658*    MOVE T209-OFICOMI              TO MIR-CENTRO-ALTA            00273056
001659*    MOVE T209-CTACOMI              TO MIR-CUENTA                 00273156
001660*    MOVE SPACES                    TO MIR-DIGICCC1               00273256
001661*                                      MIR-DIGICCC2               00273356
001662*    MOVE SPACES                    TO MIR-FECHA-VALOR            00273456
001663*    MOVE SPACES                    TO MIR-PONER-CONF-REGI        00273556
001664*    MOVE SPACES                    TO MIR-IND-CARTA              00273656
001665*    MOVE ZEROS                     TO MIR-CHEQUE                 00273756
001666*    MOVE '044'                     TO MIR-TIPO-CONTAB            00273856
001667*    MOVE SPACES                    TO MIR-TS-AVISOS              00273956
001668*    PERFORM 999999-FORMATEO-COMM                                 00274056
001669*    PERFORM 999999-LLAMADA-BG2CMIR0                              00274156
001670*                                                                 00274256
001671*    MOVE T209-ENTICOMI             TO MIR-ENTIDAD                00274356
001672*    MOVE T209-OFICOMI              TO MIR-CENTRO-ALTA            00274456
001673*    MOVE T209-CTACOMI              TO MIR-CUENTA                 00274556
001674*    MOVE SPACES                    TO MIR-DIGICCC1               00274656
001675*                                      MIR-DIGICCC2               00274756
001676*    MOVE '001'                     TO MIR-CODIGO                 00274856
001677*    MOVE SPACES                    TO MIR-CODI-ERROR(9)          00274956
001678*    MOVE SPACES                    TO MIR-OBSERVA                00275056
001679*    MOVE N721-IMPCOMI              TO MIR-IMPORTE                00275156
001680*    MULTIPLY -1                    BY MIR-IMPORTE                00275256
001681*    MOVE T209-ENTICOMI             TO MIR-ENTIDAD                00275356
001682*    MOVE T209-OFICOMI              TO MIR-CENTRO-ALTA            00275456
001683*    MOVE T209-CTACOMI              TO MIR-CUENTA                 00275556
001684*    MOVE SPACES                    TO MIR-DIGICCC1               00275656
001685*                                   MIR-DIGICCC2                  00275756
001686*    MOVE SPACES                    TO MIR-FECHA-VALOR            00275856
001687*    MOVE SPACES                    TO MIR-PONER-CONF-REGI        00275956
001688*    MOVE SPACES                    TO MIR-IND-CARTA              00276056
001689*    MOVE ZEROS                     TO MIR-CHEQUE                 00276156
001690*    MOVE T209-TIPOCONT             TO MIR-TIPO-CONTAB            00276256
001691*    MOVE SPACES                    TO MIR-TS-AVISOS              00276356
001692*    PERFORM 999999-FORMATEO-COMM                                 00276456
001693*    PERFORM 999999-LLAMADA-BG2CMIR0                              00276556
001694*                                                                 00276656
001695*    MOVE N721-CCC(1:4)             TO MIR-ENTIDAD                00276756
001696*    MOVE N721-CCC(5:4)             TO MIR-CENTRO-ALTA            00276856
001697*    MOVE N721-CCC(11:10)           TO MIR-CUENTA                 00276956
001698*    MOVE SPACES                    TO MIR-DIGICCC1               00277056
001699*                                      MIR-DIGICCC2               00277156
001700*    MOVE '017'                     TO MIR-CODIGO                 00277256
001701*    MOVE SPACES                    TO MIR-CODI-ERROR(9)          00277356
001702*    MOVE SPACES                    TO MIR-OBSERVA                00277456
001703*    MOVE N721-IMPCOMI              TO MIR-IMPORTE                00277556
001704*    MULTIPLY -1                    BY MIR-IMPORTE                00277656
001705*    MOVE SPACES                    TO MIR-FECHA-VALOR            00277756
001706*    MOVE SPACES                    TO MIR-PONER-CONF-REGI        00277856
001707*    MOVE SPACES                    TO MIR-IND-CARTA              00277956
001708*    MOVE ZEROS                     TO MIR-CHEQUE                 00278056
001709*    MOVE '044'                     TO MIR-TIPO-CONTAB            00278156
001710*    MOVE SPACES                    TO MIR-TS-AVISOS              00278256
001711*    PERFORM 999999-FORMATEO-COMM                                 00278356
001712*    PERFORM 999999-LLAMADA-BG2CMIR0.                             00278456
001713*                                                                 00278556
001714*    IF CORRECTO                                                  00278656
001715*       MOVE 'BGA0001'       TO   CAA-COD-AVISO1                  00278756
001716*    END-IF.                                                      00278856
001717/                                                                 00278956
001718******************************************************************00279056
001719*                                                                *00279156
001720*               281000-ACCEDE-BQDTSTP                            *00279256
001721*                                                                *00279356
001722******************************************************************00279456
001723*                                                                 00279556
001724*281000-ACCEDE-BQDTSTP.                                           00279656
001725*                                                                 00279756
001726*    MOVE ZEROS              TO   WS-CONTA-STP                    00279856
001727*    MOVE MAE-ENTIDAD        TO   STP-ENTIDAD                     00279956
001728*    MOVE MAE-CENTRO-ALTA    TO   STP-CENTRO-ALTA                 00280056
001729*    MOVE MAE-CUENTA         TO   STP-CUENTA                      00280156
001730*    MOVE N721-IMPORTE       TO   WS-IMPORTE-ABS                  00280256
001731*    MOVE WS-IMPORTE-ABS     TO   STP-IMPORTE                     00280356
001732*    MOVE WS-CHEQUE-STP      TO   STP-CHEQUE                      00280456
001733*                                                                 00280556
001734*    EXEC SQL                                                     00280656
001735*       SELECT   COUNT(*)                                         00280756
001736*         INTO  :WS-CONTA-STP                                     00280856
001737*         FROM   BQDTSTP                                          00280956
001738*        WHERE   STP_ENTIDAD      = :STP-ENTIDAD      AND         00281056
001739*                STP_CENTRO_ALTA  = :STP-CENTRO-ALTA  AND         00281156
001740*                STP_CUENTA       = :STP-CUENTA       AND         00281256
001741*                STP_IMPORTE      = :STP-IMPORTE     AND          00281356
001742*               (STP_CHEQUE       = :STP-CHEQUE   OR              00281456
001743*                STP_CHEQUE       = 99999999)                     00281556
001744*    END-EXEC                                                     00281656
001745*                                                                 00281756
001746*    IF SQLCODE   NOT EQUAL   ZEROS                               00281856
001747*       MOVE 'BQDTSTP'         TO   ABC-OBJETO-ERROR              00281956
001748*       MOVE 'SELECT C'        TO   ABC-REFERENCIA                00282056
001749*       PERFORM 999998-ERROR-DB2                                  00282156
001750*    END-IF.                                                      00282256
001751*                                                                 00282356
001752/                                                                 00282456
001753******************************************************************00282556
001754*                                                                *00282656
001755*               282000-INSERTA-BQDTSTP                           *00282756
001756*                                                                *00282856
001757******************************************************************00282956
001758*                                                                 00283056
001759*282000-INSERTA-BQDTSTP.                                          00283156
001760*                                                                 00283256
001761*    MOVE MAE-ENTIDAD        TO   STP-ENTIDAD                     00283356
001762*    MOVE MAE-CENTRO-ALTA    TO   STP-CENTRO-ALTA                 00283456
001763*    MOVE MAE-CUENTA         TO   STP-CUENTA                      00283556
001764*    MOVE N721-IMPORTE       TO   WS-IMPORTE-ABS                  00283656
001765*    MOVE WS-IMPORTE-ABS     TO   STP-IMPORTE                     00283756
001766*                                                                 00283856
001767*    IF WS-CHEQUE-STP  EQUAL   ZEROS                              00283956
001768*       MOVE 99999999        TO   STP-CHEQUE                      00284056
001769*                                 WS-CHEQUE-STP                   00284156
001770*    ELSE                                                         00284256
001771*       MOVE WS-CHEQUE-STP   TO   STP-CHEQUE                      00284356
001772*    END-IF                                                       00284456
001773*                                                                 00284556
001774*    MOVE SPACES             TO   STP-IND-LIBRE1                  00284656
001775*                                 STP-IND-LIBRE2                  00284756
001776*                                 STP-IND-LIBRE3                  00284856
001777*                                 STP-CAR-LIBRE1                  00284956
001778*                                 STP-CAR-LIBRE2                  00285056
001779*                                                                 00285156
001780*    MOVE CAA-ENTIDAD        TO   STP-ENTIDAD-UMO                 00285256
001781*    MOVE CAA-CENTRO-CONT    TO   STP-CENTRO-UMO                  00285356
001782*    MOVE CAA-USERID         TO   STP-USERID-UMO                  00285456
001783*    MOVE CAA-NETNAME-CONT   TO   STP-NETNAME-UMO                 00285556
001784*                                                                 00285656
001785*    EXEC SQL                                                     00285756
001786*         INSERT                                                  00285856
001787*         INTO    BQDTSTP                                         00285956
001788*         VALUES (:STP-ENTIDAD       ,                            00286056
001789*                 :STP-CENTRO-ALTA   ,                            00286156
001790*                 :STP-CUENTA        ,                            00286256
001791*                 :STP-IMPORTE       ,                            00286356
001792*                 :STP-CHEQUE        ,                            00286456
001793*                 :STP-IND-LIBRE1    ,                            00286556
001794*                 :STP-IND-LIBRE2    ,                            00286656
001795*                 :STP-IND-LIBRE3    ,                            00286756
001796*                 :STP-CAR-LIBRE1    ,                            00286856
001797*                 :STP-CAR-LIBRE2    ,                            00286956
001798*                 :STP-ENTIDAD-UMO   ,                            00287056
001799*                 :STP-CENTRO-UMO    ,                            00287156
001800*                 :STP-USERID-UMO    ,                            00287256
001801*                 :STP-NETNAME-UMO   ,                            00287356
001802*                 CURRENT TIMESTAMP)                              00287456
001803*    END-EXEC                                                     00287556
001804*                                                                 00287656
001805*    IF SQLCODE   NOT EQUAL   ZEROS                               00287756
001806*       MOVE 'BQDTSTP'                   TO   ABC-OBJETO-ERROR    00287856
001807*       MOVE 'INSERT'                    TO   ABC-REFERENCIA      00287956
001808*       PERFORM 999998-ERROR-DB2                                  00288056
001809*    END-IF.                                                      00288156
001810*                                                                 00288256
001811/                                                                 00288356
001812******************************************************************00288456
001813*                                                                *00288556
001814*               283000-UPDATE-BGDTMAE                            *00288656
001815*                                                                *00288756
001816******************************************************************00288856
001817*                                                                 00288956
001818*283000-UPDATE-BGDTMAE.                                           00289056
001819*                                                                 00289156
001820*    EXEC SQL                                                     00289256
001821*         UPDATE BGDTMAE                                          00289356
001822*            SET MAE_IND_EXCAUTO     = :WS-MARCA-STP              00289456
001823*          WHERE MAE_ENTIDAD         = :MAE-ENTIDAD      AND      00289556
001824*                MAE_CENTRO_ALTA     = :MAE-CENTRO-ALTA  AND      00289656
001825*                MAE_CUENTA          = :MAE-CUENTA                00289756
001826*    END-EXEC                                                     00289856
001827*                                                                 00289956
001828*    IF SQLCODE   NOT EQUAL   ZEROS                               00290056
001829*       MOVE 'BGDTMAE'                    TO ABC-OBJETO-ERROR     00290156
001830*       MOVE 'UPDATE BGDTMAE'             TO ABC-REFERENCIA       00290256
001831*       PERFORM 999998-ERROR-DB2                                  00290356
001832*    END-IF.                                                      00290456
001833*                                                                 00290556
001834/                                                                 00290656
001835******************************************************************00290756
001836*                                                                *00290856
001837*                284000-INSERT-MODIFI                            *00290956
001838*                                                                *00291056
001839******************************************************************00291156
001840*                                                                 00291256
001841*284000-INSERT-MODIFI.                                            00291356
001842*                                                                 00291456
001843*    SET CAA-88-TIOPER-MODIF          TO TRUE                     00291556
001844*                                                                 00291656
001845*    MOVE CAA-ENTIDAD                 TO MOD-ENTIDAD-UMO          00291756
001846*    MOVE CAA-CENTRO-CONT             TO MOD-CENTRO-UMO           00291856
001847*    MOVE CAA-USERID                  TO MOD-USERID-UMO           00291956
001848*    MOVE CAA-NETNAME-CONT            TO MOD-NETNAME-UMO          00292056
001849*    MOVE 'BQDTSTP'                   TO MOD-TABLA                00292156
001850*    MOVE SPACES                      TO MOD-CLAVE                00292256
001851*                                                                 00292356
001852*    STRING MAE-ENTIDAD MAE-CENTRO-ALTA  MAE-CUENTA               00292456
001853*            DELIMITED BY SIZE INTO MOD-CLAVE                     00292556
001854*                                                                 00292656
001855*    MOVE 'STP-CHEQUE'                TO MOD-NOMBRE-CAMPO         00292756
001856*    MOVE SPACES                      TO MOD-VALOR-ANT            00292856
001857*                                        MOD-VALOR-ACT            00292956
001858*    MOVE STP-IMPORTE                 TO WS-EDIT                  00293056
001859*    MOVE STP-CHEQUE                  TO WS-EDIT-CHEQUE           00293156
001860*                                                                 00293256
001861*    IF N721-OPCION   EQUAL  '7'                                  00293356
001862*       MOVE 'ALTA FILA   '              TO MOD-REFEREN           00293456
001863*       STRING 'CHEQUES IMPORTE ' WS-EDIT                         00293556
001864*            ' Y CHEQUE Nº ' WS-EDIT-CHEQUE ' DISPONIBLES'        00293656
001865*               DELIMITED BY SIZE INTO MOD-VALOR-ANT              00293756
001866*       STRING 'CHEQUES IMPORTE ' WS-EDIT                         00293856
001867*            ' Y CHEQUE Nº ' W-CHEQUE-ENT ' NO DISPONIBLES'       00293956
001868*               DELIMITED BY SIZE INTO MOD-VALOR-ACT              00294056
001869*    ELSE                                                         00294156
001870*       MOVE 'BAJA FILA   '              TO MOD-REFEREN           00294256
001871*       STRING 'CHEQUES IMPORTE ' WS-EDIT                         00294356
001872*         ' Y CHEQUE Nº ' WS-EDIT-CHEQUE ' NO DISPONIBLES'        00294456
001873*               DELIMITED BY SIZE INTO MOD-VALOR-ANT              00294556
001874*       STRING 'CHEQUES CON IMPORTE ' WS-EDIT                     00294656
001875*            ' Y CHEQUE Nº ' W-CHEQUE-ENT ' DISPONIBLES'          00294756
001876*               DELIMITED BY SIZE INTO MOD-VALOR-ACT              00294856
001877*    END-IF                                                       00294956
001878*                                                                 00295056
001879*    PERFORM 222200-INSERT-BGDTMOD.                               00295156
001880** FPROB-01 ******************************************************00295256
001881/                                                                 00295356
001882******************************************************************00295456
001883*                                                                *00295556
001884*               290000-OPCION-8                                  *00295656
001885*                                                                *00295756
001886* - MARCAR UN CHEQUE COMO OPERATIVO POR SU IMPORTE O POR SU      *00295856
001887*   IMPORTE + NUMERO DE CHEQUE. ESTA OPCION NO BUSCA EN LA TABLA *00295956
001888*   DE TALONARIOS PUES PUEDEN VENIR CHEQUES QUE NO EXISTAN EN    *00296056
001889*   DICHA TABLA.                                                 *00296156
001890*                                                                *00296256
001891******************************************************************00296356
001892*                                                                 00296456
001893*290000-OPCION-8.                                                 00296556
001894*                                                                 00296656
001895*    PERFORM 281000-ACCEDE-BQDTSTP                                00296756
001896*                                                                 00296856
001897*    IF CORRECTO   AND   WS-CONTA-STP   <=   ZEROS                00296956
001898*       MOVE 'BQE0063'   TO   CAA-COD-ERROR                       00297056
001899*       SET NO-CORRECTO  TO   TRUE                                00297156
001900*    END-IF                                                       00297256
001901*                                                                 00297356
001902*    IF CORRECTO                                                  00297456
001903*       PERFORM 291000-DELETE-BQDTSTP                             00297556
001904*    END-IF                                                       00297656
001905*                                                                 00297756
001906*    IF CORRECTO                                                  00297856
001907*       PERFORM 292000-CONTAR-TOTAL-FILAS                         00297956
001908*       IF CORRECTO   AND   WS-CONTA-TOT   <=   ZEROS             00298056
001909*          MOVE 'N'         TO   WS-MARCA-STP                     00298156
001910*          PERFORM 283000-UPDATE-BGDTMAE                          00298256
001911*       END-IF                                                    00298356
001912*    END-IF                                                       00298456
001913*                                                                 00298556
001914*    IF CORRECTO                                                  00298656
001915*       PERFORM 284000-INSERT-MODIFI                              00298756
001916*    END-IF                                                       00298856
001917*                                                                 00298956
001918*    IF CORRECTO                                                  00299056
001919*       MOVE 'BQA0002'                TO   CAA-COD-AVISO1         00299156
001920*       MOVE 'CHEQUE'                 TO   CAA-VAR1-AVISO1        00299256
001921*       MOVE 'DISPONIBLE'             TO   CAA-VAR2-AVISO1        00299356
001922*    END-IF.                                                      00299456
001923*                                                                 00299556
001924/                                                                 00299656
001925******************************************************************00299756
001926*                                                                *00299856
001927*                291000-DELETE-BQDTSTP                           *00299956
001928*                                                                *00300056
001929******************************************************************00300156
001930*                                                                 00300256
001931*291000-DELETE-BQDTSTP.                                           00300356
001932*                                                                 00300456
001933*    MOVE MAE-ENTIDAD        TO   STP-ENTIDAD                     00300556
001934*    MOVE MAE-CENTRO-ALTA    TO   STP-CENTRO-ALTA                 00300656
001935*    MOVE MAE-CUENTA         TO   STP-CUENTA                      00300756
001936*    MOVE N721-IMPORTE       TO   WS-IMPORTE-ABS                  00300856
001937*    MOVE WS-IMPORTE-ABS     TO   STP-IMPORTE                     00300956
001938*                                                                 00301056
001939*    IF WS-CHEQUE-STP   EQUAL   ZEROS                             00301156
001940*       MOVE 99999999        TO   STP-CHEQUE                      00301256
001941*    ELSE                                                         00301356
001942*       MOVE WS-CHEQUE-STP   TO   STP-CHEQUE                      00301456
001943*    END-IF                                                       00301556
001944*                                                                 00301656
001945*    EXEC SQL                                                     00301756
001946*         DELETE                                                  00301856
001947*           FROM BQDTSTP                                          00301956
001948*          WHERE STP_ENTIDAD         = :STP-ENTIDAD      AND      00302056
001949*                STP_CENTRO_ALTA     = :STP-CENTRO-ALTA  AND      00302156
001950*                STP_CUENTA          = :STP-CUENTA       AND      00302256
001951*                STP_IMPORTE         = :STP-IMPORTE      AND      00302356
001952*                STP_CHEQUE          = :STP-CHEQUE                00302456
001953*    END-EXEC                                                     00302556
001954*                                                                 00302656
001955*    IF SQLCODE   NOT EQUAL   ZEROS                               00302756
001956*       MOVE 'BQDTSTP'                    TO ABC-OBJETO-ERROR     00302856
001957*       MOVE 'DELETE BQDTSTP'             TO ABC-REFERENCIA       00302956
001958*       PERFORM 999998-ERROR-DB2                                  00303056
001959*    END-IF.                                                      00303156
001960*                                                                 00303256
001961/                                                                 00303356
001962******************************************************************00303456
001963*                                                                *00303556
001964*               292000-CONTAR-TOTAL-FILAS                        *00303656
001965*                                                                *00303756
001966******************************************************************00303856
001967*                                                                 00303956
001968*292000-CONTAR-TOTAL-FILAS.                                       00304056
001969*                                                                 00304156
001970*    MOVE ZEROS              TO   WS-CONTA-TOT                    00304256
001971*    MOVE MAE-ENTIDAD        TO   STP-ENTIDAD                     00304356
001972*    MOVE MAE-CENTRO-ALTA    TO   STP-CENTRO-ALTA                 00304456
001973*    MOVE MAE-CUENTA         TO   STP-CUENTA                      00304556
001974*                                                                 00304656
001975*    EXEC SQL                                                     00304756
001976*       SELECT   COUNT(*)                                         00304856
001977*         INTO  :WS-CONTA-TOT                                     00304956
001978*         FROM   BQDTSTP                                          00305056
001979*        WHERE   STP_ENTIDAD      = :STP-ENTIDAD      AND         00305156
001980*                STP_CENTRO_ALTA  = :STP-CENTRO-ALTA  AND         00305256
001981*                STP_CUENTA       = :STP-CUENTA                   00305356
001982*    END-EXEC                                                     00305456
001983*                                                                 00305556
001984*    IF SQLCODE   NOT EQUAL   ZEROS                               00305656
001985*       MOVE 'BQDTSTP'         TO   ABC-OBJETO-ERROR              00305756
001986*       MOVE 'SELECT TOTAL'    TO   ABC-REFERENCIA                00305856
001987*       PERFORM 999998-ERROR-DB2                                  00305956
001988*    END-IF.                                                      00306056
001989*                                                                 00306156
001990** FPROB-01 ******************************************************00306256
001991*                                                                 00306356
001992/                                                                 00306456
001993******************************************************************00306556
001994*                                                                *00306656
001995*               999998-ERROR-DB2                                 *00306756
001996*                                                                *00306856
001997*   EN CASO DE ERROR DB2  NO CONTROLADO, SE LLAMA AL PROGRAMA    *00306956
001998*   QG1CABC PARA QUE ABENDE DESPUES DE MANDAR UN MENSAJE A LA    *00307056
001999*   IMPRESORA DE SEGUIMIENTO E INSERTAR UNA FILA EN LA TABLA     *00307156
002000*   DE LOG.                                                      *00307256
002001*                                                                *00307356
002002******************************************************************00307456
002003                                                                  00307556
002004 999998-ERROR-DB2.                                                00307656
002005                                                                  00307756
002006     MOVE 'S'            TO ABC-ABEND                             00307856
002007     MOVE SQLCODE        TO ABC-SQLCODE                           00307956
002008     MOVE SQLERRM        TO ABC-SQLERRM                           00308056
002009                                                                  00308156
002010     EXEC CICS                                                    00308256
002011        LINK PROGRAM('QG1CABC')                                   00308356
002012        COMMAREA(QGECABC)                                         00308456
002013     END-EXEC.                                                    00308556
002014/                                                                 00308656
002015******************************************************************00308756
002016*                                                                *00308856
002017*               999999-ERROR-CICS                                *00308956
002018*                                                                *00309056
002019*   EN CASO DE ERROR CICS NO CONTROLADO, SE LLAMA AL PROGRAMA    *00309156
002020*   QG1CABC PARA QUE ABENDE DESPUES DE MANDAR UN MENSAJE A LA    *00309256
002021*   IMPRESORA DE SEGUIMIENTO E INSERTAR UNA FILA EN LA TABLA     *00309356
002022*   DE LOG.                                                      *00309456
002023*                                                                *00309556
002024******************************************************************00309656
002025                                                                  00309756
002026 999999-ERROR-CICS.                                               00309856
002027                                                                  00309956
002028     MOVE 'S'           TO ABC-ABEND                              00310056
002029     MOVE EIBFN         TO ABC-EIBFN                              00310156
002030     MOVE EIBRCODE      TO ABC-EIBRCODE                           00310256
002031     MOVE EIBRSRCE      TO ABC-EIBRSRCE                           00310356
002032     MOVE EIBRESP       TO ABC-EIBRESP1                           00310456
002033     MOVE EIBRESP2      TO ABC-EIBRESP2                           00310556
002034                                                                  00310656
002035     EXEC CICS                                                    00310756
002036        LINK PROGRAM('QG1CABC')                                   00310856
002037        COMMAREA(QGECABC)                                         00310956
002038     END-EXEC.                                                    00311056
002039                                                                  00311156
002040******************************************************************00311256
002041*                                                                *00311356
002042*                        300000-FINAL                            *00311456
002043*                                                                *00311556
002044*    SE HACE RETURN                                              *00311656
002045*                                                                *00311756
002046******************************************************************00311856
002047                                                                  00311956
002048 300000-FINAL.                                                    00312056
002049                                                                  00312156
002050     PERFORM DATOS-ANALITICA                                      00312256
002051                                                                  00312356
002052     EXEC CICS                                                    00312456
002053        RETURN                                                    00312556
002054     END-EXEC.                                                    00312656
002055/                                                                 00312756
002056******************************************************************00312856
002057*                                                                *00312956
002058*                    DATOS-ANALITICA                             *00313056
002059*                                                                *00313156
002060*   - SE INFORMAN LOS CAMPOS DE ANALITICA PARA LA ARQUITECTURA   *00313256
002061*                                                                *00313356
002062******************************************************************00313456
002063                                                                  00313556
002064 DATOS-ANALITICA.                                                 00313656
002065                                                                  00313756
002066     MOVE CAA-ENTIDAD                     TO CAA-ENTIDAD-ANA      00313856
002067     MOVE CAA-CENTRO-CONT                 TO CAA-CENTRO-ANA       00313956
002068     MOVE N721-CCC                        TO CAA-PRODUCTO-ANA     00314056
002069     MOVE SPACES                          TO CAA-CLIENTE-ANA      00314156
002070     MOVE MAE-SUBPRODU                    TO CAA-SUBPROD-ANA      00314256
002071     MOVE SPACES                          TO CAA-FINALID-ANA      00314356
002072                                             CAA-GARANTIA-ANA     00314456
002073     MOVE '000'                           TO CAA-SUB-CLASIF       00314556
002074     MOVE N721-CHEQUE                     TO W-CAA-CHEQUE         00314656
002075     MOVE N721-OPCION                     TO W-CAA-OPCION         00314756
002076     MOVE W-CAA-DATOS-APLIC               TO CAA-DATOS-APLIC.     00314856
002077** IPROB-01 ******************************************************00314956
002078******************************************************************00315056
002079*                                                                *00315156
002080*                    210000-COMPROBAR-CICS                       *00315256
002081*                                                                *00315356
002082*   - SI ESTAN EJECUTANDO LA TRANSACCION EN CICS DE EXPLOTACION  *00315456
002083*     Y EN 3270 NO LO PERMITIMOS. ENVIAMOS UN ERROR.             *00315556
002084*                                                                *00315656
002085*   - PARA COMPROBAR EL CICS EN EL QUE ESTAN TRABAJANDO ACCEDO   *00315756
002086*     A LA TABLA SWA (CONTROL DE SESION) MEDIANTE EL MODULO      *00315856
002087*     QC2CSQ1. EL PROPIO MODULO ABENDA CUANDO NO SE ENCUENTRE    *00315956
002088*     NINGUN REGISTRO EN LA TABLA.                               *00316056
002089*                                                                *00316156
002090******************************************************************00316256
002091 210000-COMPROBAR-CICS.                                           00316356
002092                                                                  00316456
002093     INITIALIZE         QCECSQ1                                   00316556
002094     MOVE C-TABLA-SWA   TO SQ1-TABLA                              00316656
002095                                                                  00316756
      *200808072-INI                                                    00316856
      *    CALL 'QC2CSQ1'  USING DFHEIBLK DFHCOMMAREA QCECSQ1           00316956
           CALL CON-PROG-QC2CSQ1 USING DFHEIBLK DFHCOMMAREA QCECSQ1     00317056
      *200808072-FIN                                                    00317156
002097                                                                  00317256
002098     EVALUATE TRUE                                                00317356
002099        WHEN (SQ1-CODERR EQUAL SPACES)                            00317456
002100                                                                  00317556
002101           SET ADDRESS OF QGECSWAM  TO SQ1-PTR-TAB                00317656
002102                                                                  00317756
002103           IF SWAM-88-ENTORNO-PROD  AND CAA-88-TIPO-TERM-3270     00317856
002104                                                                  00317956
002105               MOVE 'BGE0271'      TO CAA-COD-ERROR               00318056
002106               SET NO-CORRECTO     TO TRUE                        00318156
002107           END-IF                                                 00318256
002108                                                                  00318356
002109        WHEN OTHER                                                00318456
002110                                                                  00318556
002111           MOVE CON-PROG-QC2CSQ1  TO ABC-REFERENCIA               00318656
002112           PERFORM 999999-ERROR-CICS                              00318756
002113     END-EVALUATE.                                                00318856
002114                                                                  00318956
002115******************************************************************00319056
002116*                                                                *00319156
002117*                    999999-FORMATEO-COMM                        *00319256
002118*                                                                *00319356
002119*   - SE FORMATEA LA COMMAREA DE COMUNICACION CON EL MODULO DE   *00319456
002120*     INGRESOS REINTEGROS (RESTO DE LOS CAMPOS).                 *00319556
002121*                                                                *00319656
002122******************************************************************00319756
002123*                                                                 00319856
002124*999999-FORMATEO-COMM.                                            00319956
002125*                                                                 00320056
002126*    MOVE CAA-ENTIDAD      TO MIR-ENTIDAD-ORI                     00320156
002127*    MOVE CAA-CENTRO-CONT  TO MIR-CENTRO-ORI                      00320256
002128*    MOVE CAA-USERID       TO MIR-USERID-ORI                      00320356
002129*    MOVE CAA-NETNAME-CONT TO MIR-NETNAME-ORI                     00320456
002130*    MOVE CAA-FECHA-OPER2  TO MIR-FECHA-OPER                      00320556
002131*    MOVE CAA-HORA-TRANS   TO MIR-HORA-OPER                       00320656
002132*    MOVE 'B'              TO MIR-CAJERO-ORI                      00320756
002133*    MOVE SPACES           TO MIR-FECHA-CONTA                     00320856
002134*    MOVE 'N'              TO MIR-IND-SUM-TOT                     00320956
002135*    MOVE 'M'              TO MIR-IND-AOM                         00321056
002136*    MOVE 'R'              TO MIR-IND-REALPRUE                    00321156
002137*    MOVE '0'              TO MIR-IND-RETENCI                     00321256
002138*    MOVE ZEROS            TO MIR-IMP-RET                         00321356
002139*    MOVE '000'            TO MIR-CODIG-RET                       00321456
002140*    MOVE SPACES           TO MIR-DIASVAL-RET                     00321556
002141*    MOVE ZEROS            TO MIR-NUMER-RET                       00321656
002142*    MOVE ZEROS            TO MIR-IMP-MINIMO                      00321756
002143*    MOVE ZEROS            TO MIR-NUMER-MOV-ANUL                  00321856
002144*    MOVE 'N'              TO MIR-IND-CARGO-DISP                  00321956
002145*    MOVE 'N'              TO MIR-IND-OPER-INTER                  00322056
002146*    MOVE '1'              TO MIR-IND-ORIGEN-OP.                  00322156
002147/                                                                 00322256
002148******************************************************************00322356
002149*                                                                *00322456
002150*                  999999-LLAMADA-BG2CMIR0                       *00322556
002151*                                                                *00322656
002152*   - LINK AL MODULO DE INGRESOS-REINTEGROS: BG2CMIR0.           *00322756
002153*   - EN EL CASO DE QUE EL MODULO NOS DEVUELVA ALGUN ERROR, HA-  *00322856
002154*     REMOS ROLLBACK.                                            *00322956
002155*                                                                *00323056
002156******************************************************************00323156
002157*                                                                 00323256
002158*999999-LLAMADA-BG2CMIR0.                                         00323356
002159*                                                                 00323456
002160*    EXEC CICS                                                    00323556
002161*       LINK PROGRAM('BG2CMIR0')                                  00323656
002162*       COMMAREA(BGECMIR)                                         00323756
002163*       NOHANDLE                                                  00323856
002164*    END-EXEC                                                     00323956
002165*                                                                 00324056
002166*    IF EIBRESP EQUAL DFHRESP(NORMAL)                             00324156
002167*       IF MIR-COD-ERROR-DEV  NOT EQUAL SPACES AND                00324256
002168*          MIR-COD-ERROR-DEV  NOT EQUAL LOW-VALUES                00324356
002169*          EXEC CICS                                              00324456
002170*            SYNCPOINT ROLLBACK                                   00324556
002171*          END-EXEC                                               00324656
002172*          IF EIBRESP EQUAL DFHRESP(NORMAL)                       00324756
002173*             SET NO-CORRECTO             TO TRUE                 00324856
002174*             MOVE MIR-COD-ERROR-DEV      TO CAA-COD-ERROR        00324956
002175*             IF MIR-VAR1-ERROR NOT EQUAL LOW-VALUES              00325056
002176*                MOVE MIR-VAR1-ERROR      TO CAA-VAR1-ERROR       00325156
002177*             END-IF                                              00325256
002178*             IF MIR-VAR2-ERROR NOT EQUAL LOW-VALUES              00325356
002179*                MOVE MIR-VAR2-ERROR      TO CAA-VAR2-ERROR       00325456
002180*             END-IF                                              00325556
002181*             MOVE SPACES                 TO CAA-COD-AVISO1       00325656
002182*             MOVE SPACES                 TO CAA-COD-AVISO2       00325756
002183*             MOVE MIR-ERRORES-AUT        TO CAA-AUTORIZ          00325856
002184*             MOVE MIR-DISPO-AUT          TO W-IMPORTE-AST        00325956
002185*             MOVE W-IMPORTE-AST          TO CAA-REFER-AUTO       00326056
002186*             MOVE MIR-AUTORIZ            TO CAA-IND-AUTO         00326156
002187*             MOVE ZEROS                  TO CAA-IMPORTE-AUTO     00326256
002188*             MOVE MIR-IMPORTE            TO CUA-IMPORTE-AUTO     00326356
002189*             IF CAA-COD-ERROR = 'BGE0515'                        00326456
002190*                PERFORM 999999-SALDO-INSUFICIENTE                00326556
002191*             END-IF                                              00326656
002192*          ELSE                                                   00326756
002193*             PERFORM 999999-ERROR-CICS                           00326856
002194*          END-IF                                                 00326956
002195*       ELSE                                                      00327056
002196*          MOVE MIR-ERRORES-AUT               TO CAA-AUTORIZ      00327156
002197*          MOVE MIR-DISPO-AUT                 TO W-IMPORTE-AST    00327256
002198*          MOVE W-IMPORTE-AST                 TO CAA-REFER-AUTO   00327356
002199*          MOVE MIR-AUTORIZ                   TO CAA-IND-AUTO     00327456
002200*          MOVE ZEROS                         TO CAA-IMPORTE-AUTO 00327556
002201*          MOVE MIR-IMPORTE                   TO CUA-IMPORTE-AUTO 00327656
002202*          IF CAA-COD-AVISO1 EQUAL SPACES     OR                  00327756
002203*             CAA-COD-AVISO2 EQUAL SPACES                         00327856
002204*             IF MIR-COD-AVIS1-DEV NOT EQUAL LOW-VALUES           00327956
002205*                IF CAA-COD-AVISO1 EQUAL SPACES                   00328056
002206*                   MOVE MIR-COD-AVIS1-DEV    TO CAA-COD-AVISO1   00328156
002207*                   MOVE MIR-VAR1-AVIS1       TO CAA-VAR1-AVISO1  00328256
002208*                   MOVE MIR-VAR2-AVIS1       TO CAA-VAR2-AVISO1  00328356
002209*                ELSE                                             00328456
002210*                   IF CAA-COD-AVISO1 NOT = MIR-COD-AVIS1-DEV     00328556
002211*                      MOVE MIR-COD-AVIS1-DEV TO CAA-COD-AVISO2   00328656
002212*                      MOVE MIR-VAR1-AVIS1    TO CAA-VAR1-AVISO2  00328756
002213*                      MOVE MIR-VAR2-AVIS1    TO CAA-VAR2-AVISO2  00328856
002214*                   END-IF                                        00328956
002215*                END-IF                                           00329056
002216*             END-IF                                              00329156
002217*             IF MIR-COD-AVIS2-DEV NOT EQUAL LOW-VALUES           00329256
002218*                IF CAA-COD-AVISO2 EQUAL SPACES                   00329356
002219*                   IF MIR-COD-AVIS2-DEV NOT = CAA-COD-AVISO1     00329456
002220*                      MOVE MIR-COD-AVIS2-DEV TO CAA-COD-AVISO2   00329556
002221*                      MOVE MIR-VAR1-AVIS1    TO CAA-VAR1-AVISO2  00329656
002222*                      MOVE MIR-VAR2-AVIS1    TO CAA-VAR2-AVISO2  00329756
002223*                   END-IF                                        00329856
002224*                END-IF                                           00329956
002225*             END-IF                                              00330056
002226*          END-IF                                                 00330156
002227*       END-IF                                                    00330256
002228*    ELSE                                                         00330356
002229*       PERFORM 999999-ERROR-CICS                                 00330456
002230*    END-IF.                                                      00330556
002231/                                                                 00330656
002232******************************************************************00330756
002233*                                                                *00330856
002234*                    999999-SALDO-INSUFICIENTE                   *00330956
002235*                                                                *00331056
002236******************************************************************00331156
002237*                                                                 00331256
002238*999999-SALDO-INSUFICIENTE.                                       00331356
002239*                                                                 00331456
002240*    INITIALIZE BGWCSDO2                                          00331556
002241*                                                                 00331656
002242*    STRING MIR-ENTIDAD ' ' MIR-CENTRO-ALTA ' ' MIR-CUENTA        00331756
002243*       DELIMITED BY SIZE  INTO SDO2-CCC                          00331856
002244*                                                                 00331956
002245*    MULTIPLY MIR-IMPORTE BY 100 GIVING W-IMPX100                 00332056
002246*    MOVE MIR-IMPORTE         TO W-IMPEDI-DEC-SIG                 00332156
002247*    MOVE W-IMPEDI-SIG        TO SDO2-IMPORTE                     00332256
002248*                                                                 00332356
002249*    MULTIPLY MIR-SALDO-AUT BY 100 GIVING W-IMPX100               00332456
002250*    MOVE MIR-SALDO-AUT      TO W-IMPEDI-DEC-SIG                  00332556
002251*    MOVE W-IMPEDI-SIG       TO SDO2-SALDO                        00332656
002252*                                                                 00332756
002253*    MULTIPLY MIR-DISPO-AUT BY 100 GIVING W-IMPX100               00332856
002254*    MOVE MIR-DISPO-AUT      TO W-IMPEDI-DEC-SIG                  00332956
002255*    MOVE W-IMPEDI-SIG       TO SDO2-DISPO                        00333056
002256*                                                                 00333156
002257*    MULTIPLY MIR-LIMITE    BY 100 GIVING W-IMPX100               00333256
002258*    MOVE MIR-LIMITE         TO W-IMPEDI-DEC-SIG                  00333356
002259*    MOVE W-IMPEDI-SIG       TO SDO2-LIMITE                       00333456
002260*                                                                 00333556
002261*    MOVE SPACES             TO W-LITERAL-TS                      00333656
002262*    MOVE LENGTH OF BGWCSDO2 TO W-LONG-TS                         00333756
002263*    MOVE 'BGMSDO2'          TO W-LIT-NOMBRE                      00333856
002264*    MOVE BGWCSDO2           TO W-LIT-COPY                        00333956
002265*    ADD +8                  TO W-LONG-TS                         00334056
002266*                                                                 00334156
002267*    MOVE '+DC1'             TO W-DC                              00334256
002268*                               CAA-DESTINO(1)                    00334356
002269*    MOVE '1'                TO CAA-NUM-DOCUM(1)                  00334456
002270*    MOVE 'P'                TO CAA-IND-PANDOC(1)                 00334556
002271*                                                                 00334656
002272*    EXEC CICS                                                    00334756
002273*       WRITEQ TS QUEUE(W-TS)                                     00334856
002274*       FROM(W-LITERAL-TS)                                        00334956
002275*       LENGTH(W-LONG-TS)                                         00335056
002276*       MAIN NOHANDLE                                             00335156
002277*    END-EXEC                                                     00335256
002278*                                                                 00335356
002279*    IF EIBRESP NOT EQUAL DFHRESP(NORMAL)                         00335456
002280*       PERFORM 999999-ERROR-CICS                                 00335556
002290*    END-IF.                                                      00335656
002300** FPROB-01 ******************************************************00335756
      ******************************************************************00335856
      *                  259200-PREPARAR-CONTABLE                      *00335956
      ******************************************************************00336056
       259200-PREPARAR-CONTABLE.                                        00336156
      *------------------------*                                        00336256
                                                                        00337007
           INITIALIZE BGECCOT-01                                        00340007
                                                                        00350007
           MOVE WSC-DES-CHEQUE          TO COT-REF-OPER                 00360007
           MOVE CAA-FECHA-OPER2         TO COT-FECHA-OPER               00370007
           MOVE CAA-HORA-TRANS          TO COT-HORA-OPER                00380007
           MOVE WSC-BG                  TO COT-APLI-OPER                00390008
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-OPER             00400007
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-OPER              00410007
           MOVE CAA-USERID              TO COT-USERID-OPER              00420007
      *20220917-INI                                                     00421052
      *    MOVE CAA-NETNAME-CONT        TO COT-NETNAME-OPER             00430051
           MOVE CAA-TERMINAL-CONT       TO COT-NETNAME-OPER             00432051
      *20220917-FIN                                                     00433052
           MOVE WSC-N00                 TO COT-IND-IVA                  00440007
           MOVE CAA-FECHA-CONT2         TO COT-FECHA-CONT               00450007
           MOVE CAA-FECHA-CONT2         TO COT-FECHA-VALOR              00460007
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-CONT-ORI         00470007
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-CONT-ORI          00480007
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-CONT-DES         00490007
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-CONT-DES          00500007
           MOVE WSC-VAL                 TO COT-COD-OPER                 00510007
           MOVE WSC-BG                  TO COT-APLI-ORI                 00520008
           MOVE CAA-CODTRAN             TO COT-TRAN-ORI                 00530007
                                                                        00540007
           IF MAE-DIVISA NOT EQUAL WSC-PEN                              00550008
              MOVE WSC-CG               TO COT-CPTO                     00560007
           ELSE                                                         00570007
              MOVE WSC-CO               TO COT-CPTO                     00580007
           END-IF                                                       00590007
                                                                        00600007
           MOVE WSC-PEN                 TO COT-DIVISA                   00610007
           MOVE 1                       TO COT-IMPORTE                  00620007
           MOVE WSC-IND-CAR-ABO         TO COT-IND-CAR-ABO              00630008
           MOVE SPACES                  TO COT-SUBCPTO                  00640007
           MOVE WSC-I                   TO COT-CONTRA                   00650007
           MOVE CAA-TIPO-PROCESO        TO COT-IND-TIPO-PROC            00660007
           MOVE WSC-N                   TO COT-IND-CORREC               00670007
           MOVE WSC-N                   TO COT-IND-TOTA                 00680007
           MOVE SPACES                  TO COT-SECUENC-TOTA             00690007
           MOVE WSC-ORD                 TO COT-CLASIF-CONTAB            00700007
           MOVE MAE-ENTIDAD             TO COT-CCC-ENTIDAD              00710008
           MOVE MAE-CENTRO-ALTA         TO COT-CCC-CENTRO-ALTA          00720008
           MOVE MAE-CUENTA              TO COT-CCC-CUENTA               00730008
           MOVE WSC-09                  TO COT-PRODUCTO                 00740007
           MOVE SPACES                  TO COT-SUBPRODU                 00750007
           MOVE SPACES                  TO COT-CORASU                   00760007
           MOVE W-CHEQUE-C              TO COT-CHEQUE                   00770008
           .                                                            00780007
      ******************************************************************00790007
      *                  259300-CONTABILIZAR-VALORADO                  *00800007
      ******************************************************************00810007
       259300-CONTABILIZAR-VALORADO.                                    00820007
      *----------------------------*                                    00830007
                                                                        00840007
           EXEC CICS                                                    00850007
              LINK                                                      00860007
              PROGRAM ('BG7CCOT0')                                      00870007
              COMMAREA (BGECCOT-01)                                     00880007
              NOHANDLE                                                  00890007
           END-EXEC                                                     00900007
                                                                        00910007
           IF EIBRESP EQUAL DFHRESP(NORMAL)                             00920007
              IF COT-COD-ERROR-DEV NOT EQUAL SPACES                     00930007
                                                                        00940007
                  EXEC CICS                                             00950007
                     SYNCPOINT ROLLBACK                                 00960007
                  END-EXEC                                              00970007
                                                                        00980007
                  IF EIBRESP NOT EQUAL DFHRESP(NORMAL)                  00990007
                     PERFORM 999999-ERROR-CICS                          01000007
                  END-IF                                                01010007
                                                                        01020007
                  SET NO-CORRECTO           TO TRUE                     01030007
                                                                        01040007
                  MOVE COT-COD-ERROR-DEV TO CAA-COD-ERROR               01050007
                  MOVE COT-VAR1-ERROR       TO CAA-VAR1-ERROR           01060007
                  MOVE COT-VAR2-ERROR       TO CAA-VAR2-ERROR           01070007
                                                                        01080007
              END-IF                                                    01090007
           ELSE                                                         01100007
              PERFORM 999999-ERROR-CICS                                 01110007
           END-IF.                                                      01120007
      *201007116-FIN                                                    01130008
      *                                                                 01131009
      *201502025-INI                                                    01140009
      ******************************************************************01150009
      *               900000-AUTORIZACION                              *01160009
      *                                                                *01170009
      *   SE LLAMA A LA RUTINA DE FACULTADES PARA COMPROBAR QUE EL     *01180009
      *   USUARIO ESTA AUTORIZADO.                                     *01190009
      ******************************************************************01200009
       900000-AUTORIZACION.                                             01210009
      *--------------------*                                            01220009
OBS   *    MOVE 'BGE1195'                 TO CAA-CODERR-AUT(2)          01230022
      *                                                                 01240009
           IF CAA-CODERR-AUT(2) NOT EQUAL 'BGE1195'                     01250009
              MOVE WSC-FUNC-AUTORI        TO W-CLVFUNC                  01260012
              PERFORM 910000-AUTORIZACION-USUARIO                       01270009
           END-IF.                                                      01280009
      *                                                                 01290009
      ******************************************************************01300009
      *               910000-AUTORIZACION-USUARIO                      *01310009
      *                                                                *01320009
      *   SE LLAMA A LA RUTINA DE FACULTADES PARA COMPROBAR QUE EL     *01330009
      *   USUARIO ESTA AUTORIZADO.                                     *01340009
      ******************************************************************01350009
       910000-AUTORIZACION-USUARIO.                                     01360009
      *---------------------------*                                     01370009
           MOVE CAA-CODTRAN                TO QGEC0010-CODITRAN         01380009
           MOVE 'BG'                       TO QGEC0010-CODAPLIC         01390009
           MOVE W-CLVFUNC                  TO QGEC0010-CLVFUNC          01400009
           MOVE SPACES                     TO QGEC0010-SUBCLV           01410009
                                              QGEC0010-DIVISA           01420009
                                              QGEC0010-UGEST-PADRE      01430009
                                              QGEC0010-CENVAR           01440009
           MOVE CAA-USERID                 TO QGEC0010-CODUSU           01450009
           MOVE ZEROS                      TO QGEC0010-IMPORTE1         01460009
                                              QGEC0010-IMPORTE2         01470009
           MOVE CAA-FECHA-OPER             TO QGEC0010-FECHA            01480009
           MOVE CAA-ENTIDAD                TO QGEC0010-ENTIDAD          01490009
           MOVE CAA-CENTRO-CONT            TO QGEC0010-CEOPER           01500009
                                                                        01510009
           EXEC CICS                                                    01520009
              LINK                                                      01530009
              PROGRAM ('QG7C0010')                                      01540009
              COMMAREA (QGEC0010-01)                                    01550009
              NOHANDLE                                                  01560009
           END-EXEC                                                     01570009
                                                                        01580009
           IF EIBRESP  EQUAL DFHRESP(NORMAL)                            01590009
              EVALUATE QGEC0010-CODRETORN                               01600009
                  WHEN WSC-OK                                           01610009
                       CONTINUE                                         01620009
                  WHEN WSC-NO-FACULTADO                                 01630009
                  WHEN WSC-PROG-DEBE-PEDIR-AUT                          01640009
                       PERFORM 911000-PEDIR-AUTORIZACION                01650009
                  WHEN WSC-ENT-DATOS-ERRONEA                            01660009
                       SET NO-CORRECTO                 TO TRUE          01670009
                       MOVE 'BGE0365'                  TO CAA-COD-ERROR 01680009
                  WHEN WSC-ERR-RUTINA-DB2                               01690009
                       IF QGEC0010-SQLCODE NOT EQUAL ZERO               01700009
                          SET NO-CORRECTO              TO TRUE          01710009
                          MOVE QGEC0010-SQLCODE        TO SQLCODE       01720009
                          MOVE QGEC0010-SQLERRM        TO SQLERRM       01730009
                          MOVE QGEC0010-CODERR         TO CAA-COD-ERROR 01740009
                          PERFORM 999998-ERROR-DB2                      01750009
                       END-IF                                           01760009
                  WHEN OTHER                                            01770009
                      SET NO-CORRECTO                  TO TRUE          01780009
                      PERFORM 999999-ERROR-CICS                         01790010
              END-EVALUATE                                              01800009
           ELSE                                                         01810009
              MOVE 'QG7C0010'                       TO ABC-OBJETO-ERROR 01820009
              MOVE 'LINK RUTINA'                    TO ABC-REFERENCIA   01830009
              PERFORM 999999-ERROR-CICS                                 01840010
           END-IF.                                                      01850009
      *                                                                 01860009
      ******************************************************************01870009
      *               911000-PEDIR-AUTORIZACION                        *01880009
      *                                                                *01890009
      *    ESTE PARRAFO SE ENCARGA DE LLAMAR A LA RUTINA DE AUTORIZA-  *01900009
      *    CIONES.                                                     *01910009
      ******************************************************************01920009
       911000-PEDIR-AUTORIZACION.                                       01930009
      *-------------------------*                                       01940009
           MOVE W-CLVFUNC             TO AUTF-CLVFUNC                   01950009
           MOVE ZEROS                 TO AUTF-IMPORTE1                  01960009
           SET ADDRESS OF QGECCUA-01  TO CAA-PTR-CUA                    01970009
           MOVE ZEROS                 TO CAA-IMPORTE-AUTO               01980009
           MOVE AUTF-IMPORTE1         TO CUA-IMPORTE-AUTO               01990009
           MOVE CAA-TERMINAL          TO AUTF-TERMINAL                  02000009
           MOVE 'BG'                  TO AUTF-CODAPLIC                  02010009
           MOVE W-CCC                 TO AUTF-NUMCTA                    02020009
           MOVE SPACES                TO AUTF-SUBCLV                    02030009
           MOVE ZEROES                TO AUTF-NUMCLIEN                  02040009
           MOVE ZEROES                TO AUTF-CENVAR                    02050009
           MOVE SPACES                TO AUTF-DIVISA                    02060009
           MOVE ZEROS                 TO AUTF-IMPORTE2                  02070009
           MOVE SPACES                TO AUTF-UGEST                     02080009
           MOVE SPACES                TO AUTF-AUXILIAR                  02090009
                                                                        02100009
           EXEC CICS                                                    02110009
              LINK                                                      02120009
              PROGRAM ('QR1CWTS')                                       02130009
              COMMAREA (QCECAUTF)                                       02140009
              NOHANDLE                                                  02150009
           END-EXEC                                                     02160009
                                                                        02170009
           IF EIBRESP  EQUAL DFHRESP(NORMAL)                            02180009
             EVALUATE  TRUE                                             02190009
                WHEN AUTF-88-RETORN-OK                                  02200009
                    SET NO-CORRECTO               TO TRUE               02210009
                    IF QGEC0010-CLVFUNC EQUAL WSC-FUNC-AUTORI           02220012
                      MOVE 'BGE1195'              TO CAA-COD-ERROR      02230009
                      MOVE 'BGE1195'              TO CAA-CODERR-AUT(2)  02240009
                      MOVE 'PARA ANULACION CARTA' TO CAA-VAR1-ERROR     02250009
                      MOVE 'REQUIERE AUTORIZAC. ' TO CAA-VAR2-ERROR     02260009
                      MOVE WSC-FUNC-AUTORI        TO CAA-VAR2-ERROR(17:)02270012
                      MOVE QGEC0010-CLVFUNC       TO CAA-VAR2-ERROR     02280009
                    END-IF                                              02290009
                    SET CAA-88-IND-AUTO-SI        TO TRUE               02300009
                WHEN AUTF-88-FALTA-DATO                                 02310009
                    MOVE 'BGE0365'                TO CAA-COD-ERROR      02320009
                    SET NO-CORRECTO               TO TRUE               02330009
                WHEN AUTF-88-ABEND-RUTI                                 02340009
                    MOVE AUTF-ERROR-CODE          TO CAA-COD-ERROR      02350009
                    MOVE AUTF-VAR1-ERROR          TO CAA-VAR1-ERROR     02360009
                    SET NO-CORRECTO               TO TRUE               02370009
             END-EVALUATE                                               02380009
           ELSE                                                         02390009
               MOVE 'QR1CWTS'                     TO ABC-OBJETO-ERROR   02400009
               MOVE 'LINK RUTINA'                 TO ABC-REFERENCIA     02410009
               PERFORM 999999-ERROR-CICS                                02420010
           END-IF.                                                      02430009
      *201502025-FIN                                                    02440009
      *20220917-INI                                                     02440143
      *---------------------*                                           02440243
       224110-ACTUAL-BQDTTLN.                                           02440343
      *---------------------*                                           02440443
           IF  N721-OPCION = '2'                                        02440656
           OR (N721-OPCION = '3' AND WS-CHQ-ANU = 'SI')                 02440757
             IF SI-ACCEDE-TLN                                           02441056
                PERFORM 221000-ACCEDE-BQDTTLN                           02441156
                EVALUATE SQLCODE                                        02441256
                  WHEN ZEROS                                            02441356
                    CONTINUE                                            02441456
                  WHEN +100                                             02441556
                    SET NO-CORRECTO TO TRUE                             02441656
                    MOVE 'BQE0016'            TO CAA-COD-ERROR          02441756
                  WHEN OTHER                                            02441856
                    MOVE 'BQDTTLN'            TO ABC-OBJETO-ERROR       02441956
                    PERFORM 999998-ERROR-DB2                            02442056
                END-EVALUATE                                            02442156
             END-IF                                                     02442256
             IF CORRECTO                                                02442356
               EVALUATE N721-OPCION                                     02442556
                  WHEN '2'                                              02442649
                       COMPUTE TLNR-NUM-CHE-DISP = TLNR-NUM-CHE-DISP - 102442848
                       PERFORM 236000-UPDATE-BQDTTLN                    02442948
                  WHEN '3'                                              02443549
                       COMPUTE TLNR-NUM-CHE-DISP = TLNR-NUM-CHE-DISP + 102443648
                       PERFORM 236000-UPDATE-BQDTTLN                    02443748
               END-EVALUATE                                             02443856
             END-IF                                                     02443956
             SET NO-ACCEDE-TLN TO TRUE                                  02444056
           ELSE                                                         02444157
             CONTINUE                                                   02444257
           END-IF.                                                      02445056
      *20220917-FIN                                                     02446043
