      *BA2C6380  REGISTRO MANUAL DE CAMARA RECIBIDA COBRO INMEDIATO.
       IDENTIFICATION DIVISION.

       PROGRAM-ID. BA2C6380.
       AUTHOR. GRUPO FINANCIERO PROBURSA (SMC).
       DATE-WRITTEN. 11/05/96.
      ******************************************************************
      *                         -------                                *
      *                         BA2C6380                               *
      *                         -------                                *
      *                                                                *
      * REGISTRO MANUAL DE LOS DOCUMENTOS RECIBIDOS SIN SOPORTE        *
      * MAGNETICO DE LA CAMARA RECIBIDA  PROGRAMA ON LINE              *
      *                                                                *
      *         TRANSACCION                                            *
      *            B638                                                *
      *                                                                *
      *          MAPAS                                                *
      *          BAM6380   MAPA DE ENTRADA                             *
      *          BAM638A   MAPA DE SALIDA                              *
      *                                                                *
      ******************************************************************
      ******************************************************************
      * 22-11-96 SE HICIERON LOS CAMBIOS NECESARIOS PARA LA INTEGRACION*
      * DE BANORIE Y BANCACREMI (ES TODO AQUELLO MARCADO COMO *HHO*)   *
      * @M001  09-12-96 SE CAMBIO DIVISA MPX POR PEN E IDIOMA          *
      ******************************************************************
      *@M002  20-01-97  CARLOS SANZ (A.CONSULTING) R. PAICO (BC)       *
      *                                                                *
      *      SE ELIMINAN LOS CAMPOS ENTIDAD FEDERATIVA Y DIGITO DE     *
      *      CONTROL DEL TRANSITO. ADICION DEL CAMPO OFICINA           *
      *      PLAZA-ENTIDAD EMISORA-OFICINA                             *
      *                                                                *
      *@M003   28ENE97 RONALD PAICO (BC)                               *
      *      SE CAMBIO EL RETORNO DE LA LLAMADA A TABLAS               *
      *      CORPORATIVAS, SOLO DEVOLVERA PLAZA COMO PIC X(04)         *
      *                                                                *
      *@M004   28ENE97 RONALD PAICO (BC)                               *
      *      SE COMENTAN LAS LINEAS CORRESPONDIENTES A HHO             *
      *      DE LA CONVIVENCIA DE BANORI Y BANCREMI                    *
      *                                                                *
      *@M005   01FEB97 RONALD PAICO (BC)                               *
      *      EL RETORNO DE BA6CCDR0 EN CAMPO CHEQUE ES DE 9 POSICIONES *
      *@M006   14FEB97 JESUS SAN ROMAN (CORITEL)                       *
      *      LLAMADA A LA RUTINA BA7C6050 PARA HACER EL CARGO ON-LINE  *
      *      EN CASO DE QUE LA PLAZA ASI LO REQUIERA                   *
      *@M007   17FEB97 RONALD PAICO (BC)                               *
      *      EL CENTRO DE ALTA SE TOMARA DEL CODIGO DE TRANSITO PUES   *
      *      LAS OFICINAS PUEDEN TENER EL MISMO NUMERO DE CUENTA.      *
      *      ADEMAS EL NRO DE CHEQUE HAY QUE DIFERENCIARLO             *
      *      PUES NRO DE CTA Y NRO DE CHEQUE NO VALE, DEBE SER POR     *
      *      CENTRO DE ALTA, NRO DE CUENTA Y NUMERO DE CHEQUE.         *
      *@M008   27FEB97 RONALD PAICO (BC)                               *
      *      SOLO SE PERMITIRA EJECUTAR ESTA TRANSACCION A LA OFICINA  *
      *      CABECERA DE LA PLAZA                                      *
      *                                                                *
      *@M009   05MAR97 CARLOS SANZ (AC)                                *
      *      MODIFICACION PARA INTRODUCIR CONVIVENCIA CUENTA NUEVA /   *
      *      CUENTA VIEJA.                                             *
      *@M010   10MAR97 EDIE VERA (BC)                                  *
      *      INGRESO DE PAPELETA DE RECHAZO EN CAMARA RECIBIDA         *
      *@M011   08MAR97 SE PERMITE INGRESAR NUEVAMENTE UN CHEQUE        *
      *                 DEPOSITADO EN CUENTA, SOLO SI ESTE HA SIDO     *
      *                 DEVUELTO A CAMARA  PREVIAMENTE, ESTE REGISTRO  *
      *                 VA A UN HISTORICO (BADTREC1) Y EL REGISTRO     *
      *                 NUEVO SE GRABA EN LA REC INDICANDO EL NUMERO   *
      *                 DE VECES QUE HA SIDO PRESENTADO (TREC-BANLIBRE)*
      *@M012 11MAR97 SE CAMBIA EL FORMATO DE SALIDA, ELIMINANDO LA CLA-*
      *              VE DE TRANSACCION.                                *
      *              SE INCLUYE LA ACTUALIZACION DE LA TABLA BADTCOB0  *
      *              POR ENTIDADES CUANDO LA PLAZA TIENE CANJE DIRECTO *
      *@M013 13MAR97 VALIDACION DEL ERROR                              *
      *@M014 18MAR97 EVALUA SQLCODE LUEGO DEL SELECT  DE TCOB          *
      *@M015 26MAR97 PERMITE INGRESO DE DETALLE SUPERIOR A CIFRA DE    *
      *              CONTROL                                           *
      *@M016 27MAR97 GRABA PAPELETAS EN TSOB                           *
      *@M017 28MAR97 GENERALIZA LA UTILIZACION DE COB A PLAZAS CON     *
      *      A1126   Y SIN BCR.                                        *
      *                                                                *
      *@M018 29MAR97 SE INCLUYE EL LITERAL DEL BANCO RECEPTOR Y MUESTRA*
      *      YLS     LO QUE FALTA PARA EL CUADRE CERO POR BANCO        *
      *                                                                *
      *@M018 29MAR97 HACER LA VALIDACION DE QUE LA DIVISA DE LA CUENTA *
      *      YLS     SEA IGUAL A LA DEL DEPOSITO                       *
      *                                                                *
      *@M018 30MAR97 VALIDAR QUE NO SE HAYA EFECTUADO EL CIERRE DE     *
      *      YLS     PLAZA                                             *
      *@M019 01ABR97 MODIFICACION DE LA FECHA A VALIDAR(FECHA CONTABLE)*
      *      C.SANZ (AC)                                               *
      *@M022 11ABR97 LA FECHA DE RESOLUCION MAXIMA EN LAS TABLAS DE TI *
      *      JSP     DEBE SER LA MISMA QUE LA GRABADA EN LA TABLA DE   *
      *              CAMARA RECIBIDA (FECHA DEL DIA SIGUIENTE).        *
      *@M023 24ABR97 MODIFICACION PARA ACEPTAR LOS CHEQUES DE GERENCIA *
      *              TRATARLOS CONTABLEMENTE Y PROCESARLOS.            *
      *      C.SANZ (AC)                                               *
      *@M024 28ABR97 MODIFICACION DE LA FECHA MAXIMA DE RESOLUCION,    *
      *              QUE EN TODOS LOS CASOS SEA LA FECHA DE HOY.       *
      *@M025 05MAY97 MODIFICACION PARA QUE LOS CHEQUES DE GERENCIA DE  *
      *              ALTAMIRA Y LOS CHEQUES CERTIFICADOS NO INGRESEN EN*
      *              TRATAMIENTO INCIDENCIAS CUANDO BA7C6050 DEVUELVA  *
      *              UN ERROR.                                         *
      *      C.SANZ (AC)                                               *
      *                                                                *
      *@M026 12MAY97 CONDICIONES DE TOTALIZACION DE LA OPERACION       *
      *      A1126                                                     *
      *@M027 22MAY97 SE EFECTUA LA VALIDACION DE CIERRE CAMARA ANTES   *
      *      C5230   DE OTRO PROCESO                                   *
      *@M028 06JUN97 SE CORRIGEN LOS CHEQUES DE GERENCIAS              *
      *      C5230                                                     *
      *@M029 08JUN97 NO SE PUEDEN INGRESAR CHEQUES DESPUES DE LA CON-  *
      *      YLS     TABILIZACION DE LA DIFERENCIA DE CANJE            *
      *@M030 10JUN97 CORRECCION DE LAS OFICINAS QUE SE LE MANDAN       *
      *      YLS     A BA7C6050                                        *
      *@M031 01JUL97 SE COMPRUEBA QUE EL IMPORTE DE LOS CHEQUES CERTI- *
      *      YLS     FICADOS SEA CORRECTO.                             *
      *@M032 11JUL97 NO SE PUEDE VOLVER A INGRESAR UN CHEQUE EL MISMO  *
      *      C5230   DIA QUE FUE DEVUELTO PORQUE TERGIVERSA EL CONTA-  *
      *              BLE DEL 'BOTON'                                   *
      *@M033 13SET99 CANJE UNICO : SE RECIBEN LOS CHEUQES DE TODAS LAS *
      *      C5560   PLAZAS                                            *
      *****************************************************************
      *    REF.     FECHA    PGMADOR        DESCRIPCION
      * --------------------------------------------------------------*
      * 200303118 24-04-2003 M.TORRES  MODIFICACION DE MIR-FECHA-VALOR
      *****************************************************************
      * 200310078 23-12-2003 M.TORRES  ADECUACION ARQUITECTURA ASTA
      *****************************************************************

      ******************************************************************
      *              ENVIRONMENT DIVISION                              *
      ******************************************************************
       ENVIRONMENT DIVISION.

       CONFIGURATION SECTION.

       SOURCE-COMPUTER.
           IBM-3090.
       OBJECT-COMPUTER.
           IBM-3090.
       DATA DIVISION.
      *-----------------------------------------------------************
       WORKING-STORAGE SECTION.

      *--*--*--*--*--*--*
      *  IDENTIFICADOR DE INICIO DE WORKING STORAGE
      *--*--*--*--*--*--*

       01 LT-INICIO-WS.

          05 LT-INICIO-W                    PIC X(41) VALUE
                   '*** INICIO WORKING STORAGE (BA2C6380) ***'.

      *--*--*--*--*--*--*
      *  COPIAS DE RUTINA DE COBOL
      *--*--*--*--*--*--*

           COPY DFHAID.

      * AREA PARA ABENDAR TAREAS.
       01  DFH-ABC.
           COPY QGECABC.

      * @M010-I
      * AREA PARA CONTABILIZAR
       01 BGECCOT-01.
           COPY BGECCOT.
      * @M010-F
      *

      *  TC2C1500 (VALIDA CENTRO DE ASIGNACION)*
       01 TCWC0300.
          COPY TCWC0300.
      *
      *  TC1C1220 (RUTINA DE DIAS EN LINEA
          COPY TCWC0750.
      *
      *01  AREA PARA FORMATEAR LA COPIA TCWC1000
           COPY TCTC2830.

      *@M006-I
      *01  COPY DE LA TABLA CORPORATIVA DE CAMARAS DE COMPENSACION
           COPY TCTC2880.
      *@M006-F

      *@M004-I
      **HHOINI
      **01  PLAZAS CONVERTIDAS
      *       COPY TCTC2960.
      **HHOFIN
      *@M004-I

      *@M023-I.
      **********************************************************
      *  COPY DE COMUNICACION CON EL SISTEMA ANTIGUO
      **********************************************************
      *
       01 BKECR02.
           COPY BKECR02.
      *
           COPY BLECMVC.
      *
      *@M023-F.
      *
      *01  PLAZO DE DOCUMENTOS
           COPY TCTC2810.
      *
      *+MCC+INI+
      *
      *  BAECBCO0 (COPY PARA TRATAR LA BANDA DE LOS BANCOS CONVERTIDOS)
      *
           COPY BAECBCO0.
      *+MCC+FIN+

      * AREA PARA OBTENER EL DIGITO DE CONTROL
      *--  COPY TCWC1000.

      *  TC2C1000 (OBTIENE INFORMACION DE T.C.)*
       01  AREA-TCWC0000.
           COPY TCWC0000.
      *
      *----
      *  AREA PARA DATOS DE SALIDA             *
      *--
          COPY    BAWC6380.

      *----
      *  AREA PARA LA BANDA MAGNETICA          *
      *--
       01  WCCDRCD.
          COPY    BAECCDR0.
      *
      *  COPY DE LA RUT 'PE2C7200' PARA SABER SI LA CUENTA ES NUEVA O
      *  ES ANTIGUA.
      *
       01 PEWC7200.
          COPY PEWC7200.

      *@M006-I
      *
      *  COPY PARA LA RUTINA DE CARGO ON-LINE DE LA CAMARA RECIBIDA
      *
           COPY BAEC6050.
      *@M006-F
      *
      *  AREA PARA ATRIBUTOS DE CAMPOS.        *
      *
          COPY QCECI20.

      *
      * TABLA CONTROL DE FECHAS
      *
           EXEC SQL
              INCLUDE BAGVCNT
           END-EXEC.
      * @M029-I
      *
      *  TABLA DE DIFERENCIA DE CANJE
      *
           EXEC SQL
              INCLUDE BADTDFC0
           END-EXEC.

           EXEC SQL
              INCLUDE BAGVDFC0
           END-EXEC.

      * @M029-F
      *--*--*--*--*--*--*
      *  DCLGEN'S DE TABLAS DB2
      *--*--*--*--*--*--*

           EXEC SQL
              INCLUDE SQLCA
           END-EXEC.
      *------
      *  TABLA CONTROL DE PLAZAS           *
      *-----
           EXEC SQL
              INCLUDE BAGVCOP0
           END-EXEC.

      *------
      *  TABLA CONTROL DE PLAZAS           *
      *-----
           EXEC SQL
              INCLUDE BADTCOP0
           END-EXEC.
      *@M012-I
      * @M016-I
      *------
      *  TABLA DE SOBRANTES                *
      *-----
           EXEC SQL
              INCLUDE BAGVSOB0
           END-EXEC.

           EXEC SQL
              INCLUDE BADTSOB0
           END-EXEC.
      *@M016-F
      *@M012-I
      *------
      *  TABLA CONTROL DE PLAZAS CON CANJE DIRECTO
      *-----
           EXEC SQL
              INCLUDE BAGVCOB0
           END-EXEC.
           EXEC SQL
              INCLUDE BADTCOB0
           END-EXEC.
      *@M012-F
      *------
      *  TABLA CHEQUES RECIBIDOS           *
      *---------
           EXEC SQL
              INCLUDE BAGVREC0
           END-EXEC.
      *
      *------
      *  TABLA CHEQUES RECIBIDOS           *
      *---------
           EXEC SQL
              INCLUDE BADTREC0
           END-EXEC.
      *@M011-I
      *------
      *  TABLA CHEQUES RECIBIDOS  HISTORICO *
      *---------
      *
           EXEC SQL
              INCLUDE BAGVREC1
           END-EXEC.
      *
      *  COPY COBOL
      *
           EXEC SQL
               INCLUDE BADTREC1
           END-EXEC.
      *@M011-F
      *------
      *  TABLA MAESTRA DE CUENTAS          *
      *---------
           EXEC SQL
              INCLUDE BGGTMAE
           END-EXEC.
      *
      *------
      *  TABLA MAESTRA DE CUENTAS          *
      *---------
           EXEC SQL
              INCLUDE BGTCMAE
           END-EXEC.
      **********  DECLARE  DE TABLA TALONARIOS *************************
           EXEC SQL
              INCLUDE BQGTTLN
           END-EXEC.
      **********  COPY DE TABLA TALONARIOS *****************************
           EXEC SQL
              INCLUDE BQTCTLN
           END-EXEC.
      *************** DECLARE TABLA DE CHEQUES PAGADOS *****************
           EXEC SQL
              INCLUDE BQGTCHQ
           END-EXEC.
      *************** COPY DE TABLA DE CHEQUES PAGADOS *****************
           EXEC SQL
              INCLUDE BQTCCHQ
           END-EXEC.

      *EVM02-I
      ***** DECLARACION DE LA TABLA DB2 DE PRODUCTOS
           EXEC SQL
              INCLUDE BGGTPRO
           END-EXEC.
      ***** DECLARACION DE LA COPY DE LA TABLA DE PRODUCTOS
           EXEC SQL
              INCLUDE BGTCPRO
           END-EXEC.
      **********  DECLARE  DE TABLA DE TIPOS DE TAL. *************
           EXEC SQL
              INCLUDE BQGTCTL
           END-EXEC.
      *EVM02-F
      *--*--*--*--*--*--*
      *  SWITCHES                                                      *
      *--*--*--*--*--*--*

       01 SW-SWITCHES.

          05  SW-CORRECTO             PIC X   VALUE 'S'.
              88  CORRECTO                    VALUE 'S'.
              88  NO-CORRECTO                 VALUE 'N'.

      * @M014-I
          05  SW-CURSOR               PIC X.
              88  OPEN-CURSOR                 VALUE 'S'.
              88  NO-OPEN-CURSOR              VALUE 'N'.
      * @M014-F

      * @M000-I
          05  SW-PLAZA-BATCH          PIC X   VALUE 'N'.
              88  PLAZA-BATCH                 VALUE 'S'.
      * @M000-F
      *--*--*--*--*--*--*
      *  CONSTANTES
      *--*--*--*--*--*--*
       01 W008-WORKAREA.
          05 W008-TIPDOC                 PIC X(01).
          05 W008-INDCAP                 PIC X(01).
          05 W008-CVETRAN                PIC X(02).
          05 W008-CVETRST                PIC X(09).
          05 W008-DATCHQ                 PIC X(19).

      *@M012-I
       01 DATOS.
          05 TIPDOC                     PIC X(01).
          05 FILLER                     PIC X(03).
          05 LECTORA.
             15 PLAZA                   PIC X(3).
             15 ENTIDAD                 PIC X(3).
             15 OFICINA                 PIC X(3).
          05 CTACHE                     PIC X(10).
          05 NROCHE                     PIC X(09).

           05 W000-ERRORES OCCURS 10 TIMES.
              10 W000-ESTA                  PIC X(1).
              10 W000-ERROR                 PIC X(1).

      *@M012-F

       01    W008-ENTREC.
          02 W008-ENTREC3                PIC X(03).
          02 FILER                       PIC X(01).

       01 W008-FECHADDMMAAAA.
          05 W008-DD                     PIC X(02).
          05 W008-MM                     PIC X(02).
          05 W008-AA                     PIC X(04).

       01 W-CUENTA.
          05 W-CODISER                    PIC X(02).
          05 W-NUMECTA                    PIC X(08).

      *@M023-I
       01 W-CHEQUE.
          05 W-CHEQUE-AUX                PIC 9(08) VALUE ZEROES.
          05 W-DIGITO                    PIC 9(01) VALUE ZEROES.

       01 W-CHEQUE-TLN                   PIC S9(08) COMP-3 VALUE ZEROS.
       01 W-CHEQUE-1                     PIC 9(09) VALUE ZEROES.
      *@M023-F

       01 W008-FECHAAAAMMDD.
          05 W008-ANIO                   PIC X(04).
          05 W008-MES                    PIC X(02).
          05 W008-DIA                    PIC X(02).

       01 W008-IND                       PIC 9(02).
       01 W009-NULL                      PIC S9(04) COMP.
       01 W-NULL                      PIC S9(04) COMP.
       01 W-COUNT                     PIC S9(04) COMP VALUE ZEROS.
       01 W-CONSECU          PIC S9(07)V COMP-3 VALUE ZEROES.
       01 W009-NUMREMAL                  PIC  X(04).
       01 W009-NUMREM  REDEFINES W009-NUMREMAL PIC  9(04).
       01 W-BACLIBRE.
          05 W-BACLIBRE-X6               PIC  X(06)  VALUE SPACES.
          05 W-BACLIBRE-X4               PIC  X(04)  VALUE SPACES.
      *@M007-I
       01 WX-BACLIBRE.
          05 WX-BACLIBRE-X6              PIC  X(06).
          05 WX-CENTALT                  PIC  X(04).
          05 FILLER REDEFINES  WX-CENTALT.
             07 WX-BACLIBRE-X1           PIC  X(01).
             07 WX-BACLIBRE-X3           PIC  X(03).
      *@M007-F

      *----------------------------------------------------------
      *  AREAS PARA LA COLA DE IMPRESION    ---------------------
      *----------------------------------------------------------
      *
       01 W-LONG-TS           PIC S9(04) COMP VALUE +0.
       01 W-TS.
          05 W-PREFIJO-TS           PIC X(4)   VALUE '+DC1'.
          05 W-SUFIJO-TS            PIC X(4)   VALUE SPACES.

       01 W-CONTENIDO-TS.
          05 W-NOMBRE-FORMATO       PIC X(8)   VALUE SPACES.
          05 W-CONT-FORMATO         PIC X(999) VALUE SPACES.
      *--*--*--*--*--*--*
      *  OTRAS AREAS DE LA WORKING STORAGE SECTION
      *--*--*--*--*--*--*
      *@M002-I
      *01 W000-CVETRA.
      *   10 W000-ENTLIBFED           PIC X(02).
      *   10 W000-PZALIB              PIC X(03).
      *   10 W000-ENTLIBFIN           PIC X(03).
      *   10 W000-DIGLIB              PIC X(01).
       01 W000-CVETRA.
          10 W000-PZALIB              PIC X(03).
          10 W000-ENTLIBFIN           PIC X(03).
          10 W000-OFICINA             PIC X(03).
      *@M002-F
      *@M023-I
       01  CONVIVENCIA-GCIA         PIC X.
           88 NO-CONVIVENCIA-GCIA     VALUE 'N'.
           88 SI-CONVIVENCIA-GCIA     VALUE 'S'.
       01  WS-REF-CICS                 PIC X(20).                       00970000
       01  WS-HORA-OPER                PIC 9(06).                       00980000
       01  WS-DESC-CPTO                PIC X(40).                       00990000
      *@M023-F
      *@M003-I
      *
      *01 W-PZA-CTA.
      *   02 W-PZA-CTA-5.
      *      03 W-ENT-CTA             PIC X(02).
      *      03 W-PZA-CTA-3           PIC X(03).
      *   02 FILLER                   PIC X(05).
       01 W-PZA-CTA.
          02 W-PZA-CTA-5.
             03 W-ENT-CTA             PIC X(01).
             03 W-PZA-CTA-3           PIC X(03).
          02 FILLER                   PIC X(06).

      *01 W-CAMARA.
      *   02 W-PLAZA-5.
      *      03 W-ENTFED              PIC X(02).
      *      03 W-PLAZA-3             PIC X(03).
      *   02 FILLER                   PIC X(05).
       01 W-CAMARA.
          02 W-PLAZA-4.
             03 FILLER                PIC X(01).
             03 W-PLAZA-3             PIC X(03).
          02 FILLER                   PIC X(06).
      *@M003-F
       01 W-PLAZA-CUATRO.
          05 W-PLAZA-ZERO          PIC X(01).
          05 W-PLAZA-TRES          PIC X(03).

      *@M000-I
       01 WS-BXCOFTIT              PIC X(3).
       01 WS-CENTRO-ALTA           PIC X(3).
      *@M000-F

       01   W-CONSTANTES.
            05 W-CON-A                PIC X(01) VALUE 'A'.
            05 W-CON-I                PIC X(01) VALUE 'I'.
            05 W-CON-F                PIC X(01) VALUE 'F'.
            05 W-CON-E                PIC X(01) VALUE 'E'.
            05 W-CON-D                PIC X(01) VALUE 'D'.
            05 W-CON-X                PIC X(01) VALUE 'X'.
            05 W-CON-1                PIC 9(01) VALUE 1.
            05 W-CON-TABLA-0283       PIC X(04) VALUE '0283'.
      *@M006-I
            05 W-CON-TABLA-0288       PIC X(04) VALUE '0288'.
            05 W-CON-APLC             PIC X(03) VALUE 'BA '.
            05 W-CON-NOTR             PIC X(04) VALUE 'NOTR'.
            05 W-CON-021              PIC X(03) VALUE '021'.
      *@M006-F
      *@M011-I
            05 W-CON-ENV              PIC X(03) VALUE 'ENV'.
      *@M011-F

      *@M004-I
      **HHOINI
      *      05 W-CON-BANORIE          PIC X(03) VALUE '083'.
      *      05 W-CON-CREMI            PIC X(03) VALUE '101'.
      **HHOFIN
      *@M004-F
      *
      *@M025-I
             05 CON-GERENCIA           PIC X(02) VALUE '09'.
             05 CON-CERTIFICADO        PIC X(02) VALUE '18'.
      *@M025-F

       01 W-VARIABLES.
         05  WS-CHQ-IMPORTE              PIC 9(13)V99 VALUE ZEROS.
         05  W008-CTCH                   PIC X(10).
         05  W008-CTCH-N  REDEFINES  W008-CTCH  PIC 9(10).
      *@M005-I
      *  05  W008-NOCHE                  PIC X(09).
      *  05  W008-NOCHE-N REDEFINES  W008-NOCHE PIC 9(09).
         05  W008-NOCHE                  PIC X(09).
         05  W008-NOCHE-N REDEFINES  W008-NOCHE PIC 9(09).
      *@M005-F

         05  W-BANUMDOC                  PIC 9(9).

         05  W000-IMPORTE-ED             PIC Z,ZZZ,ZZZ,ZZZ,ZZ9.99.
         05  W000-NOCHE-ED               PIC ZZZZZ.

         05  W-IMP-AUX                   PIC S9(13)V99 VALUE ZEROS.
         05  W-DOC-AUX                   PIC S9(7) VALUE ZEROS.

         05  W-IMP-AUX-ED                PIC -ZZZZ,ZZZ,ZZZ,ZZ9.99.
         05  W-DOC-AUX-ED                PIC -Z,ZZZ,ZZ9.

      *@M018-I
         05  W-IMP-AUX-2                 PIC S9(13)V99 VALUE ZEROS.
         05  W-DOC-AUX-2                 PIC S9(7) VALUE ZEROS.

         05  W-IMP-AUX-ED-2              PIC -ZZZZ,ZZZ,ZZZ,ZZ9.99.
         05  W-DOC-AUX-ED-2              PIC -Z,ZZZ,ZZ9.
      *@M018-F

         05 W-LOTE.
            10 W-LOTE-2                  PIC 9(02)  VALUE ZEROES.
            10 W-LOTE-CAMARA             PIC 9(01)  VALUE ZEROES.
            10 W-LOTE-DIVISA             PIC 9(01)  VALUE ZEROES.
            10 W-LOTE-BANCO              PIC 9(03)  VALUE ZEROES.
         05 W-LOTE-N   REDEFINES   W-LOTE PIC 9(07).

         05 W-FECHA-CONTA                PIC X(10).
         05 W-FECHA-PRI-ACT              PIC X(10).

         05 W-FECHA-DB2.
            10 W-DB2-SIGLO               PIC X(04).
            10 FILLER                    PIC X        VALUE '-'.
            10 W-DB2-MM                  PIC X(2).
            10 FILLER                    PIC X        VALUE '-'.
            10 W-DB2-DD                  PIC X(2).
      *
         05 W-FECHA-AUX.
            10 W-AUX-SIGLO.
               15 W-AUX-AA               PIC X(2).
               15 W-AUX-AAC              PIC X(2).
            10 W-AUX-MM                  PIC X(2).
            10 W-AUX-DD                  PIC X(2).
      *
          05 W-TIMESTAMP.
             10 W-TIME-FECHA                 PIC X(10).
      *@M006-I
          05 W-REF-INTERNA.
             10 W-BANTPDOC                   PIC X(1)  VALUE SPACES.
             10 W-BANNOCHE                   PIC X(9)  VALUE SPACES.
             10 W-FILLER-RI                  PIC X(6)  VALUE SPACES.
      *@M006-F
      *@M011-I
          05  WS-BANPRESE                    PIC  9(01).
      *@M011-F
      *
      *@M023-I
          05 WS-ERROR-CONVIVENCIA            PIC  X(40) VALUE SPACES.
          05 WS-ERROR-CERTIF                 PIC  X(40) VALUE SPACES.
          05 WS-MVTO-CONVIVENCIA             PIC  9(08) VALUE ZEROES.
          05 WS-GRABACION-PREVIA             PIC  9(01) VALUE ZEROES.
          05 WS-ERROR-GERENCIA               PIC  9(01) VALUE ZEROES.
          05 SW-CONVIVENCIA                  PIC  9(01) VALUE ZEROES.
          05 WS-GERENCIA                     PIC  9(01) VALUE ZEROES.
          05 WS-CHEQUE-AUX                   PIC  X(08) VALUE SPACES.
      *@M023-F
      *
      ********************************************************
      *   DATOS DE LA COLA TS PARA CONTABILIZACION           *
      ********************************************************
       01 W-TOT.
          05 FILLER                 PIC X(4)   VALUE '+TOT'.
          05 W-SUFIJO-TOT-TS        PIC X(4)   VALUE SPACES.

       01 W-TOT-DATOS.
          05 W-JUA-DATOS            PIC X(104) VALUE SPACES.
          05 W-DATOS-APLIC          PIC X(750) VALUE SPACES.

       01 W-LON-TOT                 PIC S9(4) COMP VALUE 908.

      *@M004-I
      **HHOINI
      * 01 WS-VARIABLES-2.
      *    05 WS-BANDA.
      *        10 WS-TIPDOC               PIC X(01).
      *        10 WS-INDCAP               PIC X(01).
      *        10 WS-CVETRAN              PIC X(02).
      *        10 WS-CVETRST              PIC X(09).
      *        10 WS-DATCHQ               PIC X(19).
      *
      *    05  WS-CVETRST-2.
      *        10 WS-ENTLIBFED-2          PIC X(02).
      *        10 WS-PZALIB-2             PIC X(03).
      *        10 WS-ENTLIBFIN-2          PIC X(03).
      *        10 WS-DIGLIB-2             PIC X(01).
      *
      *    05  WS-DATCHQ-2.
      *        10 WS-CTACHQ-2             PIC X(10).
      *        10 WS-FILLER-2             PIC X VALUE '/'.
      *        10 WS-NUMCHQ-2             PIC X(08).
      *
      *    05  WS-CUENTA-NUEVA.
      *        10 WS-ENTIDAD-CUENTA       PIC X(04).
      *        10 WS-OFICINA-CUENTA       PIC X(04).
      *        10 WS-DIGITOS-CUENTA       PIC X(02).
      *        10 WS-CTA-NVA.
      *          15 WS-CODSER-CTA         PIC X(02).
      *          15 WS-NUMCTA-NVA         PIC X(08).
      *
      *
      *    05  WS-CODANTIG                PIC X(03).
      *
      * 01  WS-CUENTA-ANTIGUA.
      *     05 WS-PREFIJO-CUENTA       PIC X(08) VALUE '00000000'.
      *     05 WS-CTAANTIG             PIC X(10) VALUE SPACES.
      **HHOFIN
      *@M004-F
       01 WS-JUA-MAS-INFORM.
          05 WS-JUA-BANENLIB        PIC X(04) VALUE SPACES.
          05 WS-JUA-BANNOCHE        PIC X(12) VALUE SPACES.

      *--*--*--*--*--*--*
      *  IDENTIFICADOR DE FINAL DE WORKING STORAGE
      *--*--*--*--*--*--*

       01 LT-FINAL-WS.

          05 LT-FINAL-W                     PIC X(41) VALUE
                   '*** FINAL WORKING STORAGE  (BA2C6380) ***'.

       01 WS-JUA-REFERENC.
          05 WS-JUA-TRANSACCION     PIC X(04) VALUE SPACES.
          05 WS-JUA-CONCEPTO        PIC X(01) VALUE SPACES.
          05 WS-JUA-FECHA-OPER      PIC X(08) VALUE SPACES.
          05 WS-JUA-TIME            PIC X(06) VALUE SPACES.

      ******************************************************************
      *                LINKAGE SECTION                                 *
      ******************************************************************
       LINKAGE SECTION.

       01  DFHCOMMAREA.
      *--*--
      *  COMUNICACION CON ARQUITECTURA
      *--*--
           COPY QGECCAA.
      *
      *--*--
      *  MAPA  DE ENTRADA
      *--*--
           COPY BANC6380.
      *
      ******************************************************************
      *                    PROCEDURE DIVISION                          *
      ******************************************************************
       PROCEDURE DIVISION.
      *
           PERFORM  1000-INICIO
           PERFORM  2000-PROCESO
           PERFORM  221060-ESCRIBE-TS-1
           PERFORM  3000-FINAL.
      *
      ******************************************************************
      *                    100000-INICIO                               *
      *     INICIALIZACION DE VARIABLES,  DIRECCIONAMIENTO DEL AREA    *
      *     DE PANTALLA                                                *
      ******************************************************************
       1000-INICIO.
      *
           SET ADDRESS OF BANC6380         TO CAA-PTR-COPYIN
           INITIALIZE                         W-VARIABLES
           INITIALIZE                         BAEC6050
                                              TCTC2880
                                              QGECABC
                                              BADTREC0
                                              BAWC6380.
      *
      *200310078-INI
      *    MOVE EIBTRMID      TO W-SUFIJO-TS  W-SUFIJO-TOT-TS
           MOVE CAA-TERMINAL  TO W-SUFIJO-TS  W-SUFIJO-TOT-TS
      *200310078-FIN
           MOVE  SPACES                    TO CAA-CODTRAN-SIG
                                              ABC-ABEND.
           MOVE ZEROS                      TO ABC-SQLCODE.
           SET CORRECTO                    TO TRUE.
           SET NO-OPEN-CURSOR              TO TRUE.
           MOVE 'BA2C6380'                 TO ABC-PROGRAMA.

           EXEC SQL
                SELECT  CNT_FECHA_CONTA,
                        CNT_PRI_FHA_ACT
                  INTO :W-FECHA-CONTA,
                       :W-FECHA-PRI-ACT
                  FROM  BADTCNT
                 WHERE  CNT_CLAVE = 'CAMRE'
           END-EXEC.

           EVALUATE SQLCODE
               WHEN (ZERO)
                    CONTINUE
               WHEN (+100)
                    MOVE 'BAE0274'         TO CAA-COD-ERROR
                    MOVE 'BADTCNT'         TO CAA-VAR1-ERROR
                    MOVE SQLCODE           TO CAA-VAR2-ERROR
                    PERFORM 3000-FINAL
               WHEN OTHER
                    PERFORM 9970-ROLLBACK
                    MOVE 'BADTCNT'         TO ABC-OBJETO-ERROR
                    PERFORM 9980-ERROR-DB2
           END-EVALUATE.

           INITIALIZE                      TCWC0300
           MOVE CAA-ENTIDAD                TO W030-TCCENTITE
           MOVE '1'                        TO W030-CDOPCIO
           MOVE CAA-CENTRO-CONT            TO W030-TCCOFICIE
      *
           PERFORM 1110-AVERIGUAR-PLAZA
      *
           MOVE W030-TCCCAMBR              TO W-CAMARA.
           PERFORM   1120-OBTIENE-ESTADO.
      *@M029-I
           PERFORM VALIDAR-CONTABILIDAD.
      *@M029-F
      *
      ******************************************************************
      *               1110-AVERIGUAR-PLAZA                           *
      * HACE UN LINK A LA RUTINA TC2C1500 PARA OBTENER EL NUMERO DE    *
      * PLAZA DEL USUARIO, PARA POSTERIORMENTE ACCESAR LA TABLA DE     *
      * CONTROL DE PLAZAS.                                             *
      ******************************************************************
       1110-AVERIGUAR-PLAZA.

           EXEC CICS LINK
              PROGRAM  ('TC2C1500')
              COMMAREA (TCWC0300)
              NOHANDLE
           END-EXEC
      *
           IF EIBRESP EQUAL DFHRESP(NORMAL)
              IF W030-RETORN EQUAL '00'
                 CONTINUE
              ELSE
                 MOVE 'BAE0270'            TO CAA-COD-ERROR
                 MOVE 'TC2C1500'           TO CAA-VAR1-ERROR
                 PERFORM 9970-ROLLBACK
                 PERFORM 3000-FINAL
              END-IF
           ELSE
              PERFORM 9970-ROLLBACK
              PERFORM 9990-ERROR-CICS
           END-IF.
      *
      ******************************************************************
      *               1120-OBTIENE-ESTADO                              *
      *                                                                *
      * VALIDAR QUE LA PLAZA HA EFECTUADO LA RECEPCION DE LA CAMARA    *
      * RECIBIDA MANUAL - LEE CONTROL DE PLAZAS                        *
      ******************************************************************
       1120-OBTIENE-ESTADO.
      *
           IF  N638-DIVSA  EQUAL 'PEN'   OR
               N638-DIVSA  EQUAL 'USD'
               NEXT SENTENCE
           ELSE
             MOVE 'BAE0322'                 TO CAA-COD-ERROR
             PERFORM 3000-FINAL
           END-IF.
      *@M008-I
           PERFORM 21701-CONSULTA-TABLA-CAMARAS.

      *@M000-I
           IF T288-TCINDONL EQUAL 'N'
              SET PLAZA-BATCH TO TRUE
           END-IF.
      *@M000-I

           IF T288-TCCENASO NOT EQUAL CAA-CENTRO-CONT
              SET NO-CORRECTO TO TRUE
              MOVE 'BAE0353'  TO      CAA-COD-ERROR
              PERFORM 3000-FINAL
           END-IF
      *@M008-F
           MOVE CAA-ENTIDAD          TO TCOP-BANENPRE
           MOVE W-PLAZA-3            TO TCOP-BANPLAZA
           MOVE N638-DIVSA           TO TCOP-BADIVISA

      *@M027-I  ANTES DE HACER OTROS PROCESOS VERIFICA QUE NO SE HAYA
      *         CERRADO CAMARA RECIBIDA

           EXEC SQL
                SELECT  TCOP_BAYRECCM INTO :TCOP-BAYRECCM
                FROM  BADTCOP0
                WHERE  TCOP_BANENPRE = :TCOP-BANENPRE
                  AND  TCOP_BANPLAZA = :TCOP-BANPLAZA
                  AND  TCOP_BADIVISA = :TCOP-BADIVISA
           END-EXEC
           EVALUATE SQLCODE
              WHEN (ZERO)
                 IF TCOP-BAYRECCM = 01
                    MOVE 'BAE0284'             TO CAA-COD-ERROR
                    MOVE 'CAMARA RECIBIDA'     TO CAA-VAR1-ERROR
                    PERFORM 3000-FINAL
                 END-IF
              WHEN OTHER
                 MOVE 'BADTCOP0'         TO ABC-OBJETO-ERROR
                 PERFORM 9970-ROLLBACK
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *@M027-F

      *@M012-I
           MOVE CAA-ENTIDAD          TO TCOB-BANENPRE
           MOVE W-PLAZA-3            TO TCOB-BANPLAZA
           MOVE N638-DIVSA           TO TCOB-BADIVISA.
      *@M012-F
           EXEC SQL
               DECLARE PLAZAS CURSOR FOR
               SELECT  TCOP_BAFRECCM ,
                       TCOP_BAIMPRCM ,
                       TCOP_BANDORCM ,
                       TCOP_BAISURCM ,
                       TCOP_BANSURCM,
      *@M020-I
                       TCOP_BAYRECCM
      *@M020-F
                FROM  BADTCOP0
                WHERE  TCOP_BANENPRE = :TCOP-BANENPRE
                  AND  TCOP_BANPLAZA = :TCOP-BANPLAZA
                  AND  TCOP_BADIVISA = :TCOP-BADIVISA
                  FOR UPDATE OF  TCOP_BANSURCM,
                                 TCOP_BAISURCM,
                                 TCOP_BANENULT,
                                 TCOP_BANTRULT,
                                 TCOP_BANOFULT,
                                 TCOP_BANUSULT
           END-EXEC.
      *@M014-I
      *    MOVE W000-ENTLIBFIN   TO TCOB-BANENTTR.
           MOVE N638-ENTREC      TO TCOB-BANENTTR.
      *@M014-F
           EXEC SQL
               SELECT  TCOB_BAFRECCM ,
                       TCOB_BAIMPRCM ,
                       TCOB_BANDORCM ,
                       TCOB_BAISURCM ,
                       TCOB_BANSURCM
                 INTO  :TCOB-BAFRECCM ,
                       :TCOB-BAIMPRCM ,
                       :TCOB-BANDORCM ,
                       :TCOB-BAISURCM ,
                       :TCOB-BANSURCM
                 FROM  BADTCOB0
                WHERE  TCOB_BANENPRE = :TCOB-BANENPRE
                  AND  TCOB_BANPLAZA = :TCOB-BANPLAZA
                  AND  TCOB_BADIVISA = :TCOB-BADIVISA
                  AND  TCOB_BANENTTR = :TCOB-BANENTTR
           END-EXEC.
      *
      *@M014-I
           EVALUATE SQLCODE
              WHEN (ZERO)
                 PERFORM 1130-VALIDA-FECHAS
              WHEN (+100)
                 MOVE 'BAE0357'               TO CAA-COD-ERROR
                 MOVE TCOB-BANPLAZA           TO CAA-VAR1-ERROR
                 MOVE TCOB-BANENTTR           TO CAA-VAR2-ERROR
                 PERFORM 3000-FINAL
              WHEN OTHER
                 MOVE 'BADTCOB0'         TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *@M014-F
           PERFORM 1122-OPEN-CURSOR.
      *
      ******************************************************************
      *               1122-OPEN-CURSOR                                 *
      ******************************************************************
       1122-OPEN-CURSOR.
           EXEC SQL
              OPEN PLAZAS
           END-EXEC
           EVALUATE SQLCODE
              WHEN (ZERO)
      * @M014-I
                 SET OPEN-CURSOR TO TRUE
      * @M014-F
                 PERFORM 1126-FETCH-PLAZAS
              WHEN OTHER
                 MOVE 'BADTCOP0'         TO ABC-OBJETO-ERROR
                 PERFORM 9970-ROLLBACK
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      ******************************************************************
      *               1126-FETCH-PLAZAS                                *
      ******************************************************************
       1126-FETCH-PLAZAS.
           EXEC SQL
              FETCH PLAZAS
                INTO  :TCOP-BAFRECCM ,
                      :TCOP-BAIMPRCM ,
                      :TCOP-BANDORCM ,
                      :TCOP-BAISURCM ,
                      :TCOP-BANSURCM ,
      *@M020-I
                      :TCOP-BAYRECCM
      *@M020-F
           END-EXEC
           EVALUATE SQLCODE
              WHEN (ZERO)
      *@M020-I
      *          CONTINUE
                 IF TCOP-BAYRECCM = 01
                    MOVE 'BAE0284'             TO CAA-COD-ERROR
                    MOVE 'CAMARA RECIBIDA'     TO CAA-VAR1-ERROR
                    PERFORM 3000-FINAL
                 END-IF
      *@M020-F
              WHEN OTHER
                 MOVE 'BADTCOP0'         TO ABC-OBJETO-ERROR
                 PERFORM 9970-ROLLBACK
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *
      ******************************************************************
      *               1130-VALIDA-FECHAS                               *
      *                                                                *
      *  VALIDA QUE LA FECHA ULTIMA DE RECEPCION MANUAL                *
      *  ESTA DEBE COINCIDIR CON LA FECHA DEL DIA EN CASO CONTRARIO    *
      *  ERROR                                                         *
      ******************************************************************
       1130-VALIDA-FECHAS.
      *@M015-I
      *     IF TCOB-BAFRECCM EQUAL W-FECHA-PRI-ACT
            IF TCOB-BAFRECCM EQUAL W-FECHA-CONTA
      *@M015-F
               NEXT SENTENCE
            ELSE
               MOVE 'BAE0316'                 TO CAA-COD-ERROR
               MOVE W-PLAZA-3                 TO CAA-VAR1-ERROR
               PERFORM 3000-FINAL
            END-IF.
      *
      ******************************************************************
      *                     2000-PROCESO                               *
      *   RUTINA DE CONTROL DE LOS PROCESOS                            *
      ******************************************************************
       2000-PROCESO.
      *
            PERFORM   2100-VALIDAPANTALLA VARYING W008-IND
                      FROM 1 BY 1 UNTIL W008-IND GREATER 10.
      *
      ******************************************************************
      *                     2100-VALIDAPANTALLA                        *
      *   VALIDACION DE LOS DATOS INGRESADOS EN LA PANTALLA            *
      ******************************************************************
       2100-VALIDAPANTALLA.
      *
      *@M025-I
           INITIALIZE  WS-GRABACION-PREVIA
                       WS-ERROR-GERENCIA
                       SW-CONVIVENCIA
                       WS-GERENCIA
                       WS-CHEQUE-AUX
                       WS-ERROR-CERTIF
                       WS-ERROR-CONVIVENCIA.
      *@M025-I
           INITIALIZE  S638-ENTRESTO(W008-IND).
      *@M012-I
           INITIALIZE  W000-ERRORES(W008-IND).
      *@M012-F
           MOVE N638-DOCTO(W008-IND)  TO DATOS.

           IF N638-DOCTO(W008-IND) EQUAL     SPACES OR LOW-VALUES
              IF N638-IMPCHQ(W008-IND) IS NOT NUMERIC OR
                 N638-IMPCHQ(W008-IND) EQUAL ZEROS
                 NEXT SENTENCE
              ELSE
                 MOVE 'D' TO W000-ERROR(W008-IND)
                 MOVE  1  TO W000-ESTA(W008-IND)
      *----      MOVE N638-DOCTO(W008-IND)  TO S638-DATOS(W008-IND)
                 MOVE N638-IMPCHQ(W008-IND) TO S638-IMPCH(W008-IND)
              END-IF
           ELSE
              IF N638-IMPCHQ(W008-IND) IS NOT NUMERIC OR
                      N638-IMPCHQ(W008-IND) EQUAL ZEROS
                 MOVE 'M' TO W000-ERROR(W008-IND)
                 MOVE  1  TO W000-ESTA(W008-IND)
      *@M012-I
      *          MOVE N638-DOCTO(W008-IND)  TO S638-DATOS(W008-IND)
                 MOVE N638-DOCTO(W008-IND)  TO DATOS
      *@M019-I
      *          MOVE TIPDOC                TO S638-TIPDO(W008-IND)
      *
                 IF TIPDOC EQUAL '0'
                    MOVE 'C'                TO S638-TIPDO(W008-IND)
                 ELSE
                    MOVE TIPDOC             TO S638-TIPDO(W008-IND)
                 END-IF
      *
                 MOVE W-PLAZA-3             TO PLAZA
      *@M019-F
                 MOVE LECTORA               TO S638-LECTO(W008-IND)
      *          MOVE CTACHE                TO S638-CTACH(W008-IND)
      *EVM01-I
      *          IF TIPDOC EQUAL 'P'
                 IF TIPDOC EQUAL 'P' OR TIPDOC EQUAL 'Q'
      *EVM01-F
                    MOVE SPACES             TO S638-CTACH(W008-IND)
                 ELSE
                    MOVE CTACHE             TO S638-CTACH(W008-IND)
                 END-IF
                 MOVE NROCHE                TO S638-NROCH(W008-IND)
      *@M012-F
                 MOVE N638-IMPCHQ(W008-IND) TO S638-IMPCH(W008-IND)
              ELSE
      *@M021-I
              MOVE N638-DOCTO(W008-IND)  TO DATOS
      * EVM01-I
      *       IF TIPDOC  EQUAL 'P'
              IF TIPDOC  EQUAL 'P' OR TIPDOC EQUAL 'Q'
      * EVM01-F
                 IF NROCHE  NOT NUMERIC
                    MOVE N638-DOCTO(W008-IND)  TO DATOS
                    MOVE TIPDOC             TO S638-TIPDO(W008-IND)
                    MOVE W-PLAZA-3          TO PLAZA
                    MOVE LECTORA            TO S638-LECTO(W008-IND)
                    MOVE SPACES             TO S638-CTACH(W008-IND)
                    MOVE NROCHE             TO S638-NROCH(W008-IND)
                    MOVE N638-IMPCHQ(W008-IND) TO S638-IMPCH(W008-IND)
                    MOVE 'Q' TO W000-ERROR(W008-IND)
                    MOVE  1  TO W000-ESTA(W008-IND)
                    PERFORM   2171-MUEVE-ERROR
                 ELSE
                    MOVE NROCHE                TO W-BANUMDOC
                    MOVE W-BANUMDOC            TO TSOB-BANUMDOC
                    MOVE N638-ENTREC           TO TSOB-BANENTTR
                    MOVE W-PLAZA-3             TO TSOB-BANPLAZA
                    EXEC SQL
                       SELECT TSOB_BANUMDOC
                       INTO   :TSOB-BANUMDOC
                       FROM   BADTSOB0
                       WHERE  TSOB_BANUMDOC = :TSOB-BANUMDOC
                       AND    TSOB_BANENTTR = :TSOB-BANENTTR
                       AND    TSOB_BANPLAZA = :TSOB-BANPLAZA
                   END-EXEC
                   EVALUATE SQLCODE
                       WHEN (ZERO)
                         MOVE N638-DOCTO(W008-IND)  TO DATOS
                         MOVE TIPDOC             TO S638-TIPDO(W008-IND)
                         MOVE W-PLAZA-3          TO PLAZA
                         MOVE LECTORA            TO S638-LECTO(W008-IND)
                         MOVE SPACES             TO S638-CTACH(W008-IND)
                         MOVE NROCHE             TO S638-NROCH(W008-IND)
                      MOVE N638-IMPCHQ(W008-IND) TO S638-IMPCH(W008-IND)
                         MOVE 'Y' TO W000-ERROR(W008-IND)
                         MOVE  1  TO W000-ESTA(W008-IND)
                         PERFORM   2171-MUEVE-ERROR
                       WHEN (+100)
                          MOVE N638-DOCTO(W008-IND)  TO W008-WORKAREA
                          PERFORM  9-MOVER-DATOS
                       WHEN OTHER
                         PERFORM 9970-ROLLBACK
                         MOVE 'BADTSOB0'        TO ABC-OBJETO-ERROR
                         PERFORM 9980-ERROR-DB2
                    END-EVALUATE
                 END-IF
                 ELSE
                    MOVE N638-DOCTO(W008-IND)  TO W008-WORKAREA
                    PERFORM 9-MOVER-DATOS
                 END-IF
              END-IF.
      *
      ******************************************************************
      *                     9-MOVER-DATOS                              *
      *                                                                *
      ******************************************************************
       9-MOVER-DATOS.
      *@M023-I
            MOVE  W008-DATCHQ(1:10)    TO   W-CUENTA.
            MOVE  W008-DATCHQ(11:9)    TO   W-CHEQUE-1

            IF W-CUENTA EQUAL '0012000014'
              MOVE '1'                 TO SW-CONVIVENCIA
              MOVE 'CTA.NO EXISTE'     TO WS-ERROR-CONVIVENCIA
            ELSE
              IF W-CUENTA = '0011000010'
                  SET SI-CONVIVENCIA-GCIA TO TRUE
                  MOVE  W008-DATCHQ(11:8)    TO W-CHEQUE-AUX
                  PERFORM 999-CARGO-EN-CTA-SPTP
              ELSE
                  SET NO-CONVIVENCIA-GCIA TO TRUE
      *@M009-I
                  IF W-CODISER EQUAL '01' OR '02' OR '09'
                     OR W008-TIPDOC = 'P'
      *EVM01-I
                     OR W008-TIPDOC = 'Q'
      *EVM01-F
      *@M025-I
                     IF W-CODISER EQUAL '09'
                        MOVE 1                      TO WS-GERENCIA
                        MOVE  'C'                   TO TREC-BANTPDOC
      *@M028-I
      *                 MOVE  W-CUENTA              TO TREC-BANCTCH
      *                 MOVE  W008-DATCHQ(11:9)     TO W-CHEQUE-1
      *                 MOVE  W-CHEQUE-1            TO TREC-BANNOCHE
      *                 MOVE  N638-IMPCHQ(W008-IND) TO TREC-BAIXE
      *                 MOVE  N638-DIVSA            TO TREC-BADIVISA
      *                 MOVE  W-FECHA-CONTA         TO TREC-BAFREMAX
      *                 PERFORM  21702-LLAMADA-BA7C6050
      *@M028-F
                     END-IF
      *@M025-F
                        CONTINUE
                     ELSE
                        STRING '00000000' W-CUENTA DELIMITED BY SIZE
                            INTO W720-CTANTIG
                        PERFORM 9-CONVIERTE-CUENTA
                        MOVE W-CUENTA         TO  W008-DATCHQ(1:10)
                     END-IF
                  END-IF
      *@M009-F
                END-IF
      *@M023-F

      *@M012-I
      *@M017-I
      *    IF T288-TCINDBCR EQUAL 'N'
      *@M017-F
      * @M014-I
      *       MOVE W000-ENTLIBFIN TO TCOB-BANENTTR
              MOVE N638-ENTREC    TO TCOB-BANENTTR
      * @M014-F
              EXEC SQL
                  SELECT TCOB_BAFRECCM ,
                          TCOB_BAIMPRCM ,
                          TCOB_BANDORCM ,
                          TCOB_BAISURCM ,
                          TCOB_BANSURCM
                    INTO :TCOB-BAFRECCM ,
                          :TCOB-BAIMPRCM ,
                          :TCOB-BANDORCM ,
                          :TCOB-BAISURCM ,
                          :TCOB-BANSURCM
                    FROM BADTCOB0
                   WHERE TCOB_BANENPRE = :TCOB-BANENPRE
                     AND TCOB_BANPLAZA = :TCOB-BANPLAZA
                     AND TCOB_BADIVISA = :TCOB-BADIVISA
                     AND TCOB_BANENTTR = :TCOB-BANENTTR
              END-EXEC
      * @M014-I
              EVALUATE SQLCODE
                  WHEN (ZERO)
                       CONTINUE
                  WHEN (+100)
                        MOVE 'BAE0357'               TO CAA-COD-ERROR
                        MOVE TCOB-BANPLAZA           TO CAA-VAR1-ERROR
                        MOVE TCOB-BANENTTR           TO CAA-VAR2-ERROR
                        PERFORM 3000-FINAL
                  WHEN OTHER
                         MOVE 'BADTCOB0'         TO ABC-OBJETO-ERROR
                         PERFORM 9980-ERROR-DB2
              END-EVALUATE
      * @M014-F
      *    END-IF
      *@M012-F

                 PERFORM  2210-BANDAMAGNETICA
                 PERFORM  2200-VALIDACAMPOS.
      *@M021-I
      *       END-IF
      *    END-IF.
      *@M021-F
      *------------------------------------------------------------
      * LLAMA AL SUBPROGRAMA QUE ANALIZA Y SEPARA LA BANDA MAGNETICA
      * EN CHEQUE Y NUMERO DE CHEQUE
      *------------------------------------------------------------

       2210-BANDAMAGNETICA.

           INITIALIZE    BAECCDR0
           IF W008-CVETRST NOT NUMERIC
      *@M001-I
      *       MOVE  '017'        TO W000-ENTLIBFIN
              MOVE  '011'        TO W000-ENTLIBFIN
      *@M001-F
              MOVE  W-PLAZA-3    TO W000-PZALIB
              MOVE  W000-CVETRA     TO RCCD-BACTRAN
           ELSE
              MOVE  W008-CVETRST    TO RCCD-BACTRAN
           END-IF
           MOVE  W008-DATCHQ   TO RCCD-BANDA
           MOVE  W008-INDCAP   TO RCCD-TIPCAP
           MOVE  CAA-ENTIDAD   TO RCCD-ENTIDAD
           MOVE  'R'           TO RCCD-TIPCAM
      *
      *@M004-I
      **+MCC+INI+
      *     IF   W000-ESTA(W008-IND)  = ' '
      *       IF WS-ENTLIBFIN-2 EQUAL W-CON-BANORIE OR W-CON-CREMI
      *          PERFORM  74-VALIDCTA
      *       ELSE
      **+MCC+FIN+
      *@M004-F
      *
                EXEC CICS LINK
                   PROGRAM('BA6CCDR0')
                   COMMAREA(BAECCDR0)
                   NOHANDLE
                END-EXEC

                IF EIBRESP NOT = DFHRESP(NORMAL)
                   INITIALIZE QGECABC
                   PERFORM  9990-ERROR-CICS
                END-IF

      * @M016-I
               IF W008-TIPDOC EQUAL 'P'
      *EVM01-I
               OR W008-TIPDOC EQUAL 'Q'
      *EVM01-F
                  MOVE ZERO TO W008-CTCH
                  MOVE ZERO TO W008-NOCHE
               ELSE
      * @M016-F
                EVALUATE  RCCD-BACRETOR
                   WHEN '00'
                      MOVE RCCD-BACTAREC   TO W008-CTCH
                      MOVE RCCD-BADOCREC   TO W008-NOCHE

                      PERFORM  74-VALIDCTA
                   WHEN '99'
                      MOVE 'P'             TO W000-ERROR(W008-IND)
                      MOVE 1               TO W000-ESTA(W008-IND)
                   WHEN OTHER
                     MOVE  'BAE0270'        TO  CAA-COD-ERROR
                     MOVE  'BA6CCDR0'       TO CAA-VAR1-ERROR
                     PERFORM 9970-ROLLBACK
                     PERFORM 3000-FINAL
      *@M004-I
                END-EVALUATE
      **MCC INI
      *       END-IF
            END-IF.
      **MCC FIN
      *@M004-F

      *------------------------------------------------------------
      * VALIDA LOS CAMPOS DE LA PANTALLA
      *------------------------------------------------------------

       2200-VALIDACAMPOS.

           MOVE  W008-CVETRST             TO W000-CVETRA
           MOVE  W000-OFICINA             TO WS-CENTRO-ALTA

           IF  W000-ESTA(W008-IND)  EQUAL ' '

              IF W008-CTCH         EQUAL SPACES OR EQUAL LOW-VALUES
                 MOVE 'P'          TO W000-ERROR(W008-IND)
                 MOVE  1           TO W000-ESTA(W008-IND)
              ELSE

                IF W008-NOCHE   EQUAL SPACES OR LOW-VALUES
                   MOVE 'P'          TO W000-ERROR(W008-IND)
                   MOVE  1           TO W000-ESTA(W008-IND)
                ELSE

                  IF W008-NOCHE  EQUAL 00
                     MOVE 'P'          TO W000-ERROR(W008-IND)
                     MOVE 1            TO W000-ESTA(W008-IND)
                  ELSE

                     IF (W008-TIPDOC   NOT EQUAL '0')  AND
      * @M010-I
                        (W008-TIPDOC   NOT EQUAL 'P')
      * @M010-F
      *EVM01-I
                        AND (W008-TIPDOC   NOT EQUAL 'Q')
      *EVM01-F
                        MOVE 'O'          TO W000-ERROR(W008-IND)
                        MOVE 1            TO W000-ESTA(W008-IND)
                     ELSE

      * @M010-I
                     IF W008-TIPDOC EQUAL 'P'
      *EVM01-I
                        OR  (W008-TIPDOC EQUAL 'Q')
      *EVM01-F
                        MOVE W-CAMARA TO W-PZA-CTA
                     ELSE
      * @M010-F
                       IF W008-INDCAP EQUAL SPACES OR EQUAL LOW-VALUES
                          MOVE 'I'          TO W000-ERROR(W008-IND)
                          MOVE 1            TO W000-ESTA(W008-IND)
                       ELSE
      *@M023-I
                        IF NO-CONVIVENCIA-GCIA
      *@M023-F
                          PERFORM 2201-VALIDA-MISMA-PLAZA
      *@M028-I
                          IF W-CODISER EQUAL '09' AND
                             W000-ERROR(W008-IND) EQUAL ' '
                             MOVE 1                  TO WS-GERENCIA
                             MOVE  'C'               TO TREC-BANTPDOC
                             MOVE  W-CUENTA          TO TREC-BANCTCH
                             MOVE  W008-DATCHQ(11:9) TO W-CHEQUE-1
                             MOVE  W000-OFICINA      TO WS-CENTRO-ALTA
                             MOVE  W-CHEQUE-1        TO TREC-BANNOCHE
                             MOVE  N638-IMPCHQ(W008-IND) TO TREC-BAIXE
                             MOVE  N638-DIVSA      TO TREC-BADIVISA
      *@M000-I
                             IF PLAZA-BATCH
                                AND W-PLAZA-3 NOT EQUAL '100'
                                MOVE  W-FECHA-PRI-ACT TO TREC-BAFREMAX
                             ELSE
                                MOVE  W-FECHA-CONTA   TO TREC-BAFREMAX
                             END-IF

      * M033-I
      *                     IF W-PLAZA-3   NOT EQUAL  W-PZA-CTA-3
      *                       MOVE 'E'          TO W000-ERROR(W008-IND)
      *                       MOVE 1            TO W000-ESTA(W008-IND)
      *                     ELSE
      * M033-F
      *@M000-F
                             PERFORM  21702-LLAMADA-BA7C6050
                            END-IF
                          END-IF
      *@M028-F
      * M033-I
      *                   IF W000-ESTA(W008-IND) EQUAL ' '
      *                     IF W-PLAZA-3   NOT EQUAL  W-PZA-CTA-3
      *                       MOVE 'E'          TO W000-ERROR(W008-IND)
      *                       MOVE 1            TO W000-ESTA(W008-IND)
      *                     END-IF
      *                   END-IF
      * M033-F
      *@M023-I
                        ELSE
                          CONTINUE
                        END-IF.
      *@M023-F

      *****28-11-1996******
      *PARA PODER CONVIVIR CON SAFE SE PERMITIO CAPTURAR CHEQUES DE CUEN
      *TAS NO ALTAMIRA. POR ESTE MOTIVO AHORA SE PERMITE EL ERROR 'A'
      *A LA HORA DE RECIBIR UN CHEQUE
      *****28-11-1996******
      *@M004-I
      *     IF  W000-ESTA(W008-IND) EQUAL ' ' OR
      *        (W000-ESTA(W008-IND) EQUAL '1' AND
      *         W000-ERROR(W008-IND) EQUAL 'A')
      *@M023-I
            IF SW-CONVIVENCIA NOT EQUAL 1
      *@M023-F
              IF  W000-ESTA(W008-IND) EQUAL ' '
      * @M016-I
      *@M023-I
                IF WS-GRABACION-PREVIA NOT EQUAL 1 AND
                   WS-ERROR-GERENCIA   NOT EQUAL 1
      *@M023-F
                  IF  W008-TIPDOC  EQUAL 'P'
      *EVM01-I
                  OR  W008-TIPDOC  EQUAL 'Q'
      *EVM01-F
                      PERFORM   2190-GRABA-TSOB
                  ELSE
                    PERFORM   2170-GRABA-REGTO
                  END-IF
      *@M023-I
                END-IF
      *@M023-I
      *@M004-F
      *         PERFORM   2170-GRABA-REGTO
      * @M016-F
                MOVE 0            TO W000-ESTA(W008-IND)
      *@M023-I
                IF W000-ERROR(W008-IND) EQUAL 'K'
                  IF R605-BACRETOR EQUAL '00'
                    MOVE 'RECIBIDO (CONV.)'    TO S638-DESCR(W008-IND)
                  ELSE
                    MOVE WS-ERROR-CONVIVENCIA  TO S638-DESCR(W008-IND)
                  END-IF
                ELSE
      *@M023-F
                  IF W000-ERROR(W008-IND) EQUAL 'A'
      *@M006-I
      *           MOVE 'RECIBIDO (SAFE)  ' TO S638-DESCR(W008-IND)
      *           ELSE
      *             MOVE 'RECIBIDO'          TO S638-DESCR(W008-IND)
                    IF R605-BACRETOR NOT = '03'
                       MOVE 'RECIBIDO (SPTP)  ' TO S638-DESCR(W008-IND)
                    ELSE
                       MOVE 'INCIDENCIA (SPTP)' TO S638-DESCR(W008-IND)
                    END-IF
                  ELSE
                    IF R605-BACRETOR NOT = '03'
                       MOVE 'RECIBIDO         ' TO S638-DESCR(W008-IND)
                    ELSE
      *@M025-I
                       IF WS-ERROR-GERENCIA   EQUAL  1

                        MOVE CAA-VAR1-AVISO1   TO WS-ERROR-CERTIF(1:20)
                        MOVE CAA-VAR2-AVISO1   TO WS-ERROR-CERTIF(21:20)
                        IF W-CODISER EQUAL  '09'
                           MOVE 'ERROR EN CHEQ.GERENCIA'
                                               TO WS-ERROR-CERTIF
                        ELSE
                           MOVE 'ERROR EN CHEQ.CERTIFIC'
                                               TO WS-ERROR-CERTIF
                        END-IF

                        MOVE WS-ERROR-CERTIF   TO S638-DESCR(W008-IND)
      *@M025-F

                       ELSE
                        MOVE 'VER INCIDENCIAS  ' TO S638-DESCR(W008-IND)
                       END-IF
                    END-IF
      *@M006-F
                  END-IF
      *@M023-I
                END-IF
      *@M023-F
              ELSE
                PERFORM   2171-MUEVE-ERROR
              END-IF
      *@M023-I
            ELSE
              MOVE WS-ERROR-CONVIVENCIA  TO S638-DESCR(W008-IND)
            END-IF.
      *@M023-F
      *@M022-I

      *@M012-I
      *        MOVE N638-DOCTO(W008-IND)  TO S638-DATOS(W008-IND)
               MOVE N638-DOCTO(W008-IND)  TO DATOS
      *@M019-I
      *        MOVE TIPDOC                TO S638-TIPDO(W008-IND)
               IF TIPDOC EQUAL '0'
                  MOVE 'C'                TO S638-TIPDO(W008-IND)
               ELSE
                  MOVE TIPDOC             TO S638-TIPDO(W008-IND)
               END-IF
               IF TREC-BANTPDOC EQUAL 'C'
                  MOVE W-PLAZA-3          TO PLAZA
               END-IF
      *@M019-F
               MOVE LECTORA               TO S638-LECTO(W008-IND)
      *        MOVE CTACHE                TO S638-CTACH(W008-IND)
               IF TIPDOC EQUAL 'P'
      *EVM01-I
               OR TIPDOC EQUAL 'Q'
      *EVM01-F
                  MOVE SPACES             TO S638-CTACH(W008-IND)
               ELSE
                  MOVE CTACHE             TO S638-CTACH(W008-IND)
               END-IF
               MOVE NROCHE                TO S638-NROCH(W008-IND)
      *@M012-F
               MOVE N638-IMPCHQ(W008-IND) TO S638-IMPCH(W008-IND).

      *------------------------------------------------------------
      * VALIDA-MISMA-PLAZA ACCESAMOS LA TABLA (BGDTMAE) PARA  OBTE-
      * NER LA ENTIDAD Y OFICINA DE LA CUENTA, PARA DESPUES ACCESAR
      * LA TABLA DE CENTROS Y AHI OBTENEMOS LA PLAZA DE LA CUENTA Y
      * VALIDAMOS QUE SEAN IGUAL A LA DEL USUARIO DE CAMARA RECIBIDA.
      * DE ESTA MANERA A SU VEZ VALIDAMOS LA EXISTENCIA DE CUENTA.
      *------------------------------------------------------------

       2201-VALIDA-MISMA-PLAZA.

      *@M004-I
      **HHOINI
      *     IF WS-ENTLIBFIN-2 EQUAL W-CON-BANORIE OR W-CON-CREMI
      *        MOVE WS-CTA-NVA            TO MAE-CUENTA
      *     ELSE
      **HHOFIN
      *@M004-F
              MOVE TREC-BANCTCH          TO MAE-CUENTA
              MOVE CAA-ENTIDAD           TO MAE-ENTIDAD

           EXEC SQL
              SELECT MAE_ENTIDAD_CONTAB,
                     MAE_CENTRO_CONTAB,
      *@M019-I
                     MAE_DIVISA,
      *@M019-F
                     MAE_CENTRO_ALTA
      *EVM02-I
                    ,MAE_PRODUCTO
                    ,MAE_SUBPRODU
      *EVM02-F
                INTO :MAE-ENTIDAD-CONTAB,
                     :MAE-CENTRO-CONTAB,
      *@M019-I
                     :MAE-DIVISA,
      *@M019-F
                     :MAE-CENTRO-ALTA
      *EVM02-I
                    ,:MAE-PRODUCTO
                    ,:MAE-SUBPRODU
      *EVM02-F
                FROM BGDTMAE
               WHERE MAE_ENTIDAD = :MAE-ENTIDAD
      *@M007-I
                 AND MAE_CENTRO_ALTA = :WX-CENTALT
      *@M007-F
                 AND MAE_CUENTA = :MAE-CUENTA
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
      *EVM02-I
                 CONTINUE
      *EVM02-F
              WHEN (+100)
                 MOVE 'C'                  TO W000-ERROR(W008-IND)
                 MOVE 1                    TO W000-ESTA(W008-IND)
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BGDTMAE '         TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

           MOVE CAA-ENTIDAD       TO TLN-ENTIDAD
           MOVE MAE-CENTRO-ALTA   TO TLN-CENTRO-ALTA
           MOVE MAE-CUENTA        TO TLN-CUENTA
           MOVE 'E'               TO TLN-EST-TALONARIO
      *@M028-I
           IF W-CODISER EQUAL '09'
              MOVE 'O'             TO TLN-EST-TALONARIO
           END-IF
      *@M028-F
           MOVE  W-CHEQUE-1       TO W-CHEQUE
           MOVE  W-CHEQUE-AUX     TO W-CHEQUE-TLN

           EXEC SQL
              SELECT TLN_EST_TALONARIO
      *EVM02-I
                    ,TLN_COD_IMPRESO
      *EVM02-F
                INTO :TLN-EST-TALONARIO
      *EVM02-I
                    ,:TLN-COD-IMPRESO
      *EVM02-F
                FROM BQDTTLN
               WHERE TLN_ENTIDAD       =  :TLN-ENTIDAD       AND
                     TLN_CENTRO_ALTA   =  :TLN-CENTRO-ALTA   AND
                     TLN_CUENTA        =  :TLN-CUENTA        AND
      *@M028-I
      *              TLN_EST_TALONARIO =  :TLN-EST-TALONARIO AND
      *@M028-F
                     TLN_PRIM_CHEQUE   <= :W-CHEQUE-TLN      AND
                     TLN_ULTI_CHEQUE   >= :W-CHEQUE-TLN
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
      *@M028-I
      *          CONTINUE
      *          MOVE 'N'               TO W000-ERROR(W008-IND)
                 IF W-CODISER EQUAL '09' AND TLN-EST-TALONARIO NOT = 'O'
                    MOVE 'B'            TO W000-ERROR(W008-IND)
                    MOVE 1              TO W000-ESTA(W008-IND)
                 ELSE
                   IF (W-CODISER NOT = '09') AND
                      (TLN-EST-TALONARIO NOT = 'E')
                      MOVE 'F'            TO W000-ERROR(W008-IND)
                      MOVE 1              TO W000-ESTA(W008-IND)
                   ELSE
                      CONTINUE
                   END-IF
                 END-IF
      *@M028-F
              WHEN (+100)
                 MOVE 'N'               TO W000-ERROR(W008-IND)
                 MOVE 1                 TO W000-ESTA(W008-IND)
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BGDTTLN '           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

           PERFORM 2202-BUSCAR-SUPERCUENTA
           IF PRO-IND-LIBRE2  = 'C'
              PERFORM 2203-ACCEDE-BQDTCTL
              IF N638-DIVSA  NOT EQUAL CTLR-LIBRES(1:3)
                 MOVE 'S'        TO W000-ERROR(W008-IND)
                 MOVE 1          TO W000-ESTA (W008-IND)
              END-IF
           ELSE
              IF N638-DIVSA NOT EQUAL MAE-DIVISA
                 MOVE 'S'        TO W000-ERROR(W008-IND)
                 MOVE 1          TO W000-ESTA(W008-IND)
              END-IF
           END-IF

           INITIALIZE                   TCWC0300
           MOVE MAE-ENTIDAD-CONTAB   TO W030-TCCENTITE
           MOVE '1'                  TO W030-CDOPCIO
           MOVE MAE-CENTRO-CONTAB    TO W030-TCCOFICIE
           PERFORM 1110-AVERIGUAR-PLAZA
           MOVE W030-TCCCAMBR               TO W-PZA-CTA
      *@M028-I
           IF W000-ESTA(W008-IND) NOT EQUAL 1

           MOVE CAA-ENTIDAD       TO CHQ-ENTIDAD
           MOVE MAE-CENTRO-ALTA   TO CHQ-CENTRO
           MOVE MAE-CUENTA        TO CHQ-CUENTA
           MOVE  W-CHEQUE-1       TO W-CHEQUE
           MOVE  W-CHEQUE-AUX     TO W-CHEQUE-TLN

           EXEC SQL
              SELECT CHQ_ESTADO_CHEQUE, CHQ_IMPORTE_PAG
                INTO :CHQ-ESTADO-CHEQUE, :CHQ-IMPORTE-PAG
                FROM BQDTCHQ
               WHERE CHQ_ENTIDAD = :CHQ-ENTIDAD   AND
                     CHQ_CENTRO  = :CHQ-CENTRO    AND
                     CHQ_CUENTA  = :CHQ-CUENTA    AND
                     CHQ_CHEQUE  = :W-CHEQUE-TLN
           END-EXEC

           EVALUATE SQLCODE
              WHEN (ZERO)
                 IF CHQ-ESTADO-CHEQUE EQUAL '0' OR 'A' OR '9'
      *@M031-I
                    IF CHQ-ESTADO-CHEQUE EQUAL '9'
                       MOVE CHQ-IMPORTE-PAG     TO WS-CHQ-IMPORTE
                       IF N638-IMPCHQ(W008-IND) EQUAL WS-CHQ-IMPORTE
                          CONTINUE
                       ELSE
                          MOVE 1        TO W000-ESTA(W008-IND)
                          MOVE 'R'      TO W000-ERROR(W008-IND)
                       END-IF
                    ELSE
                       CONTINUE
                    END-IF
      *@M031-F
                 ELSE
                    MOVE 1              TO W000-ESTA(W008-IND)
      *@M028-I
      *             MOVE 'N'            TO W000-ERROR(W008-IND)
                    IF CHQ-ESTADO-CHEQUE EQUAL 'C' OR 'B' OR '3' OR '4'
                       MOVE 'G'            TO W000-ERROR(W008-IND)
                    ELSE
                       IF CHQ-ESTADO-CHEQUE EQUAL '1' OR '2'
                          MOVE 'H'            TO W000-ERROR(W008-IND)
                       ELSE
                          MOVE 'N'            TO W000-ERROR(W008-IND)
                       END-IF
                    END-IF
      *@M028-F
                 END-IF
              WHEN (+100)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BGDTCHQ '           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE
           END-IF.
      *@M028-F
      *EVM02-I
       2202-BUSCAR-SUPERCUENTA.
           MOVE MAE-PRODUCTO            TO PRO-PRODUCTO
           MOVE MAE-SUBPRODU            TO PRO-SUBPRODUC
           EXEC SQL
              SELECT PRO_IND_LIBRE2
              INTO  :PRO-IND-LIBRE2
              FROM BGDTPRO
              WHERE PRO_PRODUCTO  = :PRO-PRODUCTO  AND
                    PRO_SUBPRODUC = :PRO-SUBPRODUC
           END-EXEC
           EVALUATE SQLCODE
              WHEN ZEROS
                  CONTINUE
              WHEN +100
                  MOVE 'BAE0328'               TO CAA-COD-ERROR
                  MOVE 'CUENTA CON PRODUCTO '  TO CAA-VAR1-ERROR
                  MOVE 'ERRADO              '  TO CAA-VAR2-ERROR
                  SET NO-CORRECTO              TO TRUE
                  PERFORM  9970-ROLLBACK
                  PERFORM  3000-FINAL
              WHEN OTHER
                  MOVE 'BGDTPRO'          TO ABC-OBJETO-ERROR
                  PERFORM 9970-ROLLBACK
                  PERFORM 9980-ERROR-DB2
           END-EVALUATE.
       2203-ACCEDE-BQDTCTL.
           MOVE TLN-COD-IMPRESO TO CTLR-COD-IMPRESO
           EXEC SQL
             SELECT  CTL_LIBRES
               INTO :CTLR-LIBRES
               FROM BQDTCTL
               WHERE CTL_COD_IMPRESO = :CTLR-COD-IMPRESO
           END-EXEC
           EVALUATE SQLCODE
              WHEN ZERO
                   CONTINUE
              WHEN +100
                  MOVE 'BAE0328'               TO CAA-COD-ERROR
                  MOVE 'CUENTA SIN TIPO DE  '  TO CAA-VAR1-ERROR
                  MOVE 'TALONARIO BQDTCTL   '  TO CAA-VAR2-ERROR
                  SET NO-CORRECTO              TO TRUE
                  PERFORM  9970-ROLLBACK
                  PERFORM  3000-FINAL
              WHEN OTHER
                  MOVE 'BQDTCTL'          TO ABC-OBJETO-ERROR
                  PERFORM 9970-ROLLBACK
                  PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *EVM02-F

      *----------------------------------------------------------
      *-GRABA REGISTRO DE CHEQUES RECIBIDOS    ------------------
      *----------------------------------------------------------

       2170-GRABA-REGTO.

            MOVE     W-FECHA-CONTA           TO TREC-BAFCOMPE
            MOVE     W-PLAZA-3               TO TREC-BANPLAZA
            MOVE  '2'                        TO W-LOTE-CAMARA
      * @M001-I
      *     IF N638-DIVSA  EQUAL  'MXP'
            IF N638-DIVSA  EQUAL  'PEN'
      * @M001-F
               MOVE    '1'                   TO W-LOTE-DIVISA
            ELSE
               MOVE    '2'                   TO W-LOTE-DIVISA.
            MOVE     N638-ENTREC             TO W008-ENTREC
            MOVE     W008-ENTREC3            TO TREC-BANENREC
                                                W-LOTE-BANCO
            MOVE  W-LOTE-N                   TO TREC-BANLOTE

            PERFORM           23-REMMAX.
      ***** MOVE   W009-NUMREM               TO TREC-BANREMES
            MOVE   CAA-ENTIDAD               TO TREC-BANENLIB
            MOVE   CAA-CENTRO-CONT           TO TREC-BANOFLIB
      *@M004-I
      **HHOINI
      *      IF WS-ENTLIBFIN-2 EQUAL W-CON-BANORIE OR W-CON-CREMI
      *         MOVE WS-CTA-NVA               TO TREC-BANCTCH
      *      ELSE
      **HHOFIN
      *@M004-F
      *@M023-I
             IF NO-CONVIVENCIA-GCIA
               MOVE   W008-CTCH              TO TREC-BANCTCH
               MOVE   W008-NOCHE-N           TO TREC-BANNOCHE
             ELSE
               MOVE   W-CUENTA               TO TREC-BANCTCH
               MOVE   W-CHEQUE               TO W-CHEQUE-1
               MOVE   W-CHEQUE-1             TO TREC-BANNOCHE
             END-IF
      *@M023-F
      *@M004-I
      **HHOINI
      *      END-IF.
      **HHOFIN
      *@M004-I
            MOVE   SPACES                    TO W-BACLIBRE-X6
      *****28-11-1996******
            IF W000-ERROR(W008-IND) EQUAL 'A'
              MOVE   W720-OFIAPE               TO W-BACLIBRE-X4
            ELSE
              MOVE   MAE-CENTRO-ALTA           TO W-BACLIBRE-X4
            END-IF
      *****28-11-1996******
            MOVE   W-BACLIBRE                TO TREC-BACLIBRE
      *@M023-I
            IF  SI-CONVIVENCIA-GCIA
               MOVE  SPACES                  TO W-BACLIBRE-X6
               MOVE '0100'                   TO W-BACLIBRE-X4
               MOVE W-BACLIBRE               TO TREC-BACLIBRE
            END-IF
      *@M023-F

            MOVE    W008-CVETRST             TO  W000-CVETRA
      *@M002-I
      *     MOVE    W000-ENTLIBFED           TO TREC-BANENFTR
      *     MOVE    W000-DIGLIB              TO TREC-BANDIGTR
            MOVE    W000-OFICINA             TO TREC-BANOFITR

      *@M000-I
            MOVE    W000-OFICINA             TO WS-CENTRO-ALTA
      *@M000-F

      *@M002-F
      *@M019-I
      *     MOVE    W000-PZALIB              TO TREC-BANPLATR
            IF TIPDOC EQUAL '0'
      * M033-I
      *        MOVE W-PLAZA-3                TO TREC-BANPLATR
               MOVE W-PZA-CTA-3              TO TREC-BANPLATR
      * M003-F
            ELSE
               MOVE W000-PZALIB              TO TREC-BANPLATR
            END-IF
      *@M019-F
            MOVE    W000-ENTLIBFIN           TO TREC-BANENTTR

            MOVE  'C'                        TO TREC-BANTPDOC

            MOVE   N638-IMPCHQ(W008-IND)     TO TREC-BAIXE
            MOVE   N638-DIVSA                TO TREC-BADIVISA
      *****28-11-1996******
      *
      *@M025-I
            IF WS-GERENCIA  EQUAL  1
              MOVE 'TRA'                       TO TREC-BACESTAT
            ELSE
      *@M025-F
      *@M023-I
              IF W000-ERROR(W008-IND) EQUAL 'K'
                MOVE   'TRA'                     TO TREC-BACESTAT
              ELSE
      *@M023-F
                IF W000-ERROR(W008-IND) EQUAL 'A'
                   MOVE   'BKR'                  TO TREC-BACESTAT
                ELSE
                   MOVE   'OK'                   TO TREC-BACESTAT
                END-IF
      *@M023-I
              END-IF
      *@M023-F
      *@M025-I
            END-IF
      *@M025-F
      *****28-11-1996******


            MOVE   'M'                       TO TREC-BAYTIPCA


      *-   ENTIDAD TOMADORA NO HAY DATOS AL SER CAPTURA MANUAL
      *@M002-I
      *     MOVE   ZEROES                    TO TREC-BANENFTT
      *                                         TREC-BANPLATT
      *                                         TREC-BANENTTT
      *                                         TREC-BANDIGTT
            MOVE   ZEROES                    TO TREC-BANPLATT
                                                TREC-BANENTTT
      *@M000-I
      *                                         TREC-BANOFITT
            MOVE MAE-CENTRO-CONTAB           TO W-PLAZA-CUATRO
            MOVE W-PLAZA-TRES                TO TREC-BANOFITT
      *@M000-F
      *@M002-F
      *---DIGITO DE CONTROL DE LA TRANSITO TOMADOR
      *     PERFORM            70-DIGCONTR.

            MOVE '0001-01-01'                TO TREC-BAFRESOL
                                                TREC-BAFLIBRE
      *@M011-I
            MOVE W-CON-1                     TO TREC-BANLIBRE
            IF WS-BANPRESE GREATER ZERO
               ADD    1                      TO WS-BANPRESE
               MOVE WS-BANPRESE              TO TREC-BANLIBRE
            END-IF
      *@M011-F
            MOVE SPACES                      TO TREC-BANENRES
                                                TREC-BANOFRES
                                                TREC-BANUSRES
                                                TREC-BACRESOL
            MOVE ZEROS                       TO TREC-BAIRESOL
      *---- COMISION
      *---- PERFORM 150-COMISION.

            MOVE ZEROS                       TO TREC-BAICMCIN
                                                TREC-BAICMIVA
                                                TREC-BACCMCIN.

            MOVE '0001-01-01'                TO TREC-BAFCACH
            MOVE ZEROS                       TO TREC-BACMOVCH
            MOVE SPACES                      TO TREC-BALOBSER
            MOVE ZEROS                       TO TREC-BACINCID
                                                TREC-BANSQINC.

           PERFORM  80-FECHMAX

           MOVE SPACES                   TO  TREC-BANENCTR
                                             TREC-BANOFCTR
                                             TREC-BANNOCTR
                                             TREC-BACRECLA.
            MOVE  'N'                     TO TREC-BAYTRCIN
            MOVE  '0001-01-01'            TO TREC-BAFDEVOL
            MOVE  SPACES                  TO TREC-BANENDEV
                                               TREC-BANOFDEV.

            MOVE  ZEROS                   TO TREC-BACDEVOL
                                             TREC-BAIDEVOL.
      *@M023-I
            IF WS-GRABACION-PREVIA EQUAL 1
              MOVE WS-MVTO-CONVIVENCIA    TO TREC-BAIDEVOL
            END-IF
      *@M023-F

      * @M016-I
      * @M010-I
      *     IF W008-TIPDOC EQUAL 'P'
      *        MOVE  W-LOTE               TO TREC-BANCTCH
      *        MOVE  W-CONSECU            TO TREC-BANNOCHE
      *        MOVE 'P'                   TO TREC-BANTPDOC
      *        MOVE 'OTR'                 TO TREC-BACESTAT
      *        MOVE SPACE                 TO TREC-BACLIBRE
      *     END-IF.
      * @M010-F
      * @M016-F

            MOVE  CAA-ENTIDAD-9           TO TREC-BANENULT
            MOVE  CAA-CENTRO-CONT-9       TO TREC-BANOFULT.
            MOVE  CAA-USERID              TO TREC-BANUSULT
            MOVE  CAA-TERMINAL-CONT       TO TREC-BANTRULT.
      *
            EXEC SQL
              INSERT INTO BADTREC0
                   (TREC_BAFCOMPE  , TREC_BANENREC  ,
                    TREC_BANPLAZA  ,
                    TREC_BANLOTE   , TREC_BANSECU   ,
                    TREC_BANENLIB  , TREC_BANOFLIB  ,
                    TREC_BANCTCH   , TREC_BANNOCHE  ,
                    TREC_BANTPDOC  , TREC_BAIXE     ,
                    TREC_BADIVISA  , TREC_BACESTAT  ,
                    TREC_BAYTIPCA  , TREC_BAFLIBRE  ,
                    TREC_BANPLATR  ,
                    TREC_BANENTTR  , TREC_BANOFITR  ,
                    TREC_BANPLATT  ,
                    TREC_BANENTTT  , TREC_BANOFITT  ,
                    TREC_BAFRESOL  , TREC_BANENRES  ,
                    TREC_BANOFRES  , TREC_BANUSRES  ,
                    TREC_BACRESOL  , TREC_BAIRESOL  ,
                    TREC_BAICMCIN  , TREC_BAICMIVA  ,
                    TREC_BACCMCIN  , TREC_BAFCACH   ,
                    TREC_BACMOVCH  , TREC_BALOBSER  ,
                    TREC_BACINCID  , TREC_BANSQINC  ,
                    TREC_BAFREMAX  , TREC_BANENCTR  ,
                    TREC_BANOFCTR  , TREC_BANNOCTR  ,
                    TREC_BACRECLA  , TREC_BAYTRCIN  ,
                    TREC_BAFDEVOL  , TREC_BANENDEV  ,
                    TREC_BANOFDEV  , TREC_BACDEVOL  ,
                    TREC_BAIDEVOL  , TREC_BACLIBRE  ,
                    TREC_BANENULT  , TREC_BANOFULT  ,
                    TREC_BANUSULT  , TREC_BANTRULT  ,
      *@M011-I
      *             TREC_BANTIMES)
                    TREC_BANLIBRE,   TREC_BANTIMES)
      *@M011-F
              VALUES
                   (:TREC-BAFCOMPE  , :TREC-BANENREC  ,
                    :TREC-BANPLAZA  ,
                    :TREC-BANLOTE   , :TREC-BANSECU   ,
                    :TREC-BANENLIB  , :TREC-BANOFLIB  ,
                    :TREC-BANCTCH   , :TREC-BANNOCHE  ,
                    :TREC-BANTPDOC  , :TREC-BAIXE    ,
                    :TREC-BADIVISA  , :TREC-BACESTAT  ,
                    :TREC-BAYTIPCA  , :TREC-BAFLIBRE  ,
                    :TREC-BANPLATR  ,
                    :TREC-BANENTTR  , :TREC-BANOFITR  ,
                    :TREC-BANPLATT  ,
                    :TREC-BANENTTT  , :TREC-BANOFITT  ,
                    :TREC-BAFRESOL  , :TREC-BANENRES  ,
                    :TREC-BANOFRES  , :TREC-BANUSRES  ,
                    :TREC-BACRESOL  , :TREC-BAIRESOL  ,
                    :TREC-BAICMCIN  , :TREC-BAICMIVA  ,
                    :TREC-BACCMCIN  , :TREC-BAFCACH   ,
                    :TREC-BACMOVCH  , :TREC-BALOBSER  ,
                    :TREC-BACINCID  , :TREC-BANSQINC  ,
                    :TREC-BAFREMAX  , :TREC-BANENCTR  ,
                    :TREC-BANOFCTR  , :TREC-BANNOCTR  ,
                    :TREC-BACRECLA  , :TREC-BAYTRCIN  ,
                    :TREC-BAFDEVOL  , :TREC-BANENDEV  ,
                    :TREC-BANOFDEV  , :TREC-BACDEVOL  ,
                    :TREC-BAIDEVOL  , :TREC-BACLIBRE  ,
                    :TREC-BANENULT  , :TREC-BANOFULT  ,
                    :TREC-BANUSULT  , :TREC-BANTRULT  ,
      *@M011-I
      *              CURRENT TIMESTAMP)
                    :TREC-BANLIBRE ,  CURRENT TIMESTAMP)
      *@M011-F

             END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 MOVE   SPACES                TO CAA-COD-ERROR
                 PERFORM  221090-ACT-CONTROL-PLAZAS
      * @M012-I
      * @M017-I
      *          IF T288-TCINDBCR EQUAL 'N'
      *             PERFORM 221091-ACT-PLAZAS-CJEDIR
      *          END-IF
                 PERFORM 221091-ACT-PLAZAS-CJEDIR

                    PERFORM  21701-CONSULTA-TABLA-CAMARAS
      *@M025-I
                    IF NO-CONVIVENCIA-GCIA

                      IF WS-GERENCIA NOT EQUAL 1
RPC
      *@M025-F
                        IF T288-TCINDONL = 'S'
                           PERFORM  21702-LLAMADA-BA7C6050
                        END-IF
RPC
                      END-IF

      *@M023-I
                    END-IF
      *@M023-F
      *@M006-F
      *@M010-I
      *       END-IF
      *@M010-F
              WHEN OTHER
                 MOVE 'BADTREC0'         TO ABC-OBJETO-ERROR
                 PERFORM 9970-ROLLBACK
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *
      *@M006-I
      /*****************************************************************
      *                                                                *
      *               21701-CONSULTA-TABLA-CAMARAS                     *
      *                                                                *
      *  SE CONSULTA EL CAMPO TCINDONL DE LA TABLA CORPORATIVA 0288    *
      *  PARA SABER SI EN ESA PLAZA HAY QUE HACER EL CARGO ON-LINE     *
      *  O SE HACE BATCH. EN EL PRIMER CASO SE LLAMARA A LA RUTINA     *
      *  BA7C6050.                                                     *
      *                                                                *
      ******************************************************************
       21701-CONSULTA-TABLA-CAMARAS.
      *
           INITIALIZE AREA-TCWC0000.

           MOVE W-CON-TABLA-0288 TO W000-CDTABLA.
           MOVE CAA-ENTIDAD      TO W000-STBANCO.
           MOVE CAA-IDIOMA-TERM  TO W000-TCCIDIOM.
           MOVE W-PLAZA-4        TO W000-CLAVTG.
           MOVE W-CON-1          TO W000-NUCLAVE.

           EXEC CICS
                LINK PROGRAM ('TC2C1000')
                COMMAREA (AREA-TCWC0000)
                NOHANDLE
           END-EXEC.

           IF EIBRESP NOT EQUAL DFHRESP(NORMAL)
                 MOVE 'BAE0270'             TO CAA-COD-ERROR
                 MOVE 'TC2C1000'            TO CAA-VAR1-ERROR
                 PERFORM  9970-ROLLBACK
                 PERFORM  3000-FINAL
           ELSE
                 EVALUATE W000-CDRETORN
                 WHEN '00'
                    MOVE W000-CONTOCUR TO T288-DATOS
                 WHEN '10'
                    MOVE 'BAE0348'              TO CAA-COD-ERROR
                    MOVE 'TC2C1000 (TABLA 288)' TO CAA-VAR1-ERROR
                    MOVE 'PLAZA NO ENCONTRADA ' TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN '20'
                 WHEN '30'
                 WHEN '40'
                 WHEN '50'
                    MOVE 'BAE0348'              TO CAA-COD-ERROR
                    MOVE 'TC2C1000 (TABLA 288)' TO CAA-VAR1-ERROR
                    MOVE 'CAMPO MAL INFORMADO ' TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN '70'
                    MOVE 'BAE0348'              TO CAA-COD-ERROR
                    MOVE 'TC2C1000 (TABLA 288)' TO CAA-VAR1-ERROR
                    MOVE 'NOT FOUND TABLA DB2 ' TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN '80'
                    MOVE 'BAE0348'              TO CAA-COD-ERROR
                    MOVE 'TC2C1000 (TABLA 288)' TO CAA-VAR1-ERROR
                    MOVE 'ERROR DB2           ' TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN OTHER
                    MOVE 'BAE0348'              TO CAA-COD-ERROR
                    MOVE 'TC2C1000 (TABLA 288)' TO CAA-VAR1-ERROR
                    MOVE 'AVISAR A SISTEMAS   ' TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 END-EVALUATE
           END-IF.
      *
      /*****************************************************************
      *                                                                *
      *               21702-LLAMADA-BA7C6050                           *
      *                                                                *
      *  SE HACE LA LLAMADA A LA RUTINA BA7C6050: CARGO ON-LINE DE     *
      *  CAMARA RECIBIDA. ESTA RUTINA HARA LO SIGUIENTE:               *
      *     - LLAMADA A LA MIR PARA HACER EL CARGO.                    *
      *     - SI LA MIR DEVUELVE UN ERROR SE ENVIARA EL REGISTRO A     *
      *       TRATAMIENTO DE INCIDENCIAS, CREANDO SU CORRESPONDIENTE   *
      *       CONTABILIDAD DE ENTRADA EN INCIDENCIAS.                  *
      *     - SE ACTUALIZA LA TABLA DE CAMARA RECIBIDA (BADTREC0)      *
      *       CON 'TRA' O CON 'OPS' (SI HA IDO A TI).                  *
      *                                                                *
      ******************************************************************
       21702-LLAMADA-BA7C6050.
      *
              INITIALIZE                         BAEC6050
              MOVE CAA-ENTIDAD                   TO R605-ENTIDAD
              MOVE CAA-CENTRO-CONT               TO R605-CENTRO-CONT
              MOVE TREC-BANCTCH                  TO R605-CUENTA
              MOVE CAA-USERID                    TO R605-USERID
      *         C-CAJA  T-TELEPROCESO  I-INTERNO
              MOVE W-CON-I                       TO R605-CAJERO
              MOVE CAA-NETNAME-CONT              TO R605-NETNAME-CONT
              MOVE W-CON-APLC                    TO R605-APLC-ORI
      *         CODIGO 008: CARGO CHEQUE
              MOVE W-CON-021                     TO R605-CODIGO
              MOVE TREC-BAIXE                    TO R605-IMPORTE
              MOVE CAA-FECHA-OPER2               TO R605-FECHA-OPER2
              MOVE CAA-FECHA-CONT2               TO R605-FECHA-CONT2
      *200303118-INI
      *       MOVE CAA-FECHA-CONT2               TO R605-FECHA-VALOR
              MOVE CAA-FECHA-OPER2               TO R605-FECHA-VALOR
      *200303118-FIN
              MOVE CAA-HORA-TRANS                TO R605-HORA-TRANS
              MOVE TREC-BANNOCHE                 TO R605-CHEQUE
              MOVE TREC-BANTPDOC                 TO W-BANTPDOC
              MOVE TREC-BANNOCHE                 TO W-BANNOCHE
      *@M00X-I
              MOVE TREC-BANENREC                 TO R605-BANENREC
      *@M00X-F
              MOVE SPACES                        TO W-FILLER-RI
              MOVE W-REF-INTERNA                 TO R605-REF-INTERNA
              MOVE TREC-BADIVISA                 TO R605-DIVISA
              MOVE W-CON-NOTR                    TO R605-BXCPROCE
              MOVE CAA-ENTIDAD                   TO R605-BXCENTID
      *@M00X-I
      *       MOVE CAA-CENTRO-CONT               TO R605-BXCOFTIT
      *@M000-I
      *       MOVE '0'                           TO W-PLAZA-ZERO
      *       MOVE TREC-BANOFITR                 TO W-PLAZA-TRES
      *       MOVE W-PLAZA-CUATRO                TO R605-BXCOFTIT
              MOVE '0'                           TO W-PLAZA-ZERO
              MOVE WS-CENTRO-ALTA                TO W-PLAZA-TRES
              MOVE W-PLAZA-CUATRO                TO R605-CENTRO-ALTA
              MOVE MAE-CENTRO-CONTAB             TO R605-BXCOFTIT
      *@M000-F
      *@M022-I
      *       MOVE CAA-FECHA-CONT2               TO R605-BXFLMRES
              MOVE TREC-BAFREMAX                 TO R605-BXFLMRES
      *@M022-F
              MOVE CAA-FECHA-OPER2               TO R605-BXFENTRA
              MOVE W-REF-INTERNA                 TO R605-BXNREFER
              MOVE 'CARGO ON-LINE CAM. RECIBIDA' TO R605-BXLOBSER

              EXEC CICS LINK
                 PROGRAM  ('BA7C6050')
                 COMMAREA (BAEC6050)
                 NOHANDLE
              END-EXEC

              IF EIBRESP NOT = DFHRESP(NORMAL)
                 INITIALIZE QGECABC
                 PERFORM  9970-ROLLBACK
                 PERFORM  9990-ERROR-CICS
              END-IF

              EVALUATE R605-BACRETOR
                 WHEN '00'
                 WHEN '03'
                    MOVE R605-COD-AVISO         TO CAA-COD-AVISO1
                    MOVE R605-VAR1-AVISO        TO CAA-VAR1-AVISO1
                    MOVE R605-VAR2-AVISO        TO CAA-VAR2-AVISO1
      *@M025-I
                    IF (W-CODISER EQUAL CON-GERENCIA) AND
                       R605-BACRETOR EQUAL '03'
                         MOVE   1             TO WS-ERROR-GERENCIA
                    END-IF

                    IF R605-COD-AVISO  EQUAL 'BQE0047' AND
                       R605-VAR1-AVISO EQUAL 'CHEQUE CERTIFICADO'
                         MOVE   1             TO WS-ERROR-GERENCIA
                         PERFORM  909-DELETE-CERTIFICADO
                    END-IF
      *@M025-F
                 WHEN '20'
                    MOVE R605-COD-ERROR         TO CAA-COD-ERROR
                    MOVE R605-VAR1-ERROR        TO CAA-VAR1-ERROR
                    MOVE R605-VAR2-ERROR        TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN '30'
                    MOVE 'BAE0348'              TO CAA-COD-ERROR
                    MOVE 'BA7C6050. COMPENSAC.' TO CAA-VAR1-ERROR
                    MOVE 'BLOQUEADA EN TR.INC.' TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN '80'
                    MOVE R605-COD-ERROR         TO CAA-COD-ERROR
                    MOVE R605-VAR1-ERROR        TO CAA-VAR1-ERROR
                    MOVE R605-VAR2-ERROR        TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
                 WHEN OTHER
                    MOVE R605-COD-ERROR         TO CAA-COD-ERROR
                    MOVE R605-VAR1-ERROR        TO CAA-VAR1-ERROR
                    MOVE R605-VAR2-ERROR        TO CAA-VAR2-ERROR
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
              END-EVALUATE.
      *@M006-F
      *
      * @M010-I
      /*****************************************************************
      *                                                                *
      *               21750-CONTABILIZAR-PAPELETAS                     *
      *                                                                *
      *  CONTABILIZA LAS PAPELETAS DE RECHAZO POR EL SOBRANTE DE LA    *
      *  CAMARA RECIBIDA                                               *
      *  CONTABILIZA PAPELETAS DE COBRO DE CONSULTAS (TIPDOC=Q)        *
      *                                                                *
      ******************************************************************
       21750-CONTABILIZAR-PAPELETAS.
           INITIALIZE BGECCOT-01
           MOVE 'D'                    TO COT-IND-CAR-ABO
           MOVE 'CRR'                  TO COT-CLASIF-CONTAB
           MOVE 'DS'                   TO COT-CPTO
           MOVE 'ESR'                  TO COT-COD-OPER
           MOVE SPACES                 TO COT-CENTRO-CONT-ANT
           MOVE 'SOBRANTE EN C.R.'     TO COT-REF-OPER
           MOVE CAA-FECHA-OPER2        TO COT-FECHA-OPER
      *@M00X-I
      *    MOVE CAA-FECHA-CONT2        TO COT-FECHA-CONT
      *    IF T288-TCINDONL EQUAL 'N'
      *       MOVE W-FECHA-PRI-ACT     TO COT-FECHA-CONT
      *    ELSE
              MOVE  W-FECHA-CONTA      TO COT-FECHA-CONT
      *    END-IF
      *@M00X-F
           MOVE CAA-FECHA-CONT2        TO COT-FECHA-VALOR
           MOVE CAA-HORA-TRANS         TO COT-HORA-OPER
           MOVE 'BA'                   TO COT-APLI-OPER
           MOVE CAA-ENTIDAD            TO COT-ENTIDAD-OPER
           MOVE CAA-CENTRO-CONT        TO COT-CENTRO-OPER
           MOVE CAA-USERID             TO COT-USERID-OPER
           MOVE CAA-NETNAME-CONT       TO COT-NETNAME-OPER
           MOVE CAA-CENTRO-CONT        TO COT-CENTRO-CONT-DES
           MOVE CAA-ENTIDAD            TO COT-ENTIDAD-CONT-ORI
           MOVE CAA-CENTRO-CONT        TO COT-CENTRO-CONT-ORI
           MOVE CAA-ENTIDAD            TO COT-ENTIDAD-CONT-DES
           MOVE 'BA'                   TO COT-APLI-ORI
           MOVE CAA-CODTRAN            TO COT-TRAN-ORI
           MOVE TSOB-BAIXE             TO COT-IMPORTE
           MOVE N638-DIVSA             TO COT-DIVISA
           MOVE 'I'                    TO COT-CONTRA
           MOVE CAA-TIPO-PROCESO       TO COT-IND-TIPO-PROC
           MOVE 'N'                    TO COT-IND-CORREC
           MOVE 'N'                    TO COT-IND-TOTA
      *EVM01-I
      *    IF TIPDOC = 'Q'
      *       MOVE                     TO COT-CLASIF-CONTAB
      *       MOVE                     TO COT-CPTO
      *       MOVE                     TO COT-COD-OPER
      *       MOVE                     TO COT-REF-OPER
      *    END-IF
      *EVM01-F
           EXEC CICS
              LINK
              PROGRAM ('BG7CCOT0')
              COMMAREA (BGECCOT-01)
              NOHANDLE
           END-EXEC

           IF EIBRESP EQUAL DFHRESP(NORMAL)
              IF COT-COD-ERROR-DEV NOT EQUAL SPACES
                 PERFORM 9970-ROLLBACK
                 MOVE COT-COD-ERROR-DEV TO CAA-COD-ERROR
                 MOVE COT-VAR1-ERROR    TO CAA-VAR1-ERROR
                 MOVE COT-VAR2-ERROR    TO CAA-VAR2-ERROR
                 PERFORM 3000-FINAL
              END-IF
           ELSE
              MOVE 'ERROR LINK COT' TO ABC-REFERENCIA
              PERFORM 9990-ERROR-CICS
           END-IF.
      * @M010-F
      /*****************************************************************
      *                                                                *
      *               2180-TIPO-CUENTA                                 *
      *                                                                *
      *  AQUI ACCESAMOS LA TABLA MAESTRA DE CUENTAS PARA VERIFICAR QUE *
      *  EXISTA LA CUENTA Y ADEMAS DE TRAER SU REGIMEN FISCAL PARA     *
      *  SABER QUE TIPO DE IVA SE LE VA A COBRAR SI PERTENECE A UNA    *
      *  ZONA FRONTERIZA SE COBRA EL 10%, SI NO, SE COBRA EL 15%       *
      *                                                                *
      ******************************************************************
       2180-TIPO-CUENTA.
      *
              INITIALIZE                          PEWC7200
              MOVE  '2'                        TO W720-PEYOPCIO
              IF TREC-BANENLIB EQUAL SPACES OR LOW-VALUES OR ZERO
      *@M001     MOVE '0074'                   TO W720-PECENTID
                 MOVE '0011'                   TO W720-PECENTID
              ELSE
                 MOVE TREC-BANENLIB            TO W720-PECENTID
              END-IF
              MOVE  TREC-BANCTCH               TO W-CUENTA
              MOVE  W-CODISER                  TO W720-CODISER
              MOVE  W-NUMECTA                  TO W720-NUMECTA
              EXEC CICS LINK
                 PROGRAM  ('PE2C7200')
                 COMMAREA (PEWC7200)
                 NOHANDLE
              END-EXEC
              IF EIBRESP NOT = DFHRESP(NORMAL)
                 INITIALIZE QGECABC
      *          MOVE  'ERROR-WRITEQ'     TO WS-MENSAJE-ABC
                 PERFORM  9970-ROLLBACK
                 PERFORM  9990-ERROR-CICS
              END-IF
              EVALUATE W720-PECRETOR
                 WHEN '00'
                    IF W720-INDSIST EQUAL 'A'
                       MOVE 'A'             TO W000-ERROR(W008-IND)
                       MOVE 1               TO W000-ESTA(W008-IND)
                    ELSE
                       MOVE 'C'             TO W000-ERROR(W008-IND)
                       MOVE 1               TO W000-ESTA(W008-IND)
                    END-IF
                 WHEN '10'
                    MOVE 'C'             TO W000-ERROR(W008-IND)
                    MOVE 1               TO W000-ESTA(W008-IND)
                 WHEN OTHER
                    MOVE 'BAE0270'             TO CAA-COD-ERROR
                    MOVE 'PE2C7200'            TO CAA-VAR1-ERROR
      *@M013-I
                    SET NO-CORRECTO            TO TRUE
      *@M013-F
                    PERFORM  9970-ROLLBACK
                    PERFORM  3000-FINAL
              END-EVALUATE.
      *
      *---------------------------------------------------------
      *-MUEVE LEYENDA DE ACUERDO AL ERROR     ------------------
      *----------------------------------------------------------
       2171-MUEVE-ERROR.
           IF W000-ERROR(W008-IND) EQUAL 'Z'
              MOVE  'NO EXISTE PLAZA' TO S638-DESCR(W008-IND)
           ELSE

           IF W000-ERROR(W008-IND) EQUAL 'D'
              MOVE  'DATOS ERRONEOS  ' TO S638-DESCR(W008-IND)
           ELSE
            IF W000-ERROR(W008-IND) EQUAL 'M'
               MOVE  'IMPORTE ERRONEO ' TO S638-DESCR(W008-IND)
            ELSE
             IF W000-ERROR(W008-IND) EQUAL 'P'
                MOVE  'CTA/CHQ INVALIDO' TO S638-DESCR(W008-IND)
             ELSE
              IF W000-ERROR(W008-IND) EQUAL 'O'
                 MOVE  'TIPO DOCUMENTO  ' TO S638-DESCR(W008-IND)
              ELSE
               IF W000-ERROR(W008-IND) EQUAL 'I'
                  MOVE  'INDIC. CAPTURA  ' TO S638-DESCR(W008-IND)
               ELSE
                IF W000-ERROR(W008-IND) EQUAL 'T'
                   MOVE  'CVE. TRANSACCION' TO S638-DESCR(W008-IND)
                ELSE
      *          IF W000-ERROR(W008-IND) EQUAL 'R'
      *             MOVE  'CVE. DE TRANSITO' TO S638-DESCR(W008-IND)
                 IF W000-ERROR(W008-IND) EQUAL 'C'
                    MOVE  'CUENTA NO EXISTE' TO S638-DESCR(W008-IND)
                 ELSE
                  IF W000-ERROR(W008-IND) EQUAL 'K'
                     MOVE  'CHEQUE DUPLICADO' TO S638-DESCR(W008-IND)
                  ELSE
                   IF W000-ERROR(W008-IND) EQUAL 'E'
                      MOVE  'CHEQ. OTRA PLAZA' TO S638-DESCR(W008-IND)
                   ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'A'
                       MOVE  'CTA NO ALTAMIRA ' TO S638-DESCR(W008-IND)
      *@M019-I
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'S'
                       MOVE  'DIVISA CTA NO = ' TO S638-DESCR(W008-IND)
      *@M019-F
      *@M021-I
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'Q'
                       MOVE  'NRO RECHAZO MAL ' TO S638-DESCR(W008-IND)
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'Y'
                       MOVE  'RECHAZO DUPLICAD' TO S638-DESCR(W008-IND)
      *@M021-F
      *@M004-I
      *@M023-I
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'W'
                       MOVE  'ERR CONV.GERENCIA' TO S638-DESCR(W008-IND)
      *@M023-F
      *@M00X-I
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'N'
                       MOVE  'CHEQUE NO EXISTE' TO S638-DESCR(W008-IND)
      *@M028-I
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'B'
                       MOVE  'TAL. NO EN OFIC.' TO S638-DESCR(W008-IND)
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'F'
                       MOVE  'TAL. NO ENTREG. ' TO S638-DESCR(W008-IND)
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'G'
                       MOVE  'CHEQUE YA PAGADO' TO S638-DESCR(W008-IND)
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'H'
                       MOVE  'CHEQUE ANUL/PERD' TO S638-DESCR(W008-IND)
      *@M028-F
      *@M031-I
                    ELSE
                    IF W000-ERROR(W008-IND) EQUAL 'R'
                       MOVE 'ERROR IMP. CERTIF' TO S638-DESCR(W008-IND)
      *@M031-F
      *@M00X-F
                       END-IF.
      **HHO INI
      *             ELSE
      *              IF W000-ERROR(W008-IND) EQUAL 'B'
      *                 MOVE 'EMISOR NO EXISTE' TO S638-DESCR(W008-IND)
      *              ELSE
      *               IF W000-ERROR(W008-IND) EQUAL 'F'
      *                  MOVE 'CHQ. VIA BANAMEX' TO S638-DESCR(W008-IND)
      *               ELSE
      *                IF W000-ERROR(W008-IND) EQUAL 'G'
      *                   MOVE 'PLAZA NO EXISTE ' TO S638-DESCR(W008-IND
      *                ELSE
      *                 IF W000-ERROR(W008-IND) EQUAL 'H'
      *                   MOVE 'CTA NO EXISTE T7' TO S638-DESCR(W008-IND
      *                 ELSE
      *                  IF W000-ERROR(W008-IND) EQUAL 'J'
      *                   MOVE 'CTA NO EXISTE TM' TO S638-DESCR(W008-IND
      *                  END-IF.
      **HHO FIN
      *@M004-F

      * @M016-I
       2190-GRABA-TSOB.

           INITIALIZE BADTSOB0.
           MOVE  N638-ENTREC            TO  W008-ENTREC
           MOVE  W008-ENTREC3           TO  TSOB-BANENTTR
           MOVE  W-PLAZA-3              TO  TSOB-BANPLAZA
           MOVE  N638-DIVSA             TO  TSOB-BADIVISA
           MOVE  CAA-CENTRO-CONT        TO  TSOB-BANOFPRE
      *@M00X-I
           MOVE  W-FECHA-CONTA          TO  TSOB-BAFCICAM
      *    IF T288-TCINDONL EQUAL 'N'
      *       MOVE W-FECHA-PRI-ACT      TO  TSOB-BAFCICAM
      *    ELSE
      *       MOVE  W-FECHA-CONTA       TO  TSOB-BAFCICAM
      *    END-IF
      *@M00X-F
           MOVE  'P'                    TO  TSOB-BANTPDOC
           MOVE  N638-IMPCHQ(W008-IND)  TO  TSOB-BAIXE
           MOVE  'I'                    TO  TSOB-BAESTADO
           MOVE  SPACE                  TO  TSOB-BALOBSER
           MOVE  ZERO                   TO  TSOB-BANUMDOC
           MOVE '0001-01-01'            TO  TSOB-BAFLIBR1
           MOVE '0001-01-01'            TO  TSOB-BAFLIBR2
      *    MOVE  SPACE                  TO  TSOB-BAYLIBR1
           MOVE  'R'                    TO  TSOB-BAYLIBR1
           MOVE  SPACE                  TO  TSOB-BAYLIBR2
           MOVE  SPACE                  TO  TSOB-BACLIBRE
           MOVE  ZERO                   TO  TSOB-BANLIBRE
           MOVE  CAA-ENTIDAD            TO  TSOB-BANENULT
           MOVE  CAA-CENTRO-CONT-9      TO  TSOB-BANOFULT
           MOVE  CAA-USERID             TO  TSOB-BANUSULT
           MOVE  CAA-TERMINAL           TO  TSOB-BANTRULT

      *@M021-I
      *    EXEC SQL
      *       SELECT MAX(TSOB_BANUMDOC)
      *       INTO  :W-CONSECU :W009-NULL
      *       FROM   BADTSOB0
      *       WHERE
      *          TSOB_BANENTTR   =  :TSOB-BANENTTR AND
      *          TSOB_BANPLAZA   =  :TSOB-BANPLAZA AND
      *          TSOB_BADIVISA   =  :TSOB-BADIVISA AND
      *          TSOB_BANOFPRE   =  :TSOB-BANOFPRE AND
      *          TSOB_BAFCICAM   =  :TSOB-BAFCICAM AND
      *          TSOB_BANTPDOC   =  :TSOB-BANTPDOC
      *    END-EXEC.
      *
      *    EVALUATE SQLCODE
      *       WHEN (ZERO)
      *          ADD W-CON-1        TO  W-CONSECU
      *       WHEN (+100)
      *          MOVE W-CON-1       TO  W-CONSECU
      *       WHEN OTHER
      *          PERFORM 9970-ROLLBACK
      *          MOVE   'BADTSOB0'           TO ABC-OBJETO-ERROR
      *          PERFORM 9980-ERROR-DB2
      *    END-EVALUATE.
      *    MOVE W-CONSECU           TO TSOB-BANUMDOC.
      *
           MOVE NROCHE           TO W-BANUMDOC
           MOVE W-BANUMDOC       TO TSOB-BANUMDOC
      *@M021-F
      *EVM01-I
      *    MOVE  'R'             TO  TSOB-BAYLIBR1
      *EVM01-F

           EXEC SQL
              INSERT INTO BADTSOB0
                   (TSOB_BANENTTR  , TSOB_BANPLAZA  ,
                    TSOB_BADIVISA  , TSOB_BANOFPRE  ,
                    TSOB_BAFCICAM  , TSOB_BANTPDOC  ,
                    TSOB_BAIXE     , TSOB_BAESTADO  ,
                    TSOB_BALOBSER  , TSOB_BANUMDOC  ,
                    TSOB_BAFLIBR1  , TSOB_BAFLIBR2  ,
                    TSOB_BAYLIBR1  , TSOB_BAYLIBR2  ,
                    TSOB_BACLIBRE  , TSOB_BANLIBRE  ,
                    TSOB_BANENULT  ,
                    TSOB_BANOFULT  , TSOB_BANUSULT  ,
                    TSOB_BANTRULT  , TSOB_BANTIMES)
           VALUES
                (:TSOB-BANENTTR  , :TSOB-BANPLAZA  ,
                 :TSOB-BADIVISA  , :TSOB-BANOFPRE  ,
                 :TSOB-BAFCICAM  , :TSOB-BANTPDOC  ,
                 :TSOB-BAIXE     , :TSOB-BAESTADO  ,
                 :TSOB-BALOBSER  , :TSOB-BANUMDOC  ,
                 :TSOB-BAFLIBR1  , :TSOB-BAFLIBR2  ,
                 :TSOB-BAYLIBR1  , :TSOB-BAYLIBR2  ,
                 :TSOB-BACLIBRE  , :TSOB-BANLIBRE  ,
                 :TSOB-BANENULT  ,
                 :TSOB-BANOFULT  , :TSOB-BANUSULT  ,
                 :TSOB-BANTRULT  , CURRENT TIMESTAMP)
               END-EXEC

           EVALUATE SQLCODE
              WHEN (ZERO)
                 MOVE   SPACES   TO CAA-COD-ERROR
      *EVM01-I
      *          IF TIPDOC EQUAL 'P'
      *          PERFORM  221090-ACT-CONTROL-PLAZAS
      * @M017-I
      *          IF T288-TCINDBCR EQUAL 'N'
      *             PERFORM 221091-ACT-PLAZAS-CJEDIR
      *          END-IF
      *          PERFORM 221091-ACT-PLAZAS-CJEDIR
      *EVM01-I
      *          END-IF
      *EVM01-F
      * @M017-F
      *          PERFORM 21750-CONTABILIZAR-PAPELETAS
      *EVM01-F
              WHEN OTHER
                 MOVE 'BADTSOB0'         TO ABC-OBJETO-ERROR
                 PERFORM 9970-ROLLBACK
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *
      * @M016-F
      ******************************************************************
      *               221060-ESCRIBE-TS-1                              *
      *  ESCRIBE QUEUE TS  TS                                          *
      ******************************************************************

       221060-ESCRIBE-TS-1.
      *
      *@M018-I
           MOVE N638-ENTREC     TO S638-NROBAN
           PERFORM 9-TRAER-LITERAL-BANCO
           MOVE T281-BACDESBA   TO S638-DESBAN
           MOVE N638-DIVSA      TO S638-DIVISA
           COMPUTE W-IMP-AUX-2 = TCOB-BAIMPRCM - TCOB-BAISURCM
           COMPUTE W-DOC-AUX-2 = TCOB-BANDORCM - TCOB-BANSURCM
           MOVE   W-IMP-AUX-2           TO W-IMP-AUX-ED-2
           MOVE   W-IMP-AUX-ED-2        TO S638-IMPREC2
           MOVE   W-DOC-AUX-2           TO W-DOC-AUX-ED-2
           MOVE   W-DOC-AUX-ED-2        TO S638-DOCREC2
      *@M018-F
           COMPUTE W-IMP-AUX = TCOP-BAIMPRCM - TCOP-BAISURCM
           COMPUTE W-DOC-AUX = TCOP-BANDORCM - TCOP-BANSURCM
           MOVE   W-IMP-AUX           TO W-IMP-AUX-ED
           MOVE   W-IMP-AUX-ED        TO S638-IMPREC
           MOVE   W-DOC-AUX           TO W-DOC-AUX-ED
           MOVE   W-DOC-AUX-ED        TO S638-DOCREC
      *@M012-I
           MOVE CAA-FECHA-CONT2       TO S638-FECHA
           MOVE CAA-HORA-TRANSED      TO S638-HORA
      *@M012-F
           MOVE   LENGTH OF BAWC6380 TO W-LONG-TS
           MOVE   SPACES              TO W-CONTENIDO-TS
           MOVE   'BAM638A'           TO W-NOMBRE-FORMATO
           MOVE    BAWC6380           TO W-CONT-FORMATO
           MOVE   CAA-IDIOMA-TERM     TO CAA-IDIOMA(1)
           MOVE   '+DC1'              TO W-PREFIJO-TS
                                         CAA-DESTINO(1)
           PERFORM  221080-WRITEQ.

      ******************************************************************
      *               221080-WRITEQ                                    *
      *  ESCRITURA DE LA COLA TS +PF1XXXX (XXXX = EIBTERMID)           *
      ******************************************************************

       221080-WRITEQ.

           ADD +8                           TO W-LONG-TS
           EXEC CICS
              WRITEQ TS QUEUE(W-TS)
              FROM(W-CONTENIDO-TS)
              LENGTH(W-LONG-TS)
              MAIN NOHANDLE
           END-EXEC

           IF EIBRESP NOT = DFHRESP(NORMAL)
              INITIALIZE QGECABC
              PERFORM  9970-ROLLBACK
              PERFORM  9990-ERROR-CICS
      ***     PERFORM  3000-FINAL
           END-IF.

      ******************************************************************
      *               221090-ACT-CONTROL-PLAZAS                        *
      *  ACTUALIZA LA TABLA CONTROL DE PLAZAS (BADTCOP0) SUMANDOLE 1   *
      *  AL ACUMULADO DE MOVTOS (TCOP-BANSURCM) Y SUMANDOLE EL IMPORTE *
      *  DEL CHEQUE AL ACUMULADO DE IMPORTE(TCOP-BAISURCM)             *
      ******************************************************************

       221090-ACT-CONTROL-PLAZAS.

           MOVE  CAA-ENTIDAD                TO  TCOP-BANENULT
           MOVE  CAA-CENTRO-CONT            TO  TCOP-BANOFULT
           MOVE  CAA-TERMINAL               TO  TCOP-BANTRULT
           MOVE  CAA-USERID                 TO  TCOP-BANUSULT
           COMPUTE TCOP-BANSURCM = TCOP-BANSURCM + 1
           COMPUTE TCOP-BAISURCM = TCOP-BAISURCM + N638-IMPCHQ(W008-IND)

      * @M015-I
      *    IF TCOP-BAISURCM  >  TCOP-BAIMPRCM
      *       MOVE 'BAE0328'               TO CAA-COD-ERROR
      *       MOVE 'IMPORTE ACUM. ES > A'  TO CAA-VAR1-ERROR
      *       MOVE 'LAS CIFRAS CONTROL  '  TO CAA-VAR2-ERROR
      *       SET NO-CORRECTO              TO TRUE
      *       PERFORM  9970-ROLLBACK
      *       PERFORM  3000-FINAL
      *    END-IF
      *    IF TCOP-BANSURCM  >  TCOP-BANDORCM
      *       MOVE 'BAE0328'               TO CAA-COD-ERROR
      *       MOVE 'DOCTOS. ACUM. ES > A'  TO CAA-VAR1-ERROR
      *       MOVE 'LAS CIFRAS CONTROL  '  TO CAA-VAR2-ERROR
      *       SET NO-CORRECTO              TO TRUE
      *       PERFORM  9970-ROLLBACK
      *       PERFORM  3000-FINAL
      *    END-IF
      * @M015-I
           EXEC SQL
              UPDATE BADTCOP0
              SET
                 TCOP_BANSURCM  =  :TCOP-BANSURCM,
                 TCOP_BAISURCM  =  :TCOP-BAISURCM,
                 TCOP_BANENULT  =  :TCOP-BANENULT,
                 TCOP_BANTRULT  =  :TCOP-BANTRULT,
                 TCOP_BANOFULT  =  :TCOP-BANOFULT,
                 TCOP_BANUSULT  =  :TCOP-BANUSULT
              WHERE CURRENT OF PLAZAS
    ****      WHERE TCOP_BANENPRE = :TCOP-BANENPRE
    ****        AND TCOP_BANPLAZA = :TCOP-BANPLAZA
    ****        AND TCOP_BADIVISA = :TCOP-BADIVISA
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTCOP0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

      *@M012-I
      ******************************************************************
      *               221091-ACT-PLAZAS-CJEDIR                         *
      *  ACTUALIZA LA TABLA CONTROL DE PLAZAS (BADTCOB0) SUMANDOLE 1   *
      *  AL ACUMULADO DE MOVTOS (TCOB-BANSURCM) Y SUMANDOLE EL IMPORTE *
      *  DEL CHEQUE AL ACUMULADO DE IMPORTE(TCOB-BAISURCM)             *
      ******************************************************************

       221091-ACT-PLAZAS-CJEDIR.

      * @M014-I
      *    MOVE W000-ENTLIBFIN   TO TCOB-BANENTTR.
           MOVE N638-ENTREC      TO TCOB-BANENTTR.
      * @M014-F
           EXEC SQL
               SELECT  TCOB_BAFRECCM ,
                       TCOB_BAIMPRCM ,
                       TCOB_BANDORCM ,
                       TCOB_BAISURCM ,
                       TCOB_BANSURCM
                 INTO  :TCOB-BAFRECCM ,
                       :TCOB-BAIMPRCM ,
                       :TCOB-BANDORCM ,
                       :TCOB-BAISURCM ,
                       :TCOB-BANSURCM
                 FROM  BADTCOB0
                WHERE  TCOB_BANENPRE = :TCOB-BANENPRE
                  AND  TCOB_BANPLAZA = :TCOB-BANPLAZA
                  AND  TCOB_BADIVISA = :TCOB-BADIVISA
                  AND  TCOB_BANENTTR = :TCOB-BANENTTR
           END-EXEC.
      * @M014-I
           EVALUATE SQLCODE
              WHEN (ZERO)
                 CONTINUE
              WHEN (+100)
                MOVE 'BAE0357'               TO CAA-COD-ERROR
                MOVE TCOB-BANPLAZA           TO CAA-VAR1-ERROR
                MOVE TCOB-BANENTTR           TO CAA-VAR2-ERROR
                PERFORM 3000-FINAL
              WHEN OTHER
                 MOVE 'BADTCOB0'         TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      * @M014-F
           MOVE  CAA-ENTIDAD                TO  TCOB-BANENULT
           MOVE  CAA-CENTRO-CONT            TO  TCOB-BANOFULT
           MOVE  CAA-TERMINAL               TO  TCOB-BANTRULT
           MOVE  CAA-USERID                 TO  TCOB-BANUSULT
           COMPUTE TCOB-BANSURCM = TCOB-BANSURCM + 1
           COMPUTE TCOB-BAISURCM = TCOB-BAISURCM + N638-IMPCHQ(W008-IND)

      * @M015-I
      *    IF TCOB-BAISURCM  >  TCOB-BAIMPRCM
      *       MOVE 'BAE0328'               TO CAA-COD-ERROR
      *       MOVE 'IMPORTE ACUM. ES > A'  TO CAA-VAR1-ERROR
      *       MOVE 'LAS CIFRAS CONTROL  '  TO CAA-VAR2-ERROR
      *       SET NO-CORRECTO              TO TRUE
      *       PERFORM  9970-ROLLBACK
      *       PERFORM  3000-FINAL
      *    END-IF
      *    IF TCOB-BANSURCM  >  TCOB-BANDORCM
      *       MOVE 'BAE0328'               TO CAA-COD-ERROR
      *       MOVE 'DOCTOS. ACUM. ES > A'  TO CAA-VAR1-ERROR
      *       MOVE 'LAS CIFRAS CONTROL  '  TO CAA-VAR2-ERROR
      *       SET NO-CORRECTO              TO TRUE
      *       PERFORM  9970-ROLLBACK
      *       PERFORM  3000-FINAL
      *    END-IF
      * @M015-F
           EXEC SQL
              UPDATE BADTCOB0
              SET
                 TCOB_BANSURCM  =  :TCOB-BANSURCM,
                 TCOB_BAISURCM  =  :TCOB-BAISURCM,
                 TCOB_BANENULT  =  :TCOB-BANENULT,
                 TCOB_BANTRULT  =  :TCOB-BANTRULT,
                 TCOB_BANOFULT  =  :TCOB-BANOFULT,
                 TCOB_BANUSULT  =  :TCOB-BANUSULT,
                 TCOB_BANTIMES  =  CURRENT TIMESTAMP
              WHERE TCOB_BANENPRE = :TCOB-BANENPRE
                AND TCOB_BANPLAZA = :TCOB-BANPLAZA
                AND TCOB_BADIVISA = :TCOB-BADIVISA
                AND TCOB_BANENTTR = :TCOB-BANENTTR
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTCOB0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *@M012-F
      *------------------------------------------------------------
      * NUMERO MAXIMO DEL CONSECUTIVO DEL LOTE --------------------
      *------------------------------------------------------------
       23-REMMAX.

           EXEC SQL
              SELECT  MAX(TREC_BANSECU)
                INTO :W-CONSECU :W009-NULL
                FROM BADTREC0
               WHERE TREC_BAFCOMPE = :TREC-BAFCOMPE
                 AND TREC_BANENREC = :TREC-BANENREC
                 AND TREC_BANPLAZA = :TREC-BANPLAZA
                 AND TREC_BANLOTE  = :TREC-BANLOTE
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 ADD W-CON-1                 TO  W-CONSECU
              WHEN (+100)
                 MOVE W-CON-1                TO  W-CONSECU
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTREC0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
           MOVE W-CONSECU                    TO TREC-BANSECU.
      ******************************************************************
      *                 3000-FINAL                                   *
      ******************************************************************
       3000-FINAL.
      ** HCAINICIO
      * @M014-I
      *    IF CORRECTO
           IF OPEN-CURSOR
      * @M014-F
              EXEC SQL
                 CLOSE PLAZAS
              END-EXEC
              EVALUATE SQLCODE
                 WHEN (ZERO)
                    CONTINUE
                 WHEN OTHER
                    MOVE 'BADTCOP0'            TO ABC-OBJETO-ERROR
                    PERFORM 9970-ROLLBACK
                    PERFORM 9980-ERROR-DB2
              END-EVALUATE
           END-IF
      ** HCAFIN
      * @M014-I
      *    IF CORRECTO
      * @M014-F
           EXEC CICS
              RETURN
           END-EXEC.

      ******************************************************************
      *                     9970-ROLLBACK
      *   DA ROLLBACK EN CASO DE QUE DETECTE ALGUN ERROR GRAVE         *
      ******************************************************************

       9970-ROLLBACK.

           EXEC CICS
              SYNCPOINT ROLLBACK
           END-EXEC.
           SET NO-OPEN-CURSOR TO TRUE.

      ******************************************************************
      *                     9980-ERROR-DB2
      *   PARRAFO QUE SE EJECUTA CUANDO SE HA PRODUCIDO UN ERROR       *
      *   DB2  QUE NO CONTROLAMOS. LLAMA MEDIANTE LINK AL PROGRAMA     *
      *   QG1CABC.                                                     *
      ******************************************************************

       9980-ERROR-DB2.

           MOVE 'S'                TO ABC-ABEND
           MOVE 'BA2C6380 '        TO ABC-PROGRAMA
      ***  MOVE 'BADTCOP0'         TO ABC-OBJETO-ERROR
           MOVE SQLCODE            TO ABC-SQLCODE
           MOVE SQLERRM            TO ABC-SQLERRM

           EXEC CICS
              LINK PROGRAM('QG1CABC')
              COMMAREA (QGECABC)
              NOHANDLE
           END-EXEC.

      /*****************************************************************
      *                                                                *
      *                     9990-ERROR-CICS
      *                                                                *
      *   PARRAFO QUE SE EJECUTA CUANDO SE HA PRODUCIDO UN ERROR       *
      *   CICS QUE NO CONTROLAMOS. LLAMA MEDIANTE LINK AL PROGRAMA     *
      *   QG1CABC.                                                     *
      *                                                                *
      ******************************************************************

       9990-ERROR-CICS.

           MOVE 'S'                TO ABC-ABEND
           MOVE 'BA2C6380 '        TO ABC-PROGRAMA
           MOVE EIBFN              TO ABC-EIBFN
           MOVE EIBRSRCE           TO ABC-EIBRSRCE
           MOVE EIBRCODE           TO ABC-EIBRCODE
           MOVE EIBRESP            TO ABC-EIBRESP1
           MOVE EIBRESP2           TO ABC-EIBRESP2

           EXEC CICS
              LINK PROGRAM('QG1CABC')
              COMMAREA (QGECABC)
              NOHANDLE
           END-EXEC.
      **---------------------------------------
      ** DIGITO DE CONTROL    -----------------
      **---------------------------------------
      * @M002-I  LA RUTINA QUE EFECTUA EL PERFORM VIENE COMENTADA
      * 70-DIGCONTR.
      *     INITIALIZE AREA-TCWC0000.
      *
      *     MOVE '0281'         TO W000-CDTABLA.
      *     MOVE CAA-ENTIDAD    TO W000-STBANCO.
      ** @M001-I
      **    MOVE 'E'            TO W000-TCCIDIOM.
      *     MOVE CAA-IDIOMA-TERM TO W000-TCCIDIOM.
      ** @M001-F
      *     MOVE W008-ENTREC3   TO W000-CLAVTG.
      *     MOVE 1              TO W000-NUCLAVE.
      *
      *     EXEC CICS
      *          LINK PROGRAM ('TC2C1000')
      *          COMMAREA (AREA-TCWC0000)
      *          NOHANDLE
      *     END-EXEC
      *
      *    IF EIBRESP EQUAL DFHRESP(NORMAL)
      *       EVALUATE W000-CDRETORN
      *         WHEN '00'
      **- DIG CONTROL TOMADORR
      *            MOVE W000-CONTOCUR TO T281-DATOS
      *            MOVE T281-BACDIGCT TO TREC-BANDIGTT
      *         WHEN OTHER
      *            MOVE 0             TO TREC-BANDIGTT
      *        END-EVALUATE
      *     ELSE
      ***      MOVE 'TC2C1000'              TO CAA-COD-ERROR
      ***      MOVE 'RUTINA DIGTO CONTROL'  TO CAA-VAR1-ERROR
      *        PERFORM 9970-ROLLBACK
      *        PERFORM 9990-ERROR-CICS.
      *@M002-F
      *---------------------------------------------------------------
      *  VALIDA QUE NO EXISTA EL NUMERO DE CHEQUES
      *---------------------------------------------------------------
       74-VALIDCTA.
            MOVE  CAA-ENTIDAD             TO TREC-BANENLIB
            MOVE  CAA-CENTRO-CONT         TO TREC-BANOFLIB
            MOVE  W008-CTCH               TO TREC-BANCTCH
            MOVE  W008-NOCHE-N            TO TREC-BANNOCHE
      *@M007-I
            MOVE  W008-CVETRST            TO W000-CVETRA
            MOVE  W000-OFICINA            TO WX-BACLIBRE-X3
            MOVE  '0'                     TO WX-BACLIBRE-X1
            MOVE  SPACES                  TO WX-BACLIBRE-X6
            MOVE  WX-BACLIBRE             TO TREC-BACLIBRE
      *@M007-F
      *
           EXEC SQL
              SELECT
                    TREC_BANENLIB  ,
                    TREC_BANCTCH   ,
      *@M011-I
                    TREC_BACESTAT  ,
      *@M011-F
      *@M007-I
      *             TREC_BANOFLIB  ,
      *             TREC_BANNOCHE
                    TREC_BANNOCHE  ,
                    TREC_BACLIBRE
      *@M032-I
                   ,TREC_BAFDEVOL
      *@M032-F
      *@M007-F
              INTO
                   :TREC-BANENLIB   ,
                   :TREC-BANCTCH    ,
      *@M011-I
                   :TREC-BACESTAT  ,
      *@M011-F
      *@M007-I
      *            :TREC-BANOFLIB   ,
      *            :TREC-BANNOCHE
                   :TREC-BANNOCHE   ,
                   :TREC-BACLIBRE
      *@M007-F
      *@M032-I
                  ,:TREC-BAFDEVOL
      *@M032-F
              FROM BADTREC0
              WHERE
                  TREC_BANENLIB = :TREC-BANENLIB
             AND  TREC_BANCTCH  = :TREC-BANCTCH
             AND  TREC_BANNOCHE = :TREC-BANNOCHE
      *@M007-I
      *      AND  TREC_BANOFLIB = :TREC-BANOFLIB
             AND  TREC_BACLIBRE = :TREC-BACLIBRE
      *@M007-F
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
      *@M011-I
              IF TREC-BACESTAT EQUAL W-CON-ENV
      *@M032-I
                 AND (TREC-BAFDEVOL NOT EQUAL CAA-FECHA-CONT2)
                 PERFORM 9-CHEQUE-DUPLICADO
      *@M032-F
              ELSE
      *@M011-F
                 MOVE 'K'             TO W000-ERROR(W008-IND)
                 MOVE 1               TO W000-ESTA(W008-IND)
      *@M011-I
              END-IF
      *@M011-F
              WHEN (+100)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *----------------------------------------------------------
      *--- FECHA MAXIMA 7
      *-----------------------------------------------------------
       80-FECHMAX.
           INITIALIZE AREA-TCWC0000.

           MOVE W-CON-TABLA-0283 TO W000-CDTABLA.
           MOVE CAA-ENTIDAD      TO W000-STBANCO.
      * @M001-I
      *    MOVE 'E'              TO W000-TCCIDIOM.
           MOVE CAA-IDIOMA-TERM  TO W000-TCCIDIOM.
      * @M001-F
           MOVE W008-TIPDOC      TO W000-CLAVTG.
           MOVE W-CON-1          TO W000-NUCLAVE

           EXEC CICS
                LINK PROGRAM ('TC2C1000')
                COMMAREA (AREA-TCWC0000)
                NOHANDLE
           END-EXEC.

           IF EIBRESP EQUAL DFHRESP(NORMAL)
              EVALUATE W000-CDRETORN
              WHEN '00'
                 MOVE W000-CONTOCUR TO T283-DATOS
                 PERFORM  140-FECHAJUL
               WHEN OTHER
      *@M000-I
                  IF PLAZA-BATCH
                  AND W-PLAZA-3 NOT EQUAL '100'
                     MOVE  W-FECHA-PRI-ACT TO TREC-BAFREMAX
                  ELSE
                     MOVE  W-FECHA-CONTA   TO TREC-BAFREMAX
                  END-IF
      *@M000-F
      *@M002-I
      *           MOVE 0                  TO TREC-BANDIGTT
      *@M002-F
              END-EVALUATE
           ELSE
      ***     MOVE 'TC2C1000'              TO CAA-COD-ERROR
      ***     MOVE 'RUTINA DIGTO CONTROL'  TO CAA-VAR1-ERROR
      ***     PERFORM 3000-FINAL.
              PERFORM 9970-ROLLBACK
              PERFORM 9990-ERROR-CICS.

      *------------------------------------------------------
      *  SUMA EL PLAZO A LA FECHA   GREGORIANA---------
      *------------------------------------------------------
       140-FECHAJUL.
      *@M000-I
      *      INITIALIZE               TCWC0750.
      *      MOVE '2'                 TO W075-CDOPCIO.
      *      MOVE W-FECHA-CONTA       TO W-FECHA-DB2.
      *      MOVE W-DB2-SIGLO         TO W008-AA
      *      MOVE W-DB2-MM            TO W008-MM
      *      MOVE W-DB2-DD            TO W008-DD
      *      MOVE W008-FECHADDMMAAAA  TO W075-FHGRE1
      *      MOVE T283-TCPLRESO       TO W075-FACTOR.
      *      MOVE  'CO'               TO W075-TPTRAT.
      *
      *      EXEC CICS LINK
      *           PROGRAM ('TC1C1220')
      *           COMMAREA (TCWC0750)
      *           NOHANDLE
      *      END-EXEC.
      *
      *    IF EIBRESP EQUAL DFHRESP(NORMAL)
      *       EVALUATE W000-CDRETORN
      *       WHEN '00'
      *          MOVE W075-FHGREG    TO W008-FECHADDMMAAAA
      *          MOVE W008-AA        TO W-DB2-SIGLO
      *          MOVE W008-MM        TO W-DB2-MM
      *          MOVE W008-DD        TO W-DB2-DD
      *          MOVE W-FECHA-DB2    TO TREC-BAFREMAX
      *        WHEN OTHER
      *@M000-I
                  IF PLAZA-BATCH
                  AND W-PLAZA-3 NOT EQUAL '100'
                     MOVE  W-FECHA-PRI-ACT TO TREC-BAFREMAX
                  ELSE
                     MOVE  W-FECHA-CONTA   TO TREC-BAFREMAX
                  END-IF.
      *@M000-F
      *       END-EVALUATE
      *    ELSE
      ***     MOVE  'TC1C1220'            TO CAA-COD-ERROR
      ***     MOVE ' RUTINA DIGTO FECHAS' TO CAA-VAR1-ERROR
      ***     PERFORM 3000-FINAL.
      *       PERFORM 9970-ROLLBACK
      *       PERFORM 9990-ERROR-CICS.
      *@M000-F
      *@M004-I
      **HHO INICIO
      ******************************************************************
      ** BUSCA CODIGO ANTIGUO--CON ESTE CODIGO, LUEGO PODRA OBTENER LA *
      ** CUENTA ALTAMIRA DE ESE CHEQUE, PARA PODER GRABARALA EN LA REC0*
      ******************************************************************
      * 100-BUSCA-CODIGO-ANT.
      *     INITIALIZE AREA-TCWC0000.
      *
      *     MOVE '0281'         TO W000-CDTABLA.
      *     MOVE CAA-ENTIDAD    TO W000-STBANCO.
      ** @M001-I
      **    MOVE 'E'            TO W000-TCCIDIOM.
      *     MOVE CAA-IDIOMA-TERM TO W000-TCCIDIOM.
      ** @M001-F
      *     MOVE WS-ENTLIBFIN-2 TO W000-CLAVTG.
      *     MOVE 1              TO W000-NUCLAVE.
      *
      *     EXEC CICS
      *          LINK PROGRAM ('TC2C1000')
      *          COMMAREA (AREA-TCWC0000)
      *          NOHANDLE
      *     END-EXEC
      *
      *     IF EIBRESP EQUAL DFHRESP(NORMAL)
      *        EVALUATE W000-CDRETORN
      *         WHEN '00'
      *            MOVE W000-CONTOCUR  TO T281-DATOS
      *            MOVE T281-CODCHEQ   TO WS-CODANTIG
      *            MOVE WS-ENTLIBFIN-2 TO T296-CVEPZA-E
      *            MOVE WS-ENTLIBFED-2 TO T296-CVEPZA-1
      *            MOVE WS-PZALIB-2    TO T296-CVEPZA-2
      *            PERFORM 200-BUSCA-PLAZA-ANT
      *         WHEN OTHER
      *            MOVE 'B' TO W000-ERROR(W008-IND)
      *           MOVE 1   TO W000-ESTA(W008-IND)
      *       END-EVALUATE
      *     ELSE
      *        PERFORM 9970-ROLLBACK
      *        PERFORM 9990-ERROR-CICS.
      *
      ******************************************************************
      ** AQUI, LO QUE HACE ES AVERIGUAR SI LA PLAZA A LA QUE PERTENECE *
      ** ESE CHEQUE YA SE HA CONVERTIDO O NO. EN CASO AFIRMATIVO SIGUE,*
      ** Y DE LO CONTRARIO INDICA QUE SE VENDA ESA REMESA A BANAMEX.*
      ******************************************************************
      * 200-BUSCA-PLAZA-ANT.
      *     INITIALIZE AREA-TCWC0000.
      *
      *     MOVE '0296'         TO W000-CDTABLA.
      *     MOVE CAA-ENTIDAD    TO W000-STBANCO.
      ** @M001-I
      **    MOVE 'E'            TO W000-TCCIDIOM.
      *     MOVE CAA-IDIOMA-TERM TO W000-TCCIDIOM.
      ** @M001-F
      *     MOVE T296-CLAVTAB   TO W000-CLAVTG.
      *     MOVE 1              TO W000-NUCLAVE.
      *
      *     EXEC CICS
      *          LINK PROGRAM ('TC2C1000')
      *          COMMAREA (AREA-TCWC0000)
      *          NOHANDLE
      *     END-EXEC
      *
      *     IF EIBRESP EQUAL DFHRESP(NORMAL)
      *        EVALUATE W000-CDRETORN
      *         WHEN '00'
      *            MOVE W000-CONTOCUR TO T296-DATOS
      *            IF T296-INDCONV EQUAL 'S'
      *               INITIALIZE WS-VARIABLES-BCO
      *               MOVE WS-DATCHQ          TO WS-CTA-NUCHE
      *               PERFORM 2001001-FORMATO-BANDA
      *
      *               STRING W720-CODISER
      *                      W720-NUMECTA
      *               DELIMITED BY SIZE
      *                 INTO W008-CTCH
      *
      *               MOVE WS-CHEQUE-9        TO W008-NOCHE-N
      *            ELSE
      *               MOVE 'F' TO W000-ERROR(W008-IND)
      *               MOVE 1 TO W000-ESTA(W008-IND)
      *            END-IF
      *         WHEN OTHER
      *            MOVE 'G' TO W000-ERROR(W008-IND)
      *            MOVE 1   TO W000-ESTA(W008-IND)
      *        END-EVALUATE
      *     ELSE
      *        PERFORM 9970-ROLLBACK
      *        PERFORM 9990-ERROR-CICS.
      *
      *MCC+INI
      ******************************************************************
      *                                                                *
      *                 2001001-FORMATO-BANDA                          *
      *                                                                *
      ******************************************************************
      * 2001001-FORMATO-BANDA.
      *
      *     COPY BACBANDA.
      *     INITIALIZE W720-ENTRADA
      *     IF ERROR-BANDA
      *        MOVE 'P'                   TO W000-ERROR(W008-IND)
      *        MOVE  1                    TO W000-ESTA(W008-IND)
      *     ELSE
      *        PERFORM 210-BUSCAR-CUENTA-N
      *     END-IF.
      *
      **MCC+FIN
      ******************************************************************
      *                2 1 2 1 - B U S C A R - N U M E R O
      *
      *  ACCESO A LA TABLA POR NUMERO DE CLIENTE SI ESTE ES DISTINTO
      *  DE CERO. TRAE LA CUENTA ALTAMIRA DE ESE CHEQUE (SI SE CON
      * VIRTIO YA).
      **************************************************************
      *
      * 210-BUSCAR-CUENTA-N.
      *
      *     MOVE WS-CODANTIG             TO W720-CODANTI
      *     MOVE WS-CUENTA               TO W720-CTANTIG
      *     MOVE '1'                     TO W720-PEYOPCIO.
      *
      *     EXEC CICS
      *        LINK
      *        PROGRAM  ('PE2C7200')
      *        COMMAREA (W720-REGISTRO)
      *        NOHANDLE
      *     END-EXEC.
      *
      *     IF EIBRESP = DFHRESP(NORMAL)
      *       EVALUATE W720-PECRETOR
      *          WHEN '00'
      *              MOVE W720-PECENTID   TO WS-ENTIDAD-CUENTA
      *              MOVE W720-OFIAPE     TO WS-OFICINA-CUENTA
      *              MOVE W720-DIGICTA    TO WS-DIGITOS-CUENTA
      *              MOVE W720-CODISER    TO WS-CODSER-CTA
      *              MOVE W720-NUMECTA    TO WS-NUMCTA-NVA
      *          WHEN OTHER
      *              MOVE 'H' TO W000-ERROR(W008-IND)
      *              MOVE 1 TO W000-ESTA(W008-IND)
      *       END-EVALUATE
      *     ELSE
      *        PERFORM 9970-ROLLBACK
      *        PERFORM 9990-ERROR-CICS
      *     END-IF.
      **
      **HHO FIN
      *@M004-F
      *
      *@M009-I
      ******************************************************************
      *                9-CONVIERTE-CUENTA                              *
      *   VALIDAMOS SI LA CUENTA INFORMADA ES DE ALTAMIRA O ES DE SPTP *
      ******************************************************************
       9-CONVIERTE-CUENTA.

           MOVE '3'           TO W720-PEYOPCIO
           MOVE SPACES        TO W720-CTA-NUEVA

           EXEC CICS
              LINK
              PROGRAM ('PE2C7200')
              COMMAREA (PEWC7200)
              NOHANDLE
           END-EXEC

           IF EIBRESP EQUAL DFHRESP(NORMAL)
              EVALUATE W720-PECRETOR
                 WHEN '00'
                   EVALUATE W720-INDSIST
                      WHEN 'N'
      ******* COMO LA CUENTA ESTA CONVERTIDA, REEMPLAZAMOS LA CUENTA
      ******* Y OFICINA NUEVAS.
                         STRING W720-CODISER W720-NUMECTA
                            DELIMITED BY SIZE INTO W-CUENTA

                      WHEN 'A'
      ******* SOLO ESTA PERMITIDO CONTINUAR EL PROCESO EN EL CASO
      ******* QUE LA CUENTA SE LA DE LOS CHEQUES DE GERENCIA.
                         IF W-CUENTA EQUAL '0011000010'
                            CONTINUE
                         ELSE
                            MOVE 'C'         TO W000-ERROR(W008-IND)
                            MOVE  1          TO W000-ESTA(W008-IND)
                         END-IF
                      WHEN OTHER
                            MOVE 'C'         TO W000-ERROR(W008-IND)
                            MOVE  1          TO W000-ESTA(W008-IND)

                   END-EVALUATE

                 WHEN OTHER

                   MOVE 'CTA.NO EXISTE 70' TO S638-DESCR(W008-IND)
                   MOVE  1                 TO W000-ESTA(W008-IND)

              END-EVALUATE
           ELSE
              INITIALIZE QGECABC
              PERFORM  9990-ERROR-CICS
           END-IF.

      *@M009-F

      *@M011-I
      ******************************************************************
      *                                                                *
      *                 9-CHEQUE-DUPLICADO                             *
      *                                                                *
      *    SOLO SE ACEPTA SI EL CHEQUE ESTA EN ESTADO 'ENV' (DEVUELTO  *
      *    A CAMARA), SE EFECTUARAN LOS SGTES PROCESOS :               *
      *    1. OBTENER LOS DATOS DATOS DE REGISTRO EN BADTREC0          *
      *    1. OBTENER EL NUMERO DE VECES QUE EL CHEQUE HA SIDO         *
      *       PRESENTADO                                               *
      *    3. GRABAR LA TABLA BADTREC1                                 *
      *    4. ANULAR EL REGISTRO EXISTENTE EN BADTREC0                 *
      *    5. AL GRABAR EL NUEVO REGISTRO SE INCREMENTARA EN UNO EL    *
      *       CAMPO TREC_BANLIBRE                                      *
      *  *** TREC-BANLIBRE DEBE SER SIEMPRE UNO *****
      ******************************************************************
       9-CHEQUE-DUPLICADO.

           MOVE ZERO           TO WS-BANPRESE.

           EXEC SQL
             SELECT
               TREC_BAFCOMPE , TREC_BANENREC , TREC_BANPLAZA ,
               TREC_BANLOTE  , TREC_BANSECU  , TREC_BANENLIB ,
               TREC_BANOFLIB , TREC_BANCTCH  , TREC_BANNOCHE ,
               TREC_BANTPDOC , TREC_BAIXE    , TREC_BADIVISA ,
               TREC_BACESTAT , TREC_BAYTIPCA , TREC_BANPLATR ,
               TREC_BANENTTR , TREC_BANOFITR , TREC_BANPLATT ,
               TREC_BANENTTT , TREC_BANOFITT , TREC_BAFRESOL ,
               TREC_BANENRES , TREC_BANOFRES , TREC_BANUSRES ,
               TREC_BACRESOL , TREC_BAIRESOL , TREC_BAICMCIN ,
               TREC_BAICMIVA , TREC_BACCMCIN , TREC_BAFCACH  ,
               TREC_BACMOVCH , TREC_BALOBSER , TREC_BACINCID ,
               TREC_BANSQINC , TREC_BAFREMAX , TREC_BANENCTR ,
               TREC_BANOFCTR , TREC_BANNOCTR , TREC_BACRECLA ,
               TREC_BAYTRCIN , TREC_BAFDEVOL , TREC_BANENDEV ,
               TREC_BANOFDEV , TREC_BACDEVOL , TREC_BAIDEVOL ,
               TREC_BAFLIBRE , TREC_BAYLIBRE , TREC_BACLIBRE ,
               TREC_BANLIBRE , TREC_BANENULT , TREC_BANOFULT ,
               TREC_BANUSULT , TREC_BANTRULT , TREC_BANTIMES
             INTO
               :TRE1-BAFCOMPE , :TRE1-BANENREC , :TRE1-BANPLAZA ,
               :TRE1-BANLOTE  , :TRE1-BANSECU  , :TRE1-BANENLIB ,
               :TRE1-BANOFLIB , :TRE1-BANCTCH  , :TRE1-BANNOCHE ,
               :TRE1-BANTPDOC , :TRE1-BAIXE    , :TRE1-BADIVISA ,
               :TRE1-BACESTAT , :TRE1-BAYTIPCA , :TRE1-BANPLATR ,
               :TRE1-BANENTTR , :TRE1-BANOFITR , :TRE1-BANPLATT ,
               :TRE1-BANENTTT , :TRE1-BANOFITT , :TRE1-BAFRESOL ,
               :TRE1-BANENRES , :TRE1-BANOFRES , :TRE1-BANUSRES ,
               :TRE1-BACRESOL , :TRE1-BAIRESOL , :TRE1-BAICMCIN ,
               :TRE1-BAICMIVA , :TRE1-BACCMCIN , :TRE1-BAFCACH  ,
               :TRE1-BACMOVCH , :TRE1-BALOBSER , :TRE1-BACINCID ,
               :TRE1-BANSQINC , :TRE1-BAFREMAX , :TRE1-BANENCTR ,
               :TRE1-BANOFCTR , :TRE1-BANNOCTR , :TRE1-BACRECLA ,
               :TRE1-BAYTRCIN , :TRE1-BAFDEVOL , :TRE1-BANENDEV ,
               :TRE1-BANOFDEV , :TRE1-BACDEVOL , :TRE1-BAIDEVOL ,
               :TRE1-BAFLIBRE , :TRE1-BAYLIBRE , :TRE1-BACLIBRE ,
               :TRE1-BANLIBRE , :TRE1-BANENULT , :TRE1-BANOFULT ,
               :TRE1-BANUSULT , :TRE1-BANTRULT , :TRE1-BANTIMES
             FROM    BADTREC0
                WHERE   TREC_BANENLIB = :TREC-BANENLIB
                AND     TREC_BANCTCH  = :TREC-BANCTCH
                AND     TREC_BANNOCHE = :TREC-BANNOCHE
                AND     TREC_BACLIBRE = :TREC-BACLIBRE
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTREC0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

           MOVE   TRE1-BANLIBRE   TO WS-BANPRESE.

           EXEC SQL
                INSERT
                INTO BADTREC1
                 (TRE1_BAFCOMPE , TRE1_BANENREC , TRE1_BANPLAZA ,
                  TRE1_BANLOTE  , TRE1_BANSECU  , TRE1_BANENLIB ,
                  TRE1_BANOFLIB , TRE1_BANCTCH  , TRE1_BANNOCHE ,
                  TRE1_BANTPDOC , TRE1_BAIXE    , TRE1_BADIVISA ,
                  TRE1_BACESTAT , TRE1_BAYTIPCA , TRE1_BANPLATR ,
                  TRE1_BANENTTR , TRE1_BANOFITR , TRE1_BANPLATT ,
                  TRE1_BANENTTT , TRE1_BANOFITT , TRE1_BAFRESOL ,
                  TRE1_BANENRES , TRE1_BANOFRES , TRE1_BANUSRES ,
                  TRE1_BACRESOL , TRE1_BAIRESOL , TRE1_BAICMCIN ,
                  TRE1_BAICMIVA , TRE1_BACCMCIN , TRE1_BAFCACH  ,
                  TRE1_BACMOVCH , TRE1_BALOBSER , TRE1_BACINCID ,
                  TRE1_BANSQINC , TRE1_BAFREMAX , TRE1_BANENCTR ,
                  TRE1_BANOFCTR , TRE1_BANNOCTR , TRE1_BACRECLA ,
                  TRE1_BAYTRCIN , TRE1_BAFDEVOL , TRE1_BANENDEV ,
                  TRE1_BANOFDEV , TRE1_BACDEVOL , TRE1_BAIDEVOL ,
                  TRE1_BAFLIBRE , TRE1_BAYLIBRE , TRE1_BACLIBRE ,
                  TRE1_BANLIBRE , TRE1_BANENULT , TRE1_BANOFULT ,
                  TRE1_BANUSULT , TRE1_BANTRULT , TRE1_BANTIMES )
             VALUES
                  (:TRE1-BAFCOMPE , :TRE1-BANENREC , :TRE1-BANPLAZA ,
                   :TRE1-BANLOTE  , :TRE1-BANSECU  , :TRE1-BANENLIB ,
                   :TRE1-BANOFLIB , :TRE1-BANCTCH ,  :TRE1-BANNOCHE ,
                   :TRE1-BANTPDOC , :TRE1-BAIXE ,    :TRE1-BADIVISA ,
                   :TRE1-BACESTAT , :TRE1-BAYTIPCA , :TRE1-BANPLATR ,
                   :TRE1-BANENTTR , :TRE1-BANOFITR , :TRE1-BANPLATT ,
                   :TRE1-BANENTTT , :TRE1-BANOFITT , :TRE1-BAFRESOL ,
                   :TRE1-BANENRES , :TRE1-BANOFRES , :TRE1-BANUSRES ,
                   :TRE1-BACRESOL , :TRE1-BAIRESOL , :TRE1-BAICMCIN ,
                   :TRE1-BAICMIVA , :TRE1-BACCMCIN , :TRE1-BAFCACH ,
                   :TRE1-BACMOVCH , :TRE1-BALOBSER , :TRE1-BACINCID ,
                   :TRE1-BANSQINC , :TRE1-BAFREMAX , :TRE1-BANENCTR ,
                   :TRE1-BANOFCTR , :TRE1-BANNOCTR , :TRE1-BACRECLA ,
                   :TRE1-BAYTRCIN , :TRE1-BAFDEVOL , :TRE1-BANENDEV ,
                   :TRE1-BANOFDEV , :TRE1-BACDEVOL , :TRE1-BAIDEVOL ,
                   :TRE1-BAFLIBRE , :TRE1-BAYLIBRE , :TRE1-BACLIBRE ,
                   :TRE1-BANLIBRE , :TRE1-BANENULT , :TRE1-BANOFULT ,
                   :TRE1-BANUSULT , :TRE1-BANTRULT , :TRE1-BANTIMES )
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTREC1'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

           EXEC SQL
             DELETE FROM BADTREC0
                WHERE   TREC_BANENLIB = :TREC-BANENLIB
                   AND  TREC_BANCTCH  = :TREC-BANCTCH
                   AND  TREC_BANNOCHE = :TREC-BANNOCHE
                   AND  TREC_BACLIBRE = :TREC-BACLIBRE
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTREC0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

      *@M011-F
      *@M018-I
      ******************************************************************
      *                                                                *
      *              TRAER-LITERAL-BANCO                               *
      *                                                                *
      *    CONSULTAR LA TABLA CORPORATIVA 0281 CON LA CLAVE DEL BANCO  *
      *    Y TRAE EL LITERAL, SI POR CUALQUIER CIRCUNSTANCI ESTE NO    *
      *    EXISTIERA SE MANDA UN ERROR.                                *
      *                                                                *
      ******************************************************************
       9-TRAER-LITERAL-BANCO.

           INITIALIZE AREA-TCWC0000

           MOVE  N638-ENTREC            TO W000-CLAVTG

           MOVE '0281'                  TO W000-CDTABLA
           MOVE CAA-ENTIDAD             TO W000-STBANCO
           MOVE CAA-IDIOMA-TERM         TO W000-TCCIDIOM
           MOVE 1                       TO W000-NUCLAVE

           EXEC CICS
                LINK PROGRAM ('TC2C1000')
                COMMAREA (AREA-TCWC0000)
                NOHANDLE
           END-EXEC

           IF EIBRESP EQUAL DFHRESP(NORMAL)
              EVALUATE W000-CDRETORN
                 WHEN '00'
                      MOVE W000-CONTOCUR      TO T281-DATOS
                 WHEN '10'
                      MOVE SPACES             TO T281-BACDESBA
                 WHEN '80'
                      MOVE 'BAE0270'          TO CAA-COD-ERROR
                      MOVE 'TCTC2810' TO CAA-VAR1-ERROR
                      PERFORM 3000-FINAL
                 WHEN OTHER
                      MOVE 'BAE0274'          TO CAA-COD-ERROR
                      MOVE 'TC2C1000'         TO CAA-VAR1-ERROR
                      MOVE W000-CDRETORN      TO CAA-VAR2-ERROR
                      PERFORM 3000-FINAL
              END-EVALUATE
           ELSE
              MOVE 'BAE0270'                  TO CAA-COD-ERROR
              MOVE 'TC2C1000'                 TO CAA-VAR1-ERROR
              PERFORM 3000-FINAL
           END-IF.
      *@M018-F
      *
      *@M023-I. MODIFICACIONES POR CONVIVENCIA
      *
      ******************************************************************06870000
      *                                                                *06880000
      *                999-CARGO-EN-CTA-SPTP                           *06890000
      *                                                                *06900000
      * - SE MUEVEN LAS VARIABLES DE ENTRADA A RUTINA SISTEMA ANTIGUO. *06910000
      * - SE LLAMA AL SISTEMA ANTIGUO PARA HACER LA OPERACION.         *06920000
      * - SE MUEVEN LOS DATOS DEVUELTOS POR SISTEMA ANTIGUO, A SALIDA  *06930000
      * - SE INFORMAN LOS DATOS DE CONTABILIDAD, Y CONTABILIZA.        *06940000
      *                                                                *06950000
      ******************************************************************06960000
       999-CARGO-EN-CTA-SPTP.                                           06970000

           PERFORM 22-INICIALIZA-SIST-ANTIGUO                           04380000
                                                                        06980000
           PERFORM 700-OBTIENE-DESC-CPTO                                06990000
                                                                        07000000
           MOVE WS-DESC-CPTO            TO R02-REFEREN                  07010000
                                                                        07020000
           PERFORM 800-LLAMAR-SISTEMA-ANTIGUO.                          07030000
                                                                        07040000

      ******************************************************************04370000
       22-INICIALIZA-SIST-ANTIGUO.                                      04380000
      *                                                                 04420000
           INITIALIZE BKECR02                                           04430000
                                                                        04440000
           MOVE '0650'                TO R02-CODTRA                     04450000
           MOVE CAA-USERID            TO R02-CODCAJ                     04460000
           MOVE CAA-CENTRO-CONT(2:3)  TO R02-AGEOPE                     04470000
                                                                        04480000
           STRING CAA-CENTRO-CONT(2:3) ' '                              04490000
                  DELIMITED BY SIZE INTO R02-CODTER                     04500000
                                                                        04510000
           IF N638-DIVSA EQUAL 'PEN'
               MOVE W-CUENTA          TO R02-CUENTA                     04520000
           ELSE
               MOVE '0012000014'      TO R02-CUENTA
           END-IF
           MOVE N638-IMPCHQ(W008-IND) TO R02-IMPTRA                     04530000
           MOVE NROCHE                TO WS-CHEQUE-AUX                  04540000
           MOVE WS-CHEQUE-AUX         TO R02-NRODOC                     04540000
           MOVE 'R'                   TO R02-INDPRUE                    04560000
           MOVE '0'                   TO R02-EXTORNO                    04570000
           MOVE 'S'                   TO R02-AUTSOB.                    04600000

      ******************************************************************08260000
       700-OBTIENE-DESC-CPTO.                                           08270000
      *                                                                 08280000
           MOVE '021'                  TO MVC-CODIGO                    08290000
           MOVE '1'                    TO MVC-FUNCION                   08300000
           MOVE 'R'                    TO MVC-IDIOMA                    08310000
                                                                        08320000
           EXEC CICS LINK                                               08330000
              PROGRAM('BL2CMVC0')                                       08340000
              COMMAREA(BLECMVC)                                         08350000
              NOHANDLE                                                  08360000
           END-EXEC                                                     08370000
                                                                        08380000
           IF EIBRESP NOT EQUAL DFHRESP(NORMAL)                         08390000
              MOVE 'LINK BG2CMVC0' TO WS-REF-CICS                       08400000
              PERFORM 9990-ERROR-CICS                                   08410000
           ELSE                                                         08420000
              IF MVC-CODERR NOT EQUAL SPACES                            08430000
                 MOVE SPACES         TO WS-DESC-CPTO                    08440000
              ELSE                                                      08450000
                 MOVE MVC-CONCEP-AMP TO WS-DESC-CPTO                    08460000
              END-IF                                                    08470000
           END-IF.                                                      08480000
      *                                                                 04620000
      ******************************************************************08500000
      *                 800-LLAMAR-SISTEMA-ANTIGUO                     *08520000
      *   SE LLAMA A LA RUTINA QUE OPERA EN EL SISTEMA ANTIGUO.        *08540000
      ******************************************************************08560000
       800-LLAMAR-SISTEMA-ANTIGUO.                                      08570000
                                                                        08580000
           EXEC CICS                                                    08590000
              LINK                                                      08600000
              PROGRAM ('PROGALSP')                                      08610000
              COMMAREA (BKECR02)                                        08620000
              NOHANDLE                                                  08630000
           END-EXEC                                                     08640000
                                                                        08650000
           IF EIBRESP EQUAL DFHRESP(NORMAL)                             08660000

              MOVE 'K'                 TO W000-ERROR(W008-IND)

              IF R02-STATUS NOT EQUAL 1                                 08670000
                 MOVE '99'             TO R605-BACRETOR
                 MOVE  1               TO SW-CONVIVENCIA
                 PERFORM 810-ERROR-RUTINA                               08680000
              ELSE
                 MOVE '00'             TO R605-BACRETOR
                 MOVE  1               TO WS-GRABACION-PREVIA
                 MOVE R02-PTRJRL       TO WS-MVTO-CONVIVENCIA

                 PERFORM 999-CONTABILIZO-ENTRADA-CHEQUE

                 IF W008-TIPDOC EQUAL 'P'
      *EVM01-I
                 OR W008-TIPDOC EQUAL 'Q'
      *EVM01-F
                    PERFORM 2190-GRABA-TSOB
                 ELSE
                    PERFORM 2170-GRABA-REGTO
                 END-IF

              END-IF                                                    08690000
           ELSE                                                         08700000
              MOVE 'LINK PROGALSP'     TO WS-REF-CICS                   08710000
              PERFORM 9990-ERROR-CICS                                   08720000
           END-IF.                                                      08730000
      *
      ******************************************************************08750000
      *                      810-ERROR-RUTINA                          *08770000
      * - FORMATEA EL ERROR DE ARQUITECTURA CON EL ERROR DADO POR LA   *08790000
      *   RUTINA PROGALSP.                                             *08800000
      ******************************************************************08820000
       810-ERROR-RUTINA.                                                08830000
                                                                        08840000
           MOVE R02-DESERR1         TO CAA-VAR1-ERROR.                  08850000
           MOVE R02-DESERR2         TO CAA-VAR2-ERROR.                  08860000

           MOVE R02-DESERR1         TO WS-ERROR-CONVIVENCIA(1:20).      08850000
           MOVE R02-DESERR2         TO WS-ERROR-CONVIVENCIA(21:20).     08860000

      ******************************************************************
      *           999-CONTABILIZO-ENTRADA-CHEQUE                       *
      *                 (CONVIVENCIA)                                  *
      *          CONTABILIZO EL INGRESO DE LOS CHEQUES                 *
      ******************************************************************
       999-CONTABILIZO-ENTRADA-CHEQUE.

           INITIALIZE BGECCOT-01
           MOVE 'H'     TO COT-IND-CAR-ABO
           MOVE 'CTP'   TO COT-CLASIF-CONTAB
           MOVE 'C3'    TO COT-CPTO
           MOVE 'DCR'   TO COT-COD-OPER
           MOVE 'CONVIVENCIA.  ONLI'  TO COT-REF-OPER
           MOVE 'N'     TO COT-IND-CORREC

           PERFORM 9991-GRABAR-CONTABILIDAD.

      ******************************************************************
      *               9991-GRABAR-CONTABILIDAD                         *
      *       - LLENAR DATOS CONTABILIZACION.                          *
      *       - LLAMAR RUTINA DE CONTABILIZACION.                      *
      ******************************************************************
       9991-GRABAR-CONTABILIDAD.

           MOVE N638-IMPCHQ(W008-IND)   TO COT-IMPORTE
           MOVE N638-DIVSA              TO COT-DIVISA
           MOVE NROCHE                  TO COT-CHEQUE
           MOVE CAA-ENTIDAD             TO COT-CCC-ENTIDAD
           MOVE W-REF-INTERNA           TO COT-REF-INTERNA
           MOVE 'O'                     TO COT-IND-TIPO-PROC
           MOVE CAA-FECHA-OPER2         TO COT-FECHA-OPER
           MOVE CAA-HORA-TRANS          TO COT-HORA-OPER
      *    MOVE 'BK'                    TO COT-APLI-OPER
           MOVE 'BA'                    TO COT-APLI-OPER
      *    MOVE 'BK'                    TO COT-APLI-ORI
           MOVE 'BG'                    TO COT-APLI-ORI
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-OPER
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-OPER
           MOVE CAA-USERID              TO COT-USERID-OPER
           MOVE CAA-NETNAME-CONT        TO COT-NETNAME-OPER
           MOVE CAA-FECHA-CONT2         TO COT-FECHA-CONT
           MOVE CAA-FECHA-CONT2         TO COT-FECHA-VALOR
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-CONT-ORI
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-CONT-ORI
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-CONT-DES
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-CONT-DES
           MOVE 'B638'                  TO COT-TRAN-ORI
           MOVE 'I'                     TO COT-CONTRA
      *@M024-I.
      *    MOVE 'N'                     TO COT-IND-TOTA
           MOVE 'S'                     TO COT-IND-TOTA
      *    MOVE '001'                   TO COT-SECUENC-TOTA
           MOVE '002'                   TO COT-SECUENC-TOTA
      *@M024-F.

           EXEC CICS
              LINK
              PROGRAM ('BG7CCOT0')
              COMMAREA (BGECCOT-01)
              NOHANDLE
           END-EXEC

           IF EIBRESP EQUAL DFHRESP(NORMAL)
               IF COT-COD-ERROR-DEV NOT EQUAL SPACES
                  PERFORM 9970-ROLLBACK
                  MOVE COT-COD-ERROR-DEV TO CAA-COD-ERROR
                  MOVE COT-VAR1-ERROR    TO CAA-VAR1-ERROR
                  MOVE COT-VAR2-ERROR    TO CAA-VAR2-ERROR
                  PERFORM 3000-FINAL
               END-IF
           ELSE
               MOVE 'ERROR LINK COT' TO ABC-REFERENCIA
               PERFORM 9990-ERROR-CICS
           END-IF

      ******************************************************************

           INITIALIZE BGECCOT-01
           MOVE 'D'     TO COT-IND-CAR-ABO
           MOVE 'CTP'   TO COT-CLASIF-CONTAB
           MOVE 'T3'    TO COT-CPTO
           MOVE 'RDC'   TO COT-COD-OPER
           MOVE 'CONVIVENCIA.  ONLI'  TO COT-REF-OPER
           MOVE 'N'     TO COT-IND-CORREC
           MOVE N638-IMPCHQ(W008-IND)   TO COT-IMPORTE
           MOVE N638-DIVSA              TO COT-DIVISA
           MOVE NROCHE                  TO COT-CHEQUE
           MOVE CAA-ENTIDAD             TO COT-CCC-ENTIDAD
           MOVE W-REF-INTERNA           TO COT-REF-INTERNA
           MOVE 'O'                     TO COT-IND-TIPO-PROC
           MOVE CAA-FECHA-OPER2         TO COT-FECHA-OPER
           MOVE CAA-HORA-TRANS          TO COT-HORA-OPER
           MOVE 'BG'                    TO COT-APLI-OPER
           MOVE 'BA'                    TO COT-APLI-ORI
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-OPER
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-OPER
           MOVE CAA-USERID              TO COT-USERID-OPER
           MOVE CAA-NETNAME-CONT        TO COT-NETNAME-OPER
           MOVE CAA-FECHA-CONT2         TO COT-FECHA-CONT
           MOVE CAA-FECHA-CONT2         TO COT-FECHA-VALOR
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-CONT-ORI
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-CONT-ORI
           MOVE CAA-ENTIDAD             TO COT-ENTIDAD-CONT-DES
           MOVE CAA-CENTRO-CONT         TO COT-CENTRO-CONT-DES
           MOVE 'B638'                  TO COT-TRAN-ORI
           MOVE 'I'                     TO COT-CONTRA
           MOVE 'S'                     TO COT-IND-TOTA
           MOVE '004'                   TO COT-SECUENC-TOTA
      *@M024-F.

           EXEC CICS
              LINK
              PROGRAM ('BG7CCOT0')
              COMMAREA (BGECCOT-01)
              NOHANDLE
           END-EXEC

           IF EIBRESP EQUAL DFHRESP(NORMAL)
               IF COT-COD-ERROR-DEV NOT EQUAL SPACES
                  PERFORM 9970-ROLLBACK
                  MOVE COT-COD-ERROR-DEV TO CAA-COD-ERROR
                  MOVE COT-VAR1-ERROR    TO CAA-VAR1-ERROR
                  MOVE COT-VAR2-ERROR    TO CAA-VAR2-ERROR
                  PERFORM 3000-FINAL
               END-IF
           ELSE
               MOVE 'ERROR LINK COT' TO ABC-REFERENCIA
               PERFORM 9990-ERROR-CICS
           END-IF.
      *@M023-F. MODIFICACIONES POR CONVIVENCIA
      *@M025-I
      ******************************************************************
      *                909-DELETE-CERTIFICADO                          *
      ******************************************************************
       909-DELETE-CERTIFICADO.

              MOVE W-CUENTA             TO TREC-BANCTCH
              MOVE W-CHEQUE-1           TO TREC-BANNOCHE

              EXEC SQL
                DELETE  FROM BADTREC0
                WHERE TREC_BANENLIB = :TREC-BANENLIB
                  AND TREC_BANOFLIB = :TREC-BANOFLIB
                  AND TREC_BANCTCH  = :TREC-BANCTCH
                  AND TREC_BANNOCHE = :TREC-BANNOCHE

              END-EXEC.

              EVALUATE SQLCODE
                  WHEN (ZERO)
                  WHEN (+100)
                       CONTINUE
                  WHEN OTHER
                         MOVE 'BADTCOB0'         TO ABC-OBJETO-ERROR
                         PERFORM 9970-ROLLBACK
                         PERFORM 9980-ERROR-DB2
              END-EVALUATE.

              PERFORM 221090-ACT-CONTROL-PLAZAS-AUX.

              PERFORM 221091-ACT-PLAZAS-CJEDIR-AUX.


      ******************************************************************
      *               221090-ACT-CONTROL-PLAZAS-AUX                    *
      *  ACTUALIZA LA TABLA CONTROL DE PLAZAS (BADTCOP0) RESTANDOLE 1  *
      *  AL ACUMULADO DE MOVTOS (TCOP-BANSURCM) Y RESTANDO  EL IMPORTE *
      *  DEL CHEQUE AL ACUMULADO DE IMPORTE(TCOP-BAISURCM)             *
      ******************************************************************

       221090-ACT-CONTROL-PLAZAS-AUX.

           MOVE  CAA-ENTIDAD                TO  TCOP-BANENULT
           MOVE  CAA-CENTRO-CONT            TO  TCOP-BANOFULT
           MOVE  CAA-TERMINAL               TO  TCOP-BANTRULT
           MOVE  CAA-USERID                 TO  TCOP-BANUSULT
           COMPUTE TCOP-BANSURCM = TCOP-BANSURCM - 1
           COMPUTE TCOP-BAISURCM = TCOP-BAISURCM - N638-IMPCHQ(W008-IND)

           EXEC SQL
              UPDATE BADTCOP0
              SET
                 TCOP_BANSURCM  =  :TCOP-BANSURCM,
                 TCOP_BAISURCM  =  :TCOP-BAISURCM,
                 TCOP_BANENULT  =  :TCOP-BANENULT,
                 TCOP_BANTRULT  =  :TCOP-BANTRULT,
                 TCOP_BANOFULT  =  :TCOP-BANOFULT,
                 TCOP_BANUSULT  =  :TCOP-BANUSULT
              WHERE CURRENT OF PLAZAS
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
              WHEN (+100)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTCOP0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

      ******************************************************************
      *               221091-ACT-PLAZAS-CJEDIR-AUX                     *
      *  ACTUALIZA LA TABLA CONTROL DE PLAZAS (BADTCOB0) RESTANDOLE 1  *
      *  AL ACUMULADO DE MOVTOS (TCOB-BANSURCM) Y RESTANDO  EL IMPORTE *
      *  DEL CHEQUE AL ACUMULADO DE IMPORTE(TCOB-BAISURCM)             *
      ******************************************************************

       221091-ACT-PLAZAS-CJEDIR-AUX.

           MOVE N638-ENTREC      TO TCOB-BANENTTR.
           EXEC SQL
               SELECT  TCOB_BAFRECCM ,
                       TCOB_BAIMPRCM ,
                       TCOB_BANDORCM ,
                       TCOB_BAISURCM ,
                       TCOB_BANSURCM
                 INTO  :TCOB-BAFRECCM ,
                       :TCOB-BAIMPRCM ,
                       :TCOB-BANDORCM ,
                       :TCOB-BAISURCM ,
                       :TCOB-BANSURCM
                 FROM  BADTCOB0
                WHERE  TCOB_BANENPRE = :TCOB-BANENPRE
                  AND  TCOB_BANPLAZA = :TCOB-BANPLAZA
                  AND  TCOB_BADIVISA = :TCOB-BADIVISA
                  AND  TCOB_BANENTTR = :TCOB-BANENTTR
           END-EXEC.
           EVALUATE SQLCODE
              WHEN (ZERO)
              WHEN (+100)
                 CONTINUE
              WHEN OTHER
                 MOVE 'BADTCOB0'         TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

           MOVE  CAA-ENTIDAD                TO  TCOB-BANENULT
           MOVE  CAA-CENTRO-CONT            TO  TCOB-BANOFULT
           MOVE  CAA-TERMINAL               TO  TCOB-BANTRULT
           MOVE  CAA-USERID                 TO  TCOB-BANUSULT
           COMPUTE TCOB-BANSURCM = TCOB-BANSURCM - 1
           COMPUTE TCOB-BAISURCM = TCOB-BAISURCM - N638-IMPCHQ(W008-IND)

           EXEC SQL
              UPDATE BADTCOB0
              SET
                 TCOB_BANSURCM  =  :TCOB-BANSURCM,
                 TCOB_BAISURCM  =  :TCOB-BAISURCM,
                 TCOB_BANENULT  =  :TCOB-BANENULT,
                 TCOB_BANTRULT  =  :TCOB-BANTRULT,
                 TCOB_BANOFULT  =  :TCOB-BANOFULT,
                 TCOB_BANUSULT  =  :TCOB-BANUSULT,
                 TCOB_BANTIMES  =  CURRENT TIMESTAMP
              WHERE TCOB_BANENPRE = :TCOB-BANENPRE
                AND TCOB_BANPLAZA = :TCOB-BANPLAZA
                AND TCOB_BADIVISA = :TCOB-BADIVISA
                AND TCOB_BANENTTR = :TCOB-BANENTTR
           END-EXEC.

           EVALUATE SQLCODE
              WHEN (ZERO)
              WHEN (+100)
                 CONTINUE
              WHEN OTHER
                 PERFORM 9970-ROLLBACK
                 MOVE   'BADTCOB0'           TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.

      *@M029-I
      ******************************************************************
      *       VALIDAR-CONTABILIDAD                                     *
      ******************************************************************
       VALIDAR-CONTABILIDAD.

           MOVE '0011'           TO TDFC-BANENPRE.
           MOVE W-FECHA-CONTA    TO TDFC-BAFECCON.
           MOVE W-PLAZA-3        TO TDFC-BANPLAZA.

           EXEC SQL
               SELECT  COUNT(*)
                 INTO  :W-COUNT :W-NULL
                 FROM  BADTDFC0
                WHERE  TDFC_BANENPRE = :TDFC-BANENPRE
                  AND  TDFC_BAFECCON = :TDFC-BAFECCON
                  AND  TDFC_BANPLAZA = :TDFC-BANPLAZA
           END-EXEC.
           EVALUATE SQLCODE
              WHEN (ZERO)
                 IF W-COUNT EQUAL ZEROS
                    CONTINUE
                 ELSE
                    MOVE 'BAE0395'            TO CAA-COD-ERROR
                    PERFORM 3000-FINAL
                 END-IF
              WHEN (+100)
                 CONTINUE
              WHEN OTHER
                 MOVE 'BADTDFC0'         TO ABC-OBJETO-ERROR
                 PERFORM 9980-ERROR-DB2
           END-EVALUATE.
      *@M029-F
