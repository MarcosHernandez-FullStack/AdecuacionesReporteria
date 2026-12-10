      ******************************************************************00010003
      *                           BQECPDT                              *00020004
      *   COPY DEL ARCHIVO DE LA PENDIENTE DE CHEQUES                  *00030004
      *   LONGITUD REGISTRO = 150                                      *00040004
      ******************************************************************00050003
       01  BQECPDT.                                                     00060004
           02  PDT-ENTIDAD           PIC X(04).                         00071007
           02  PDT-CENTRO            PIC X(04).                         00080004
           02  PDT-CUENTA            PIC X(10).                         00090004
           02  PDT-CHEQUE            PIC 9(09).                         00100004
           02  PDT-DIVISA            PIC X(04).                         00110004
           02  PDT-TIPO              PIC X(02).                         00120004
           02  PDT-CENTRO-CONTAB     PIC X(04).                         00130004
           02  PDT-PRODUCTO          PIC X(02).                         00140004
           02  PDT-SUBPRODU          PIC X(04).                         00150004
           02  PDT-CORASU            PIC X(03).                         00160004
           02  PDT-IMPORTE-PAG       PIC S9(13)V9(2) COMP-3.            00170004
           02  PDT-NOMBRE            PIC X(40).                         00180004
           02  PDT-FHA-CONTA-PAGO    PIC X(10).                         00190004
           02  PDT-CLASE-CHEQUE      PIC X(01).                         00200004
           02  PDT-ESTADO-CHEQUE     PIC X(01).                         00210004
           02  PDT-ESTADO-ANTERI     PIC X(01).                         00220004
           02  PDT-OFICINA-PAGO      PIC X(04).                         00230004
           02  PDT-USERID-CHE        PIC X(08).                         00240005
           02  PDT-ESPERA.                                              00250004
               03 PDT-ENTIDAD-ESPERA PIC X(04).                         00260004
               03 PDT-CENTRO-ESPERA  PIC X(04).                         00270004
               03 PDT-CUENTA-ESPERA  PIC X(10).                         00280004
           02  FILLER                PIC X(13).                         00290006
