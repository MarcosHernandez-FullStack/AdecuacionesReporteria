//BLPC3060 PROC                                                         00010001
//**********************************************************************00020000
//* SISTEMA : BG(MODULO DE CUENTAS PERSONALES)                         *00030000
//*                                                                    *00040000
//*** BORRADO INICIAL DE LOS FICHEROS DE SALIDA                      ***00050000
//**********************************************************************00060000
//BGL30609 EXEC  PGM=IDCAMS,COND=(4,LT)                                 00070000
//SYSPRINT DD  SYSOUT=*                                                 00080000
//SYSIN    DD  DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30609),DISP=SHR         00090001
//*                                                                     00100000
//**********************************************************************00110000
//**********  DESCARGA DE LA TABLA DE DE CHEQUES BQDTCHQ  **************00120000
//**********************************************************************00130000
//*************    BMC -------  DESCARGA DE TABLAS DB2     *************00131001
//BGL30608 EXEC PGM=ADUUMAIN,REGION=4M,COND=(4,LT),                     00135101
//         PARM='DTDB,BQCHQUNL&AMB.,NEW,,MSGLEVEL(1)'                   00135201
//STEPLIB  DD DISP=SHR,DSN='BMC.DB2.LOAD'                               00135202
//         DD DISP=SHR,DSN='LDB2DTDB.SDSNEXIT'                          00135203
//         DD DISP=SHR,DSN='LDB2DTDB.SDSNLOAD'                          00135204
//SYSPRINT DD SYSOUT=*                                                  00135703
//UTPRINT  DD SYSOUT=*                                                  00135803
//SYSOUT   DD SYSOUT=*                                                  00135903
//SYSCNTL  DD DUMMY                                                     00136003
//SYSREC   DD DSN=PEB&AMB..BG.WKF.BQDTCHQ,                              00200003
//            DISP=(NEW,CATLG,DELETE),AVGREC=K,                         00210000
//            UNIT=CRUZADO,BLKSIZE=27900,                               00220005
//            SPACE=(CYL,(3000,1000),RLSE),                             00230005
//            RECFM=FB,LRECL=155                                        00240000
//SYSIN    DD DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30608),DISP=SHR          00250004
//**********************************************************************00260000
//**************  SORT DEL ARCHIVO DE CHEQUES   ************************00270000
//*SE SELECCIONAN LOS CHEQUES GEREN Y CERTI Y SE ORDENA POR CUENTA,CHEQ*00280000
//**********************************************************************00290000
//BGL30607 EXEC  PGM=SORT,COND=(0,NE)                                   00300000
//SORTWK01 DD  UNIT=3390,                                               00310000
//             SPACE=(CYL,(60,40))                                      00320000
//SORTWK02 DD  UNIT=3390,                                               00330000
//             SPACE=(CYL,(60,40))                                      00340000
//SORTWK03 DD  UNIT=3390,                                               00350000
//             SPACE=(CYL,(60,40))                                      00360000
//SORTWK04 DD  UNIT=3390,                                               00370000
//             SPACE=(CYL,(60,40))                                      00380000
//SORTWK05 DD  UNIT=3390,                                               00390000
//             SPACE=(CYL,(60,40))                                      00400000
//SORTWK06 DD  UNIT=3390,                                               00410000
//             SPACE=(CYL,(60,40))                                      00420000
//SORTIN   DD  DSN=PEB&AMB..BG.WKF.BQDTCHQ,                             00430000
//             DISP=SHR                                                 00440000
//SORTOUT  DD  DSN=PEB&AMB..BG.WKF.BQDTCHQ.SORT,                        00450000
//             DISP=(NEW,CATLG,CATLG),                                  00460000
//             UNIT=3390,                                               00470000
//             SPACE=(CYL,(60,40),RLSE)                                 00480000
//SYSOUT   DD  SYSOUT=*                                                 00490000
//SYSIN    DD  DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30607),DISP=SHR         00500001
//**********************************************************************00510000
//**********  DESCARGA DE LA TABLA DATOS COMPLEMENTARIOS BQDTDCC  ******00520000
//**********************************************************************00530000
//*************     BMC ------  DESCARGA DE TABLAS DB2     *************00531001
//BGL30606 EXEC PGM=ADUUMAIN,REGION=4M,COND=(4,LT),                     00535101
//         PARM='DTDB,BQDCCUNL&AMB.,NEW,,MSGLEVEL(1)'                   00535201
//STEPLIB  DD DISP=SHR,DSN='BMC.DB2.LOAD'                               00535202
//         DD DISP=SHR,DSN='LDB2DTDB.SDSNEXIT'                          00535203
//         DD DISP=SHR,DSN='LDB2DTDB.SDSNLOAD'                          00535204
//SYSPRINT DD SYSOUT=*                                                  00535703
//UTPRINT  DD SYSOUT=*                                                  00535803
//SYSOUT   DD SYSOUT=*                                                  00535903
//SYSCNTL  DD DUMMY                                                     00536003
//SYSREC   DD DSN=PEB&AMB..BG.WKF.BQDTDCC,                              00600003
//            DISP=(NEW,CATLG,DELETE),AVGREC=K,                         00610000
//            UNIT=SYSDA,BLKSIZE=27720,                                 00620000
//            SPACE=(CYL,(160,40),RLSE),                                00630005
//            RECFM=FB,LRECL=360                                        00640000
//SYSIN    DD DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30606),DISP=SHR          00650004
//**********************************************************************00660000
//**************  SORT DEL ARCHIVO DE DATOS COMPLEMENTARIOS  ***********00670000
//*SE ORDENA POR CUENTA Y CHEQUE                                       *00680000
//**********************************************************************00690000
//BGL30605 EXEC  PGM=SORT,COND=(0,NE)                                   00700000
//SORTWK01 DD  UNIT=3390,                                               00710000
//             SPACE=(CYL,(60,40))                                      00720000
//SORTWK02 DD  UNIT=3390,                                               00730000
//             SPACE=(CYL,(60,40))                                      00740000
//SORTWK03 DD  UNIT=3390,                                               00750000
//             SPACE=(CYL,(60,40))                                      00760000
//SORTWK04 DD  UNIT=3390,                                               00770000
//             SPACE=(CYL,(60,40))                                      00780000
//SORTWK05 DD  UNIT=3390,                                               00790000
//             SPACE=(CYL,(60,40))                                      00800000
//SORTWK06 DD  UNIT=3390,                                               00810000
//             SPACE=(CYL,(60,40))                                      00820000
//SORTIN   DD  DSN=PEB&AMB..BG.WKF.BQDTDCC,                             00830000
//             DISP=SHR                                                 00840000
//SORTOUT  DD  DSN=PEB&AMB..BG.WKF.BQDTDCC.SORT,                        00850000
//             DISP=(NEW,CATLG,CATLG),                                  00860000
//             UNIT=3390,                                               00870000
//             SPACE=(CYL,(160,40),RLSE)                                00880005
//SYSOUT   DD  SYSOUT=*                                                 00890000
//SYSIN    DD  DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30605),DISP=SHR         00900001
//*---------------------------------------------------------------------00910000
//*- CREACION DE SYSTSIN PARA DB2 PRG BG4C3060                          00920000
//*---------------------------------------------------------------------00930000
//S0023S  EXEC PGM=QU3CSTS,PARM=('&AMB,BG4C3060')                       00940000
//E1DQDAE0  DD DSN=PEB&AMB..QGFD.FIX.A000DAE0.X0000,DISP=SHR            00950001
//SYSTSIN   DD DISP=(NEW,PASS),AVGREC=U,UNIT=SYSDA,                     00960000
//             SPACE=(100,(1,1),RLSE),RECFM=FB,LRECL=100                00970000
//IGZSRTCD DD  DUMMY                                                    00980000
//*                                                                     00990000
//**********************************************************************01000000
//****************** EJECUCION DEL PROGRAMA  BG4C3060 ******************01010000
//**********************************************************************01020000
//BGL30604 EXEC  PGM=IKJEFT01,COND=(4,LT),                              01030000
//             REGION=4M,                                               01040000
//             DYNAMNBR=20                                              01050000
//QRLSDB2  DD  SYSOUT=*                                                 01060000
//S1DQ0000 DD  SYSOUT=*                                                 01070000
//SYSPRINT DD  SYSOUT=*                                                 01080000
//SYSOUT   DD  SYSOUT=*                                                 01090000
//SYSABOUT DD  SYSOUT=*                                                 01100000
//SYSDBOUT DD  SYSOUT=*                                                 01110000
//SYSTSPRT DD  SYSOUT=*                                                 01120000
//S1DLINC0 DD  SYSOUT=*                                                 01130000
//SYSIN    DD  DUMMY                                                    01140000
//SYSTSIN  DD  DSN=*.S0023S.SYSTSIN,DISP=(OLD,DELETE,DELETE)            01150000
//TCDF0000 DD  DSN=PEB&AMB..TCFD.VSL.TCDF0001,DISP=SHR                  01160001
//E1DQDAE0 DD  DSN=PEB&AMB..QGFD.FIX.A000DAE0.X0000,DISP=SHR            01170001
//E1DQCHQ0 DD  DSN=PEB&AMB..BG.WKF.BQDTCHQ.SORT,DISP=SHR                01180000
//E1DQDCC0 DD  DSN=PEB&AMB..BG.WKF.BQDTDCC.SORT,DISP=SHR                01190000
//S1DQREF0 DD  DSN=PEB&AMB..BGFD.FIX.BQPDTCHQ.D1&FECHA,                 01200000
//             DISP=(NEW,CATLG,CATLG),                                  01210000
//             UNIT=3390,                                               01220000
//             SPACE=(CYL,(60,40),RLSE),                                01230000
//             LRECL=150,RECFM=FB,                                      01240000
//             BLKSIZE=0                                                01250000
//*                                                                     01260000
//********************************************************************  01270000
//**** SORT DE ARCHIVO POR: CENTRO-CONTAB, DIVISA, TIPO Y CHEQUE     *  01280000
//********************************************************************  01290000
//BGL30603 EXEC  PGM=SORT,COND=(0,NE)                                   01300000
//SORTWK01 DD  UNIT=3390,                                               01310000
//             SPACE=(CYL,(60,40))                                      01320000
//SORTWK02 DD  UNIT=3390,                                               01330000
//             SPACE=(CYL,(60,40))                                      01340000
//SORTWK03 DD  UNIT=3390,                                               01350000
//             SPACE=(CYL,(60,40))                                      01360000
//SORTWK04 DD  UNIT=3390,                                               01370000
//             SPACE=(CYL,(60,40))                                      01380000
//SORTWK05 DD  UNIT=3390,                                               01390000
//             SPACE=(CYL,(60,40))                                      01400000
//SORTWK06 DD  UNIT=3390,                                               01410000
//             SPACE=(CYL,(60,40))                                      01420000
//SORTIN   DD  DSN=PEB&AMB..BGFD.FIX.BQPDTCHQ.D1&FECHA,DISP=SHR         01430000
//SORTOUT  DD  DSN=PEB&AMB..BG.WKF.S1DQREF0.SORT,                       01440000
//             DISP=(NEW,CATLG,CATLG),                                  01450000
//             UNIT=3390,                                               01460000
//             SPACE=(CYL,(60,40),RLSE)                                 01470000
//SYSOUT   DD  SYSOUT=*                                                 01480000
//SYSIN    DD  DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30603),DISP=SHR         01490001
//*---------------------------------------------------------------------01500000
//*- CREACION DE SYSTSIN PARA DB2 PRG BG3C3060                          01510000
//*---------------------------------------------------------------------01520000
//S0022S  EXEC PGM=QU3CSTS,PARM=('&AMB,BG3C3060,&FECHA')                01530000
//E1DQDAE0  DD DSN=PEB&AMB..QGFD.FIX.A000DAE0.X0000,DISP=SHR            01540001
//SYSTSIN   DD DISP=(NEW,PASS),AVGREC=U,UNIT=SYSDA,                     01550000
//             SPACE=(100,(1,1),RLSE),RECFM=FB,LRECL=100                01560000
//IGZSRTCD DD  DUMMY                                                    01570000
//*                                                                     01580000
//**********************************************************************01590000
//***************** EJECUCION DEL PROGRAMA  BG3C3060 *******************01600000
//**********************************************************************01610000
//BGL30602 EXEC  PGM=IKJEFT01,COND=(4,LT),                              01620000
//             REGION=4M,                                               01630000
//             DYNAMNBR=20                                              01640000
//QRLSDB2  DD  SYSOUT=*                                                 01650000
//S1DQ0000 DD  SYSOUT=*                                                 01660000
//SYSPRINT DD  SYSOUT=*                                                 01670000
//SYSOUT   DD  SYSOUT=*                                                 01680000
//SYSABOUT DD  SYSOUT=*                                                 01690000
//SYSDBOUT DD  SYSOUT=*                                                 01700000
//SYSTSPRT DD  SYSOUT=*                                                 01710000
//SYSIN    DD  DUMMY                                                    01720000
//SYSTSIN  DD  DSN=*.S0022S.SYSTSIN,DISP=(OLD,DELETE,DELETE)            01730000
//TCDF0000 DD  DSN=PEB&AMB..TCFD.VSL.TCDF0001,DISP=SHR                  01740001
//E1DQDAE0  DD DSN=PEB&AMB..QGFD.FIX.A000DAE0.X0000,DISP=SHR            01750001
//E1DQREF0 DD  DSN=PEB&AMB..BG.WKF.S1DQREF0.SORT,DISP=SHR               01760000
//BGLSREFV DD  DSN=PEB&AMB..BGFD.FIX.QIBGREF0.D1&FECHA,                 01770000
//             DISP=(NEW,CATLG,CATLG),                                  01780000
//             UNIT=3390,                                               01790000
//             SPACE=(CYL,(60,40),RLSE),                                01800000
//             LRECL=183,RECFM=FB,                                      01810000
//             BLKSIZE=1830                                             01820000
//S1DLINC0 DD  SYSOUT=*                                                 01830000
//*                                                                     01840000
//********************************************************************  01850000
//* BGL30601   : MANDA REPORTE AL SPOOL PARA SER TOMADO POR CTD      *  01860000
//* PROGRAMA   : SORT                                                *  01870000
//* CODIGOS    : 00  PROCESO CORRECTO                                *  01880000
//********************************************************************  01890000
//BGL30601 EXEC  PGM=SORT,COND=(4,LT)                                   01900005
//SORTLIB  DD DSN=SYS1.SORTLIB,DISP=SHR                                 01910000
//SYSOUT   DD SYSOUT=*                                                  01920000
//SORTWK01 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01930000
//SORTWK02 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01940000
//SORTWK03 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01950000
//SORTWK04 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01960000
//SORTWK05 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01970000
//SORTWK06 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01980000
//SORTWK07 DD UNIT=SYSDA,SPACE=(CYL,(60,40))                            01990000
//SORTIN   DD DSN=PEB&AMB..BGFD.FIX.QIBGREF0.D1&FECHA,DISP=SHR          02000000
//SORTOUT  DD SYSOUT=(D,,L001),FCB=H001,DCB=RECFM=FBA                   02010000
//SYSIN    DD DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL30601),DISP=SHR          02020001
//*                                                                     02030000
//********************************************************************  02040000
//**** SORT DE ARCHIVO POR: CENTRO-CONTAB, DIVISA, CORASU Y CHEQUE   *  02050000
//********************************************************************  02060000
//BGL3060A EXEC  PGM=SORT,COND=(0,NE)                                   02070000
//SORTWK01 DD  UNIT=3390,                                               02080000
//             SPACE=(CYL,(60,40))                                      02090000
//SORTWK02 DD  UNIT=3390,                                               02100000
//             SPACE=(CYL,(60,40))                                      02110000
//SORTWK03 DD  UNIT=3390,                                               02120000
//             SPACE=(CYL,(60,40))                                      02130000
//SORTWK04 DD  UNIT=3390,                                               02140000
//             SPACE=(CYL,(60,40))                                      02150000
//SORTWK05 DD  UNIT=3390,                                               02160000
//             SPACE=(CYL,(60,40))                                      02170000
//SORTWK06 DD  UNIT=3390,                                               02180000
//             SPACE=(CYL,(60,40))                                      02190000
//SORTIN   DD  DSN=PEB&AMB..BGFD.FIX.BQPDTCHQ.D1&FECHA,DISP=SHR         02200000
//SORTOUT  DD  DSN=PEB&AMB..BG.WKF.S1DQREF1.SORT,                       02210000
//             DISP=(NEW,CATLG,CATLG),                                  02220000
//             UNIT=3390,                                               02230000
//             SPACE=(CYL,(60,40),RLSE)                                 02240000
//SYSOUT   DD  SYSOUT=*                                                 02250000
//SYSIN    DD  DSN=MBV&AMB..ALTAMIRA.PARMLIB(BGL3060A),DISP=SHR         02260001
//*---------------------------------------------------------------------02270000
//*- CREACION DE SYSTSIN PARA DB2 PRG BG3C3061                          02280000
//*---------------------------------------------------------------------02290000
//S0024S  EXEC PGM=QU3CSTS,PARM=('&AMB,BG3C3061,&FECHA')                02300000
//E1DQDAE0  DD DSN=PEB&AMB..QGFD.FIX.A000DAE0.X0000,DISP=SHR            02310001
//SYSTSIN   DD DISP=(NEW,PASS),AVGREC=U,UNIT=SYSDA,                     02320000
//             SPACE=(100,(1,1),RLSE),RECFM=FB,LRECL=100                02330000
//IGZSRTCD DD  DUMMY                                                    02340000
//*                                                                     02350000
//**********************************************************************02360000
//***************** EJECUCION DEL PROGRAMA  BG3C3061 *******************02370000
//**********************************************************************02380000
//BGL3060B EXEC  PGM=IKJEFT01,COND=(4,LT),                              02390000
//             REGION=4M,                                               02400000
//             DYNAMNBR=20                                              02410000
//QRLSDB2  DD  SYSOUT=*                                                 02420000
//S1DQ0000 DD  SYSOUT=*                                                 02430000
//SYSPRINT DD  SYSOUT=*                                                 02440000
//SYSOUT   DD  SYSOUT=*                                                 02450000
//SYSABOUT DD  SYSOUT=*                                                 02460000
//SYSDBOUT DD  SYSOUT=*                                                 02470000
//SYSTSPRT DD  SYSOUT=*                                                 02480000
//SYSIN    DD  DUMMY                                                    02490000
//SYSTSIN  DD  DSN=*.S0024S.SYSTSIN,DISP=(OLD,DELETE,DELETE)            02500000
//TCDF0000 DD  DSN=PEB&AMB..TCFD.VSL.TCDF0001,DISP=SHR                  02510001
//E1DQDAE0  DD DSN=PEB&AMB..QGFD.FIX.A000DAE0.X0000,DISP=SHR            02520001
//E1DQREF0 DD  DSN=PEB&AMB..BG.WKF.S1DQREF1.SORT,DISP=SHR               02530000
//BGLSCERT DD  DSN=PEB&AMB..BGFD.FIX.BGLSCERT.D1&FECHA,                 02540000
//             DISP=(NEW,CATLG,CATLG),                                  02550000
//             UNIT=3390,                                               02560000
//             SPACE=(CYL,(60,40),RLSE),                                02570000
//             LRECL=133,RECFM=FB,                                      02580000
//             BLKSIZE=0                                                02590000
//S1DLINC0 DD  SYSOUT=*                                                 02600000
//*                                                                     02610000
//**********************************************************************02620000
//* - PASO A CONTROL D -                                                02630000
//**********************************************************************02640000
//BGL3060C EXEC  PGM=ICEGENER,COND=(0,NE)                               02650000
//SYSUT1   DD DSN=PEB&AMB..BGFD.FIX.BGLSCERT.D1&FECHA,DISP=SHR          02660000
//SYSUT2   DD   SYSOUT=D                                                02670000
//SYSPRINT DD   SYSOUT=*                                                02680000
//SYSIN    DD   DUMMY                                                   02690000
