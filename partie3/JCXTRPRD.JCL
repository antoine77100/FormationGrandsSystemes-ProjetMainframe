//JOBFACT  JOB (ACCT),'GEN FACTURES',
//         CLASS=A,MSGCLASS=H,MSGLEVEL=(1,1),NOTIFY=&SYSUID
//*-----------------------------------------------------------
//* ETAPE 1 : EXTRACTION DES COMMANDES (EXTRPROD)
//*-----------------------------------------------------------
//STEP1    EXEC PGM=EXTRPROD
//STEPLIB  DD  DISP=SHR,DSN=API8.LOADLIB     <-- lib où est le pgm
//SYSOUT   DD  SYSOUT=*
//SYSPRINT DD  SYSOUT=*
//SYSUDUMP DD  SYSOUT=*
//*
//EXTRACT  DD  DSN=PROJET.EXTRACT.DATA,       <-- fichier export
//             DISP=(NEW,CATLG,DELETE),
//             UNIT=SYSDA,
//             SPACE=(CYL,(1,1),RLSE),
//             DCB=(RECFM=FB,LRECL=200,BLKSIZE=0)
//SYSIN    DD  DUMMY                          <-- pas de param ici
//*-----------------------------------------------------------
//* ETAPE 2 : GENERATION DES FACTURES (GENFACT)
//*-----------------------------------------------------------
//STEP2    EXEC PGM=GENFACT
//STEPLIB  DD  DISP=SHR,DSN=API8.LOADLIB
//SYSOUT   DD  SYSOUT=*
//SYSPRINT DD  SYSOUT=*
//SYSUDUMP DD  SYSOUT=*
//*
//EXTRACT  DD  DSN=PROJET.EXTRACT.DATA,       <-- réutilisation
//             DISP=SHR
//FACTURE  DD  DSN=PROJET.FACTURES.DATA,      <-- fichier facture
//             DISP=(NEW,CATLG,DELETE),
//             UNIT=SYSDA,
//             SPACE=(CYL,(1,1),RLSE),
//             DCB=(RECFM=FB,LRECL=132,BLKSIZE=0)
//SYSIN    DD  *
TAX=20.0
/*
//