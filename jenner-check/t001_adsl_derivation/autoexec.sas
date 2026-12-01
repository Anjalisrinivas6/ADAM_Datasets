/* cap input rows for the captured run */
options obs=100;

/* Mock SDTM inputs (6 subjects) so ADSL.sas can run as written. */
libname sdtm ".";
libname adam ".";

data sdtm.dm;
  length studyid siteid $25 usubjid subjid $50 ageu armcd actarmcd $20 sex $1 race ethnic $100
         arm actarm $200 rfxstdtc rfxendtc rfstdtc rfendtc rfpendtc rficdtc dthdtc dthfl dmdtc $30;
  input studyid $ siteid $ usubjid $ subjid $ age ageu $ sex $ race & $40. ethnic & $30.
        armcd $ arm & $20. actarmcd $ actarm & $20. rfxstdtc $ rfxendtc $ rfstdtc $ rfendtc $
        rfpendtc $ rficdtc $ dthdtc $ dthfl $ dmdtc $ dmdy;
  datalines;
S01 101 S01-001 001 34 YEARS F WHITE  Not Hispanic or Latino  A Drug A  A Drug A  2023-01-10T08:30:00 2023-03-10 2023-01-10 2023-03-10 2023-04-10 2022-12-20 . N 2023-01-05 -5
S01 101 S01-002 002 52 YEARS M ASIAN  Not Hispanic or Latino  B Drug B  B Drug B  2023-01-12T09:00:00 2023-03-12 2023-01-12 2023-03-12 2023-04-12 2022-12-22 . N 2023-01-07 -5
S01 102 S01-003 003 67 YEARS F WHITE  Unknown  C Drug C  C Drug C  2023-02-01T10:15:00 2023-04-01 2023-02-01 2023-04-01 2023-05-01 2023-01-15 2023-03-20 Y 2023-01-28 -4
S01 102 S01-004 004 45 YEARS M ASIAN  Hispanic or Latino  A Drug A  A Drug A  2023-02-03T07:45:00 2023-04-03 2023-02-03 2023-04-03 2023-05-03 2023-01-17 . N 2023-01-30 -4
S01 103 S01-005 005 58 YEARS F WHITE  Not Hispanic or Latino  B Drug B  B Drug B  2023-02-10T11:00:00 2023-04-10 2023-02-10 2023-04-10 2023-05-10 2023-01-25 . N 2023-02-05 -5
S01 103 S01-006 006 29 YEARS M WHITE  Unknown  SCRNFAIL Screen Failure  SCRNFAIL Screen Failure  2023-02-15T12:00:00 2023-04-15 2023-02-15 2023-04-15 2023-05-15 2023-02-01 . N 2023-02-10 -5
;
run;

data sdtm.suppdm;
  length usubjid $50 qnam $8 qval $40;
  input usubjid $ qnam $ qval & $30.;
  datalines;
S01-002 RACOTH Other Asian
S01-005 RACOTH Middle Eastern
;
run;

data sdtm.ds1;
  length usubjid $50 dscat epoch dsdecod dsterm $40 dsstdtc $20;
  input usubjid $ dscat & $25. epoch & $15. dsdecod & $15. dsterm & $15. dsstdtc $ dsstdy;
  datalines;
S01-001 DISPOSITION EVENT  TREATMENT  COMPLETED  COMPLETED  2023-03-10 60
S01-001 DISPOSITION EVENT  FOLLOW-UP  COMPLETED  COMPLETED  2023-04-10 91
S01-001 PROTOCOL MILESTONE  SCREENING  RANDOMIZED  RANDOMIZED  2023-01-10 1
S01-002 DISPOSITION EVENT  TREATMENT  COMPLETED  COMPLETED  2023-03-12 60
S01-002 PROTOCOL MILESTONE  SCREENING  RANDOMIZED  RANDOMIZED  2023-01-12 1
S01-003 DISPOSITION EVENT  TREATMENT  DEATH  DEATH  2023-03-20 48
S01-004 DISPOSITION EVENT  TREATMENT  COMPLETED  COMPLETED  2023-04-03 60
S01-004 PROTOCOL MILESTONE  SCREENING  RANDOMIZED  RANDOMIZED  2023-02-03 1
S01-005 DISPOSITION EVENT  TREATMENT  COMPLETED  COMPLETED  2023-04-10 60
;
run;

data sdtm.ds;
  set sdtm.ds1;
run;

data sdtm.vs;
  length usubjid $50 vsblfl $1 vstestcd $8;
  input usubjid $ vsblfl $ vstestcd $ vsstresn;
  datalines;
S01-001 Y HEIGHT 1.68
S01-001 Y WEIGHT 64
S01-001 Y SYS_BP 118
S01-001 Y DIA_BP 76
S01-001 Y RESP_RATE 16
S01-001 Y HEART_RATE 70
S01-001 Y TEMPERATURE 36.6
S01-002 Y HEIGHT 1.80
S01-002 Y WEIGHT 82
S01-002 Y SYS_BP 126
S01-002 Y DIA_BP 82
S01-002 Y RESP_RATE 14
S01-002 Y HEART_RATE 66
S01-002 Y TEMPERATURE 36.8
S01-003 Y HEIGHT 1.60
S01-003 Y WEIGHT 70
S01-003 Y SYS_BP 138
S01-003 Y DIA_BP 88
S01-003 Y RESP_RATE 18
S01-003 Y HEART_RATE 78
S01-003 Y TEMPERATURE 36.5
S01-004 Y HEIGHT 1.75
S01-004 Y WEIGHT 77
S01-004 Y SYS_BP 122
S01-004 Y DIA_BP 80
S01-004 Y RESP_RATE 15
S01-004 Y HEART_RATE 72
S01-004 Y TEMPERATURE 36.7
S01-005 Y HEIGHT 1.65
S01-005 Y WEIGHT 68
S01-005 Y SYS_BP 130
S01-005 Y DIA_BP 84
S01-005 Y RESP_RATE 16
S01-005 Y HEART_RATE 74
S01-005 Y TEMPERATURE 36.6
;
run;

data sdtm.mh;
  length usubjid $50 mhcat mhoccur $20;
  input usubjid $ mhcat $ mhoccur $;
  datalines;
S01-001 CANCER Y
S01-002 CANCER N
S01-003 CANCER Y
;
run;

data sdtm.ex;
  length usubjid $50 exstdtc $20;
  input usubjid $ exstdtc $ exstdy;
  datalines;
S01-001 2023-01-10 1
S01-001 2023-03-28 78
S01-002 2023-01-12 1
S01-003 2023-02-01 1
S01-004 2023-02-03 1
S01-004 2023-04-25 82
S01-005 2023-02-10 1
;
run;
