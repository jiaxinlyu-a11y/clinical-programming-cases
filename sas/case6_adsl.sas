/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_adsl.sas
  Purpose : Build ADaM ADSL (subject-level analysis dataset)
            from SDTM domains
  Data    : PHUSE public CDISC pilot SDTM (.xpt), uploaded to
            SAS OnDemand home folder
------------------------------------------------------------*/

/* Step 2.1: read SDTM DM ---------------------------------- */

/* Point a library at the transport file */
libname sdtm xport "~/dm.xpt";

/* Copy it into the WORK library as a normal SAS dataset */
data work.dm;
  set sdtm.dm;
run;

/* Show the first 3 rows of a few key columns */
proc print data=work.dm(obs=3);
  var usubjid age sex arm actarm rfstdtc;
run;

/* Step 2.2: keep randomized subjects only ----------------- */
data work.adsl;
  set work.dm;
  where arm ne "Screen Failure";   /* drop screen failures */
run;

/* Count subjects per planned arm (expect 86 / 84 / 84 = 254) */
proc freq data=work.adsl;
  tables arm;
run;

/* Step 2.3: planned and actual treatment variables -------- */
/* Dose codes 0 / 54 / 81 mg are set from the ARM text       */
/* (Placebo / Low Dose = 54 mg / High Dose = 81 mg)          */
data work.adsl;
  set work.adsl;
  length trt01p trt01a $40;

  /* Planned treatment: copy ARM, add a numeric code for ordering */
  trt01p = arm;
  select (arm);
    when ("Placebo")              trt01pn = 0;
    when ("Xanomeline Low Dose")  trt01pn = 54;
    when ("Xanomeline High Dose") trt01pn = 81;
    otherwise;
  end;

  /* Actual treatment: same idea, based on ACTARM */
  trt01a = actarm;
  select (actarm);
    when ("Placebo")              trt01an = 0;
    when ("Xanomeline Low Dose")  trt01an = 54;
    when ("Xanomeline High Dose") trt01an = 81;
    otherwise;
  end;
run;

/* Compare planned vs actual treatment */
/* Result: 12 subjects planned 81 mg actually received 54 mg */
proc freq data=work.adsl;
  tables trt01pn * trt01an / norow nocol nopercent;
run;

/* Step 2.3.1: first and last dose dates from EX ----------- */
/* EX has one row per dosing record (591 rows, 254 subjects). */
/* First dose = earliest start date, last dose = latest end   */
/* date. min() and max() in SQL skip missing values.          */
libname sdtmex xport "~/ex.xpt";      /* upload ex.xpt to Home first */

proc sql;
  create table work.ex_dates as
  select usubjid,
         min(input(exstdtc, yymmdd10.)) as ex_start format=date9.,
         max(input(exendtc, yymmdd10.)) as ex_end   format=date9.
  from sdtmex.ex
  group by usubjid;

  /* Attach the dates to ADSL; keep every ADSL subject.        */
  /* New table name: SQL cannot overwrite a table it is reading */
  create table work.adsl_ex as
  select a.*, b.ex_start, b.ex_end
  from work.adsl as a
       left join work.ex_dates as b
       on a.usubjid = b.usubjid;
quit;

/* Step 2.4: treatment dates and safety flag --------------- */
/* Result: SAFFL = Y for all 254; TRTDURD missing for 2      */
/* subjects with no last-dose date (no end date in EX)       */
data work.adsl;
  set work.adsl_ex;

  /* Treatment dates come from EX (derived in Step 2.3.1) */
  trtsdt = ex_start;
  trtedt = ex_end;
  format trtsdt trtedt date9.;

  /* Days on treatment, counting both first and last day */
  if not missing(trtsdt) and not missing(trtedt) then
    trtdurd = trtedt - trtsdt + 1;

  /* Safety population: took at least one dose */
  length saffl $1;
  if not missing(trtsdt) then saffl = "Y";
  else saffl = "N";
run;

/* Cross-check against the DM reference dates (RFXSTDTC / RFXENDTC) */
/* Expect 0 differences. Missing equals missing in SAS comparisons.  */
proc sql;
  select count(*) as n_date_diff
  from work.adsl
  where input(rfxstdtc, yymmdd10.) ne trtsdt
     or input(rfxendtc, yymmdd10.) ne trtedt;
quit;

proc print data=work.adsl(obs=3);
  var usubjid rfxstdtc trtsdt trtedt trtdurd saffl;
run;

proc freq data=work.adsl;
  tables saffl;
run;

proc means data=work.adsl n nmiss min median max;
  var trtdurd;
run;

/* Step 2.5: age group and ITT flag ------------------------ */
/* ITTFL = Y when the subject has a planned treatment (ARM), */
/* i.e. was randomized. Cross-checked against DS in Step 2.8 */
data work.adsl;
  set work.adsl;
  length agegr1 $5 ittfl $1;

  /* Age groups used in the CDISC pilot ADSL */
  if not missing(age) then do;
    if age < 65 then do;
      agegr1 = "<65";   agegr1n = 1;
    end;
    else if age <= 80 then do;
      agegr1 = "65-80"; agegr1n = 2;
    end;
    else do;
      agegr1 = ">80";   agegr1n = 3;
    end;
  end;

  /* ITT population: everyone randomized (screen failures already removed) */
  if not missing(trt01p) then ittfl = "Y";
  else ittfl = "N";
run;

/* Age groups by planned treatment (expect 33 / 144 / 77) */
proc freq data=work.adsl;
  tables agegr1n * trt01pn / norow nocol nopercent;
run;

/* Step 2.6: keep, label and save ADSL --------------------- */
/* Output: ~/adsl.sas7bdat (SAS) and ~/adsl.xpt (for R)      */
libname adam "~";                     /* permanent library: your home folder */

data adam.adsl;
  retain studyid usubjid subjid siteid
         age ageu agegr1 agegr1n sex race ethnic
         arm actarm trt01p trt01pn trt01a trt01an
         trtsdt trtedt trtdurd ittfl saffl;   /* column order */
  set work.adsl;
  keep   studyid usubjid subjid siteid
         age ageu agegr1 agegr1n sex race ethnic
         arm actarm trt01p trt01pn trt01a trt01an
         trtsdt trtedt trtdurd ittfl saffl;
  label  trt01p  = "Planned Treatment for Period 01"
         trt01pn = "Planned Treatment for Period 01 (N)"
         trt01a  = "Actual Treatment for Period 01"
         trt01an = "Actual Treatment for Period 01 (N)"
         trtsdt  = "Date of First Exposure to Treatment"
         trtedt  = "Date of Last Exposure to Treatment"
         trtdurd = "Total Treatment Duration (Days)"
         agegr1  = "Pooled Age Group 1"
         agegr1n = "Pooled Age Group 1 (N)"
         ittfl   = "Intent-To-Treat Population Flag"
         saffl   = "Safety Population Flag";
run;

/* Also save a transport copy for the R check */
libname xout xport "~/adsl.xpt";
data xout.adsl;
  set adam.adsl;
run;

/* Check the final structure (expect 254 obs, 22 variables) */
proc contents data=adam.adsl varnum;
run;

/* Step 2.7: completion status from DS -------------------- */
/* After a new login, re-point the libraries first          */
libname adam "~";
libname xout xport "~/adsl.xpt";
libname sdtmds xport "~/ds.xpt";      /* upload ds.xpt to Home first */

/* One disposition record per subject */
data work.ds_disp;
  set sdtmds.ds;
  where dscat = "DISPOSITION EVENT";
  keep usubjid dsdecod;
run;

/* Both tables must be sorted by the key before merging */
proc sort data=work.ds_disp;               by usubjid; run;
proc sort data=adam.adsl out=work.adsl_s;  by usubjid; run;

/* Add EOSSTT and DCSREAS to ADSL */
data adam.adsl;
  merge work.adsl_s(in=inadsl) work.ds_disp;
  by usubjid;
  if inadsl;                                /* keep ADSL subjects only */
  length eosstt $12 dcsreas $40;
  if dsdecod = "COMPLETED" then eosstt = "COMPLETED";
  else if not missing(dsdecod) then do;
    eosstt  = "DISCONTINUED";
    dcsreas = dsdecod;
  end;
  label eosstt  = "End of Study Status"
        dcsreas = "Reason for Discontinuation from Study";
  drop dsdecod;
run;

/* Expect COMPLETED 58 / 25 / 27 and DISCONTINUED 28 / 59 / 57 */
proc freq data=adam.adsl;
  tables eosstt * trt01pn dcsreas * trt01pn / norow nocol nopercent;
run;

/* Refresh the transport copy (24 variables).                 */
/* label= sets the dataset label, which Pinnacle 21 checks     */
/* (rule AD0320: ADSL label must be the standard one).         */
data xout.adsl(label="Subject-Level Analysis Dataset");
  set adam.adsl;
run;

/* Step 2.8: cross-check the ITT flag against DS ---------- */
/* This DS has no "RANDOMIZED" record, so ITTFL cannot be     */
/* derived from it. Instead, check that two independent       */
/* sources agree on who was randomized:                       */
/*   DM: ARM is not "Screen Failure"                          */
/*   DS: disposition is not "SCREEN FAILURE"                  */
libname sdtm xport "~/dm.xpt";

proc sql;
  create table work.itt_chk as
  select a.usubjid,
         case when a.arm ne "Screen Failure" then "Y" else "N" end as dm_rand,
         case when b.dsdecod = "SCREEN FAILURE" then "N"
              when missing(b.dsdecod)           then "?"   /* no DS record */
              else "Y" end as ds_rand
  from sdtm.dm as a
       left join work.ds_disp as b
       on a.usubjid = b.usubjid;
quit;

/* Expect: Y/Y = 254, N/N = 52, and nothing in any other cell */
proc freq data=work.itt_chk;
  tables dm_rand * ds_rand / missing norow nocol nopercent;
run;
