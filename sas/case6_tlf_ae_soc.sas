/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_tlf_ae_soc.sas
  Purpose : Table 14.3.2 Treatment-Emergent Adverse Events by
            System Organ Class and Preferred Term (Safety Population)
  Inputs  : ~/adsl.sas7bdat, ~/adae.sas7bdat (with TRTEMFL)
  Outputs : the report, and ~/ae_soc.xpt (counts for the R check)
------------------------------------------------------------*/

/* Library: run first after every login -------------------- */
libname adam "~";

/* Step 5.6.1: safety population size per ACTUAL arm ---------- */
/* These are the denominators AND the N in the column headers,  */
/* so nothing is typed by hand.                                 */
proc sql noprint;
  select count(*) into :b0  trimmed from adam.adsl where saffl = "Y" and trt01an = 0;
  select count(*) into :b54 trimmed from adam.adsl where saffl = "Y" and trt01an = 54;
  select count(*) into :b81 trimmed from adam.adsl where saffl = "Y" and trt01an = 81;
quit;

/* Expect: 86 96 72 */
%put NOTE: safety N = &b0 &b54 &b81;

/* Step 5.6.2: keep treatment-emergent AEs of the safety population */
data work.teae;
  set adam.adae;
  where trtemfl = "Y" and saffl = "Y";
run;

/* Step 5.6.3: count SUBJECTS (not events) at three levels ---- */
/* lvl 0 = any TEAE, lvl 1 = by system organ class (SOC),       */
/* lvl 2 = by SOC and preferred term (PT)                       */
proc sql;
  create table work.c0 as
  select trtan, 0 as lvl,
         "Subjects with any TEAE" as soc length=100,
         " "                      as pt  length=60,
         count(distinct usubjid)  as n
  from work.teae
  group by trtan;

  create table work.c1 as
  select trtan, 1 as lvl,
         aebodsys as soc length=100,
         " "      as pt  length=60,
         count(distinct usubjid) as n
  from work.teae
  group by trtan, aebodsys;

  create table work.c2 as
  select trtan, 2 as lvl,
         aebodsys as soc length=100,
         aedecod  as pt  length=60,
         count(distinct usubjid) as n
  from work.teae
  group by trtan, aebodsys, aedecod;
quit;

/* Stack the three tables (set with several tables = stack rows) */
data work.cnt_all;
  set work.c0 work.c1 work.c2;
  length soc1 $100;
  if lvl = 0 then soc1 = " ";      /* blank sorts first: "any TEAE" row on top */
  else soc1 = soc;
run;

proc sort data=work.cnt_all;
  by soc1 lvl soc pt trtan;
run;

/* One column per actual arm: n0, n54, n81 */
proc transpose data=work.cnt_all out=work.cnt_wide(drop=_name_) prefix=n;
  by soc1 lvl soc pt;
  id trtan;
  var n;
run;

/* Expect 254 rows: lvl 0 = 1, lvl 1 = 23, lvl 2 = 230 */
proc freq data=work.cnt_wide;
  tables lvl;
run;

/* Step 5.6.4: "n (%)" text. A class with no subjects in one arm */
/* has a missing count after transpose, so it is set to 0 first. */
data work.soc_rows;
  set work.cnt_wide;
  length label $110 c0 c54 c81 $20;
  array nn {3} n0 n54 n81;
  array cc {3} c0 c54 c81;
  array bb {3} _temporary_ (&b0 &b54 &b81);

  do i = 1 to 3;
    if missing(nn{i}) then nn{i} = 0;
    cc{i} = strip(put(nn{i}, 3.)) || " (" || strip(put(nn{i} / bb{i} * 100, 5.1)) || "%)";
  end;

  if lvl = 2 then label = "   " || strip(pt);   /* indent preferred terms */
  else label = strip(soc);
  drop i;
run;

/* Expect first row: Subjects with any TEAE  65 (75.6%) 84 (87.5%) 69 (95.8%) */
/* Expect second row: CARDIAC DISORDERS      12 (14.0%) 14 (14.6%) 14 (19.4%) */
proc print data=work.soc_rows(obs=3);
  var label c0 c54 c81;
run;

/* Step 5.6.5: export the counts so R can compare them ------ */
libname xout xport "~/ae_soc.xpt";
data xout.aesoc;
  set work.soc_rows(keep=soc1 lvl soc pt n0 n54 n81);
run;

/* Step 5.6.6: final table ----------------------------------- */
title1 "Table 14.3.2 Treatment-Emergent Adverse Events by System Organ Class and Preferred Term";
title2 "(Safety Population)";
footnote1 "TEAE = adverse event that started on or after the first dose date.";
footnote2 "Subjects are counted once per row. Percentages use the safety population N of each actual treatment arm.";
footnote3 "System organ classes and preferred terms are sorted alphabetically.";

/* missing: keep rows whose order variables are blank (the "any TEAE" and SOC rows have a blank pt) */
proc report data=work.soc_rows nowd split="|" missing;
  column soc1 lvl pt label c0 c54 c81;
  define soc1  / order noprint;
  define lvl   / order noprint;
  define pt    / order noprint;
  define label / display "System Organ Class|   Preferred Term" style(column)={asis=on};
  define c0    / display "Placebo|(N=&b0)";
  define c54   / display "Xanomeline|Low Dose|(N=&b54)";
  define c81   / display "Xanomeline|High Dose|(N=&b81)";
run;

title;
footnote;
