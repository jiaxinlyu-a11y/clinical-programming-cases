/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_adqsadas.sas
  Purpose : Build the ADaM BDS dataset for the ADAS-Cog (11)
            total score (ADQSADAS), then Table 14.4.1: score and
            change from baseline by visit, efficacy population
  Inputs  : ~/qs.xpt (upload to Home first), ~/adsl.sas7bdat
  Outputs : ~/adqsadas.sas7bdat, ~/adqsadas.xpt, ~/adasstat.xpt
  Note    : ADAS-Cog is a cognition test; a HIGHER score means
            MORE impairment, so a positive change is a worsening
------------------------------------------------------------*/

/* Library: run first after every login -------------------- */
libname adam "~";
libname sdtmqs xport "~/qs.xpt";

/* Step 6.1: keep the ADAS-Cog total score records from QS ---- */
/* QS holds many questionnaires; ACTOT is the ADAS-Cog total.    */
data work.qs_act;
  set sdtmqs.qs;
  where qstestcd = "ACTOT";
  keep usubjid qsseq qsstresn qsdtc;
run;

/* Expect 818 rows from 254 subjects */
proc sql;
  select count(*) as n_rows, count(distinct usubjid) as n_subj
  from work.qs_act;
quit;

/* Step 6.2: add the treatment start date from ADSL ----------- */
/* Study day 1 = first dose, so we need TRTSDT for every row.    */
proc sql;
  create table work.act1 as
  select a.usubjid, a.qsseq,
         a.qsstresn as aval,
         input(a.qsdtc, yymmdd10.) as adt format=date9.,
         b.trtsdt
  from work.qs_act as a
       inner join adam.adsl as b
       on a.usubjid = b.usubjid;
quit;

/* Step 6.3: analysis day and analysis visit window ----------- */
/* The raw visit names are not used for analysis. Each record is  */
/* placed in a window by its study day (ADY).                     */
/*   ADY <= 1     Baseline  (target day 1)                        */
/*   ADY 2-84     Week 8    (target day 56)                       */
/*   ADY 85-140   Week 16   (target day 112)                      */
/*   ADY >= 141   Week 24   (target day 168)                      */
data work.act2;
  set work.act1;
  length avisit $8;
  ady = adt - trtsdt + 1;
  if ady <= 1 then do;
    avisit = "Baseline"; avisitn = 0;  awtarget = 1;
  end;
  else if ady <= 84 then do;
    avisit = "Week 8";   avisitn = 8;  awtarget = 56;
  end;
  else if ady <= 140 then do;
    avisit = "Week 16";  avisitn = 16; awtarget = 112;
  end;
  else do;
    avisit = "Week 24";  avisitn = 24; awtarget = 168;
  end;
  awtdiff = abs(ady - awtarget);     /* distance from the target day */
run;

/* Step 6.4: one analysis record per subject and window ------- */
/* Several records can fall in one window. Keep the one closest    */
/* to the target day; on a tie, the later date.                    */
proc sort data=work.act2;
  by usubjid avisitn awtdiff descending adt;
run;

data work.act3;
  set work.act2;
  by usubjid avisitn;
  if first.avisitn;                  /* first row = the closest one */
run;

/* Step 6.5: give every subject all four visits, then LOCF ---- */
/* A subject with no record in a window gets that visit from the  */
/* last earlier value (Last Observation Carried Forward, LOCF).   */
/* First build the full grid: 254 subjects x 4 visits = 1016.     */
data work.visits;
  length avisit $8;
  avisit = "Baseline"; avisitn = 0;  output;
  avisit = "Week 8";   avisitn = 8;  output;
  avisit = "Week 16";  avisitn = 16; output;
  avisit = "Week 24";  avisitn = 24; output;
run;

proc sql;
  create table work.grid as
  select a.studyid, a.usubjid, a.trt01p as trtp, a.trt01pn as trtpn,
         a.ittfl, b.avisit, b.avisitn
  from adam.adsl as a, work.visits as b;      /* every subject x every visit */

  create table work.grid2 as
  select g.*, c.aval, c.ady, c.adt
  from work.grid as g
       left join work.act3 as c
       on g.usubjid = c.usubjid and g.avisitn = c.avisitn;
quit;

proc sort data=work.grid2;
  by usubjid avisitn;
run;

/* Carry the last non-missing value down within each subject */
data work.act4;
  length dtype $4;
  set work.grid2;
  by usubjid;
  retain last_aval last_ady last_adt;
  if first.usubjid then call missing(last_aval, last_ady, last_adt);
  if not missing(aval) then do;
    last_aval = aval;  last_ady = ady;  last_adt = adt;     /* real value: remember it */
  end;
  else if not missing(last_aval) then do;
    aval = last_aval;  ady = last_ady;  adt = last_adt;     /* fill from the last one */
    dtype = "LOCF";
  end;
  drop last_aval last_ady last_adt;
run;

/* Expect LOCF: week 8 = 19, week 16 = 104, week 24 = 99 */
proc freq data=work.act4;
  tables dtype * avisitn / missing norow nocol nopercent;
run;

/* Step 6.6: baseline, change, flags ---------------------------- */
/* BASE = the subject's baseline value, repeated on every row.    */
/* EFFFL = efficacy population: a REAL baseline value and at       */
/* least one REAL (not carried forward) post-baseline value.       */
proc sql;
  create table work.base as
  select usubjid, aval as base
  from work.act4
  where avisitn = 0;

  create table work.eff as
  select usubjid,
         max(avisitn = 0) as has_base,
         max(avisitn > 0) as has_post
  from work.act3
  group by usubjid;

  create table work.act5 as
  select a.*, b.base, c.has_base, c.has_post
  from work.act4 as a
       left join work.base as b on a.usubjid = b.usubjid
       left join work.eff  as c on a.usubjid = c.usubjid;
quit;

/* Step 6.7: final variables, labels, save and export ---------- */
/* First derive the new variables ...                              */
data work.act6;
  set work.act5;
  length paramcd $8 param $40 ablfl anl01fl efffl $1;

  paramcd = "ACTOT";
  param   = "ADAS-Cog(11) Total Score";

  if has_base = 1 and has_post = 1 then efffl = "Y";
  else efffl = "N";

  if avisitn = 0 then ablfl = "Y";          /* baseline record flag */
  else chg = aval - base;                    /* change from baseline */
  anl01fl = "Y";                             /* one analysis record per visit */

  if avisitn = 0 then awtarget = 1;
  else if avisitn = 8 then awtarget = 56;
  else if avisitn = 16 then awtarget = 112;
  else awtarget = 168;
run;

/* ... then put the columns in order, add labels and save.        */
data adam.adqsadas(label="ADAS-Cog Analysis Dataset");   /* dataset label */
  retain studyid usubjid trtp trtpn ittfl efffl paramcd param
         avisit avisitn adt ady aval base chg ablfl anl01fl dtype awtarget;
  set work.act6;
  keep   studyid usubjid trtp trtpn ittfl efffl paramcd param
         avisit avisitn adt ady aval base chg ablfl anl01fl dtype awtarget;
  format adt date9.;
  label trtp     = "Planned Treatment"
        trtpn    = "Planned Treatment (N)"
        ittfl    = "Intent-To-Treat Population Flag"
        efffl    = "Efficacy Population Flag"
        paramcd  = "Parameter Code"
        param    = "Parameter"
        avisit   = "Analysis Visit"
        avisitn  = "Analysis Visit (N)"
        adt      = "Analysis Date"
        ady      = "Analysis Relative Day"
        aval     = "Analysis Value"
        base     = "Baseline Value"
        chg      = "Change from Baseline"
        ablfl    = "Baseline Record Flag"
        anl01fl  = "Analysis Flag 01"
        dtype    = "Derivation Type"
        awtarget = "Analysis Window Target Day";
run;

/* Expect 1016 rows (254 x 4); efficacy flag Y at baseline: 235 */
proc contents data=adam.adqsadas varnum;
run;

proc freq data=adam.adqsadas;
  where avisitn = 0;
  tables efffl;
run;

/* Transport copy for the R check */
libname xqs xport "~/adqsadas.xpt";
data xqs.adqsadas(label="ADAS-Cog Analysis Dataset");   /* keep the label in the xpt */
  set adam.adqsadas;
run;

/* Step 6.8: N for the column headers ---------------------------- */
proc sql noprint;
  select count(*) into :e0  trimmed from adam.adqsadas where avisitn = 0 and efffl = "Y" and trtpn = 0;
  select count(*) into :e54 trimmed from adam.adqsadas where avisitn = 0 and efffl = "Y" and trtpn = 54;
  select count(*) into :e81 trimmed from adam.adqsadas where avisitn = 0 and efffl = "Y" and trtpn = 81;
quit;

/* Expect: 79 82 74 */
%put NOTE: efficacy N = &e0 &e54 &e81;

/* Step 6.9: statistics per arm and visit ------------------------- */
/* n=, mean=, std= give the value of AVAL first, then CHG.          */
proc means data=adam.adqsadas(where=(efffl = "Y")) nway noprint;
  class trtpn avisitn;
  var aval chg;
  output out=work.st n=an cn mean=am cm std=asd csd;
run;

/* Save the statistics so R can compare them */
libname xst xport "~/adasstat.xpt";
data xst.adasstat;
  set work.st(keep=trtpn avisitn an am asd cn cm csd);
run;

/* Step 6.10: text rows, one block per visit ---------------------- */
data work.t_rows;
  set work.st;
  length visit $10 label $34 txt $24;
  if avisitn = 0 then visit = "Baseline";
  else visit = "Week " || strip(put(avisitn, 2.));
  ord1 = avisitn;

  ord2 = 1; label = "n";
  txt = strip(put(an, 3.));
  output;

  ord2 = 2; label = "Mean (SD)";
  txt = strip(put(am, 5.1)) || " (" || strip(put(asd, 5.2)) || ")";
  output;

  if avisitn > 0 then do;                 /* baseline has no change */
    ord2 = 3; label = "Change from baseline, mean (SD)";
    txt = strip(put(cm, 5.1)) || " (" || strip(put(csd, 5.2)) || ")";
    output;
  end;
  keep trtpn ord1 ord2 visit label txt;
run;

proc sort data=work.t_rows;
  by ord1 ord2 visit label trtpn;
run;

/* One column per arm: c0, c54, c81 */
proc transpose data=work.t_rows out=work.t_wide(drop=_name_) prefix=c;
  by ord1 ord2 visit label;
  id trtpn;
  var txt;
run;

/* Expect Baseline mean (SD): 24.1 (12.19)  24.8 (13.43)  21.3 (11.74) */
/* Expect Week 24 change:      2.5 (5.80)    1.9 (5.61)    1.5 (4.26)  */
proc print data=work.t_wide;
run;

/* Step 6.11: final table ------------------------------------------ */
title1 "Table 14.4.1 ADAS-Cog (11) Total Score: Value and Change from Baseline by Visit";
title2 "(Efficacy Population, Last Observation Carried Forward)";
footnote1 "ADAS-Cog (11): a higher score means more impairment, so a positive change is a worsening.";
footnote2 "Efficacy population: a baseline value and at least one post-baseline value. Planned treatment arm.";
footnote3 "Visit windows by study day: 2-84 week 8, 85-140 week 16, 141 and later week 24. A visit with no value is filled with the last earlier value.";

proc report data=work.t_wide nowd split="|" missing;
  /* visit comes before ord2, so a repeated visit name is shown once */
  column ord1 visit ord2 label c0 c54 c81;
  define ord1  / order noprint;
  define ord2  / order noprint;
  define visit / order "Visit";
  define label / display "Statistic";
  define c0    / display "Placebo|(N=&e0)";
  define c54   / display "Xanomeline|Low Dose|(N=&e54)";
  define c81   / display "Xanomeline|High Dose|(N=&e81)";
run;

title;
footnote;
