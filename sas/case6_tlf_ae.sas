/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_tlf_ae.sas
  Purpose : Table 14.3.1 Overview of Treatment-Emergent
            Adverse Events (Safety Population)
  Inputs  : ~/adsl.sas7bdat, ~/adae.sas7bdat
------------------------------------------------------------*/

/* Library: run first after every login -------------------- */
libname adam "~";

/* Step 5.4.1: number of subjects with TEAE by actual arm -- */
proc sql;
  /* Denominator: subjects in the safety population per actual arm */
  create table work.bign as
  select trt01an as trtan, count(*) as bign
  from adam.adsl
  where saffl = "Y"
  group by trt01an;

  /* Numerator: subjects with at least one TEAE of each kind */
  create table work.ae_cnt as
  select trtan,
         count(distinct usubjid) as n_any,
         count(distinct case when aeser = "Y"      then usubjid end) as n_ser,
         count(distinct case when aesev = "SEVERE" then usubjid end) as n_sev,
         count(distinct case when aerel in ("POSSIBLE", "PROBABLE")
                             then usubjid end) as n_rel
  from adam.adae
  where trtemfl = "Y" and saffl = "Y"
  group by trtan;

  /* Put numerator and denominator side by side */
  create table work.ae_sum as
  select a.trtan, b.bign, a.n_any, a.n_ser, a.n_sev, a.n_rel
  from work.ae_cnt as a
       left join work.bign as b
       on a.trtan = b.trtan
  order by a.trtan;
quit;

/* Expect: 0: 86 65 0 5 43 / 54: 96 84 2 16 77 / 81: 72 69 1 8 65 */
proc print data=work.ae_sum;
run;

/* Step 5.4.2: "n (%)" text, one column per arm, final table */
data work.ae_rows;
  set work.ae_sum;
  length stat $60 value $20;
  ord = 1; stat = "Subjects with any TEAE";
  value = strip(put(n_any, 3.)) || " (" || strip(put(n_any / bign * 100, 5.1)) || "%)"; output;
  ord = 2; stat = "Subjects with any serious TEAE";
  value = strip(put(n_ser, 3.)) || " (" || strip(put(n_ser / bign * 100, 5.1)) || "%)"; output;
  ord = 3; stat = "Subjects with any severe TEAE";
  value = strip(put(n_sev, 3.)) || " (" || strip(put(n_sev / bign * 100, 5.1)) || "%)"; output;
  ord = 4; stat = "Subjects with any drug-related TEAE";
  value = strip(put(n_rel, 3.)) || " (" || strip(put(n_rel / bign * 100, 5.1)) || "%)"; output;
  keep trtan ord stat value;
run;

proc sort data=work.ae_rows;
  by ord stat trtan;
run;

proc transpose data=work.ae_rows out=work.ae_wide(drop=_name_) prefix=trt;
  by ord stat;
  id trtan;
  var value;
run;

title "Table 14.3.1 Overview of Treatment-Emergent Adverse Events (Safety Population)";

proc report data=work.ae_wide nowd split="|";
  column ord stat trt0 trt54 trt81;
  define ord   / order noprint;
  define stat  / display "";
  define trt0  / display "Placebo|(N=86)";
  define trt54 / display "Xanomeline|Low Dose|(N=96)";
  define trt81 / display "Xanomeline|High Dose|(N=72)";
run;

title;
