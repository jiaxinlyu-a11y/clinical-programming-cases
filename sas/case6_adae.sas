/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_adae.sas
  Purpose : Build ADaM ADAE (adverse events analysis dataset)
            from SDTM AE plus ADSL
  Inputs  : ~/ae.xpt (SDTM), ~/adsl.sas7bdat (from case6_adsl.sas)
------------------------------------------------------------*/

/* Libraries: run these first after every login ------------ */
libname adam "~";                   /* home folder: adsl.sas7bdat lives here */
libname sdtmae xport "~/ae.xpt";    /* SDTM AE (upload ae.xpt first) */

/* Step 4.1: read SDTM AE ---------------------------------- */
data work.ae;
  set sdtmae.ae;
run;

/* Expect 1191 rows (one per adverse event) */
proc print data=work.ae(obs=3);
  var usubjid aeterm aedecod aebodsys aesev aeser aerel aestdtc;
run;

/* How many events by severity and seriousness */
proc freq data=work.ae;
  tables aesev aeser;
run;

/* Step 4.2: bring treatment info from ADSL ---------------- */
/* Safety analysis uses ACTUAL treatment: TRT01A -> TRTA    */
data work.adsl_keep;
  set adam.adsl;
  keep usubjid trt01a trt01an trtsdt trtedt saffl;
  rename trt01a = trta  trt01an = trtan;
run;

proc sort data=work.ae;        by usubjid; run;
proc sort data=work.adsl_keep; by usubjid; run;

data work.adae;
  merge work.ae(in=inae) work.adsl_keep(in=inadsl);
  by usubjid;
  if inae;                       /* keep every AE record */
  if not inadsl then put "WARNING: AE subject not in ADSL " usubjid=;
run;

/* Expect 1191 events: Placebo 301, Low 454, High 436 */
proc freq data=work.adae;
  tables trta;
run;

data _chk;
  set work.adae;
  len = length(aeendtc);
run;
proc freq data=_chk; tables len / missing; run;
/* Step 4.3: analysis dates with partial-date imputation --- */
/* AESTDTC: 1165 full dates, 15 year-month, 11 year only     */
/* Rule: missing day -> 01, missing month and day -> 01-01   */
data work.adae;
  set work.adae;
  length astdtf $1;

  if length(aestdtc) = 10 then astdt = input(aestdtc, yymmdd10.);
  else if length(aestdtc) = 7 then do;
    astdt  = input(cats(aestdtc, "-01"), yymmdd10.);
    astdtf = "D";                    /* day imputed */
  end;
  else if length(aestdtc) = 4 then do;
    astdt  = input(cats(aestdtc, "-01-01"), yymmdd10.);
    astdtf = "M";                    /* month and day imputed */
  end;

  aendt = input(aeendtc, yymmdd10.); /* blank end date = still ongoing */
  format astdt aendt date9.;

  /* Relative day vs first dose: the first dose date is day 1 and  */
  /* there is no day 0, so earlier dates go -1, -2 ... (CDISC rule) */
  if not missing(astdt) and not missing(trtsdt) then do;
    if astdt >= trtsdt then astdy = astdt - trtsdt + 1;
    else astdy = astdt - trtsdt;
  end;
  if not missing(aendt) and not missing(trtsdt) then do;
    if aendt >= trtsdt then aendy = aendt - trtsdt + 1;
    else aendy = aendt - trtsdt;
  end;

  label astdt  = "Analysis Start Date"
        aendt  = "Analysis End Date"
        astdtf = "Analysis Start Date Imputation Flag"
        astdy  = "Analysis Start Relative Day"
        aendy  = "Analysis End Relative Day";
run;

/* Expect ASTDTF: blank 1165, D 15, M 11; ASTDT never missing */
proc freq data=work.adae;
  tables astdtf / missing;
run;

proc print data=work.adae(obs=5);
  where not missing(astdtf);
  var usubjid aestdtc astdt astdtf;
run;

/* Expect ASTDY: 1191 non-missing, 65 negative (= the 65 non-TEAE);  */
/*        AENDY: 718 non-missing, 473 missing, 4 negative            */
proc means data=work.adae n nmiss min max;
  var astdy aendy;
run;

/* Step 4.4: treatment-emergent flag ------------------------ */
/* Y if the AE started on or after the first dose date        */
data work.adae;
  set work.adae;
  length trtemfl $1;
  if not missing(astdt) and not missing(trtsdt) and astdt >= trtsdt
    then trtemfl = "Y";
  label trtemfl = "Treatment Emergent Analysis Flag";
run;

/* Expect Y: Placebo 281, High 418, Low 427 (same as R) */
proc freq data=work.adae;
  tables trta * trtemfl / missing nopercent norow nocol;
run;

/* Save a permanent copy and export to xpt for the R check */
data adam.adae;
  set work.adae;
run;

libname xout xport "~/adae.xpt";
/* label= sets the standard dataset label (Pinnacle 21 checks it) */
data xout.adae(label="Adverse Events Analysis Dataset");
  set adam.adae;
run;