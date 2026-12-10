/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_tlf_demog.sas
  Purpose : Table 14.2.1 Summary of Demographic Characteristics
  Input   : ~/adsl.sas7bdat (from case6_adsl.sas)
------------------------------------------------------------*/

/* Library: run first after every login -------------------- */
libname adam "~";

/* Step 5.1: age summary by planned arm -------------------- */
proc means data=adam.adsl n mean std median min max maxdec=1;
  where ittfl = "Y";
  class trt01pn;
  var age;
run;

/* Step 5.2: categorical variables, column percent --------- */
proc freq data=adam.adsl;
  where ittfl = "Y";
  tables (sex race agegr1) * trt01pn / nopercent norow;
run;

/* Step 5.3.1: age statistics as display text -------------- */
proc means data=adam.adsl noprint nway;
  where ittfl = "Y";
  class trt01pn;
  var age;
  output out=work.age_stats n=n mean=mean std=sd median=median min=min max=max;
run;

data work.age_rows;
  set work.age_stats;
  length stat $20 value $20;
  stat = "n";         value = strip(put(n, 3.));                                           output;
  stat = "Mean (SD)"; value = strip(put(mean, 5.1)) || " (" || strip(put(sd, 5.2)) || ")"; output;
  stat = "Median";    value = strip(put(median, 5.1));                                     output;
  stat = "Min, Max";  value = strip(put(min, 3.)) || ", " || strip(put(max, 3.));          output;
  keep trt01pn stat value;
run;

/* Step 5.3.2: categorical variables as "n (%)" text ------- */
proc freq data=adam.adsl noprint;
  where ittfl = "Y";
  tables sex    * trt01pn / out=work.f_sex   outpct sparse;
  tables race   * trt01pn / out=work.f_race  outpct sparse;
  tables agegr1 * trt01pn / out=work.f_agegr outpct sparse;
run;

data work.cat_rows;
  length param $20 stat $40 value $20;
  set work.f_sex   (in=a rename=(sex=stat))
      work.f_race  (in=b rename=(race=stat))
      work.f_agegr (in=c rename=(agegr1=stat));

  if a then param = "Sex";
  else if b then param = "Race";
  else if c then param = "Age Group";

  value = strip(put(count, 3.)) || " (" || strip(put(pct_col, 5.1)) || "%)";
  keep param stat trt01pn value;
run;

/* Step 5.3.3: stack all rows and set display order -------- */
data work.all_rows;
  length param $20 stat $40 value $20;
  set work.age_rows (in=a)
      work.cat_rows;
  if a then param = "Age (years)";

  /* Order of the blocks in the table */
  if      param = "Age (years)" then ord1 = 1;
  else if param = "Age Group"   then ord1 = 2;
  else if param = "Sex"         then ord1 = 3;
  else if param = "Race"        then ord1 = 4;

  /* Order of the rows inside each block */
  select (stat);
    when ("n")         ord2 = 1;
    when ("Mean (SD)") ord2 = 2;
    when ("Median")    ord2 = 3;
    when ("Min, Max")  ord2 = 4;
    when ("<65")       ord2 = 1;
    when ("65-80")     ord2 = 2;
    when (">80")       ord2 = 3;
    otherwise          ord2 = 9;   /* sex and race: keep alphabetical */
  end;
run;

proc sort data=work.all_rows;
  by ord1 ord2 param stat trt01pn;
run;

/* Expect 36 rows: age, age group, sex, race */
proc print data=work.all_rows;
run;

/* Step 5.3.4: one column per treatment group -------------- */
proc transpose data=work.all_rows out=work.demog_wide(drop=_name_) prefix=trt;
  by ord1 ord2 param stat;   /* rows that stay as rows */
  id trt01pn;                /* values that become column names */
  var value;                 /* what goes into the new columns */
run;

/* Expect 12 rows: columns trt0, trt54, trt81 */
proc print data=work.demog_wide;
run;

/* Step 5.3.5: final demographics table -------------------- */
title "Table 14.2.1 Summary of Demographic Characteristics (ITT Population)";

proc report data=work.demog_wide nowd split="|";
  column ord1 ord2 param stat trt0 trt54 trt81;
  define ord1  / order noprint;
  define ord2  / order noprint;
  define param / order order=data "Characteristic";
  define stat  / display "";
  define trt0  / display "Placebo|(N=86)";
  define trt54 / display "Xanomeline|Low Dose|(N=84)";
  define trt81 / display "Xanomeline|High Dose|(N=84)";
run;

title;
