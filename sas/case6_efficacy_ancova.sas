/*------------------------------------------------------------
  Case 6: CDISC pilot study (CDISCPILOT01)
  Program : case6_efficacy_ancova.sas
  Purpose : Primary efficacy test: ADAS-Cog (11) change from
            baseline at Week 24 (LOCF), ANCOVA
  Model   : CHG = treatment + site group + baseline
  Inputs  : ~/adqsadas.sas7bdat, ~/adsl.sas7bdat
  Note    : Same model as the published CDISC pilot analysis
            (treatment and site group as factors, baseline as
            covariate; pairwise p-values not adjusted).
------------------------------------------------------------*/

/* Library: run first after every login -------------------- */
libname adam "~";

/* Step 7.1: analysis dataset: efficacy population, Week 24 -- */
/* One row per subject. SITEID comes from ADSL.               */
proc sql;
  create table work.ana as
  select a.usubjid, a.trtpn, a.base, a.chg, b.siteid
  from adam.adqsadas as a
       inner join adam.adsl as b
       on a.usubjid = b.usubjid
  where a.efffl = "Y" and a.avisitn = 24 and not missing(a.chg);
quit;

/* Expect 235 rows: Placebo 79, Low 82, High 74 */
proc freq data=work.ana;
  tables trtpn;
run;

/* Step 7.1.1: look at the subjects per site before pooling ------ */
/* 17 sites; the 7 smallest have only 1 to 8 subjects each.      */
proc freq data=work.ana;
  tables siteid;
run;

/* Step 7.2: pooled site group ---------------------------------- */
/* Small sites are pooled into one group "900". The list follows */
/* the grouping in the public CDISC pilot ADaM data (sites with   */
/* fewer than 9 subjects in the full 254 are pooled). It is read  */
/* from that dataset, not from a written rule.                    */
data work.ana;
  set work.ana;
  length sitegr1 $3;
  if siteid in ("702", "706", "707", "711", "714", "715", "717")
    then sitegr1 = "900";
  else sitegr1 = siteid;
run;

/* Expect 11 site groups, "900" has 29 subjects (713 has 8) */
proc freq data=work.ana;
  tables sitegr1;
run;

/* Step 7.3: ANCOVA with treatment as a category ---------------- */
/* class    : variables treated as groups, not as numbers         */
/* model    : outcome = terms; baseline (base) is a number        */
/* lsmeans  : adjusted group means; pdiff=all = every pair;       */
/*            adjust=t = plain t-test p-values, no multiplicity   */
/*            adjustment (as in the published analysis; without   */
/*            it SAS reports Tukey-adjusted p-values here)        */
/*            cl = confidence intervals                           */
/*                                                                */
/* How to read the output:                                        */
/*  1. Class Level Information: trtpn 3 levels, sitegr1 11        */
/*     levels, 235 observations used.                             */
/*  2. Type III SS table: is each term related to chg after the   */
/*     others are accounted for? Expect p: trtpn 0.4752,          */
/*     sitegr1 0.0296, base 0.5152. A p-value below 0.05 would    */
/*     mean a real effect; only the site group is below it.       */
/*  3. Least Squares Means: group means adjusted for baseline and */
/*     site. Expect 0 = 2.48, 54 = 1.91, 81 = 1.46 (1 = placebo, */
/*     2 = low, 3 = high in the pairwise tables).                 */
/*  4. Pairwise p-values (matrix, i vs j): expect                 */
/*     1 vs 2 = 0.4838, 1 vs 3 = 0.2252, 2 vs 3 = 0.5902.         */
/*     All above 0.05: no evidence that any dose differs from     */
/*     placebo. Differences are row minus column, e.g. placebo    */
/*     minus low = +0.57 (a positive difference means the first   */
/*     group worsened more).                                      */
proc glm data=work.ana;
  class trtpn sitegr1;
  model chg = trtpn sitegr1 base / solution ss3;
  lsmeans trtpn / pdiff=all adjust=t cl stderr;
run;
quit;

/* Step 7.4: dose-response test --------------------------------- */
/* trtpn (0, 54, 81 mg) is now a number, not a class variable,   */
/* so the model fits one slope per mg. Look at the trtpn row     */
/* of the Type III table: expect p = 0.2255. Above 0.05, so    */
/* no evidence of a dose-response relationship.                  */
proc glm data=work.ana;
  class sitegr1;
  model chg = trtpn sitegr1 base / solution ss3;
run;
quit;
