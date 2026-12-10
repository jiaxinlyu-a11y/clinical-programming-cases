# CDISC pilot study: SDTM to ADaM, TLF and define.xml

Case study on the public CDISC pilot study (CDISCPILOT01, Alzheimer's disease). SAS builds the analysis datasets, tables and ANCOVA; R independently reproduces every value.

- ADaM datasets: ADSL, ADAE, ADQSADAS (from SDTM DM, DS, EX, AE, QS)
- Report tables: demographics, adverse-event overview, adverse events by SOC/PT, ADAS-Cog change from baseline
- Statistics: ANCOVA on the week-24 ADAS-Cog change
- Quality control: R double programming, 0 differences
- define.xml generated with Pinnacle 21; datasets and define.xml pass validation with no findings

## Folders

- `sas/` SAS programs (SDTM to ADaM, tables, ANCOVA)
- `r/` R programs that reproduce the SAS results
- `docs/` define specification and Pinnacle 21 report
- `data/` ADaM datasets and define.xml (the large SDTM file qs.xpt is not included)

Full write-up: https://jiaxinlyu-a11y.github.io/projects/cdisc-pilot.html
