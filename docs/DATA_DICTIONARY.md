# Data dictionary

> Generated from `config/dataset_dictionary.csv`, `config/data_dictionary.csv`, and
> `config/endpoint_dictionary.csv` by `tools/build_docs.R`. Edit those files, not this page.
> The CSV files also record the CDISC standard each variable follows and how it was verified.

Names follow the CDISC SDTM Implementation Guide v3.4, the ADaM Implementation Guide v1.3, and
ADaM OCCDS v1.1; coded values follow CDISC Controlled Terminology (2026-09-25 release).
**Required** columns must be present and filled in; **Conditional** columns are required only
in the situation shown; **Optional** columns may be left out.

## Datasets

| Dataset | File | One row per | Needed? | Changes each data version? | Standard |
| --- | --- | --- | --- | --- | --- |
| [Screening log](#screening-log) | `screening.csv` | Person screened | Optional | Yes | Template |
| [Subject level (incl. demographics)](#subject-level-incl-demographics) | `adsl.csv` | Randomized participant | Required | Yes | ADaM ADSL |
| [Randomization key](#randomization-key) | `closed/randomization_key.csv` | Randomized participant | Optional | Yes | ADaM ADSL arm variables |
| [Intervention delivery](#intervention-delivery) | `adex.csv` | Contact x parameter | Optional | Yes | ADaM ADEX (BDS) |
| [Visits](#visits) | `sv.csv` | Planned visit | Optional | Yes | SDTM SV |
| [Adverse events](#adverse-events) | `adae.csv` | Event | Required | Yes | ADaM ADAE (OCCDS) |
| [Time-to-event endpoints](#time-to-event-endpoints) | `adtte.csv` | Participant x parameter | Optional | Yes | ADaM ADTTE (BDS-TTE) |
| [Questionnaires](#questionnaires) | `adqs.csv` | Participant x parameter x visit | Optional | Yes | ADaM ADQS (BDS) |
| [Laboratory results](#laboratory-results) | `adlb.csv` | Participant x parameter x visit | Optional | Yes | ADaM ADLB (BDS) |
| [Responses](#responses) | `adrs.csv` | Participant x parameter x visit | Optional | Yes | ADaM ADRS (BDS) |
| [Vital signs](#vital-signs) | `advs.csv` | Participant x parameter x visit | Optional | Yes | ADaM ADVS (BDS) |
| [Protocol deviations](#protocol-deviations) | `addv.csv` | Deviation | Optional | Yes | ADaM ADDV (OCCDS) |
| [Arms](#arms) | `config/arms.csv` | Arm | Required | No (in `config/`) | Template |
| [Endpoint dictionary](#endpoint-dictionary) | `config/endpoint_dictionary.csv` | Parameter | Required | No (in `config/`) | Template |
| [Sites](#sites) | `config/sites.csv` | Site | Optional | No (in `config/`) | Template |
| [Dataset dictionary](#dataset-dictionary) | `config/dataset_dictionary.csv` | Data file | Required | No (in `config/`) | Template |

## Data versions in the example

Each data version is a folder holding that version's files. The example is one simulated trial seen at four dates.

| Version | Label | Data as of | Folder |
| --- | --- | --- | --- |
| M03 | Month 3 | 2025-04-06 | `data/sim_M03` |
| M12 | Month 12 | 2026-01-06 | `data/sim_M12` |
| M18 | Month 18 | 2026-07-06 | `data/sim_M18` |
| FINAL | Final (all follow-up complete) | 2027-02-01 | `data/sim_FINAL` |

## Screening log

`screening.csv` | one row per person screened | Template

Everyone screened, with whether they were randomized and, if not, why. Feeds the CONSORT diagram.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `SCRNID` | Screening Identifier | character | Required |  |  | Unique ID for each person screened, assigned before randomization. |
| `SITEID` | Study Site Identifier | character | Required |  |  | Site where screening took place. |
| `SCRNDT` | Screening Outcome Date | date | Required |  |  | Date the screening outcome (randomized or excluded) was determined. A row appears in a data version only if this date is on or before the data date. |
| `RFICDT` | Date of Informed Consent | date | Conditional: required when RANDFL = Y |  |  | Date the person signed informed consent; blank if they never consented (e.g., declined). Must be on or before SCRNDT. Used to count people consented. |
| `RANDFL` | Randomized Flag | character | Required | `Y`, `N` |  | Y if the person was randomized. |
| `EXCLCAT` | Exclusion Category | character | Conditional: required when RANDFL = N | `NOT MEETING INCLUSION CRITERIA`, `DECLINED TO PARTICIPATE`, `OTHER REASONS` |  | CONSORT exclusion category for people not randomized. |
| `EXCLREAS` | Exclusion Reason (Detail) | character | Optional |  |  | Specific reason within the exclusion category; shown as sub-reasons in the CONSORT diagram. |
| `USUBJID` | Unique Subject Identifier | character | Conditional: required when RANDFL = Y |  |  | Participant ID assigned at randomization; links to all other datasets. |

## Subject level (incl. demographics)

`adsl.csv` | one row per randomized participant | ADaM ADSL

One row per randomized participant: demographics, baseline characteristics, randomization, treatment and study dates, disposition, and death. Any column with role BASELINE goes in the baseline table.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per randomized participant; links every dataset. |
| `SUBJID` | Subject Identifier for the Study | character | Optional |  |  | Participant number within the study. |
| `SITEID` | Study Site Identifier | character | Required |  |  | Site of enrollment. *Role: BASELINE, SUBGROUP* |
| `COUNTRY` | Country | character | Optional |  |  | Country of the site (ISO 3166-1 alpha-3). |
| `AGE` | Age | numeric | Optional |  | years | Age at randomization. Demographic: shown in the baseline table. *Role: BASELINE* |
| `AGEU` | Age Units | character | Optional | `YEARS`, `MONTHS`, `WEEKS`, `DAYS`, `HOURS` |  | Units for AGE. |
| `SEX` | Sex | character | Optional | `F = Female`, `M = Male`, `INTERSEX = Intersex`, `U = Unknown` |  | Demographic: shown in the baseline table. *Role: BASELINE, SUBGROUP* |
| `RACE` | Race | character | Optional | `AMERICAN INDIAN OR ALASKA NATIVE = American Indian or Alaska Native`, `ASIAN = Asian`, `BLACK OR AFRICAN AMERICAN = Black or African American`, `NATIVE HAWAIIAN OR PACIFIC ISLANDER = Native Hawaiian or Pacific Islander`, `WHITE = White`, `MULTIPLE = Multiple`, `OTHER = Other`, `NOT REPORTED = Not reported`, `UNKNOWN = Unknown` |  | Demographic: shown in the baseline table. *Role: BASELINE, SUBGROUP* |
| `ETHNIC` | Ethnicity | character | Optional | `HISPANIC OR LATINO = Hispanic or Latino`, `NOT HISPANIC OR LATINO = Not Hispanic or Latino`, `NOT REPORTED = Not reported`, `UNKNOWN = Unknown` |  | Demographic: shown in the baseline table. *Role: BASELINE* |
| `BMIBL` | Baseline BMI | numeric | Optional |  | kg/m2 | Example of a study-specific continuous baseline variable. Any ADSL column with role BASELINE is shown in the baseline table; add a column to adsl.csv and a row here to include it. *Role: BASELINE* |
| `EDUCLVL` | Education Level | character | Optional | `LESS THAN HIGH SCHOOL = Less than high school`, `HIGH SCHOOL OR EQUIVALENT = High school or equivalent`, `SOME COLLEGE = Some college`, `BACHELOR'S DEGREE OR HIGHER = Bachelor's degree or higher` |  | Example of a study-specific categorical baseline variable. *Role: BASELINE* |
| `STRAT1R` | Stratification factor 1 | character | Optional | `LEVEL 1 = Level 1`, `LEVEL 2 = Level 2` |  | Example randomization stratification factor, as used at randomization. Change the label to the factor's real name (e.g. Disease severity at screening); it is shown in table titles. Add STRAT2R, STRAT3R, ... for more factors and list all strata columns under 'strata' in study_config.yml. *Role: BASELINE, SUBGROUP* |
| `RANDDT` | Date of Randomization | date | Required |  |  | Date of randomization. |
| `RFICDT` | Date of Informed Consent | date | Optional |  |  | Date the participant signed informed consent; on or before RANDDT. Should match the screening log. |
| `ITTFL` | Intent-To-Treat Population Flag | character | Required | `Y`, `N` |  | Y for all randomized participants unless the protocol defines otherwise. |
| `SAFFL` | Safety Population Flag | character | Required | `Y`, `N` |  | Y if the participant received any part of the allocated intervention. |
| `TRTRCVFL` | Received Allocated Intervention Flag | character | Required | `Y`, `N` |  | Y if the participant received the allocated intervention (CONSORT allocation box). |
| `TRTNRRS` | Reason Intervention Not Received | character | Conditional: required when TRTRCVFL = N |  |  | Reason the allocated intervention was not received. |
| `TRTSDT` | Date of First Exposure to Treatment | date | Conditional: required when TRTRCVFL = Y |  |  | Date the intervention (or control) was first delivered. |
| `TRTEDT` | Date of Last Exposure to Treatment | date | Optional |  |  | Date the intervention was last delivered, as of the data date. |
| `EOTSTT` | End of Treatment Status | character | Required | `COMPLETED`, `DISCONTINUED`, `ONGOING` |  | Intervention status at the data date (CONSORT follow-up box). |
| `DCTREAS` | Reason for Discontinuation of Treatment | character | Conditional: required when EOTSTT = DISCONTINUED | `ADVERSE EVENT`, `APPROVED DRUG AVAILABLE FOR INDICATION`, `COMPLETED`, `DEATH`, `DISEASE RELAPSE`, `FAILURE TO MEET CONTINUATION CRITERIA`, `FAILURE TO MEET RANDOMIZATION CRITERIA`, `INVESTIGATOR DECISION`, `LACK OF EFFICACY`, `LOGISTICAL PROBLEM`, `LOST TO FOLLOW-UP`, `MET ELIGIBILITY CRITERIA BUT NOT ENROLLED`, `MET ELIGIBILITY CRITERIA BUT NOT NEEDED`, `NEVER DOSED`, `NO LONGER CLINICALLY BENEFITING`, `NON-COMPLIANCE WITH NON-STUDY DEVICE`, `NON-COMPLIANCE WITH STUDY DEVICE`, `NON-COMPLIANCE WITH STUDY DRUG`, `NON-COMPLIANCE WITH STUDY SCHEDULE`, `NON-COMPLIANCE`, `PARTNER PREGNANCY`, `PHYSICIAN DECISION`, `PREGNANCY`, `PROGRESSIVE DISEASE`, `PROTOCOL DEVIATION`, `PROTOCOL VIOLATION`, `PROTOCOL-SPECIFIED WITHDRAWAL CRITERION MET`, `RANDOMIZED BY MISTAKE WITH STUDY TREATMENT`, `RANDOMIZED BY MISTAKE WITHOUT STUDY TREATMENT`, `RANDOMIZED BY MISTAKE`, `RECOVERY`, `REQUIRES PROHIBITED MEDICATION`, `REQUIRES PROHIBITED PROCEDURE`, `SCREEN FAILURE`, `SCREENING NOT COMPLETED`, `SERIOUS ADVERSE EVENT`, `SITE TERMINATED BY SPONSOR`, `SPONSOR REQUEST`, `STUDY TERMINATED BY SPONSOR`, `TECHNICAL PROBLEMS`, `UNDERWENT PROHIBITED PROCEDURE`, `USED PROHIBITED MEDICATION`, `WITHDRAWAL BY PARENT/GUARDIAN`, `WITHDRAWAL BY SUBJECT`, `WITHDRAWAL OF ASSENT`, `WITHDRAWAL OF CONSENT` |  | Reason the participant stopped the intervention early. |
| `EOSSTT` | End of Study Status | character | Required | `COMPLETED`, `DISCONTINUED`, `ONGOING` |  | Study participation status at the data date. |
| `EOSDT` | End of Study Date | date | Conditional: required when EOSSTT is COMPLETED or DISCONTINUED |  |  | Date participation ended. |
| `DCSREAS` | Reason for Discontinuation from Study | character | Conditional: required when EOSSTT = DISCONTINUED | `ADVERSE EVENT`, `APPROVED DRUG AVAILABLE FOR INDICATION`, `COMPLETED`, `DEATH`, `DISEASE RELAPSE`, `FAILURE TO MEET CONTINUATION CRITERIA`, `FAILURE TO MEET RANDOMIZATION CRITERIA`, `INVESTIGATOR DECISION`, `LACK OF EFFICACY`, `LOGISTICAL PROBLEM`, `LOST TO FOLLOW-UP`, `MET ELIGIBILITY CRITERIA BUT NOT ENROLLED`, `MET ELIGIBILITY CRITERIA BUT NOT NEEDED`, `NEVER DOSED`, `NO LONGER CLINICALLY BENEFITING`, `NON-COMPLIANCE WITH NON-STUDY DEVICE`, `NON-COMPLIANCE WITH STUDY DEVICE`, `NON-COMPLIANCE WITH STUDY DRUG`, `NON-COMPLIANCE WITH STUDY SCHEDULE`, `NON-COMPLIANCE`, `PARTNER PREGNANCY`, `PHYSICIAN DECISION`, `PREGNANCY`, `PROGRESSIVE DISEASE`, `PROTOCOL DEVIATION`, `PROTOCOL VIOLATION`, `PROTOCOL-SPECIFIED WITHDRAWAL CRITERION MET`, `RANDOMIZED BY MISTAKE WITH STUDY TREATMENT`, `RANDOMIZED BY MISTAKE WITHOUT STUDY TREATMENT`, `RANDOMIZED BY MISTAKE`, `RECOVERY`, `REQUIRES PROHIBITED MEDICATION`, `REQUIRES PROHIBITED PROCEDURE`, `SCREEN FAILURE`, `SCREENING NOT COMPLETED`, `SERIOUS ADVERSE EVENT`, `SITE TERMINATED BY SPONSOR`, `SPONSOR REQUEST`, `STUDY TERMINATED BY SPONSOR`, `TECHNICAL PROBLEMS`, `UNDERWENT PROHIBITED PROCEDURE`, `USED PROHIBITED MEDICATION`, `WITHDRAWAL BY PARENT/GUARDIAN`, `WITHDRAWAL BY SUBJECT`, `WITHDRAWAL OF ASSENT`, `WITHDRAWAL OF CONSENT` |  | Reason the participant left the study early (CONSORT follow-up box). |
| `DTHFL` | Subject Death Flag | character | Optional | `Y` |  | Y if the participant died on or before the data date; blank otherwise. |
| `DTHDT` | Date of Death | date | Conditional: required when DTHFL = Y |  |  | Date of death. |
| `DTHCAT` | Cause of Death Category | character | Optional | `ADVERSE EVENT`, `PROGRESSIVE DISEASE`, `OTHER` |  | Category of the cause of death. |
| `DTHCAUS` | Cause of Death | character | Optional |  |  | Cause of death (e.g., the preferred term of the fatal adverse event). |
| `LSTALVDT` | Date Last Known Alive | date | Optional |  |  | Last date known alive, as of the data date. Used for censoring when supplied. |

## Randomization key

`closed/randomization_key.csv` | one row per randomized participant | ADaM ADSL arm variables

Planned and actual arm for each participant. Kept in closed/ so the open report can be produced without it; when it is absent, only the open (pooled) report is made.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per randomized participant. Kept in closed/; without this file the app produces the open report only. *Report: CLOSED only* |
| `ARMCD` | Planned Arm Code | character | Required |  |  | Randomized arm; must match an ARMCD in arms.csv. *Report: CLOSED only* |
| `ARM` | Description of Planned Arm | character | Optional |  |  | Defaults to the label in arms.csv. *Report: CLOSED only* |
| `ACTARMCD` | Actual Arm Code | character | Optional |  |  | Arm actually received; used for safety analyses by treatment received. Blank if never treated (reason in ARMNRS). *Report: CLOSED only* |
| `ACTARM` | Description of Actual Arm | character | Optional |  |  | Label of the arm actually received; blank if never treated. *Report: CLOSED only* |
| `ARMNRS` | Reason Arm and/or Actual Arm is Null | character | Optional | `ASSIGNED, NOT TREATED`, `NOT ASSIGNED`, `SCREEN FAILURE`, `SCREENING NOT COMPLETED`, `UNPLANNED TREATMENT` |  | Why ACTARMCD is blank, e.g., ASSIGNED, NOT TREATED for randomized participants who never received the intervention. *Report: CLOSED only* |
| `TRT01P` | Planned Treatment for Period 01 | character | Optional |  |  | Planned treatment. *Report: CLOSED only* |
| `TRT01A` | Actual Treatment for Period 01 | character | Optional |  |  | Actual treatment; blank if never treated. *Report: CLOSED only* |
| `RANDNO` | Randomization Number | character | Optional |  |  | Randomization list number. *Report: CLOSED only* |

## Intervention delivery

`adex.csv` | one row per contact x parameter | ADaM ADEX (BDS)

Whether each planned intervention contact (dose, session, module, ...) was delivered, and how much of it. Planned contacts are listed in study_config.yml.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | Participant. |
| `PARAMCD` | Parameter Code | character | Required | `DELIV`, `FIDPCT` |  | DELIV = contact delivered (AVAL 1/0); FIDPCT = fidelity, percent of protocol delivered (optional). |
| `PARAM` | Parameter | character | Optional |  |  | Parameter label. |
| `AVISITN` | Analysis Visit (N) | integer | Required |  |  | Planned intervention contact number; must match intervention_contacts in study_config.yml. |
| `AVISIT` | Analysis Visit | character | Optional |  |  | Contact label; defaults to the label in study_config.yml. |
| `AVAL` | Analysis Value | numeric | Required |  |  | DELIV: 1 = delivered, 0 = not delivered. FIDPCT: percent. Rows with DELIV = 0 are optional; a contact that came due with no row counts as not delivered. |
| `AVALU` | Analysis Value Unit | character | Optional |  |  | Units of AVAL. |
| `ASTDT` | Analysis Start Date | date | Conditional: required when AVAL = 1 |  |  | Date the contact was delivered. |
| `NDREAS` | Reason Not Delivered | character | Optional |  |  | Reason a contact was not delivered (DELIV rows with AVAL = 0). |

## Visits

`sv.csv` | one row per planned visit | SDTM SV

Visits that took place (and, optionally, planned visits that did not, with a reason). Planned visits are listed in study_config.yml; a due visit with no row counts as not done.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | Participant. |
| `VISITNUM` | Visit Number | numeric | Required |  |  | Planned visit number; must match visit_schedule in study_config.yml. |
| `VISIT` | Visit Name | character | Optional |  |  | Visit label; defaults to the label in study_config.yml. |
| `SVPRESP` | Pre-specified | character | Optional | `Y` |  | Y for planned visits (the ones in visit_schedule). Assumed Y when absent; this template does not use unplanned visits. |
| `SVOCCUR` | Occurrence | character | Required | `Y`, `N` |  | Whether the planned visit took place: Y or N. N rows are optional; a visit that came due with no row counts as not done. Per SDTMIG, N rows are only for visits expected before the participant's study end. |
| `SVREASOC` | Reason for Occur Value | character | Optional |  |  | When SVOCCUR = N, the reason the visit did not take place. |
| `SVSTDTC` | Start Date/Time of Observation | date | Conditional: required when SVOCCUR = Y |  |  | ISO 8601 date the visit took place. |

## Adverse events

`adae.csv` | one row per event | ADaM ADAE (OCCDS)

One row per adverse event: term and body system, dates, seriousness and criteria, severity, relatedness, outcome, action taken, and optional groupings (SMQ, custom queries).

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | Participant. |
| `AESEQ` | Sequence Number | integer | Optional |  |  | Unique within participant. |
| `AETERM` | Reported Term for the Adverse Event | character | Required |  |  | Verbatim term. |
| `AEDESC` | Adverse Event Description | character | Optional |  |  | Free-text description of the event as entered by the site (shown in the AE listing). Often stored in SUPPAE in SDTM. |
| `AEDECOD` | Dictionary-Derived Term | character | Optional |  |  | Coded preferred term (e.g., MedDRA PT). The app uses AETERM when absent. |
| `AEBODSYS` | Body System or Organ Class | character | Required |  |  | Coded system organ class; groups events in tables. |
| `AESOC` | Primary System Organ Class | character | Optional |  |  | Primary SOC when it differs from AEBODSYS. |
| `ASTDT` | Analysis Start Date | date | Required |  |  | Onset date. |
| `AENDT` | Analysis End Date | date | Optional |  |  | Resolution date; blank if ongoing at the data date. |
| `TRTEMFL` | Treatment Emergent Analysis Flag | character | Optional | `Y` |  | Y if the event started on or after first exposure. The app derives it from TRTSDT when absent. |
| `AESER` | Serious Event | character | Required | `Y`, `N` |  | Y if the event meets the regulatory definition of serious. |
| `AESDTH` | Results in Death | character | Optional | `Y`, `N` |  | Seriousness criterion; Y/N for serious events. |
| `AESLIFE` | Is Life Threatening | character | Optional | `Y`, `N` |  | Seriousness criterion; Y/N for serious events. |
| `AESHOSP` | Requires or Prolongs Hospitalization | character | Optional | `Y`, `N` |  | Seriousness criterion; Y/N for serious events. |
| `AESDISAB` | Persist or Signif Disability/Incapacity | character | Optional | `Y`, `N` |  | Seriousness criterion; Y/N for serious events. |
| `AESCONG` | Congenital Anomaly or Birth Defect | character | Optional | `Y`, `N` |  | Seriousness criterion; Y/N for serious events. |
| `AESMIE` | Other Medically Important Serious Event | character | Optional | `Y`, `N` |  | Seriousness criterion; Y/N for serious events. |
| `AESEV` | Severity/Intensity | character | Optional | `MILD`, `MODERATE`, `SEVERE` |  | Severity. Supply AESEV or AETOXGR, depending on the protocol. |
| `AETOXGR` | Standard Toxicity Grade | character | Optional | `1`, `2`, `3`, `4`, `5` |  | Toxicity grade (e.g., CTCAE 1-5) when used instead of AESEV. |
| `AEREL` | Causality | character | Optional | `Y`, `N` |  | Related to study intervention. Which values count as related is set in study_config.yml (default Y). |
| `AEOUT` | Outcome of Adverse Event | character | Optional | `RECOVERED/RESOLVED`, `RECOVERING/RESOLVING`, `NOT RECOVERED/NOT RESOLVED`, `RECOVERED/RESOLVED WITH SEQUELAE`, `FATAL`, `UNKNOWN` |  | Outcome as of the data date. |
| `AEACN` | Action Taken with Study Treatment | character | Optional | `DOSE INCREASED`, `DOSE NOT CHANGED`, `DOSE RATE REDUCED`, `DOSE REDUCED`, `DRUG INTERRUPTED`, `DRUG WITHDRAWN`, `NOT APPLICABLE`, `UNKNOWN` |  | Action taken with the intervention. CT values are drug-oriented; other interventions may use their own values. |
| `SMQ01NAM` | SMQ 01 Name | character | Optional |  |  | Standardised MedDRA Query the term belongs to (blank if none). SMQ02NAM, ... may be added. |
| `CQ01NAM` | Customized Query 01 Name | character | Optional |  |  | Custom query (e.g., an adverse event of special interest group) the term belongs to; blank if none. CQ02NAM, ... may be added. |
| `CQ02NAM` | Customized Query 02 Name | character | Optional |  |  | Second custom query, same rules as CQ01NAM. |

## Time-to-event endpoints

`adtte.csv` | one row per participant x parameter | ADaM ADTTE (BDS-TTE)

One row per participant per time-to-event endpoint: start date, event or censoring date, time, and censoring code (0 = event). Endpoints are listed in endpoint_dictionary.csv.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per participant per endpoint. |
| `PARAMCD` | Parameter Code | character | Required |  |  | Must match a PARAMCD in endpoint_dictionary.csv with SOURCE = adtte. |
| `PARAM` | Parameter | character | Optional |  |  | Defaults to the label in endpoint_dictionary.csv. |
| `STARTDT` | Time-to-Event Origin Date for Subject | date | Conditional: required when AVAL is not supplied |  |  | Start of the at-risk period (usually randomization). |
| `ADT` | Analysis Date | date | Conditional: required when AVAL is not supplied |  |  | Date of the event or censoring. |
| `AVAL` | Analysis Value | numeric | Conditional: required when STARTDT/ADT are not supplied |  | days | Time from origin to event or censoring. The app computes ADT - STARTDT + 1 when absent. |
| `AVALU` | Analysis Value Unit | character | Optional | `DAYS`, `WEEKS`, `MONTHS`, `YEARS` |  | Units of AVAL. |
| `CNSR` | Censor | integer | Required | `0`, `1`, `2`, `3` |  | 0 = event; positive integer = censored (codes described in study_config.yml). |
| `EVNTDESC` | Event or Censoring Description | character | Optional |  |  | Text describing the event or censoring reason. |
| `CNSDTDSC` | Censor Date Description | character | Optional |  |  | Text describing the censoring date. |

## Questionnaires

`adqs.csv` | one row per participant x parameter x visit | ADaM ADQS (BDS)

Questionnaire and score results by visit. Parameters are listed in endpoint_dictionary.csv.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per participant per parameter per visit (Questionnaires analysis dataset). |
| `PARAMCD` | Parameter Code | character | Required |  |  | Must match a PARAMCD in endpoint_dictionary.csv with SOURCE = adqs. |
| `PARAM` | Parameter | character | Optional |  |  | Defaults to the label in endpoint_dictionary.csv. |
| `AVISITN` | Analysis Visit (N) | numeric | Required |  |  | Must match a VISITNUM in visit_schedule. |
| `AVISIT` | Analysis Visit | character | Optional |  |  | Defaults to the visit label in study_config.yml. |
| `ADT` | Analysis Date | date | Optional |  |  | Date of the assessment. |
| `AVAL` | Analysis Value | numeric | Conditional: required for continuous parameters; required for binary unless AVALC is supplied |  |  | Numeric value; 1/0 for binary parameters. |
| `AVALU` | Analysis Value Unit | character | Optional |  |  | Units of AVAL; use CDISC UNIT codelist values (e.g., mmHg, beats/min, U/mL). |
| `ABLFL` | Baseline Record Flag | character | Conditional: required for change-from-baseline summaries | `Y` |  | Y on the baseline record; the app derives BASE and CHG. |

## Laboratory results

`adlb.csv` | one row per participant x parameter x visit | ADaM ADLB (BDS)

Laboratory results by visit, with normal ranges. Parameters are listed in endpoint_dictionary.csv.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per participant per parameter per visit (Laboratory analysis dataset). |
| `PARAMCD` | Parameter Code | character | Required |  |  | Must match a PARAMCD in endpoint_dictionary.csv with SOURCE = adlb. |
| `PARAM` | Parameter | character | Optional |  |  | Defaults to the label in endpoint_dictionary.csv. |
| `AVISITN` | Analysis Visit (N) | numeric | Required |  |  | Must match a VISITNUM in visit_schedule. |
| `AVISIT` | Analysis Visit | character | Optional |  |  | Defaults to the visit label in study_config.yml. |
| `ADT` | Analysis Date | date | Optional |  |  | Date of the assessment. |
| `AVAL` | Analysis Value | numeric | Conditional: required for continuous parameters; required for binary unless AVALC is supplied |  |  | Numeric value; 1/0 for binary parameters. |
| `AVALU` | Analysis Value Unit | character | Optional |  |  | Units of AVAL; use CDISC UNIT codelist values (e.g., mmHg, beats/min, U/mL). |
| `ABLFL` | Baseline Record Flag | character | Conditional: required for change-from-baseline summaries | `Y` |  | Y on the baseline record; the app derives BASE and CHG. |
| `ANRLO` | Analysis Normal Range Lower Limit | numeric | Optional |  |  | Lower limit of normal. |
| `ANRHI` | Analysis Normal Range Upper Limit | numeric | Optional |  |  | Upper limit of normal. |
| `ANRIND` | Analysis Reference Range Indicator | character | Optional | `LOW`, `LOW NORMAL`, `NORMAL`, `HIGH NORMAL`, `HIGH`, `ABNORMAL` |  | Value relative to the normal range; feeds abnormality and shift tables. |
| `BNRIND` | Baseline Reference Range Indicator | character | Optional | `LOW`, `LOW NORMAL`, `NORMAL`, `HIGH NORMAL`, `HIGH`, `ABNORMAL` |  | Baseline value relative to the normal range. |

## Responses

`adrs.csv` | one row per participant x parameter x visit | ADaM ADRS (BDS)

Binary or categorical responses by visit (e.g., responder, success). Parameters are listed in endpoint_dictionary.csv.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per participant per parameter per visit (Response analysis dataset). |
| `PARAMCD` | Parameter Code | character | Required |  |  | Must match a PARAMCD in endpoint_dictionary.csv with SOURCE = adrs. |
| `PARAM` | Parameter | character | Optional |  |  | Defaults to the label in endpoint_dictionary.csv. |
| `AVISITN` | Analysis Visit (N) | numeric | Required |  |  | Must match a VISITNUM in visit_schedule. |
| `AVISIT` | Analysis Visit | character | Optional |  |  | Defaults to the visit label in study_config.yml. |
| `ADT` | Analysis Date | date | Optional |  |  | Date of the assessment. |
| `AVAL` | Analysis Value | numeric | Conditional: required for continuous parameters; required for binary unless AVALC is supplied |  |  | Numeric value; 1/0 for binary parameters. |
| `AVALC` | Analysis Value (C) | character | Conditional: required for categorical parameters |  |  | Character value (e.g., RESPONDER). |

## Vital signs

`advs.csv` | one row per participant x parameter x visit | ADaM ADVS (BDS)

Vital signs by visit, with normal ranges. Parameters are listed in endpoint_dictionary.csv.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | One row per participant per parameter per visit (Vital Signs analysis dataset). |
| `PARAMCD` | Parameter Code | character | Required |  |  | Must match a PARAMCD in endpoint_dictionary.csv with SOURCE = advs. |
| `PARAM` | Parameter | character | Optional |  |  | Defaults to the label in endpoint_dictionary.csv. |
| `AVISITN` | Analysis Visit (N) | numeric | Required |  |  | Must match a VISITNUM in visit_schedule. |
| `AVISIT` | Analysis Visit | character | Optional |  |  | Defaults to the visit label in study_config.yml. |
| `ADT` | Analysis Date | date | Optional |  |  | Date of the assessment. |
| `AVAL` | Analysis Value | numeric | Conditional: required for continuous parameters; required for binary unless AVALC is supplied |  |  | Numeric value; 1/0 for binary parameters. |
| `AVALU` | Analysis Value Unit | character | Optional |  |  | Units of AVAL; use CDISC UNIT codelist values (e.g., mmHg, beats/min, U/mL). |
| `ABLFL` | Baseline Record Flag | character | Conditional: required for change-from-baseline summaries | `Y` |  | Y on the baseline record; the app derives BASE and CHG. |
| `ANRLO` | Analysis Normal Range Lower Limit | numeric | Optional |  |  | Lower limit of normal. |
| `ANRHI` | Analysis Normal Range Upper Limit | numeric | Optional |  |  | Upper limit of normal. |
| `ANRIND` | Analysis Reference Range Indicator | character | Optional | `LOW`, `LOW NORMAL`, `NORMAL`, `HIGH NORMAL`, `HIGH`, `ABNORMAL` |  | Value relative to the normal range; feeds abnormality and shift tables. |
| `BNRIND` | Baseline Reference Range Indicator | character | Optional | `LOW`, `LOW NORMAL`, `NORMAL`, `HIGH NORMAL`, `HIGH`, `ABNORMAL` |  | Baseline value relative to the normal range. |

## Protocol deviations

`addv.csv` | one row per deviation | ADaM ADDV (OCCDS)

One row per protocol deviation: coded term, MAJOR/MINOR category, and date.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `STUDYID` | Study Identifier | character | Optional |  |  | Study identifier. |
| `USUBJID` | Unique Subject Identifier | character | Required |  |  | Participant. |
| `DVSEQ` | Sequence Number | integer | Optional |  |  | Unique within participant. |
| `DVTERM` | Protocol Deviation Term | character | Optional |  |  | Description of the deviation. |
| `DVDECOD` | Protocol Deviation Coded Term | character | Required |  |  | Coded deviation category (e.g., INCLUSION CRITERIA, VISIT OUT OF WINDOW); tables use whatever terms are present. |
| `DVCAT` | Category for Protocol Deviation | character | Required | `MAJOR`, `MINOR` |  | MAJOR or MINOR (importance), as in random.cdisc.data. |
| `DVSCAT` | Subcategory for Protocol Deviation | character | Optional |  |  | Subcategory. |
| `DVREAS` | Reason for Deviation | character | Optional |  |  | Reason the deviation occurred. |
| `ASTDT` | Analysis Start Date | date | Required |  |  | Date the deviation occurred. |

## Arms

`config/arms.csv` | one row per arm | Template

The trial's arms: code, name, the coded label used in the closed report (Group A, B, ...), display order, reference arm, and allocation ratio.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `ARMCD` | Planned Arm Code | character | Required |  |  | Short code for the arm. *Report: CLOSED only* |
| `ARM` | Description of Planned Arm | character | Required |  |  | Label used in the unblinded closed report. *Report: CLOSED only* |
| `ARMCODED` | Coded Arm Label | character | Required |  |  | Label used in the coded closed report (e.g., Group A). Must not reveal the arm. *Report: CLOSED only* |
| `ARMORD` | Arm Display Order | integer | Required |  |  | Column order of the arm in tables and figure legends. *Report: CLOSED only* |
| `REFFL` | Reference Arm Flag | character | Required | `Y`, `N` |  | Y for exactly one arm: the comparator for risk differences and hazard ratios. *Report: CLOSED only* |
| `ALLOCRAT` | Allocation Ratio | numeric | Optional |  |  | Planned allocation weight (e.g., 1 and 1 for 1:1). *Report: CLOSED only* |

## Endpoint dictionary

`config/endpoint_dictionary.csv` | one row per parameter | Template

Every outcome the report summarizes: where it is, what type it is, which section and level (primary, secondary, ...) it belongs to, and when it is assessed. Add a row to add an outcome.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `SOURCE` | Source Dataset | character | Required |  |  | Dataset that holds the parameter: any dataset name listed under files: in study_config.yml (e.g. adtte, adlb, or a trial's own adeg). Together with PARAMCD it identifies the endpoint. |
| `PARAMCD` | Parameter Code | character | Required |  |  | Parameter code, unique within SOURCE. |
| `PARAM` | Parameter | character | Required |  |  | Label shown in the report. |
| `TYPE` | Endpoint Type | character | Required | `tte`, `continuous`, `binary`, `categorical`, `ordinal` |  | Determines the summary. tte: Kaplan-Meier and cumulative incidence curves, median time to event, log-rank test, hazard ratio. continuous: summary statistics and violin plots by visit, t-test or one-way linear model, difference in mean change. binary, categorical: counts and percentages by visit, Pearson chi-square (binary also gets a risk difference). ordinal: as categorical, with the Cochran-Mantel-Haenszel mean score test (ORDINAL_TEST in R/settings.R). See R/app_outcomes.R. |
| `UNIT` | Units | character | Optional |  |  | Units of the value. |
| `SECTION` | Report Section | character | Required | `Efficacy`, `Safety`, `Other` |  | Report section where the endpoint appears. |
| `LEVEL` | Endpoint Level | character | Required | `PRIMARY`, `SECONDARY`, `EXPLORATORY`, `SAFETY` |  | PRIMARY, SECONDARY, EXPLORATORY, or SAFETY, as in the protocol. Printed in table titles so readers know the status of each result. EXPLORATORY endpoints get descriptive summaries only (no p-values or confidence intervals for the arm comparison). |
| `DIRECT` | Favorable Direction | character | Optional | `higher_better`, `lower_better` |  | Which direction is favorable; used for annotation only. |
| `VISITS` | Assessment Visits | character | Optional |  |  | Pipe-separated VISITNUMs at which the parameter is assessed; blank = every scheduled visit. |
| `ORDER` | Display Order | integer | Optional |  |  | Order within the report section. |
| `OUTLIER_SCALE` | Outlier Check Scale | character | Optional | `LINEAR`, `LOG` |  | Scale for the outlier check of a continuous parameter: LINEAR (default when blank) or LOG. Use LOG for right-skewed variables such as many lab values; values of zero or below are then reported as not checked. Fences are shown in the original units. |
| `CATEGORIES` | Outcome Categories | character | Conditional: recommended when TYPE is ordinal (gives the order) |  |  | Pipe-separated AVALC values in display order (lowest to highest for ordinal outcomes), e.g. NONE\|MILD\|MODERATE\|SEVERE. Blank: values in alphabetical order. |

## Sites

`config/sites.csv` | one row per site | Template

The trial's sites: code, name, activation and closure dates, and enrollment target. Used for sites active, enrollment projections by site, and site-level date checks.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `SITEID` | Study Site Identifier | character | Required |  |  | Site code, as used in adsl.csv and screening.csv. |
| `SITENAME` | Site Name | character | Optional |  |  | Name shown in reports; the site code is shown if blank. |
| `ACTIVDT` | Site Activation Date | date | Required |  |  | Date the site was activated (open to enrollment). A site counts as active at a data version if activated on or before the data date and not closed. No participant may be randomized at a site before this date. |
| `CLOSEDT` | Site Closure Date | date | Optional |  |  | Date the site closed to enrollment, if it has. |
| `TARGETN` | Site Enrollment Target | integer | Optional |  |  | Planned number of participants at the site; used for projections by site. Targets need not add up exactly to the study target. |

## Dataset dictionary

`config/dataset_dictionary.csv` | one row per data file | Template

One row per data file and dictionary: its label (shown in the app and report), what one row represents, whether it is needed, and a description. Add a row for any file you add.

| Variable | Label | Type | Needed? | Allowed values | Units | Description |
| --- | --- | --- | --- | --- | --- | --- |
| `dataset` | Dataset Name | character | Required |  |  | Name of the data file as listed under files: or dictionaries: in study_config.yml (e.g. adsl). |
| `file` | File | character | Required |  |  | File name or path, as in study_config.yml. |
| `label` | Dataset Label | character | Required |  |  | Short readable name shown in the app and the report (e.g. Adverse events). Every data file needs one. |
| `one_row_per` | One Row Per | character | Optional |  |  | What one row represents (e.g. Event; Participant x parameter x visit). |
| `core` | Needed? | character | Optional | `Required`, `Optional` |  | Whether the app needs this file. |
| `changes_by_version` | Changes Each Data Version | character | Optional | `Y`, `N` |  | Y for data files that change with every data version; N for fixed configuration files. |
| `standard` | Standard | character | Optional |  |  | Data standard the file follows (e.g. ADaM ADAE (OCCDS)). |
| `description` | Description | character | Optional |  |  | One or two sentences on what the file holds. |

## Endpoints in the example

Rows of `config/endpoint_dictionary.csv`. Add a row to add an outcome to the report.

| Code | Name | Dataset | Type | Unit | Section | Level | Visits | Outlier check scale |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| `TTPE` | Time to primary event | `adtte` | tte | days | Efficacy | PRIMARY |  | LINEAR |
| `TTSAE` | Time to first serious adverse event | `adtte` | tte | days | Safety | SAFETY |  | LINEAR |
| `SCOREA` | Score A | `adqs` | continuous | points | Efficacy | SECONDARY | 0, 3, 6, 12 | LINEAR |
| `BIOMB` | Biomarker B | `adlb` | continuous | U/mL | Efficacy | EXPLORATORY | 0, 6, 12 | LOG |
| `RSP` | Response | `adrs` | binary |  | Efficacy | SECONDARY | 3, 6, 12 | LINEAR |
| `SUCC12` | Success at month 12 | `adrs` | binary |  | Efficacy | SECONDARY | 12 | LINEAR |
| `SEVCAT` | Symptom severity | `adrs` | ordinal |  | Efficacy | SECONDARY | 3, 6, 12 | LINEAR |
| `SYSBP` | Systolic Blood Pressure | `advs` | continuous | mmHg | Safety | SAFETY | 0, 3, 6, 12 | LINEAR |
| `DIABP` | Diastolic Blood Pressure | `advs` | continuous | mmHg | Safety | SAFETY | 0, 3, 6, 12 | LINEAR |
| `PULSE` | Pulse Rate | `advs` | continuous | beats/min | Safety | SAFETY | 0, 3, 6, 12 | LINEAR |
