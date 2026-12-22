# Linked hospital records (HES)

`react_hes()` returns REACT's linked Hospital Episode Statistics for a set of
participants: admitted patient care (one row per episode) and outpatients (one
row per appointment). Records cover April 2015 to March 2023, the period of
REACT's linked HES. As with `react_extract()`, only the source changes between
synthetic and real data.

```r
source <- react_synthetic(n_per_round = 1000L, seed = 1L)
result <- react_extract(source, families = "people-households/demographics")
hes <- react_hes(source, result)

apc <- hes$NHSE_HES_ADMITTED_PATIENTS
op  <- hes$NHSE_HES_OUTPATIENTS
```

In the secure environment, use the same code with `source <- react_oracle(con)`.
`react_hes()` then queries the real tables for the participants'
`SUBJECT_ID`s, 1,000 at a time. Use `columns` to fetch only what you need:

```r
hes <- react_hes(source, result, tables = "apc",
                 columns = c("ADMIDATE", "DISDATE", "ADMIMETH", "DIAG_4_01", "DIAG_4_CONCAT"))
```

> **Synthetic data are for learning and writing code, not for findings.** The
> records are fictional, made from summary tables rather than anyone's records.

## How the tables match the real data

| Real table | Rows | Columns |
|---|---|---|
| `NHSE_HES_ADMITTED_PATIENTS` | Episodes (spells can have several) | 239 |
| `NHSE_HES_OUTPATIENTS` | Appointments | 147 |

Synthetic tables have the real column names, order and types:

- dates are `POSIXct` at UTC midnight;
- Oracle `NUMBER` columns are double;
- text columns are character.

This follows odbc's usual mapping of Oracle types (to confirm in the enclave).
`SUBJECT_ID` keeps the type of the participants' IDs.

Codes use HES formats:

- ICD-10 without the dot (`J181`, `I10X`), in `DIAG_4_01`–`DIAG_4_12`, with
  every code in `DIAG_4_CONCAT`;
- OPCS-4 procedures (`X292`), with `-` for no procedure;
- `R69X` for an outpatient appointment with no diagnosis recorded.

## What the synthetic records capture

By default, each person's records depend on their age and sex in the REACT
data, and on nothing else in it. Their age is taken to apply on 1 April 2021
(or on `age_date`, if you give one), so they age through the records. Their
REACT ethnic group fills `ETHNOS`. Nothing else changes a person's records
unless you ask for it: see "Building your own relationships into the records"
below.

- **Who uses hospitals, and how much.** Admission and appointment rates depend
  on age and sex. Some people use hospitals far more than others, and people
  admitted more often also have more outpatient appointments. Calibrated so
  that, for the synthetic REACT participants, these match REACT's linked HES:
  - records per person and the share of people with any record;
  - the age distribution;
  - the sex split.
- **When.** Yearly trends, the drop in admissions in spring 2020, and COVID-19
  admissions (U07.1/U07.2) following REACT's monthly counts from February 2020.
- **Hospital stays.**
  - Spells made of one or more episodes, day cases and length of stay.
  - Admission method and source, discharge method and destination.
  - In-hospital deaths; nothing happens to a person after they die in hospital.
- **Diagnoses and procedures.** They depend on age, sex and admission type,
  following national HES 2023-24 statistics. Older patients have more
  secondary diagnoses. A code that only one sex can have, such as a pregnancy
  or prostate code, is never given to the other.
- **Specialty.** `MAINSPEF` and `TRETSPEF` fit the patient: obstetrics and
  midwifery go to women aged 15 to 49, gynaecology to women and girls from 10,
  paediatric specialties to under-18s and elderly medicine to people aged 65
  or over. Their age and sex are taken at the start of the spell or outpatient
  course. How common each specialty is among the people it sees is an
  assumption: its overall frequency divided by those people's share of
  national hospital episodes.
- **Outpatient courses.** A first attendance, then follow-ups in the same
  specialty and provider.

## What they do not capture

- **Other columns are independent of each other.** Provider, commissioner,
  HRG, geography and similar columns take plausible values chosen
  independently. Residence fields stay the same for a person. Provider and
  specialty stay the same within a spell or outpatient course. Specialty
  does not follow the diagnosis, and `MAINSPEF` and `TRETSPEF` are chosen
  separately.
- **No link to the rest of the REACT data, unless you build one.** By
  default, test results, symptoms, pre-existing conditions, recent hospital
  attendance (`HOSP01`–`HOSP05`) and vaccination have no effect on a person's
  records. A positive synthetic swab does not make a later COVID-19 admission
  more likely, and someone who reported diabetes is no more likely to have a
  diabetes code than others of the same age and sex. Ethnicity affects only
  `ETHNOS`.
- **No deaths outside hospital**, and no mortality register. If you give a
  `death_date`, a person's records stop on it (see below).
- **No GP, A&E or critical care records** from `react_hes()`.
  `react_signal_records()` writes simple GP and death registration tables for
  outcomes you simulate (see `SIGNAL.md`).
- **Some differences from REACT's aggregates:**
  - emergency admissions are 37% of episodes, against REACT's 33%;
  - delivery episodes are 1.2%, against 3.2%;
  - outpatient appointments are 20.8 per person, against 22.0.

  See `scripts/hes/VALIDATION.md` in the source repository.

## Differences that come only from age and sex

This section describes the default records, with none of the options in the
next section.

Synthetic pre-existing conditions, and PCR and antibody results, also depend
on age (see `CONDITION_AGE_GRADIENTS.md`). So crude comparisons between survey
answers and hospital records show differences that disappear once age and sex
are allowed for. In 50,000 synthetic people in each of REACT-1 rounds 8 and
17, people who reported diabetes, against those who did not:

| | Crude | Adjusted for age group and sex |
|---|---|---|
| Had an admission in 2021 | 29% against 23% (odds ratio 1.4) | odds ratio close to 1 |
| Had a diabetes code (E10–E14) | 28% against 18% (odds ratio 1.8) | odds ratio close to 1 |

Use this to practise adjusting for confounding. The figures describe the
generator, not REACT participants.

## Building your own relationships into the records

To test analysis code against a known answer, you can decide parts of a
person's synthetic records yourself. Everything here is optional and applies
to synthetic sources only. Without it, the records are exactly the default
ones described above, and the same seed gives the same records as before.

All of it needs your own `people` data frame (`SUBJECT_ID`, `sex`, `age`, and
optionally `age_date` and `ethnicity`), which may carry two more columns:

| Column | Meaning |
|---|---|
| `activity` | Relative rate of hospital contact. 1 is the usual rate for the person's age and sex; 2 gives twice as many admissions and outpatient courses on average. Missing is read as 1. |
| `death_date` | The date the person dies. They have no admission, episode or appointment after it. A stay in progress on that date ends on it as an in-hospital death (`DISMETH` `"4"`, `DISDEST` `"79"`). |

The generator draws no in-hospital death of its own for a person with a
`death_date`. People without one can still die in hospital, as by default. To
know every death, give everyone a `death_date`, with a far-future date for
people who do not die.

### Outcomes you own

`onsets` and `codes` fix the date on which each person first has a hospital
record of chosen outcomes:

- `codes` has `outcome_id`, `coding_system` and `code`. Rows with
  `coding_system` `"ICD10"` are used, each code as a prefix after removing
  dots: `I63` covers `I630` to `I639`, and one letter covers a chapter. The
  reactAtlas `codes.csv` can be passed as it is; rows with `active` `FALSE` or
  `source_group` `"death"` are left out. Every outcome with a row is "owned".
- `onsets` has one row per person and outcome: `SUBJECT_ID`, `outcome_id`,
  `onset_date` and `source`, as `react_signal_onsets()` returns them.

```r
source <- react_synthetic(n_per_round = c(REACT1_R08 = 10L), seed = 1L)
people <- data.frame(SUBJECT_ID = 1:2000, sex = c("Female", "Male"), age = 40:79,
                     activity = 1, death_date = as.Date("2100-01-01"))
# invented values
codes <- data.frame(outcome_id = "stroke", coding_system = "ICD10", code = c("I63", "I64"))
onsets <- data.frame(SUBJECT_ID = c(1, 2, 3), outcome_id = "stroke",
                     onset_date = as.Date(c("2021-06-01", "2022-02-10", "2019-11-05")),
                     source = c("hes_apc", "hes_op", "gp"))
hes <- react_hes(source, people, onsets = onsets, codes = codes,
                 columns = c("ADMIDATE", "APPTDATE", "DIAG_4_01", "DIAG_4_CONCAT"))
attr(hes, "onsets_not_written")
```

With these arguments:

- **No code of an owned outcome appears before the person's onset.** It is
  removed from every admission dated (`ADMIDATE`) and every appointment dated
  (`APPTDATE`) before the onset, and from everyone with no onset. From the
  onset date, the person's records can hold the code as they otherwise would.
  A code that belongs to several owned outcomes stays only once the person
  has reached all of them.
- **The diagnosis columns stay consistent.** The next code moves up, and
  `DIAG_4_01`–`DIAG_4_12`, `DIAG_3_01`–`DIAG_3_12`, the two `CONCAT` columns,
  `DIAG_COUNT`, and the outpatient `DIAG_01`–`DIAG_12` and `NODIAGS` all agree.
  An episode left with no code gets `R69X`, as an outpatient appointment with
  no diagnosis does. The external cause columns of admissions (`CAUSE`,
  `CAUSE_3`, `CAUSE_4`) are blanked by the same rule.
- **An onset with source `"hes_apc"` becomes an admission on `onset_date`.**
  The primary diagnosis of its first episode is a code of the outcome, chosen
  by the national mix for the person's age and sex among the outcome's codes.
  Admission method, length of stay, further episodes, secondary diagnoses,
  procedures and the other columns are filled as for any admission with that
  diagnosis. Other admissions move so that none overlaps it. Two onsets of one
  person on the same day share a spell, as the first two episodes.
- **An onset with source `"hes_op"` becomes an appointment on `onset_date`**
  with a code of the outcome in `DIAG_4_01`, as the first attendance of a
  course.
- **An onset with any other source** (such as `"gp"` or `"deaths"`) is taken
  to be recorded elsewhere on that date. No hospital record is written, and
  the outcome's codes are allowed from then on.
- An outcome whose codes are all unknown to the national figures (for example
  `U09.9`) is written with its listed codes, padded to four characters with
  `X`.

Removal leaves every other random draw as it was: with `codes` and no
`onsets`, the records are the default ones without the owned codes.

### Onsets that are not written

The result has an `"onsets_not_written"` attribute: the rows of `onsets` for
which no record was written, with a `reason`. It has no rows when every onset
was written.

| `reason` | When | The person is treated as |
|---|---|---|
| `before_window`, `after_window` | A `"hes_apc"` or `"hes_op"` onset outside April 2015 to March 2023 | having no onset |
| `before_birth` | A `"hes_apc"` or `"hes_op"` onset before the person's birth | having no onset |
| `no_icd10_code` | A `"hes_apc"` or `"hes_op"` onset of an outcome with no usable ICD-10 row | having no onset |
| `code_conflict` | Every code of the outcome also belongs to another owned outcome the person has not reached by then | having no onset |
| `after_death` | Any onset after the person's `death_date`, or after an in-hospital death the generator drew | having the onset (there are no later records) |
| `table_not_requested` | A `"hes_op"` onset when `tables = "apc"`, or the reverse | having the onset |
| `person_not_in_people` | The `SUBJECT_ID` is not in `people` | not applicable |

Where the person is treated as having no onset, none of the outcome's codes
appear in their records. Remove those rows from your own table of onsets (or
give them another source before the call), so that it still says when each
outcome is first recorded.

### Points to plan for

- Ask for both tables in one call. A person's records are not the same in a
  second call for a different set of tables, people or chunk size.
- Onset dates before April 2015 cannot be hospital records. Give them a
  source other than `"hes_apc"` and `"hes_op"`.
- Pass only the outcomes that hospital records can hold. A list that covers a
  whole chapter removes that chapter from everyone without the onset.
- When one owned outcome's list lies inside another's (say ischaemic stroke
  inside any stroke), an onset of the narrower one can be written only once
  the person has reached the wider one.
- With `columns`, only those columns of each chunk of people are kept, so a
  few columns of many people need little memory.
- Read in-hospital deaths from the admitted patient table as the rows with
  `DISMETH` `"4"` (the last episode of the stay; `DISDEST` is `"79"`). The
  date of death is `DISDATE`.

## Sources

The profile behind the synthetic records (`extdata/hes-profile.rds`) contains:

- Public sector information licensed under the
  [Open Government Licence v3.0](https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/),
  © Crown copyright:
  - NHS England artificial HES data (admitted patient care and outpatients,
    February 2023 v1);
  - NHS England, Hospital Admitted Patient Care Activity 2023-24 (diagnosis
    and procedure open data).
- Aggregates of REACT's linked HES tables that passed output checking in the
  REACT secure environment:
  - column layout;
  - value frequencies from counts of at least 10, rounded to 5;
  - completeness and 5th–95th percentiles;
  - monthly COVID-19 admission counts.

  No records, identifiers or small counts.

How the profile is built, and its assumptions, are in `scripts/hes/README.md`
in the source repository.
