# Synthetic REACT Clinical Study data

Status: updated 8 December 2026. The generator runs on the bundled profile
`clinical-profile-v1` (formally approved for release on 5 November 2026), on a
local inventory candidate (`clinical-inventory-v1.2`) for development, or on
invented fixtures in the tests. [Still open](#still-open) lists what it doesn't
generate yet.

`react_clinical()` returns the REACT Clinical Study's wrangled release: the
nested list that the canonical wrangling pipeline saves as
`ge_lc_wrangled.rds`. `react_clinical_omics()` returns the omics files for the
same synthetic cohort. As with `react_extract()` and `react_hes()`, only the
source changes for the wrangled list:

```r
profile <- react_clinical_profile()          # bundled, or REACTEXTRACT_CLINICAL_PROFILE
source  <- react_synthetic(seed = 1L)
gelc    <- react_clinical(source, profile = profile)
omics   <- react_clinical_omics(source, sources = "proteomics", profile = profile)

gelc$registration_data
gelc$clinic_data$clinical_tests
```

In the enclave, the same code reads the real list:

```r
source <- react_wrangled(file.path(Sys.getenv("REACT_DATA_ROOT"), "metadata", "ge_lc_wrangled.rds"))
gelc   <- react_clinical(source)
```

Given a profile as well, `react_clinical()` checks the real tables against its
inventory and warns about any table whose column names, order or classes
differ, which is how drift between the synthetic and real structure shows up.
The omics files have no real-data path yet: in the enclave, read them from
their files (the kit's `sources.R` lists the paths).

> **Synthetic data are for learning and writing code, not for findings.**
> Never present results computed on them as REACT results.

## Decisions this design follows

| Decision | Choice |
|---|---|
| Hub H08 | Reproduce the analysis-ready layer: table and column names, order, types, codings and keys |
| Hub H09 | The generator lives in reactextract behind the source interface. A profile from REACT aggregates is bundled only when it has no counts below 10, is checksum-pinned and has an approval record. Suppressed counts are treated as zero |
| Hub H13 | react_twin uses this generator and doesn't copy it |
| Open decision 1 (3 November 2026) | Students load the **wrangled list as it is**. If a flat release is built later, it is a reactextract function that runs on the real and the synthetic list alike, so this generator doesn't change |
| Open decision 2 (3 November 2026) | The cohort **links to reactextract's synthetic people**: it is drawn from the people of a `react_synthetic()` source, so linked synthetic records can be generated for the same people |
| Open decision 4 (3 November 2026) | The Clinical Study comes **before** further NHS linkage (GP records) for term 2 |

## Where the profile comes from

The input is the checked output of the enclave inventory kit. The
`clinical-inventory-v1.2` candidate (passed output checking on 5 November
2026) profiles all 25 sources with kit v1.2. It replaces the first run (2
November) and the v1.1 supplement (3 November), which re-ran the sources that
had stopped on kit bugs. Each candidate has an `inventory/` folder
(structure) and a `profile/` folder (distributions). The kit's `README.md`
and `REVIEWER.md` explain each file.

The candidate itself is never distributed:

- `scripts/clinical/01_build_clinical_profile.R` builds the bundled profile
  `clinical-profile-v1` (`inst/extdata/clinical-profile.rds`) from it: only
  what the generator reads, suppressed level counts as zero, and a check that
  no count of people or rows lies between 1 and 9. `profile$sources` records
  the SHA-256 of every candidate file. `scripts/clinical/README.md` lists what
  is kept and left out, and `DISCLOSURE_REVIEW.md` what would become public;
- by default, `react_clinical_profile()` returns the bundled profile, but only
  when `inst/extdata/clinical-profile-approval.csv` says `formally_approved`
  and its SHA-256 matches the one pinned in `R/clinical_profile.R` (as for
  `hes-profile-v1`);
- for development, `react_clinical_profile(path)` (by default
  `REACTEXTRACT_CLINICAL_PROFILE`) reads a candidate folder and verifies its
  `manifest.csv` checksums. The profile's `version` is then the kit version
  recorded in `00_sources.csv`. Files a candidate lacks (an earlier kit wrote
  fewer) read as empty tables;
- the package's tests use a small invented candidate in the v1.2 layout
  (`tests/testthat/fixtures/clinical-candidate/`, written by
  `make-clinical-candidate.R` beside it). It copies the kit's file layout and
  disclosure rules, not REACT content: table paths, column names and values
  are invented;
- nothing from the candidate beyond the approved profile is committed. The
  release profile produces the same synthetic data as the candidate it was
  built from (a test checks this on the fixture).

## The wrangled list

Every leaf of the wrangled list that `inventory/02_structure.csv` names is
generated at the same path. A full-scale run on the local v1.2 candidate gives
every table the inventory's column names, order and classes.

The leaves are of several kinds, each recognised from the inventory rather
than by name:

| Kind | How it is recognised | Synthetic rows |
|---|---|---|
| Person tables | `has_persons` in `03_tables.csv` | The table's number of main-cohort people and other registrants, scaled by `n`; several rows per person where the rows-per-person bands say so |
| Tables without people | No person key | The inventory's row count |
| Population tables | Person-level, with more than twice as many people as registered (the whole REACT study) | One row for every person in the synthetic REACT population, the cohort included |
| Branch tables | A subtree mirroring top-level tables (registrants who weren't REACT participants) | Their own small group of invented people, with nine-digit IDs from 900,000,001; a structure-only table borrows the distributions of the table it mirrors |
| Suppressed tables | Blank row or people count | No rows (suppressed counts are zero), with the right columns |
| Values | A leaf that isn't a data frame (such as a date limit) | One value: a date whose name says min or max takes the first or last day of the released months of related tables; anything else is missing |

Column classes (`numeric`, `integer`, `character`, `logical`, `Date`,
`POSIXct`, `factor`) are copied. Tibble classes are copied (no tibble package
needed); a `data.table` becomes a plain `data.frame`, since a `data.table`
can't be made correctly in base R.

Each column's values depend on its role in `04_columns.csv`:

| Role | Synthetic values |
|---|---|
| `identifier` | The person key (`subject_id`, however written) comes from the person. Other identifiers take a shape from `14_id_shapes.csv` (letters to `A`, digits to `9`), unique per person and the same in every table |
| `categorical` | Released levels and counts from `11_categorical.csv` |
| `coded_numeric` | Levels from `11_categorical.csv` where present, otherwise as `continuous` |
| `continuous` | Quantiles from `10_numeric.csv`, with its decimals, share of whole numbers and missing codes (`-77`, `-91`, `-92`, `-99`, `-66`, `-555`, `-999`) |
| `date` | Timing intervals where they apply (below), otherwise month counts from `13_date_months.csv` (or month quantiles in `12_date_summary.csv`) with a uniform day; `POSIXct` columns also get a uniform time of day, in UTC (to confirm against the real list) |
| `high_cardinality` | Shapes from `14_id_shapes.csv` where present, otherwise placeholders such as `column_017` |
| `free_text` | `"Synthetic free text"`, at the column's completeness |
| `empty`, `withheld` | Missing throughout; withheld columns (such as dates of birth) are never generated |

Each column is missing at the rate `04_columns.csv` gives. A blank count
there is suppressed and counts as zero.

## People and anchors

**People.** The generator extracts the source's synthetic people
(`people-households/demographics`) as the synthetic REACT population. The
cohort's registrants are drawn from its adults with a recorded sex, weighted
so that age group and sex follow the anchors' counts. Each clinical
`subject_id` is a whole number made from the person's reactextract
`SUBJECT_ID`: `100000000 + 1000000 × round index + person number`, which has
the real key's type (double, nine digits) and can be reversed.
`react_clinical_subject_id()` gives the `subject_id` of each `SUBJECT_ID`.
`people` can be supplied instead as a data frame (`SUBJECT_ID`, `sex`, `age`)
or an extraction result. When it holds exactly `n` adults with a recorded
sex, all of them are registrants (see Supplying the cohort).

**Anchors.** The kit profiles by seven anchors (sex, age group, long COVID
group, registration route, study, ethnicity, main-cohort membership), named in
`inventory/01_context.csv`. The kit takes them from `combined_data_set.rds`,
so their counts are in that source's rows, which the generator reads. Each
registrant gets all seven: sex and age group from the person; main-cohort
membership for the right number of registrants (weighted by age group); the
others drawn from their counts by age group, sex and main cohort. Anchor
columns that appear in a table hold the person's anchor. People in a
population table who didn't register have "(missing)" anchors (and aren't in
the main cohort), as in the kit, whose anchors exist only for registrants.

**Membership.** Each table takes its people from one ranking per visit, so
tables of a visit nest. The follow-up group is drawn from the main cohort,
weighted by long COVID group so that its mix matches the follow-up tables'.
Tables with more people than registrants are capped at the registrants.

**Availability.** Each main-cohort member gets availability flags from the
kit's patterns (`16_availability_patterns.csv`): one pattern per group of
flags (baseline, follow-up, linkage, later studies), in proportion to its
count, with follow-up patterns only for the follow-up group. Suppressed
patterns count as zero. The flags decide who has omics samples (below).

## Supplying the cohort

A `people` data frame can fix what the generator would otherwise draw for a
person, so that the Clinical Study cohort agrees with data made elsewhere for
the same people (their survey answers, or linked records). Every column is
optional, and a missing value leaves that person's draw as it is.

| Column | Fixes | Values (bundled profile) |
|---|---|---|
| `lc_group` | long COVID group anchor | `"Asymptomatic"`, `"Long COVID"`, `"Non-persistent symptoms"` |
| `route` | registration route anchor | `"GE"`, `"LC"` |
| `study` | study anchor | `"REACT-1"`, `"REACT-2"` |
| `ethnicity_group` | ethnicity anchor | `"asian"`, `"black"`, `"mixed"`, `"other"`, `"white"` |
| `onset_date` (a `Date`) | symptom-onset or infection date | any date |
| `survey_date` (a `Date`) | earliest registration: the day after it | any date; used only with `onset_date` |

The ethnicity anchor has its own column because `ethnicity` already holds the
reactextract label or HES code that `react_hes()` reads; `ethnicity` isn't
used here. A value that isn't a level of the profile's anchor is an error that
lists the levels. Sex and age group always come from the person's `sex` and
`age`.

**Who registers.** To make a given set of people the cohort, pass exactly
those people and `n = nrow(people)`: with exactly `n` adults who have a sex
and an age, everyone is drawn. `n` counts registrants; the main cohort and
the follow-up group are the profile's shares of them (10,760 and 2,070 of
13,415 in `clinical-profile-v1`), so 10,000 main-cohort members need
`n = 12467`. With a larger pool, registrants are drawn by the age-and-sex
weights, which in `clinical-profile-v1` leave out men under 65 and women aged
65 and over when the pool is large enough (their counts are hidden by
complementary suppression).

**Anchors.** A supplied anchor replaces the person's drawn one. The draw is
still made, so other people's anchors don't depend on who has a supplied
value. The anchor then acts as a drawn one does: anchor columns hold it
(`lc_categorical` and `registered_under` in `registration_data`,
`ethnic_new` in `original_react_data`, `lc_categorical` in the stacked
proteomics table), other columns follow it through their anchored
distributions, and the follow-up group is weighted by long COVID group. The
study anchor has no column of its own in the generated tables, so it acts
only through other columns' distributions.

**Onset date.** A supplied `onset_date` is the person's onset date wherever
the release records it:

- the date that starts the timing intervals (`onset_date_harmonised`, in
  `registration_data` and `infection_dates`) is the supplied date and is never
  missing for that person, and the columns exactly as complete as it (its
  source, `onset_date_source`) keep a value;
- other date columns of those tables named after onset or the infection date
  (`symptom_onset`, `onset_date_combined`, `onset_date_combined_clean`,
  `onset_date_harmonised_raw`, `react_infection_date`,
  `react_infection_date_raw`) hold the supplied date where they have a value;
  their missing values stay missing;
- `days_since_symptom_onset` is the registration date less the supplied date;
- in the population table (`infection_dates`) it applies to everyone in
  `people`, registrants or not.

Later dates follow it. Each timing interval that ends in a date (onset to
registration, registration to baseline clinic, onset to baseline blood,
baseline to follow-up) is read, for that person, from the part of the
interval's released distribution that puts the end date inside the months
the end date was released for. A person whose onset was early gets a long
interval and one whose onset was late a short one, so registration stays in
the registration period wherever an interval allows it. Where none does (an
onset after the registration period, say), the nearest 1% of intervals is
used, so the end date falls outside its released months rather than before
its start: registration is never before onset. In `clinical-profile-v1`
registration was released for January to September 2021, so an onset from
about September 2021 on gives a registration three to five weeks later, a
baseline visit the next day and a follow-up visit about three months after
that, later than the real visits. Intervals that start from the
onset date share one probability, so they keep their order (registration
before the baseline blood sample, for example). Then, for these people only:

- with a supplied `survey_date`, registration and the baseline blood sample
  fall after it. The Clinical Study recruited people from the REACT surveys,
  so nobody registered before theirs. The interval is read from the part of
  its distribution that ends after the survey, so people surveyed late
  register late; a survey after the registration period gives a registration
  outside its released months. The survey date isn't written to any column;
- a visit's date is never before its floor: the registration date for the
  baseline visit, the baseline visit's date for the follow-up visit;
- any other date in a table of that visit (the survey date, screening and
  consent times, the sample date) that would fall before the floor becomes
  the visit's date;
- interval dates are never placeholders.

People without a supplied onset date keep exactly the dates they had: every
random draw is still made for everyone, from the dates as they would be
without supplied ones. Dates that no interval reaches and that aren't in a
visit's table (vaccination dates, `when_positive`, the REACT-1/2 component
dates such as `react_covidb_date`, Pillar 2 test dates) are still drawn from
their own months and don't follow the supplied date.

## Values that agree with each other

Columns are drawn from their own distributions, linked by rank correlations.
That is not enough where two values have to agree, so two rules are applied to
each table afterwards:

- **Lipids.** LDL is handed out in the order of the Friedewald estimate from
  the same sample (total cholesterol less HDL less triglycerides / 2.2, in
  mmol/L), so it keeps its released distribution to within about 0.2 mmol/L.
  HDL and LDL never add up to more than total cholesterol.
- **Height and dominant hand.** At follow-up, `height_cm`, `height_m` and
  `grip_dominant_hand` keep the person's baseline value where both visits have
  one. Height differs by a measurement error with a standard deviation of 0.5
  cm (an assumption). Weight, waist and grip strength still change with the
  released correlation between visits.

## Planted signal

`react_clinical()` and `react_clinical_omics()` take
`signal = list(scores, loadings)`, which makes chosen features follow latent
scores of the people. It is for building data with a known answer; with
`signal = NULL` nothing changes.

- `scores`: a data frame with `SUBJECT_ID` (the reactextract ID, or the
  clinical `subject_id` as a whole number) and one numeric column per score,
  about standardised. People without a row, and missing scores, count as 0.
- `loadings`: a data frame with `table`, `feature`, `score` and `loading`.
  Each function uses the rows for its own tables and ignores the others, so
  one `signal` serves both.

`react_clinical_signal_targets()` lists every `table` and `feature` that can
be named:

| `table` | What it names | `feature` |
|---|---|---|
| `"proteomics/LCMS"`, `"proteomics/Olink"`, `"proteomics/Alamar"` | a measurement group of an omics source that holds several: the samples and values shared by its wide, long and stacked tables | the protein's name as any of those tables gives it (`crp`; for Olink also the `olink_id`, such as `OID20419`) |
| `"metabolomics_rpos"`, `"metabolomics_rneg"`, `"lipids"` | an omics source with one measurement group | the feature's column name (`"5"`, `BSL_11_HETE`) |
| a wrangled table's path, such as `"clinic_data/assay/assay_t0"` | that table | a numeric column drawn from a released distribution (`hba1c`) |

Omics sources whose samples belong to no one (the untargeted XCMS table and
the RNA-seq matrices) and person tables that aren't measurements (APOE4,
autoantibodies, genomics lookups) can't be loaded. Unknown tables, features
and scores are errors that list what is available.

**What a loading does.** A loaded feature's normal score `z` becomes

`z' = (sqrt(1 - sum(b^2)) * z + sum(b * s)) / sd`

where `b` are the feature's loadings, `s` the person's scores centred among
the table's rows (the group's samples, for omics), and `sd` the standard
deviation of the numerator given the covariance of those scores:
`sqrt(1 - sum(b^2) + b' Cov(s) b)`. `z'` has variance one, so the value read
from the feature's distribution has the released distribution. With one score
of variance one, the correlation of the feature's normal score with the score
is `b` (Spearman's rho is slightly smaller: `6 / pi * asin(b / 2)`); with
correlated or non-standard scores it is `Cov(s, b's) / (sd(s) * sd)`. The
squared loadings of a feature must sum to less than 1.

- **Omics.** The blend is applied to the group's normal scores, after the
  visit link and before they become probabilities, so every table of the
  group (wide, long and stacked; raw and normalised values) carries the same
  values. The same scores apply at both visits; the visit link is made at the
  correlation that leaves the feature's visit correlation as released. A
  loaded feature keeps its distribution and its missing values; its
  correlations with unloaded features shrink by `sqrt(1 - sum(b^2)) / sd`.
  Features that aren't loaded are identical to a run without the signal.
- **Wrangled tables.** A numeric column is blended on the ranks of its values
  (so after the anchors have acted), and mapped back to the column's overall
  quantiles by rank; a coded column drawn from levels (a 0/1 column, say) is
  blended on its probability before the anchors act, so its levels keep their
  shares. A person's value moves; missing values, missing codes and every
  other column stay as they were. To plant the same signal at both visits,
  give a row for each visit's table (`.../assay_t0` and `.../assay_t1`) with
  the same loading: the follow-up value is then linked to the part of the
  baseline value that isn't signal, at the correlation that keeps the
  released visit correlation. With only the baseline table loaded, the
  follow-up column carries the signal weakened by the visit correlation.

Signal is planted only in the main cohort's tables, not in the branches of
invented people.

## Dependencies

Fidelity goes on what analyses rely on (synthetic data plan, principle 4).

**On the anchors.** For each column, the anchored rows of `10_numeric.csv` and
`11_categorical.csv` give its distribution within each level of each anchor,
one anchor at a time:

- categorical columns: a person's level probabilities multiply the overall
  probabilities by each anchor's within-level ratio (a log-linear model with
  no interactions). Within an anchor level, a blank cell keeps the level's
  overall share and the released cells share the rest, except in a column
  that records the anchor itself (see Suppressed cells);
- numeric columns: each anchor's shift from the overall quantile function at
  the person's probability (the kit gives anchored quantiles from p10 to p90;
  the shift is held flat beyond) is added, and the values are then mapped back
  to the overall quantiles by rank. The anchors overlap (route, study and age
  group, for example), so added shifts overshoot; mapping back keeps the
  overall distribution while the anchors decide who is high or low. Checked
  against the profile's anchored medians, adding the shifts this way fits
  better than averaging them.

**Within tables (`18_correlations.csv`).** Columns of one table with rank
correlations are drawn from a Gaussian copula: Spearman's rho becomes a
Pearson correlation (`2 sin(pi rho / 6)`), the matrix is made positive
definite, and each column's normal score sets the probability at which its
anchor-conditional distribution is read.

**Between visits (`19_visit_pairs.csv`).** A family (such as clinical tests)
names a path element; a follow-up table's baseline table is its path with
`t1` changed to `t0`. For each column with a rank correlation, the follow-up
normal score is `r × baseline score + sqrt(1 − r²) × its own score` (with `r`
converted as above), so both the visit correlation and the follow-up table's
own correlations are approximately kept. The baseline score is that of the
person's baseline *value* (its mid-rank percentile), which carries the
anchors' effect: a column that follows an anchor at baseline but whose
anchored cells are suppressed at follow-up still tracks the baseline value. A follow-up table makes its baseline
table first, in that table's own random stream, so the same baseline is used
whichever tables are requested.

**Timing (`20_timing.csv`).** Each interval links two person-level dates.
Dates that only start intervals are drawn from their months; each end date is
its start date plus an interval drawn from the interval's quantiles. A start
or end in `combined_data_set.rds`, which isn't generated, is taken from the
first wrangled table holding the same column (for example the onset date in
the population table of infection dates). A date that is a placeholder doesn't
start an interval: another person's real date stands in for it. A person's
supplied onset date replaces the drawn start date, and that person's
intervals are read so that their end dates stay in the released months (see
Supplying the cohort).

**Placeholder dates.** Some date columns hold placeholders for unknown dates:
dates up to 1900-01-01 or in 9999 (the kit's cut-off from v1.2, and react-hub
H18's for HES and GP dates), mostly SPSS's zero date, 1582-10-14. Kit v1.2
counts them in `n_placeholder` (`12_date_summary.csv`) and leaves them out of
the date quantiles; their months stay in `13_date_months.csv`. They are kept
as real messiness (plan principle 5), so downstream code meets them as it
does in the real data:

- a placeholder month gives the placeholder date itself (1582-10-14 for
  October 1582, 9999-12-31 for December 9999, the first of the month
  otherwise), at its released share, including for dates set by intervals;
- where the placeholder months are suppressed one by one but their count
  isn't, 1582-10-14 is used at the counted share;
- a placeholder doesn't start an interval: another person's real date stands
  in for it.

## Omics

`react_clinical_omics()` returns each omics source shaped like the object read
from its file: a data frame for a CSV or a single table, or a named list for an
RDS holding several objects (the proteomics tables) or a tximport list of
RNA-seq matrices. It uses the same people as `react_clinical()` for the same
arguments.

**Samples.** A platform's samples at each visit (`30_omics_platform.csv`) go
to people with the matching availability flag: the baseline or follow-up flag
that shares a word with the platform's name, otherwise the flag with the
fewest people that still covers the samples wanted (so RNA-seq samples come
from people flagged in the sequencing manifests, a superset as in the real
data, and genotypes from people with a genome). Flags are matched by their
names in the profile; none is written in the code. Where the flagged people
are too few, others of the main cohort (or follow-up group) are drawn at
random.

**Visit pairs.** The kit profiles baseline and follow-up availability as
separate groups of patterns, so the flags alone give few people samples at
both visits
(148 of the 1,250 Olink follow-up samples, against all 1,250 in the real
file). A samples table's baseline and follow-up sample counts less its people
(`03_tables.csv`) give the number with both: follow-up samples are drawn
first, that many of them get a baseline sample too (those with the baseline
flag first), and the other baseline samples go to people without a follow-up
sample. Olink samples therefore all come in pairs, and nearly every Alamar,
LC-MS, metabolomics and lipid follow-up sample has a baseline sample, as in
the real files.

**Visit columns.** A samples table's column that records the visit (such as
`timepoint`, "First visit" or "Second visit") is recognised by its counts: a
categorical column with two released levels whose counts are the platform's
baseline and follow-up sample counts (to the kit's rounding). It holds each
sample's own visit; where both visits have the same count, the first level in
the kit's order is the baseline.

**Values.** For each platform, `33_omics_eigen.csv` and `34_omics_loadings.csv`
summarise the correlation of rank-based normal scores by up to ten components.
A sample's normal scores are

```
z = sum over components k of sqrt(eigenvalue_k) × s_k × loading_k + e
```

with `s_k` standard normal and `e` independent noise topping each feature up
to variance one. A follow-up sample is correlated feature by feature with the
same person's baseline sample (`36_omics_visit.csv`). Each feature's normal
score is read through its quantiles (`31_omics_features.csv`, which the kit
computes on the raw values; its `log2(x + 1)` transform is only for the
low-rank summary, which uses ranks), and set missing at the feature's share
missing.

**Shared measurements.** Platforms of one source with the same samples and
features (raw and normalised values, the same measurements in wide and long
tables, and each platform's rows in the table that stacks all three proteomics
platforms) form one group with one set of samples, sample IDs and
probabilities. Features are matched across a group by name, then by identical
quantiles (the stacked table names proteins differently but holds the same
values), then by position. Raw and normalised values therefore keep their
monotone relation, and the stacked table is built from the same generated
values as the platform tables, split by its platform column.

**Layouts.**

- Wide tables: the sample-level columns, then one column per feature.
- Long tables: one row per sample and feature. The kit profiles them as
  sample-level and row-level columns; `04b_source_columns.csv` (kit v1.2)
  then gives the source table's column order and classes. A row-level column
  that a samples table of the source also holds (such as a plate) describes
  the sample (one value per sample). Otherwise a column with no more distinct
  values than the whole table has features (all three platforms for the
  stacked table, allowing for the kit's rounding to 5) describes the feature,
  so a protein keeps one name, gene name and UniProt ID; the rest vary by
  row. Identifiers and names that describe samples or vary by row are drawn
  from as many distinct values as the profile gives (135 plates in the stacked
  table), not one per row.
- tximport lists: `abundance` (TPM, from the profile), `counts` (abundance
  times a length per gene, scaled to a library size per sample from
  `32_omics_samples.csv`), `length` and `countsFromAbundance`.
- Person-level tables (such as genotype carriers) are made like wrangled
  tables, from the people with the matching flag.
- Reference tables without people (such as the proteomics name lookup,
  protein summary and detectability table) are made from their profiles, with
  the inventory's row count, or no rows where it is suppressed. Their name
  columns hold the generated protein names, so they join to the tables: with
  two or more name columns, each row pairs a platform's own name for a
  protein with the stacked table's name for it (a lookup); a single name
  column holds the matched platform's own names, or else the stacked table's
  names. The pairing follows the generator's feature matching, not the real
  lookup.

Identifiers that share a name (ignoring case) with one in the wrangled list,
such as a barcode, take the person's value from there, so the files link.
Other identifiers of a samples table are unique per sample, except where the
profile gives fewer distinct values than samples: with about as many as
people (such as Olink's `u_passcode`) a person keeps one value, and otherwise
(plates, wells) the samples share a pool of that many values.

**Size and time.** At the profile's full size (13,415 registrants), all ten
sources together take about half a minute and hold 7 GB: the proteomics
tables 3.8 GB, the RNA-seq matrices 1.9 GB and 1.1 GB, the untargeted XCMS
table 0.2 GB. Generating them needs about 10 GB at the peak (proteomics alone
about 6 GB). Use `n` or `sources` for less.
Every call first extracts the source's synthetic people (about 15 seconds for
`react_synthetic()`'s default people); to generate sources in separate calls,
extract them once with
`react_extract(source, families = "people-households/demographics")` and pass
the result as `people`. `progress = TRUE` (the default in interactive
sessions) reports the cohort, each source and each object with elapsed time.

**Not linked.** The untargeted XCMS table has no sample IDs, so it is
generated unlinked: its samples belong to no one.

## Suppressed cells

The kit suppresses counts below 10 (zeros included), hides a second cell where
one hidden cell could be recovered, rounds other counts to 5, blanks
quantiles that rest on fewer than 30 values or fewer than 10 on either side,
and shows labels only when 10 people share them. The generator:

- reads every blank count as zero (H09). A level, pattern or table that is
  blank is never generated;
- interpolates quantile functions only through the quantiles released, with
  linear tails a quarter of the nearest step beyond the outermost one (and not
  below zero when no released quantile is negative). A column with fewer than
  two released quantiles is missing throughout;
- within an anchor level, gives a blank cell the level's overall share and
  rescales the released cells to the rest. Complementary suppression can blank
  a common level within an anchor level, so a blank there isn't evidence of a
  rare level; this uses no count that wasn't released. A whole anchor level
  that is blank falls back to the overall distribution;
- makes one exception, for a column that records an anchor itself: where,
  within every level of an anchor that has a released cell, the only released
  cell is the level with that anchor level's own label (`gender` within sex:
  "Female" within Female, "Male" within Male), the blank cells for the other
  anchor levels' labels are zeros. Nobody then has another level's label, so
  `gender` and `gender_group` agree with the person's sex and
  `lc_ever_categorical` with the long COVID group. Levels that are no anchor
  label (such as "Other") keep their overall share. Up to 0.7.0 these blanks
  got the overall share too, which made such columns nearly independent of
  the anchor;
- treats a blank `n_missing` in `04_columns.csv` as no missing values.

## Still open

- **Sources not generated.** The later questionnaires (2022, 2025), the
  Cognitron tests, the clinical cohort's extracts of NHS records, the
  identifier and linkage files and `combined_data_set.rds` aren't generated;
  `combined_data_set.rds`'s anchors and availability flags are used. Kit v1.2
  profiles them, so they could be added as person tables (the 2025
  questionnaire's `date` is now a date; the 2022 questionnaire's interview
  start and finish times are free text and would need inventing).
- **Omics gaps.** RNA-seq matrices have only the profiled genes (expressed in
  at least 10% of samples), and their samples don't yet link to people (the
  sequencing manifests, which map them, are workbooks and aren't generated).
  Component R² with visit, batch and anchors (`35_omics_r2.csv`), per-sample
  missingness and non-numeric tokens aren't used yet. Long tables' columns
  that the kit's tables don't hold are missing. Only the samples the kit
  mapped to cohort participants are generated, so samples it couldn't map
  (such as quality-control samples) are left out: a metabolomics table has
  12,235 rows where the real file has 14,680.
- **Person attributes in sample tables.** Columns of a samples table other
  than the anchors and linked identifiers (such as `gender`, `age_on_date` or
  long COVID status) are drawn for each sample, so a person's baseline and
  follow-up samples can disagree, and needn't match the wrangled list.
  Where complementary suppression hides a large level (such as "M" in the
  metabolomics tables' `GENDER`), that level is never generated (H09).
- **Missing values across tables.** Where the same measurement appears in two
  tables, its missing values are drawn separately for each. Only the lipids
  table has missing values in `clinical-profile-v1`, so this doesn't arise
  yet.
- **Cohort selection.** By default registrants are drawn from all synthetic
  adults, not only people with a positive test, and the population table's
  dates for people outside the cohort are drawn without regard to their
  synthetic test results. A caller can now choose the registrants and supply
  their anchors and onset dates (see Supplying the cohort), but the generator
  doesn't derive them from the survey answers itself. With a pool larger than
  `n`, the age-and-sex weights still leave out the age-by-sex cells that
  complementary suppression hides.
- **Registration answers beyond the anchors.** A supplied long COVID group
  sets `lc_categorical` (and `lc_ever_categorical`), but the registration
  columns whose cells within the long COVID group are all suppressed are
  still drawn from their overall distributions, whatever the person's group:
  `lc_binary`, `lc_ever_binary`, `symptomatic_anysymp`, and the symptom
  columns (`symptoms_present_*`, `symptoms_duration_*`, `sympcount_*`). A
  person in the "Long COVID" group can have `lc_binary` 0. There is no way
  yet to supply a person's symptoms.
- **Dates beside the onset date.** A supplied onset date doesn't reach
  `when_positive`, the REACT-1/2 component dates (`react_covidb_date`,
  `react_agprev5_new_date`, `react_abprev5_date`), vaccination dates or
  Pillar 2 test dates, which can fall on either side of it.
- **Signal.** A planted signal can't be loaded on the XCMS table or the
  RNA-seq matrices (their samples belong to no one), nor on a categorical
  column held as text. The same measurement in two tables (weight in the
  clinical tests and in the assay table) is still two columns, each loaded
  separately. Sample tables' own copies of person attributes (such as `BMI`)
  don't follow the scores.
- **REACT-1/2 records.** The cohort's REACT-1/2 survey records are generated
  from their profile, not from `react_extract()` for the same people.
