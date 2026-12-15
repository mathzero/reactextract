# Planting a known signal in synthetic data

Synthetic REACT data have realistic margins but almost no relationships
between variables. The `react_signal_*()` functions let you write a
relationship in yourself, with effect sizes you choose, so that analysis code
can be checked against a known answer.

| Function | Makes |
|---|---|
| `react_signal_predictor()` | A linear predictor for each node of a model, from a table of paths |
| `react_signal_latent()` | A standardised latent score, with a chosen share of its variance explained by the predictor |
| `react_signal_binary()` | A 0/1 variable with a chosen prevalence |
| `react_signal_onsets()` | Onset dates of outcomes, with a chosen hazard ratio before and after a date |

All four are base R, take plain data frames and matrices, and know nothing
about REACT: the variables, effect sizes, rates and prevalences are yours.

> **Synthetic data are for learning and writing code, not for findings.** A
> signal found in data made this way is the one that was put there.

## The model

The functions are the pieces of a model with one row per person, built in
layers:

```
survey variables ──> latent scores ──> omics features, clinic measures
   (sources)          (pathways)   └─> phenotype (0/1) ──> hazards of outcomes
```

- **Sources** are columns you already have: age, sex, smoking, reported
  conditions.
- **Latent scores** are the truth behind the signal. Each is
  `sqrt(share) * z(predictor) + sqrt(1 - share) * noise`, with mean 0 and
  variance about 1. Keep them out of the released tables.
- **Features** that should carry a score `s` with loading `b` can be blended
  as `sqrt(1 - b^2) * z + b * s`, where `z` is the feature's standard normal
  score. Its distribution is unchanged, and its correlation with `s` is `b`.
- **Phenotype** variables are drawn on the logit scale, with an intercept
  solved so that the prevalence is the one you ask for.
- **Outcomes** have one onset date at most per person, from a constant
  baseline rate multiplied by `exp(log hazard ratio)`, with one log hazard
  ratio before a person's change date (their infection, say) and another
  after it.

One table of paths (`from`, `to`, `effect`) can describe every layer. Each
call to `react_signal_predictor()` works out one layer, from columns that
already exist.

## A worked example

Twenty thousand invented people. Age and smoking raise an "airway" score; the
score raises the odds of long COVID and loads on a protein; long COVID doubles
the hazard of a first asthma record after infection.

```r
library(reactextract)

n <- 20000
set.seed(1)
people <- data.frame(
  SUBJECT_ID = seq_len(n),
  age = round(runif(n, 18, 90)),
  smoker = rbinom(n, 1, 0.15),
  change = as.Date("2020-09-01") + sample(0:480, n, replace = TRUE),  # infection
  end = as.Date("2023-03-31")                                         # end of follow-up
)
people$age_z <- (people$age - mean(people$age)) / sd(people$age)
people$age_band <- ifelse(people$age < 65, "18-64", "65+")

paths <- data.frame(
  from   = c("age_z", "smoker", "airway", "long_covid"),
  to     = c("airway", "airway", "long_covid", "asthma"),
  effect = c(0.5, 1.0, 0.8, log(2))
)
```

**Layer 1: a latent score.** Age and smoking explain 30% of its variance.

```r
predictor <- react_signal_predictor(people, paths, to = "airway")
people$airway <- react_signal_latent(predictor, share = 0.3, seed = 1)[, "airway"]

c(mean(people$airway), var(people$airway))               # -0.007, 1.005
summary(lm(airway ~ age_z + smoker, people))$r.squared   # 0.309
```

**Layer 2: a phenotype.** One in ten has long COVID; each standard deviation
of the airway score multiplies the odds by `exp(0.8)`, about 2.2.

```r
offsets <- react_signal_predictor(people, paths, to = "long_covid")
drawn <- react_signal_binary(offsets, prevalence = 0.10, seed = 1)
people$long_covid <- drawn[, "long_covid"]

mean(people$long_covid)                                   # 0.098
attr(drawn, "intercept")                                  # -2.44
exp(coef(glm(long_covid ~ airway, binomial, people)))     # airway: 2.14
```

**A feature that carries the score.** The blend keeps a standard normal
feature standard normal.

```r
z <- rnorm(n)
protein <- sqrt(1 - 0.4^2) * z + 0.4 * people$airway
c(var(protein), cor(protein, people$airway))              # 1.02, 0.40
```

**Layer 3: onsets.** Rates are per person-year, so 6 per 1,000 person-years
is `0.006`. `prevalence` is the chance that a reference person already has the
outcome at their change date. Asthma has a row for each age band; stroke has
one row for everyone.

```r
rates <- data.frame(
  outcome_id = c("asthma", "asthma", "stroke"),
  age_band   = c("18-64", "65+", NA),
  rate       = c(0.006, 0.004, 0.003),
  prevalence = c(0.12, 0.10, 0.02)
)
sources <- data.frame(
  outcome_id = c("asthma", "asthma", "stroke", "stroke"),
  source     = c("gp", "hes_apc", "hes_apc", "deaths"),
  share      = c(0.9, 0.1, 0.8, 0.2)
)
after <- react_signal_predictor(people, paths, to = "asthma")  # log(2) * long_covid

onsets <- react_signal_onsets(people, rates, after = after, sources = sources, seed = 1)
head(onsets, 3)
#>   SUBJECT_ID outcome_id onset_date period source
#> 1         11     asthma 2002-10-01 before     gp
#> 2         12     asthma 2017-07-08 before     gp
#> 3         33     asthma 2010-12-14 before     gp
table(onsets$outcome_id, onsets$period)
#>          after before
#>   asthma   199   2225
#>   stroke   100    404
```

**Check the planted hazard ratio.** Among people with no asthma before their
infection, a Poisson model of first asthma onset on long COVID, with
follow-up time as the offset:

```r
asthma <- onsets[onsets$outcome_id == "asthma", ]
people$onset <- asthma$onset_date[match(people$SUBJECT_ID, asthma$SUBJECT_ID)]
at_risk <- people[is.na(people$onset) | people$onset >= people$change, ]
at_risk$event <- !is.na(at_risk$onset)
at_risk$years <- as.numeric(ifelse(at_risk$event, at_risk$onset, at_risk$end) -
                              as.numeric(at_risk$change)) / 365.25
fit <- glm(event ~ long_covid + age_band + offset(log(years)), poisson,
           at_risk[at_risk$years > 0, ])
exp(coef(fit))["long_covid"]    # 2.15 (95% CI 1.50 to 3.09); planted: 2
```

## The functions

### `react_signal_predictor(data, paths, to = NULL, missing = c("error", "zero"))`

- Returns a matrix, one row per row of `data` and one column per node in
  `to`: the sum over the paths into that node of `effect * data[[from]]`.
- `from` columns must be numeric or logical. Recode categories as 0/1
  columns first, and standardise continuous variables yourself if effects are
  meant per standard deviation.
- Only paths into the requested nodes are read, so later layers can sit in
  the same table before their `from` columns exist. With `to = NULL`, every
  node is worked out, and every `from` must be a column.
- A node with no path into it is a column of zeros. Repeated paths add up.
- A missing value in a `from` column is an error; `missing = "zero"` counts
  it as 0.

### `react_signal_latent(predictor, share = 0.3, seed = 1L)`

- Takes a vector or a matrix (people by nodes) and returns the same shape.
- `share`, one number or one per column, is the share of the score's variance
  that the predictor explains: the squared correlation between the two.
- A predictor that does not vary (a node with no paths, say) gives pure
  noise.

### `react_signal_binary(predictor, prevalence, seed = 1L)`

- Takes log-odds offsets (a vector or matrix) and returns integer 0/1 in the
  same shape. For each column the intercept `a` is solved so that
  `mean(plogis(a + predictor)) == prevalence`; `attr(, "intercept")` holds
  the intercepts.
- An effect of `0.8` in the paths is a log odds ratio of 0.8 given the other
  inputs.
- An offset of `-Inf` marks someone who cannot have the variable (`Inf`:
  always has it). The prevalence still refers to everyone passed in, so to
  calibrate within a subgroup, pass only its rows.

### `react_signal_onsets(people, rates, before = NULL, after = NULL, sources = NULL, start = as.Date("2000-01-01"), seed = 1L)`

`people` has `SUBJECT_ID`, `change` and `end` (both Dates) and any stratifying
columns. `rates` has `outcome_id`, `rate`, optionally `prevalence`, and any
stratifying columns. `before` and `after` are matrices of log hazard ratios,
one row per person in the order of `people`, with columns named by
`outcome_id`; a missing matrix or column means 0.

For one person and one outcome:

- **Before the change date**, over `[start, change)`, the chance of an onset
  is `1 - (1 - prevalence)^exp(before)`, dated by a constant hazard over that
  window. A rate row with no `prevalence` uses `rate * exp(before)` as the
  hazard instead.
- **From the change date**, over `[change, end)`, people with no earlier
  onset wait an exponential time with hazard `rate * exp(after)` per year.
  The onset is kept if it falls before `end`, so a person is at risk for
  `end - change` days.

The result has one row per onset: `SUBJECT_ID`, `outcome_id`, `onset_date`,
`period` (`"before"` or `"after"`) and `source`. Details:

- **Units.** `rate` is onsets per person-year: divide a rate per 1,000
  person-years by 1,000. A year is 365.25 days. Dates are whole days.
- **Strata.** Every column that `people` and `rates` share is a stratifying
  column. Values are compared as text, so `age_band` must use the same labels
  in both; ages are not cut into bands for you. A missing value in a row of
  `rates` means "any". The row with the most stratifying values that applies
  to a person is used, so a row with all of them missing is the outcome's
  fallback. A person with no applicable row has no onset of that outcome. Two
  rows for the same outcome and stratum are an error, and so are two equally
  specific rows that both apply to one person (one giving only `sex` and one
  giving only `age_band`, say).
- **Strata are fixed.** A person keeps one age band for the whole period.
- **Edges.**
  - `change` on or before `start`: no before-window; the after-window runs
    from `start`.
  - `change` missing: the whole of `[start, end]` is a before-window, and
    `prevalence` is the chance over it.
  - `end` before `change`: no after-window, and before-onsets dated after
    `end` are dropped.
  - No onset is dated before `start` or after `end`.
- **Sources.** `sources` (`outcome_id`, `source`, `share`) says which source
  records an outcome first. Shares are relative within an outcome. An outcome
  with no rows there has a missing `source`.
- **Switching a window off.** A log hazard ratio of `-Inf` means no onset in
  that window; a `prevalence` or `rate` of 0 does the same for everyone.

## Seeds

- The same inputs and seed always give the same result, and the global random
  number state is left unchanged.
- Each column (latent, binary) and each outcome (onsets) has its own random
  stream, named by its column name or `outcome_id`. So a column or outcome
  gets the same draws whichever others are generated with it, and the row
  order of `rates` and `sources` does not matter. Draws do depend on the order
  of the people.
- Changing an effect size keeps the random numbers, so results change only
  where the effect makes them.
- Two calls with the same seed and the same column name share their random
  numbers, as do two calls on unnamed vectors. Pass one matrix with named
  columns, or give each call its own seed. Otherwise two "independent"
  variables will be strongly correlated.

## From onsets to records

Onsets become records elsewhere: `react_hes()` takes `onsets` and code lists
and writes hospital records consistent with them, `react_signal_records()`
writes GP and death records, and `react_clinical()` and
`react_clinical_omics()` take scores and loadings in `signal`. See their help
pages. The first record of an outcome is written on its onset date, and none
before it, so the hazard ratio planted on onsets is the hazard ratio for
"first record in any source".

## What these functions do not do

- **No effect sizes are supplied.** Nothing here comes from REACT. Results
  describe your settings, not participants.
- **Linear, additive paths only.** No interactions, thresholds or non-linear
  terms, unless you make the product or transformed column yourself and name
  it in `from`.
- **One layer per call.** `react_signal_predictor()` does not follow chains
  of paths; you add each layer's columns before the next call.
- **Constant hazards.** Baseline rates do not change with calendar time or
  with ageing during follow-up, and there are only two periods. Differences by
  age come from stratified rates.
- **One onset per person and outcome.** No recurrence, no remission.
- **Outcomes are independent given the inputs.** Two outcomes are related
  only through the log hazard ratios and strata you give them. Death does not
  compete unless you end follow-up at the date of death.
- **Not exact in small samples.** The prevalence of a binary variable is
  exact in expectation, and the share of a latent score is the population
  value; both vary by chance in a sample.
- **No records.** These functions return scores, draws and dates. The
  record-writing functions above turn them into tables.
