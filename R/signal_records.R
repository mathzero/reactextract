# Synthetic GP and death records around planted outcome onsets ------------------

.sigrec_tables <- c(gp = "NHSE_GDPPR", deaths = "NHSE_CIVREG_MORT")

# Routine observations written as background GP records (SNOMED CT concept
# ids): blood pressure, systolic and diastolic blood pressure, body mass
# index, body weight, body height, heart rate, respiratory rate and body
# temperature. They are in no outcome's code list.
.sigrec_background_codes <- c(
  "75367002", "271649006", "271650006", "60621009", "27113001", "50373000",
  "364075005", "86290005", "386725007"
)

# Underlying cause written when a death has no other: R99, "other ill-defined
# and unspecified causes of mortality".
.sigrec_fallback_cause <- "R99X"

# Mean days from an outcome's first GP record to each repeat record (invented).
.sigrec_repeat_gap <- 365

# Chance per day that a GP record waits another day before it is entered
# (invented): six in ten records are entered on the day.
.sigrec_entry_prob <- 0.6

# GDPPR was first collected in May 2020, so no record is given an earlier
# reporting period (that each period ends at a month end is an assumption).
.sigrec_first_extract <- as.numeric(as.Date("2020-05-31"))

#' Synthetic GP and death records for simulated outcome onsets
#'
#' Writes fictional GP records (`NHSE_GDPPR`) and death registrations
#' (`NHSE_CIVREG_MORT`) in REACT's real column layouts for a set of people and
#' the outcome onsets simulated for them by [react_signal_onsets()]. Together
#' with [react_hes()], which writes the onsets first recorded in hospital, it
#' makes the linked records of a simulated cohort.
#'
#' An outcome's first record is on its onset date, in the source that
#' `onsets$source` names, and the person has no record of that outcome before
#' it. This function writes the onsets whose source is `"gp"` or `"deaths"`:
#'
#' - **GP.** An onset with source `"gp"` gets a row on `onset_date` whose
#'   `CODE` is one of the outcome's SNOMED CT codes. An onset first recorded
#'   elsewhere gets a later GP row with probability `gp_later`, at least one
#'   day after the onset and about `gp_delay` days after it on average. Each
#'   outcome with a GP row gets further rows after it, `gp_repeats` on average.
#'   Background rows are routine observations such as blood pressure and
#'   weight, on separate days in `gp_window`: their yearly number rises with
#'   age and is multiplied by `people$activity`. No GP row has a clinical date
#'   after the person's death, and only onset rows can be dated after
#'   `gp_window`.
#' - **Deaths.** Each person with a `death_date` gets one registration. The
#'   underlying cause is an ICD-10 code of the outcome whose onset has source
#'   `"deaths"` on that date; otherwise `people$death_cause`; otherwise `R99X`
#'   (ill-defined cause). A `death_cause` that is a code of an outcome in
#'   `codes` is replaced by `R99X` unless the person has an onset of that
#'   outcome. `S_COD_CODE_1` repeats the underlying cause. When several onsets
#'   have source `"deaths"` on the same date, the later ones in `outcome_id`
#'   order fill `S_COD_CODE_2` onward.
#'
#' An onset that cannot be written is listed, with a `reason`, in the
#' `"onsets_not_written"` attribute of the result, as [react_hes()] does (a
#' data frame with the columns of `onsets`; no rows when every onset was
#' written). The reasons are `"after_death"` (an onset after the person's
#' `death_date`), `"not_at_death"` (an onset with source `"deaths"` that is
#' not on the person's `death_date`: an onset first recorded at death is the
#' death), `"no_snomed_code"` (source `"gp"`, but `codes` has no SNOMED code
#' for the outcome), `"no_icd10_code"` (source `"deaths"`, no ICD-10 code) and
#' `"person_not_in_people"`. Such an onset gets no record here, so drop those
#' rows from your own table of onsets, or change the death date or the source
#' and run again.
#'
#' Codes are drawn evenly from the outcome's list. A code that is also a
#' record of another outcome in `codes` is avoided when the outcome has other
#' codes, and a warning names the outcomes that have none. Every outcome in
#' `codes` is treated as simulated, so pass only the rows of the outcomes you
#' simulate.
#'
#' `RECORD_DATE`, the date of entry, is the clinical date or a few days after
#' it. `REPORTING_PERIOD_END_DATE` is the end of the month of entry, and 31
#' May 2020, when GDPPR began, for earlier entries.
#'
#' The yearly number of background records, their codes, the entry delay and
#' the timing of repeat records are invented, not estimated from any data.
#' **Synthetic data are for learning and writing code, not for findings.**
#'
#' Background records make the GP table large: about 100 bytes a row at full
#' width, so 200,000 people with `gp_activity = 10` give about 12 million rows
#' and 1.1 GB (2 GB at peak). Lower `gp_activity`, set it to `0`, or keep only
#' the `columns` you read.
#'
#' @param people One row per person: a data frame with `SUBJECT_ID` and,
#'   optionally, `death_date` (a `Date`; `NA` for people who did not die),
#'   `death_cause` (ICD-10), `activity` (relative rate of background GP
#'   records; 1 when absent or missing), `age` and `age_date` (the date `age`
#'   applies to, default 1 April 2021). `age` is needed for background GP
#'   records. Rows with a missing or repeated `SUBJECT_ID` are dropped.
#' @param onsets Onsets as returned by [react_signal_onsets()]: a data frame
#'   with `SUBJECT_ID`, `outcome_id`, `onset_date` and `source`, at most one
#'   row per person and outcome. `NULL` for none. An onset with source
#'   `"deaths"` should be on the person's `death_date`, and no onset should
#'   follow it.
#' @param codes Code lists: a data frame with `outcome_id`, `coding_system`
#'   and `code`, such as reactAtlas's `codes.csv`. Rows with coding system
#'   `"SNOMED"` are used for GP records, matched exactly, and rows with
#'   `"ICD10"` for causes of death, matched by prefix. Rows whose `active`
#'   column is `FALSE` are dropped. `code` must be character: SNOMED CT ids
#'   can have 18 digits, more than a number holds.
#' @param tables `"gp"`, `"deaths"` or both.
#' @param gp_activity Mean background GP records per year for a person aged 50
#'   with `activity` 1. The mean is about two thirds of this at age 20 and one
#'   and a half times it at age 80. `0` writes no background records.
#' @param seed Random seed. The same inputs and seed always give each person
#'   the same records, whatever the row order of `people`, `onsets` and
#'   `codes`, and the global random number state is left unchanged. A person's
#'   records do depend on who else is in `people`: to get a subset of a
#'   cohort, filter the result.
#' @param gp_window First and last date of background GP records. Later and
#'   repeat records of outcomes also stop at the last date.
#' @param gp_later Probability that an onset first recorded in hospital is
#'   later recorded by the GP.
#' @param gp_delay Mean days from such an onset to its GP record.
#' @param gp_repeats Mean number of further GP records of an outcome after its
#'   first GP record.
#' @param background_codes SNOMED CT codes for background GP records, as
#'   character. The default is nine routine observations. None may be in
#'   `codes`.
#' @param columns Optional column names to keep. `SUBJECT_ID` is always kept;
#'   each table keeps the requested columns it has. Columns left out are never
#'   built, which saves memory in large runs.
#'
#' @return A named list of data frames, `NHSE_GDPPR` (12 columns, one row per
#'   coded entry) and `NHSE_CIVREG_MORT` (44 columns, one row per death), with
#'   the real column names and order. As in [react_hes()], dates are `POSIXct`
#'   at midnight UTC, numbers are double and codes are character.
#'   `SUBJECT_ID` keeps the type supplied. Rows follow the order of `people`,
#'   and GP rows are then in date order. Columns whose contents are not
#'   documented are `NA`. With `onsets`, the list has an
#'   `"onsets_not_written"` attribute.
#' @export
#' @examples
#' people <- data.frame(
#'   SUBJECT_ID = 1:4,
#'   age = c(34, 51, 68, 80),
#'   death_date = as.Date(c(NA, NA, NA, "2022-06-01"))
#' )
#' onsets <- data.frame(
#'   SUBJECT_ID = c(1, 2, 4),
#'   outcome_id = "wheeze",
#'   onset_date = as.Date(c("2021-03-01", "2021-09-15", "2022-06-01")),
#'   source = c("gp", "hes_apc", "deaths")
#' )
#' codes <- data.frame(
#'   outcome_id = "wheeze",
#'   coding_system = c("SNOMED", "ICD10"),
#'   code = c("999000000000000101", "R062")
#' )
#' records <- react_signal_records(people, onsets, codes, seed = 3)
#' records$NHSE_GDPPR[records$NHSE_GDPPR$CODE == "999000000000000101", 1:3]
#' records$NHSE_CIVREG_MORT[, c("SUBJECT_ID", "REG_DATE_OF_DEATH", "S_UNDERLYING_COD_ICD10")]
react_signal_records <- function(people, onsets, codes, tables = c("gp", "deaths"),
                                 gp_activity = 6, seed = 1L,
                                 gp_window = as.Date(c("2018-01-01", "2023-03-31")),
                                 gp_later = 0.6, gp_delay = 30, gp_repeats = 1,
                                 background_codes = NULL, columns = NULL) {
  tables <- match.arg(tables, several.ok = TRUE)
  gp_activity <- .sigrec_number(gp_activity, "gp_activity")
  gp_later <- .sigrec_number(gp_later, "gp_later", upper = 1)
  gp_delay <- .sigrec_number(gp_delay, "gp_delay")
  gp_repeats <- .sigrec_number(gp_repeats, "gp_repeats")
  if (!is.numeric(seed) || length(seed) != 1L || is.na(seed) || seed != round(seed)) {
    stop("`seed` must be one whole number.", call. = FALSE)
  }
  window <- .sigrec_days(gp_window, "gp_window")
  if (length(window) != 2L || anyNA(window) || window[1] > window[2]) {
    stop("`gp_window` must be two dates, the first no later than the second.", call. = FALSE)
  }
  if (!is.null(columns)) {
    columns <- as.character(columns)
    known <- unique(unlist(lapply(tables, function(table) .sigrec_schema(table)$column)))
    unknown <- setdiff(columns, known)
    if (length(unknown) > 0) {
      stop("Unknown column(s): ", paste(unknown, collapse = ", "), call. = FALSE)
    }
  }

  background <- "gp" %in% tables && gp_activity > 0
  p <- .sigrec_people(people, need_age = background)
  lists <- .sigrec_codes(codes)
  checked <- .sigrec_onsets(onsets, p, lists)
  on <- checked$onsets

  result <- list()
  if ("gp" %in% tables) {
    background_codes <- .sigrec_background(background_codes, codes)
    result[[.sigrec_tables[["gp"]]]] <- .sigrec_gp(
      p, on, lists, gp_activity, window, gp_later, gp_delay, gp_repeats,
      background_codes, seed, columns
    )
  }
  if ("deaths" %in% tables) {
    result[[.sigrec_tables[["deaths"]]]] <- .sigrec_deaths(p, on, lists, seed, columns)
  }
  if (!is.null(onsets)) attr(result, "onsets_not_written") <- checked$not_written
  result
}

# Layouts ----------------------------------------------------------------------

# Column names, order and Oracle types of the real tables (REACT data wiki,
# nhs_linkage family; reactAtlas docs/nhs_tables.md). Of GDPPR's twelve
# columns only SUBJECT_ID, CODE and the three dates are documented; of the
# death table's 44, SUBJECT_ID, the date and the ICD-10 causes.
.sigrec_schema <- function(table) {
  if (table == "gp") {
    column <- c("SUBJECT_ID", "CODE", "DATE_DATE", "EPISODE_CONDITION", "EPISODE_PRESCRIPTION",
                "LINKS", "RECORD_DATE", "REPORTING_PERIOD_END_DATE", "VALUE1_CONDITION",
                "VALUE1_PRESCRIPTION", "VALUE2_CONDITION", "VALUE2_PRESCRIPTION")
    type <- rep("VARCHAR2", length(column))
    type[column %in% c("DATE_DATE", "RECORD_DATE", "REPORTING_PERIOD_END_DATE")] <- "DATE"
  } else {
    column <- c("SUBJECT_ID", "REG_DATE_OF_DEATH", "DEC_OCC_TYPE", "DEC_OCCUPATION",
                "DEC_OCCUPATION_FREE", paste0("MED_C_OF_D_LINE_", 1:5), "POD_CODE",
                "POD_ESTABLISHMENT_TYPE", "S_UNDERLYING_COD_ICD10", paste0("S_COD_CODE_", 1:15),
                "S_INJURY_EXTERNAL", paste0("S_COD_LINE_", 1:15))
    type <- rep("VARCHAR2", length(column))
    type[column == "REG_DATE_OF_DEATH"] <- "DATE"
    type[column == "DEC_OCC_TYPE"] <- "NUMBER"
  }
  type[column == "SUBJECT_ID"] <- "NUMBER"
  data.frame(column = column, type = type, stringsAsFactors = FALSE)
}

# A table in the real column order with the types react_hes() gives: DATE as
# POSIXct at midnight UTC (from day numbers), NUMBER as double, VARCHAR2 as
# character. SUBJECT_ID keeps the type supplied. Columns absent from `cols`
# are NA; columns not in `keep` are not built.
.sigrec_as_table <- function(cols, schema, keep = NULL) {
  n <- length(cols$SUBJECT_ID)
  if (!is.null(keep)) schema <- schema[schema$column %in% c("SUBJECT_ID", keep), , drop = FALSE]
  out <- vector("list", nrow(schema))
  names(out) <- schema$column
  for (j in seq_len(nrow(schema))) {
    column <- schema$column[j]
    x <- cols[[column]]
    if (is.null(x)) x <- rep(NA, n)
    out[[j]] <- if (column == "SUBJECT_ID") {
      x
    } else {
      switch(schema$type[j],
             DATE = .POSIXct(as.numeric(x) * 86400, tz = "UTC"),
             NUMBER = as.numeric(x),
             as.character(x))
    }
  }
  structure(out, class = "data.frame", row.names = .set_row_names(n))
}

# Inputs -----------------------------------------------------------------------

.sigrec_number <- function(x, name, upper = Inf) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || x < 0 || x > upper) {
    stop("`", name, "` must be one number", if (is.finite(upper)) paste0(" from 0 to ", upper) else
      " that is not negative", ".", call. = FALSE)
  }
  as.numeric(x)
}

.sigrec_some <- function(x, n = 5L) {
  paste0(paste(utils::head(x, n), collapse = ", "), if (length(x) > n) ", ..." else "")
}

# Dates as whole day numbers. A date-time keeps its recorded calendar date.
.sigrec_days <- function(x, name) {
  if (inherits(x, "Date")) return(floor(as.numeric(x)))
  if (inherits(x, "POSIXt")) return(as.numeric(as.Date(format(x, "%Y-%m-%d"))))
  if (is.factor(x)) x <- as.character(x)
  if (is.character(x)) {
    days <- suppressWarnings(as.numeric(as.Date(x, format = "%Y-%m-%d")))
    if (any(is.na(days) & !is.na(x))) {
      stop("`", name, "` has text that is not a YYYY-MM-DD date.", call. = FALSE)
    }
    return(days)
  }
  if (is.logical(x) && all(is.na(x))) return(rep(NA_real_, length(x)))
  stop("`", name, "` must be a Date.", call. = FALSE)
}

# SUBJECT_ID as text, so that onsets and people match whether the ids were
# supplied as numbers or as text.
.sigrec_key <- function(x) {
  if (is.numeric(x)) return(trimws(format(x, scientific = FALSE, trim = TRUE)))
  as.character(x)
}

# ICD-10 as the linked tables hold it: upper case, letters and digits only,
# four characters, with a three-character code padded by X. A shorter prefix
# such as "I" is first filled with 9s ("I99X"), so that it still matches.
.sigrec_icd4 <- function(code) {
  code <- gsub("[^A-Z0-9]", "", toupper(as.character(code)))
  short <- !is.na(code) & nchar(code) > 0 & nchar(code) < 3
  code[short] <- substr(paste0(code[short], "99"), 1, 3)
  padded <- !is.na(code) & nchar(code) == 3
  code[padded] <- paste0(code[padded], "X")
  code[!is.na(code) & code == ""] <- NA_character_
  substr(code, 1, 4)
}

# One row per person. `order` lists the rows in SUBJECT_ID order (C locale)
# and `rank` is each row's place in it: random draws are made in that order,
# so a person's records do not depend on the row order of `people`.
.sigrec_people <- function(people, need_age) {
  if (!is.data.frame(people) || !"SUBJECT_ID" %in% names(people)) {
    stop("`people` must be a data frame with a SUBJECT_ID column.", call. = FALSE)
  }
  people <- people[!is.na(people$SUBJECT_ID) & !duplicated(people$SUBJECT_ID), , drop = FALSE]
  n <- nrow(people)
  if (n == 0) stop("`people` has no rows.", call. = FALSE)
  key <- .sigrec_key(people$SUBJECT_ID)
  if (anyDuplicated(key) > 0) stop("`people$SUBJECT_ID` values are not distinct as text.", call. = FALSE)
  order_key <- order(key, method = "radix")
  rank <- integer(n)
  rank[order_key] <- seq_len(n)

  # as in react_hes(): a missing activity is the usual rate
  activity <- if ("activity" %in% names(people)) suppressWarnings(as.numeric(people$activity)) else rep(1, n)
  if ("activity" %in% names(people)) activity[is.na(people$activity)] <- 1
  if (anyNA(activity) || any(!is.finite(activity) | activity < 0)) {
    stop("`people$activity` must hold numbers that are not negative.", call. = FALSE)
  }
  death_day <- if ("death_date" %in% names(people)) {
    .sigrec_days(people$death_date, "people$death_date")
  } else {
    rep(NA_real_, n)
  }
  death_cause <- if ("death_cause" %in% names(people)) .sigrec_icd4(people$death_cause) else rep(NA_character_, n)
  if (any(!is.na(death_cause) & !grepl("^[A-Z][0-9]{2}[0-9A-Z]$", death_cause))) {
    stop("`people$death_cause` must hold ICD-10 codes such as I219 or I21.9.", call. = FALSE)
  }

  age <- rep(NA_real_, n)
  age_day <- rep(as.numeric(as.Date("2021-04-01")), n)
  if (need_age) {
    if (!"age" %in% names(people) || !is.numeric(people$age) || anyNA(people$age)) {
      stop("`people` needs a numeric `age` with no missing values for background GP records ",
           "(or set `gp_activity = 0`).", call. = FALSE)
    }
    age <- as.numeric(people$age)
    if ("age_date" %in% names(people)) {
      supplied <- .sigrec_days(people$age_date, "people$age_date")
      age_day[!is.na(supplied)] <- supplied[!is.na(supplied)]
    }
  }

  list(SUBJECT_ID = people$SUBJECT_ID, key = key, order = order_key, rank = rank, n = n,
       activity = activity, death_day = death_day, death_cause = death_cause,
       age = age, age_day = age_day)
}

# Code lists as pools to draw from. A pool holds, for each outcome, the codes
# that are a record of that outcome only; an outcome whose every code is also
# a record of another outcome keeps them all and is listed in `shared`.
.sigrec_pool <- function(outcome, code, shared) {
  if (length(code) == 0) {
    return(list(code = character(), start = integer(), n = integer(), shared = character()))
  }
  all_shared <- tapply(shared, outcome, all)
  keep <- !shared | all_shared[outcome]
  outcome <- outcome[keep]
  code <- code[keep]
  ord <- order(outcome, code, method = "radix")
  outcome <- outcome[ord]
  code <- code[ord]
  first <- which(!duplicated(outcome))
  n <- diff(c(first, length(code) + 1L))
  list(code = code,
       start = stats::setNames(first - 1L, outcome[first]),
       n = stats::setNames(n, outcome[first]),
       shared = names(all_shared)[all_shared])
}

# One code per element of `outcome`, drawn evenly from that outcome's pool
# with the uniform numbers `u`.
.sigrec_pick <- function(pool, outcome, u) {
  pool$code[pool$start[outcome] + floor(u * pool$n[outcome]) + 1L]
}

.sigrec_codes <- function(codes) {
  empty <- data.frame(outcome_id = character(), prefix = character(), stringsAsFactors = FALSE)
  none <- .sigrec_pool(character(), character(), logical())
  if (is.null(codes)) return(list(snomed = none, icd = none, prefixes = empty))
  missing_cols <- setdiff(c("outcome_id", "coding_system", "code"), names(codes))
  if (!is.data.frame(codes) || length(missing_cols) > 0) {
    stop("`codes` must be a data frame with outcome_id, coding_system and code.", call. = FALSE)
  }
  if (is.numeric(codes$code)) {
    stop("`codes$code` must be character: SNOMED CT ids can have 18 digits, more than a ",
         "number holds. Read the code list with every column as text.", call. = FALSE)
  }
  system <- gsub("[^A-Z0-9]", "", toupper(as.character(codes$coding_system)))
  outcome <- as.character(codes$outcome_id)
  code <- trimws(as.character(codes$code))
  used <- !is.na(outcome) & !is.na(code) & code != ""
  # as in react_hes(): rows marked inactive are dropped
  if ("active" %in% names(codes)) {
    used <- used & !toupper(trimws(as.character(codes$active))) %in% c("FALSE", "F", "0")
  }

  is_snomed <- used & system %in% c("SNOMED", "SNOMEDCT")
  snomed <- unique(data.frame(outcome_id = outcome[is_snomed], code = code[is_snomed],
                              stringsAsFactors = FALSE))
  if (any(!grepl("^[0-9]{1,18}$", snomed$code))) {
    stop("SNOMED codes in `codes` must be 1 to 18 digits: ",
         .sigrec_some(snomed$code[!grepl("^[0-9]{1,18}$", snomed$code)]), call. = FALSE)
  }
  snomed_shared <- snomed$code %in% snomed$code[duplicated(snomed$code)]

  is_icd <- used & system == "ICD10"
  icd <- unique(data.frame(outcome_id = outcome[is_icd],
                           prefix = gsub("[^A-Z0-9]", "", toupper(code[is_icd])),
                           stringsAsFactors = FALSE))
  icd <- icd[icd$prefix != "", , drop = FALSE]
  icd$code <- .sigrec_icd4(icd$prefix)
  icd_shared <- rep(FALSE, nrow(icd))
  for (j in seq_len(nrow(icd))) {
    icd_shared[startsWith(icd$code, icd$prefix[j]) & icd$outcome_id != icd$outcome_id[j]] <- TRUE
  }

  list(snomed = .sigrec_pool(snomed$outcome_id, snomed$code, snomed_shared),
       icd = .sigrec_pool(icd$outcome_id, icd$code, icd_shared),
       prefixes = icd[c("outcome_id", "prefix")])
}

# Onsets as person (row of the standardised people), outcome, day number and
# source, in SUBJECT_ID and outcome order so that draws do not depend on the
# row order of `onsets`. Onsets that cannot be written are set aside, as
# supplied, with the reason: react_hes() reports its own in the same way.
.sigrec_onsets <- function(onsets, p, lists) {
  if (is.null(onsets)) {
    kept <- data.frame(person = integer(), outcome_id = character(), day = numeric(),
                       source = character(), stringsAsFactors = FALSE)
    return(list(onsets = kept, not_written = NULL))
  }
  missing_cols <- setdiff(c("SUBJECT_ID", "outcome_id", "onset_date"), names(onsets))
  if (!is.data.frame(onsets) || length(missing_cols) > 0) {
    stop("`onsets` must be a data frame with SUBJECT_ID, outcome_id, onset_date and source.",
         call. = FALSE)
  }
  key <- .sigrec_key(onsets$SUBJECT_ID)
  outcome <- as.character(onsets$outcome_id)
  day <- .sigrec_days(onsets$onset_date, "onsets$onset_date")
  if (anyNA(key) || anyNA(outcome) || anyNA(day)) {
    stop("`onsets` needs a SUBJECT_ID, outcome_id and onset_date in every row.", call. = FALSE)
  }
  if (anyDuplicated(paste(key, outcome, sep = "\r")) > 0) {
    stop("`onsets` must have at most one row per SUBJECT_ID and outcome_id.", call. = FALSE)
  }
  source <- if ("source" %in% names(onsets)) tolower(trimws(as.character(onsets$source))) else
    rep(NA_character_, length(key))

  person <- match(key, p$key)
  death <- p$death_day[person]
  reason <- rep(NA_character_, length(key))
  reason[is.na(person)] <- "person_not_in_people"
  reason[is.na(reason) & !is.na(death) & day > death] <- "after_death"
  # an onset first recorded at death is the death, so it has to be on its date
  reason[is.na(reason) & source %in% "deaths" & (is.na(death) | death != day)] <- "not_at_death"
  reason[is.na(reason) & source %in% "gp" & !outcome %in% names(lists$snomed$n)] <- "no_snomed_code"
  reason[is.na(reason) & source %in% "deaths" & !outcome %in% names(lists$icd$n)] <- "no_icd10_code"

  not_written <- onsets[!is.na(reason), , drop = FALSE]
  not_written$reason <- reason[!is.na(reason)]
  rownames(not_written) <- NULL

  keep <- which(is.na(reason))
  keep <- keep[order(p$rank[person[keep]], outcome[keep], method = "radix")]
  kept <- data.frame(person = person[keep], outcome_id = outcome[keep], day = day[keep],
                     source = source[keep], stringsAsFactors = FALSE)
  list(onsets = kept, not_written = not_written)
}

.sigrec_background <- function(background_codes, codes) {
  if (is.null(background_codes)) background_codes <- .sigrec_background_codes
  if (!is.character(background_codes) || length(background_codes) == 0 || anyNA(background_codes) ||
      any(!grepl("^[0-9]{1,18}$", background_codes))) {
    stop("`background_codes` must be SNOMED CT ids as character, 1 to 18 digits each.", call. = FALSE)
  }
  background_codes <- unique(background_codes)
  listed <- if (is.null(codes)) character() else trimws(as.character(codes$code))
  clash <- intersect(background_codes, listed)
  if (length(clash) > 0) {
    stop("Background GP code(s) are also in `codes`: ", .sigrec_some(clash),
         ". Give other `background_codes`.", call. = FALSE)
  }
  background_codes
}

# Generation -------------------------------------------------------------------

# A named random stream: each part of the records has its own, so one part
# does not change when another is switched off, and the global random number
# state is restored afterwards.
.sigrec_stream <- function(seed, name, expr) {
  .hes_with_seed(.stable_stream_seed(seed, "react_signal_records", name), expr)
}

# Relative yearly number of background GP records by age (invented): 1 at age
# 50, rising by 1.5% for each year of age, flat below 0 and above 95.
.sigrec_age_gradient <- function(age) {
  exp(0.015 * (pmin(pmax(age, 0), 95) - 50))
}

# Last day of each month-long reporting period that holds `day`, found on the
# distinct days only.
.sigrec_month_end <- function(day) {
  if (length(day) == 0) return(numeric())
  days <- sort(unique(day))
  first <- as.Date(format(.Date(days[1]), "%Y-%m-01"))
  starts <- as.numeric(seq(first, by = "month", length.out = ceiling((max(days) - days[1]) / 28) + 3L))
  ends <- starts[findInterval(days, starts) + 1L] - 1
  ends[match(day, days)]
}

.sigrec_shared_warning <- function(pool, used, what) {
  shared <- intersect(pool$shared, used)
  if (length(shared) > 0) {
    warning("Every ", what, " code of ", .sigrec_some(shared), " is also a record of another ",
            "outcome in `codes`, so its records count for that outcome too.", call. = FALSE)
  }
}

.sigrec_gp <- function(p, on, lists, gp_activity, window, gp_later, gp_delay, gp_repeats,
                       background_codes, seed, columns) {
  # last day a person's later, repeat and background records can have
  limit <- pmin(p$death_day, window[2], na.rm = TRUE)

  outcome_rows <- .sigrec_stream(seed, "gp outcomes", {
    m <- nrow(on)
    listed <- on$outcome_id %in% names(lists$snomed$n)
    first_gp <- on$source %in% "gp"
    # every onset draws its numbers, used or not, so that changing one
    # setting leaves the other draws as they were
    u_later <- stats::runif(m)
    wait <- 1 + floor(stats::rexp(m) * gp_delay)
    n_repeat <- stats::rpois(m, gp_repeats)

    # the outcome's first GP record: the onset itself, or a later record of
    # an onset first recorded in hospital
    first_day <- ifelse(first_gp, on$day, on$day + wait)
    last_day <- limit[on$person]
    has_gp <- first_gp |
      (listed & !on$source %in% "deaths" & u_later < gp_later & first_day <= last_day)

    # repeat records after it
    n_repeat[!has_gp] <- 0L
    from <- rep.int(seq_len(m), n_repeat)
    repeat_day <- first_day[from] + 1 + floor(stats::rexp(length(from)) * .sigrec_repeat_gap)
    in_time <- repeat_day <= last_day[from]

    onset <- c(which(has_gp), from[in_time])
    .sigrec_shared_warning(lists$snomed, unique(on$outcome_id[onset]), "SNOMED")
    list(person = on$person[onset],
         day = c(first_day[has_gp], repeat_day[in_time]),
         code = .sigrec_pick(lists$snomed, on$outcome_id[onset], stats::runif(length(onset))),
         delay = stats::rgeom(length(onset), .sigrec_entry_prob))
  })

  background_rows <- list(person = integer(), day = numeric(), code = character(), delay = numeric())
  if (gp_activity > 0) {
    background_rows <- .sigrec_stream(seed, "gp background", {
      # each person's days at risk: the window, from birth and up to death
      start <- pmax(window[1], ceiling(p$age_day - p$age * 365.25))
      span <- pmax(limit - start + 1, 0)
      age_mid <- p$age + ((start + limit) / 2 - p$age_day) / 365.25
      mean_days <- gp_activity * .sigrec_age_gradient(age_mid) * p$activity * span / 365.25

      # people in SUBJECT_ID order, then one draw per record
      n_days <- pmin(stats::rpois(p$n, mean_days[p$order]), span[p$order])
      person <- rep.int(p$order, n_days)
      offset <- floor(stats::runif(length(person)) * span[person])
      code <- background_codes[floor(stats::runif(length(person)) * length(background_codes)) + 1L]
      delay <- stats::rgeom(length(person), .sigrec_entry_prob)

      # one background record a day: a second draw of the same day is dropped
      distinct <- !duplicated(person * (max(span, 1) + 1) + offset)
      list(person = person[distinct], day = start[person[distinct]] + offset[distinct],
           code = code[distinct], delay = delay[distinct])
    })
  }

  person <- c(outcome_rows$person, background_rows$person)
  day <- c(outcome_rows$day, background_rows$day)
  code <- c(outcome_rows$code, background_rows$code)
  delay <- c(outcome_rows$delay, background_rows$delay)
  rm(outcome_rows, background_rows)
  ord <- order(person, day, method = "radix")
  person <- person[ord]
  day <- day[ord]

  # entered on the clinical date or a few days later, but not after the
  # person's death or the end of the window
  record_day <- pmin(day + delay[ord], pmax(day, limit[person]))
  cols <- list(SUBJECT_ID = p$SUBJECT_ID[person], CODE = code[ord], DATE_DATE = day,
               RECORD_DATE = record_day)
  if (is.null(columns) || "REPORTING_PERIOD_END_DATE" %in% columns) {
    cols$REPORTING_PERIOD_END_DATE <- pmax(.sigrec_month_end(record_day), .sigrec_first_extract)
  }
  .sigrec_as_table(cols, .sigrec_schema("gp"), columns)
}

.sigrec_deaths <- function(p, on, lists, seed, columns) {
  died <- which(!is.na(p$death_day))
  cause <- p$death_cause[died]

  # a supplied cause that is a code of a simulated outcome stays only if the
  # person has an onset of that outcome (those after the death were set aside)
  onset_key <- paste(on$person, on$outcome_id, sep = "\r")
  owned <- rep(FALSE, length(died))
  for (j in seq_len(nrow(lists$prefixes))) {
    hit <- which(!is.na(cause) & startsWith(cause, lists$prefixes$prefix[j]))
    if (length(hit) > 0) {
      has_onset <- paste(died[hit], lists$prefixes$outcome_id[j], sep = "\r") %in% onset_key
      owned[hit[!has_onset]] <- TRUE
    }
  }
  cause[owned] <- NA_character_

  # causes from onsets first recorded at death, in outcome order
  at_death <- on[on$source %in% "deaths", , drop = FALSE]
  .sigrec_shared_warning(lists$icd, unique(at_death$outcome_id), "ICD10")
  onset_cause <- .sigrec_stream(seed, "deaths", {
    .sigrec_pick(lists$icd, at_death$outcome_id, stats::runif(nrow(at_death)))
  })
  causes <- matrix(NA_character_, nrow = length(died), ncol = 15L)
  if (nrow(at_death) > 0) {
    position <- stats::ave(seq_len(nrow(at_death)), at_death$person, FUN = seq_along)
    if (max(position) > 15L) {
      stop("A person has more than 15 onsets with source \"deaths\".", call. = FALSE)
    }
    causes[cbind(match(at_death$person, died), position)] <- onset_cause
  }

  # underlying cause: the onset's code, else the supplied cause, else R99X
  no_onset_cause <- is.na(causes[, 1])
  causes[no_onset_cause, 1] <- cause[no_onset_cause]
  unknown <- is.na(causes[, 1])
  if (any(unknown) && any(startsWith(.sigrec_fallback_cause, lists$prefixes$prefix))) {
    stop("`codes` lists ", .sigrec_fallback_cause, ", the cause written when a death has no ",
         "other. Give every death a `death_cause` that is in no simulated outcome's list.",
         call. = FALSE)
  }
  causes[unknown, 1] <- .sigrec_fallback_cause

  cols <- list(SUBJECT_ID = p$SUBJECT_ID[died], REG_DATE_OF_DEATH = p$death_day[died],
               S_UNDERLYING_COD_ICD10 = causes[, 1])
  for (k in seq_len(15L)) cols[[paste0("S_COD_CODE_", k)]] <- causes[, k]
  .sigrec_as_table(cols, .sigrec_schema("deaths"), columns)
}
