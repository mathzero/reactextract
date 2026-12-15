# Linked Hospital Episode Statistics (HES) -------------------------------------

.hes_tables <- c(apc = "NHSE_HES_ADMITTED_PATIENTS", op = "NHSE_HES_OUTPATIENTS")

#' Hospital Episode Statistics for REACT participants
#'
#' Returns REACT's linked HES admitted patient care (one row per episode) and
#' outpatient (one row per appointment) records for a set of participants. As
#' with [react_extract()], only the source changes between synthetic and real
#' data:
#'
#' - with [react_synthetic()], fictional records are generated for the
#'   participants;
#' - with [react_oracle()], the real `NHSE_HES_ADMITTED_PATIENTS` and
#'   `NHSE_HES_OUTPATIENTS` tables are queried for the participants'
#'   `SUBJECT_ID`s.
#'
#' Both give the same table names, column names, column order and column
#' types (dates as `POSIXct`, numbers as double, codes as character), so code
#' written on synthetic records runs unchanged on the real ones. Records cover
#' April 2015 to March 2023.
#'
#' Synthetic records model each person's admissions and appointments by age
#' and sex, calendar trends including COVID-19 admissions, spells of one or
#' more episodes, day cases, length of stay, in-hospital deaths, diagnoses and
#' procedures by age, sex and admission type, and outpatient courses. Other
#' columns take plausible values independently of each other. By default a
#' person's records depend only on their age and sex: synthetic test results,
#' symptoms and reported conditions have no effect, though crude comparisons
#' with them differ through age. See
#' `inst/HES_SYNTHETIC.md` for what is and is not captured. **Synthetic data
#' are for learning and writing code, not for findings.**
#'
#' @section Building your own relationships into synthetic records:
#' Nothing in this section applies unless you ask for it. A `people` data frame
#' may carry two more columns:
#'
#' - `activity`: the person's relative rate of hospital contact (1 = the usual
#'   rate for their age and sex; 2 = twice as many admissions and outpatient
#'   courses on average). Missing values are read as 1.
#' - `death_date`: the date the person dies. They have no admission, episode
#'   or appointment after it; a stay in progress on that date ends on it as an
#'   in-hospital death (`DISMETH` `"4"`, `DISDEST` `"79"`). The generator draws
#'   no in-hospital death of its own for a person with a `death_date`, so a
#'   date after March 2023 keeps them alive throughout the records.
#'
#' `onsets` and `codes` fix when each person first has a record of chosen
#' outcomes. Every outcome with ICD-10 rows in `codes` is "owned" by the
#' caller:
#'
#' - a diagnosis code of an owned outcome is removed from every admission and
#'   appointment dated before the person's onset of that outcome (`ADMIDATE`
#'   for admissions, `APPTDATE` for appointments), and from people with no
#'   onset. A code that belongs to several owned outcomes stays only once the
#'   person has reached all of them. The other diagnosis columns stay
#'   consistent; a record left with no code gets `R69X`. The external cause
#'   columns of admissions (`CAUSE`, `CAUSE_3`, `CAUSE_4`) are blanked by the
#'   same rule.
#' - an onset whose `source` is `"hes_apc"` becomes an admission on
#'   `onset_date` whose primary diagnosis (`DIAG_4_01` of its first episode) is
#'   a code of the outcome, and one whose `source` is `"hes_op"` becomes an
#'   appointment on `onset_date` with that code in `DIAG_4_01`. The code
#'   follows the national mix for the person's age and sex among the outcome's
#'   codes; an outcome with no code in the national figures is written with
#'   its listed codes, padded to four characters with `X`. Onsets with any
#'   other `source` are taken to be recorded elsewhere on `onset_date`, and
#'   only lift the removal from that date.
#'
#' An onset that cannot be written is listed, with a `reason`, in the
#' `"onsets_not_written"` attribute of the result (a data frame with the
#' columns of `onsets`; no rows when every onset was written). For five
#' reasons the person is treated as having no onset of that outcome, so none
#' of its codes appear in their records: `"before_window"` and
#' `"after_window"` (a `"hes_apc"` or `"hes_op"` onset outside April 2015 to
#' March 2023), `"before_birth"`, `"no_icd10_code"` (the outcome has no usable
#' ICD-10 row in `codes`) and `"code_conflict"` (every code of the outcome
#' also belongs to an owned outcome the person has not reached by then). Drop
#' those rows from your own table of onsets, or give them another source
#' before the call. For two reasons the onset stands and only its record is
#' missing: `"after_death"` (any onset after the person's `death_date`, or
#' after an in-hospital death the generator drew) and `"table_not_requested"`
#' (a `"hes_op"` onset when `tables` is `"apc"`, or the reverse).
#' `"person_not_in_people"` marks onsets of people who were not supplied.
#'
#' Give everyone a `death_date` (a far-future date for people who do not die)
#' if you need to know every death: otherwise the generator still draws
#' in-hospital deaths for people without one. They can be read from the
#' admitted patient table as rows with `DISMETH` `"4"`, dated `DISDATE`.
#'
#' @param source A source from [react_synthetic()] or [react_oracle()].
#' @param people The participants: an extraction result from
#'   [react_extract()], or a data frame with a `SUBJECT_ID` column. For a
#'   synthetic source, a data frame also needs `sex` and `age` (and may have
#'   `age_date`, `ethnicity`, `activity` and `death_date`); an extraction
#'   result without the `people-households/demographics` family has those
#'   added from `source`.
#' @param tables `"apc"` (admitted patient care), `"op"` (outpatients) or both.
#' @param columns Optional column names to keep. `SUBJECT_ID` is always kept;
#'   each table keeps the requested columns it has.
#' @param seed Random seed for synthetic records; defaults to the source's
#'   seed. The same source, people, seed and `chunk_size` always give the same
#'   records, and the global random number state is left unchanged.
#' @param chunk_size Synthetic people generated at a time; lower it if memory
#'   is short. With `columns`, only those columns of each chunk are kept.
#' @param onsets Synthetic sources only. Optional data frame with one row per
#'   person and outcome: `SUBJECT_ID`, `outcome_id`, `onset_date` and `source`
#'   (as returned by `react_signal_onsets()`). Needs `codes`.
#' @param codes Synthetic sources only. Optional data frame of code lists with
#'   `outcome_id`, `coding_system` and `code`. Rows whose `coding_system` is
#'   `"ICD10"` are used, each code as a prefix after removing dots (`"I63"`
#'   covers `I630` to `I639`; one character covers a chapter letter; a code
#'   longer than four characters is cut to four). The
#'   reactAtlas `codes.csv` layout can be passed as it is: rows with `active`
#'   `FALSE`, or with `source_group` `"death"`, are left out. Pass only the
#'   outcomes that hospital records can hold. Without `onsets`, the codes are
#'   removed from everyone's records.
#'
#' @return A named list of data frames, named like the REACT tables. With
#'   `onsets`, the list has an `"onsets_not_written"` attribute.
#' @examples
#' source <- react_synthetic(n_per_round = c(REACT1_R08 = 10L), seed = 1L)
#' people <- data.frame(SUBJECT_ID = 1:200, sex = c("Female", "Male"), age = 20:69)
#' # invented values: person 1 first has a record of "stroke" as an admission
#' onsets <- data.frame(SUBJECT_ID = 1, outcome_id = "stroke",
#'                      onset_date = as.Date("2021-06-01"), source = "hes_apc")
#' codes <- data.frame(outcome_id = "stroke", coding_system = "ICD10", code = c("I63", "I64"))
#' hes <- react_hes(source, people, tables = "apc", onsets = onsets, codes = codes,
#'                  columns = c("ADMIDATE", "DIAG_4_01", "DIAG_4_CONCAT"))
#' apc <- hes$NHSE_HES_ADMITTED_PATIENTS
#' apc[grepl("I6[34]", apc$DIAG_4_CONCAT), ]
#' attr(hes, "onsets_not_written")
#' @export
react_hes <- function(source, people, tables = c("apc", "op"), columns = NULL,
                      seed = NULL, chunk_size = 20000L, onsets = NULL, codes = NULL) {
  tables <- match.arg(tables, several.ok = TRUE)
  if (!inherits(source, "react_source")) {
    stop("`source` must be created by `react_synthetic()` or `react_oracle()`.", call. = FALSE)
  }
  if (inherits(source, "react_file_source")) {
    stop("HES records come from `react_synthetic()` or `react_oracle()`, not round files.", call. = FALSE)
  }
  profile <- .hes_profile()
  if (!is.null(columns)) {
    columns <- as.character(columns)
    known <- unique(unlist(lapply(profile$schema[tables], `[[`, "column")))
    unknown <- setdiff(columns, known)
    if (length(unknown) > 0) {
      stop("Unknown HES column(s): ", paste(unknown, collapse = ", "), call. = FALSE)
    }
  }

  if (!is.null(onsets) && is.null(codes)) {
    stop("`onsets` needs `codes`, the code lists of the outcomes.", call. = FALSE)
  }
  if (inherits(source, "react_oracle_source")) {
    if (!is.null(onsets) || !is.null(codes)) {
      stop("`onsets` and `codes` change synthetic records only; leave them out for real data.",
           call. = FALSE)
    }
    ids <- .hes_subject_ids(people)
    return(.hes_oracle(source, ids, tables, columns, profile))
  }

  if (inherits(people, "react_extract_result") &&
      !"people_households.demographics.gender" %in% names(people$data)) {
    people <- react_extract(source, families = "people-households/demographics",
                            rounds = unique(people$data$survey_id), progress = FALSE)
  }
  if (is.null(seed)) seed <- source$seed
  if (!is.null(onsets)) onsets <- .hes_check_onsets(onsets)
  .hes_synthetic(.hes_people(people), tables, columns, seed, chunk_size, profile, onsets, codes)
}

.hes_subject_ids <- function(people) {
  ids <- if (inherits(people, "react_extract_result")) {
    people$data$SUBJECT_ID
  } else if (is.data.frame(people)) {
    if (!"SUBJECT_ID" %in% names(people)) stop("`people` needs a SUBJECT_ID column.", call. = FALSE)
    people$SUBJECT_ID
  } else {
    people
  }
  ids <- unique(ids[!is.na(ids)])
  if (length(ids) == 0) stop("`people` has no SUBJECT_ID values.", call. = FALSE)
  ids
}

# Real records: the linked tables queried in batches of 1,000 SUBJECT_IDs
# (Oracle's limit for an IN list). Column names come from the profile schema,
# so only known names reach the SQL.
.hes_oracle <- function(source, ids, tables, columns, profile) {
  text <- trimws(format(ids, scientific = FALSE, trim = TRUE))
  if (!all(grepl("^[0-9]+$", text))) {
    stop("SUBJECT_ID values must be whole numbers for the linked HES tables.", call. = FALSE)
  }
  batches <- split(text, ceiling(seq_along(text) / 1000))
  result <- list()
  for (table in tables) {
    keep <- if (is.null(columns)) "*" else {
      schema_columns <- profile$schema[[table]]$column
      paste(schema_columns[schema_columns %in% c("SUBJECT_ID", columns)], collapse = ", ")
    }
    parts <- lapply(batches, function(batch) {
      sql <- sprintf("SELECT %s FROM %s WHERE SUBJECT_ID IN (%s)", keep, .hes_tables[[table]],
                     paste(batch, collapse = ", "))
      source$query_fn(source$connection, sql)
    })
    result[[.hes_tables[[table]]]] <- do.call(rbind, parts)
  }
  result
}

.hes_synthetic <- function(people, tables, columns, seed, chunk_size, profile,
                           onsets = NULL, codes = NULL) {
  if (nrow(people) == 0) stop("`people` has no rows.", call. = FALSE)
  # only the columns asked for are kept from each chunk, so a few columns of
  # many people never need the full-width tables in memory
  schema <- profile$schema[c("apc", "op")]
  if (!is.null(columns)) {
    schema <- lapply(schema, function(x) x[x$column %in% c("SUBJECT_ID", columns), , drop = FALSE])
  }
  .hes_with_seed(seed, {
    n <- nrow(people)
    unknown_sex <- is.na(people$sex)
    people$sex[unknown_sex] <- sample(c("1", "2"), sum(unknown_sex), replace = TRUE)
    unknown_ethnicity <- is.na(people$ethnicity)
    people$ethnicity[unknown_ethnicity] <- .hes_sample(profile$ethnicity$known, sum(unknown_ethnicity))
    people$female <- as.numeric(people$sex == "2")
    people$birth <- as.numeric(people$age_date) - (people$age + stats::runif(n)) * 365.25

    # correlated frailties: people who are admitted more also attend more
    rho <- profile$frailty_correlation
    z_apc <- stats::rnorm(n)
    z_op <- rho * z_apc + sqrt(1 - rho^2) * stats::rnorm(n)
    k_apc <- exp(profile$rates$apc$par[["log_k"]])
    k_op <- exp(profile$rates$op$par[["log_k"]])
    frailty_apc <- stats::qgamma(stats::pnorm(z_apc), shape = k_apc, rate = k_apc)
    frailty_op <- stats::qgamma(stats::pnorm(z_op), shape = k_op, rate = k_op)
    # a supplied activity multiplies both rates, on top of the frailties
    if (!is.null(people$activity)) {
      frailty_apc <- frailty_apc * people$activity
      frailty_op <- frailty_op * people$activity
    }
    # owned outcomes: which codes to hold back until onset, and what to plant
    plan <- if (is.null(codes)) NULL else .hes_outcome_plan(people, onsets, codes, profile)
    after_death <- integer()

    apc_parts <- list()
    op_parts <- list()
    for (idx in split(seq_len(n), ceiling(seq_len(n) / chunk_size))) {
      p <- people[idx, , drop = FALSE]
      part <- if (is.null(plan)) NULL else .hes_outcome_chunk(plan, idx)
      # admitted care always runs: in-hospital deaths end later outpatient activity
      apc <- .hes_apc(p, frailty_apc[idx], profile, part$apc, part$own)
      if ("apc" %in% tables && !is.null(apc$data)) {
        apc_parts[[length(apc_parts) + 1L]] <- .hes_as_table(apc$data, schema$apc)
      }
      if ("op" %in% tables) {
        op <- .hes_op(p, frailty_op[idx], profile, apc$death_day, part$op, part$own)
        if (!is.null(op)) op_parts[[length(op_parts) + 1L]] <- .hes_as_table(op, schema$op)
      }
      if (!is.null(part)) {
        after_death <- c(after_death, .hes_outcome_after_death(part, apc$death_day, apc$planted))
      }
    }

    # keys are drawn whether or not their column is kept, so that asking for
    # fewer columns never changes the records
    result <- list()
    if ("apc" %in% tables) {
      apc <- .hes_bind(apc_parts, schema$apc, people$SUBJECT_ID)
      keys <- .hes_unique_keys(nrow(apc))
      if ("EPIKEY" %in% names(apc)) apc$EPIKEY <- keys
      result[[.hes_tables[["apc"]]]] <- apc
    }
    if ("op" %in% tables) {
      op <- .hes_bind(op_parts, schema$op, people$SUBJECT_ID)
      keys <- .hes_unique_keys(nrow(op))
      if ("ATTENDKEY" %in% names(op)) op$ATTENDKEY <- keys
      result[[.hes_tables[["op"]]]] <- op
    }
    if (!is.null(onsets)) {
      attr(result, "onsets_not_written") <- .hes_outcome_not_written(plan, after_death, tables)
    }
    result
  })
}

# Columns in the REACT order and with the types DBI/odbc returns for the Oracle
# tables: DATE as POSIXct (UTC midnight), NUMBER as double, VARCHAR2 as
# character. SUBJECT_ID keeps the type of the IDs supplied.
.hes_as_table <- function(cols, schema) {
  n <- length(cols$SUBJECT_ID)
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

.hes_bind <- function(parts, schema, ids) {
  if (length(parts) == 0) {
    return(.hes_as_table(list(SUBJECT_ID = ids[0]), schema))
  }
  do.call(rbind, parts)
}

.hes_with_seed <- function(seed, expr) {
  seed <- as.integer(seed)
  if (length(seed) != 1L || is.na(seed)) stop("`seed` must be one whole number.", call. = FALSE)
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv(), inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    RNGkind(old_kind[1], old_kind[2], old_kind[3])
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = globalenv())
    } else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
      rm(".Random.seed", envir = globalenv())
    }
  })
  set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  force(expr)
}
