# Invented people, onsets and code lists: every id, code list and date here is
# made up for the tests.

n_people <- 600L
people <- data.frame(
  SUBJECT_ID = 900000000 + seq_len(n_people),
  age = rep(c(22, 37, 51, 66, 84), length.out = n_people),
  activity = rep(c(0.5, 1, 2), length.out = n_people),
  death_date = as.Date(NA),
  death_cause = NA_character_,
  stringsAsFactors = FALSE
)
people$death_date[1:40] <- as.Date("2021-06-01") + (1:40 * 13) %% 600
people$death_cause[11:20] <- "C34.9"
people$death_cause[21:25] <- "J18"
people$death_cause[26:35] <- "I21.9"

codes <- data.frame(
  outcome_id = c("mi", "mi", "mi", "mi", "copd", "copd", "fatigue", "fatigue", "fatigue", "appendicitis"),
  coding_system = c("SNOMED", "SNOMED", "ICD10", "ICD10", "SNOMED", "ICD10", "SNOMED", "SNOMED", "ICD10", "ICD10"),
  code = c("900000000000000111", "900000000000000122", "I21", "I22", "900000000000000213", "J44",
           "900000310", "900000000000000329", "G93.3", "K35"),
  stringsAsFactors = FALSE
)
snomed <- codes[codes$coding_system == "SNOMED", ]

id <- function(i) people$SUBJECT_ID[i]
onsets <- rbind(
  # first recorded at death; person 1 has two outcomes first recorded there
  data.frame(SUBJECT_ID = id(1:5), outcome_id = "mi", onset_date = people$death_date[1:5], source = "deaths"),
  data.frame(SUBJECT_ID = id(c(1, 6:10)), outcome_id = "copd", onset_date = people$death_date[c(1, 6:10)],
             source = "deaths"),
  # in hospital before a death whose supplied cause is the same outcome
  data.frame(SUBJECT_ID = id(31:35), outcome_id = "mi", onset_date = people$death_date[31:35] - 100,
             source = "hes_apc"),
  # first recorded by the GP, some long before the background window
  data.frame(SUBJECT_ID = id(101:250), outcome_id = rep(c("mi", "fatigue", "copd"), 50),
             onset_date = as.Date("2011-01-05") + (101:250 * 29) %% 4400, source = "gp"),
  data.frame(SUBJECT_ID = id(101:130), outcome_id = "appendicitis",
             onset_date = as.Date("2019-02-01") + 1:30 * 20, source = "hes_apc"),
  # first recorded in hospital
  data.frame(SUBJECT_ID = id(251:400), outcome_id = rep(c("mi", "fatigue"), 75),
             onset_date = as.Date("2018-06-01") + (251:400 * 11) %% 1500, source = "hes_apc"),
  data.frame(SUBJECT_ID = id(401:450), outcome_id = "copd",
             onset_date = as.Date("2019-01-01") + (401:450 * 7) %% 1200, source = "hes_op"),
  data.frame(SUBJECT_ID = id(451:460), outcome_id = "fatigue", onset_date = as.Date("2020-03-01"),
             source = NA_character_),
  stringsAsFactors = FALSE
)

records <- react_signal_records(people, onsets, codes, seed = 7)
gp <- records$NHSE_GDPPR
deaths <- records$NHSE_CIVREG_MORT

as_day <- function(x) as.Date(format(x, "%Y-%m-%d"))
tables_only <- function(x) {
  attr(x, "onsets_not_written") <- NULL
  x
}
sorted <- function(d) {
  d <- d[do.call(order, unname(lapply(d, as.character))), , drop = FALSE]
  rownames(d) <- NULL
  d
}
# GP rows of simulated outcomes, with the outcome and the person's onset
outcome_rows <- function(gp) {
  d <- merge(gp[gp$CODE %in% snomed$code, c("SUBJECT_ID", "CODE", "DATE_DATE", "RECORD_DATE")],
             snomed[c("outcome_id", "code")], by.x = "CODE", by.y = "code")
  merge(d, onsets, by = c("SUBJECT_ID", "outcome_id"), all.x = TRUE)
}

test_that("tables have the documented names, column order and types", {
  expect_named(records, c("NHSE_GDPPR", "NHSE_CIVREG_MORT"))

  gp_columns <- c("SUBJECT_ID", "CODE", "DATE_DATE", "EPISODE_CONDITION", "EPISODE_PRESCRIPTION", "LINKS",
                  "RECORD_DATE", "REPORTING_PERIOD_END_DATE", "VALUE1_CONDITION", "VALUE1_PRESCRIPTION",
                  "VALUE2_CONDITION", "VALUE2_PRESCRIPTION")
  expect_identical(names(gp), gp_columns)
  gp_dates <- c("DATE_DATE", "RECORD_DATE", "REPORTING_PERIOD_END_DATE")
  classes <- vapply(gp, function(x) class(x)[1], character(1))
  expect_true(all(classes[gp_dates] == "POSIXct"))
  expect_true(all(classes[setdiff(gp_columns, c("SUBJECT_ID", gp_dates))] == "character"))
  expect_identical(class(gp$SUBJECT_ID), class(people$SUBJECT_ID))
  expect_true(all(is.na(gp[setdiff(gp_columns, c("SUBJECT_ID", "CODE", gp_dates))])))
  expect_false(anyNA(gp[c("SUBJECT_ID", "CODE", gp_dates)]))

  death_columns <- c("SUBJECT_ID", "REG_DATE_OF_DEATH", "DEC_OCC_TYPE", "DEC_OCCUPATION", "DEC_OCCUPATION_FREE",
                     paste0("MED_C_OF_D_LINE_", 1:5), "POD_CODE", "POD_ESTABLISHMENT_TYPE",
                     "S_UNDERLYING_COD_ICD10", paste0("S_COD_CODE_", 1:15), "S_INJURY_EXTERNAL",
                     paste0("S_COD_LINE_", 1:15))
  expect_length(death_columns, 44)
  expect_identical(names(deaths), death_columns)
  classes <- vapply(deaths, function(x) class(x)[1], character(1))
  expect_identical(unname(classes[["REG_DATE_OF_DEATH"]]), "POSIXct")
  expect_identical(unname(classes[["DEC_OCC_TYPE"]]), "numeric")
  expect_true(all(classes[setdiff(death_columns, c("SUBJECT_ID", "REG_DATE_OF_DEATH", "DEC_OCC_TYPE"))] ==
                    "character"))
  expect_identical(class(deaths$SUBJECT_ID), class(people$SUBJECT_ID))

  # dates are at midnight UTC, as react_hes() writes them
  expect_identical(attr(gp$DATE_DATE, "tzone"), "UTC")
  expect_true(all(as.numeric(gp$DATE_DATE) %% 86400 == 0))
  expect_true(all(as.numeric(deaths$REG_DATE_OF_DEATH) %% 86400 == 0))
})

test_that("an outcome has no GP record before its onset, and none without an onset", {
  d <- outcome_rows(gp)
  expect_gt(nrow(d), 300)
  expect_false(anyNA(d$onset_date))
  expect_true(all(as_day(d$DATE_DATE) >= d$onset_date))

  # an outcome with no SNOMED list has no GP record at all
  expect_true(all(gp$CODE %in% c(snomed$code, .sigrec_background_codes)))
})

test_that("an onset first recorded by the GP has a GP record on the onset date", {
  d <- outcome_rows(gp)
  first <- stats::aggregate(DATE_DATE ~ SUBJECT_ID + outcome_id, data = d, FUN = min)
  first <- merge(first, onsets, by = c("SUBJECT_ID", "outcome_id"))
  from_gp <- first[first$source %in% "gp", ]
  expect_identical(nrow(from_gp), sum(onsets$source %in% "gp"))
  expect_true(all(as_day(from_gp$DATE_DATE) == from_gp$onset_date))
  # including onsets long before the background window
  expect_true(any(from_gp$onset_date < as.Date("2018-01-01")))

  # one first recorded elsewhere is recorded by the GP later, if at all
  elsewhere <- first[!first$source %in% "gp", ]
  expect_gt(nrow(elsewhere), 50)
  expect_lt(nrow(elsewhere), sum(!onsets$source %in% c("gp", "deaths")))
  expect_true(all(as_day(elsewhere$DATE_DATE) > elsewhere$onset_date))
  expect_false(any(elsewhere$source %in% "deaths"))
})

test_that("later and repeat GP records follow their settings", {
  all_later <- outcome_rows(react_signal_records(people, onsets, codes, tables = "gp", gp_activity = 0,
                                                 gp_later = 1, gp_delay = 5, gp_repeats = 0, seed = 7)$NHSE_GDPPR)
  expect_false(anyDuplicated(all_later[c("SUBJECT_ID", "outcome_id")]) > 0)
  hospital <- all_later[!all_later$source %in% "gp", ]
  wait <- as.numeric(as_day(hospital$DATE_DATE) - hospital$onset_date)
  expect_true(all(wait >= 1))
  expect_lt(abs(mean(wait) - 5.5), 1.5)
  # every hospital onset with a SNOMED list and time left is recorded
  expect_gt(nrow(hospital), 0.95 * sum(onsets$source %in% c("hes_apc", "hes_op", NA) &
                                          onsets$outcome_id != "appendicitis"))

  none_later <- outcome_rows(react_signal_records(people, onsets, codes, tables = "gp", gp_activity = 0,
                                                  gp_later = 0, gp_repeats = 0, seed = 7)$NHSE_GDPPR)
  expect_true(all(none_later$source %in% "gp"))
  expect_identical(nrow(none_later), sum(onsets$source %in% "gp"))

  many <- outcome_rows(react_signal_records(people, onsets, codes, tables = "gp", gp_activity = 0,
                                            gp_later = 0, gp_repeats = 3, seed = 7)$NHSE_GDPPR)
  expect_gt(nrow(many), 2 * nrow(none_later))
})

test_that("nothing is dated after a person's death or, onsets apart, the window", {
  d <- merge(gp, people[c("SUBJECT_ID", "death_date")], by = "SUBJECT_ID")
  died <- d[!is.na(d$death_date), ]
  expect_gt(nrow(died), 100)
  expect_true(all(as_day(died$DATE_DATE) <= died$death_date))
  expect_true(all(as_day(died$RECORD_DATE) <= died$death_date))

  expect_true(all(gp$DATE_DATE <= gp$RECORD_DATE))
  expect_true(all(as_day(gp$DATE_DATE) <= as.Date("2023-03-31")))
  expect_true(all(as_day(gp$RECORD_DATE) <= as.Date("2023-03-31")))
  background <- gp[gp$CODE %in% .sigrec_background_codes, ]
  expect_true(all(as_day(background$DATE_DATE) >= as.Date("2018-01-01")))
  expect_false(anyDuplicated(background[c("SUBJECT_ID", "DATE_DATE")]) > 0)

  # the reporting period is the month of entry, from GDPPR's first extraction
  period <- as_day(gp$REPORTING_PERIOD_END_DATE)
  expect_true(all(format(period + 1, "%d") == "01"))
  expect_true(all(period >= as_day(gp$RECORD_DATE)))
  recent <- as_day(gp$RECORD_DATE) > as.Date("2020-05-31")
  expect_true(all(format(period[recent], "%Y-%m") == format(gp$RECORD_DATE[recent], "%Y-%m")))
  expect_true(all(period[!recent] == as.Date("2020-05-31")))

  # an onset after the window still has its record, entered that day
  late <- data.frame(SUBJECT_ID = id(500), outcome_id = "mi", onset_date = as.Date("2023-09-09"), source = "gp")
  late_gp <- react_signal_records(people, late, codes, tables = "gp", gp_activity = 0)$NHSE_GDPPR
  expect_identical(nrow(late_gp), 1L)
  expect_identical(as_day(late_gp$DATE_DATE), as.Date("2023-09-09"))
  expect_identical(late_gp$RECORD_DATE, late_gp$DATE_DATE)
})

test_that("the same seed gives the same records and the global RNG is untouched", {
  set.seed(99)
  before <- .Random.seed
  again <- react_signal_records(people, onsets, codes, seed = 7)
  expect_identical(.Random.seed, before)
  expect_identical(again, records)
  expect_false(identical(react_signal_records(people, onsets, codes, seed = 8), records))

  # the row order of the inputs does not change anyone's records
  shuffled <- react_signal_records(people[sample(nrow(people)), ], onsets[sample(nrow(onsets)), ],
                                   codes[sample(nrow(codes)), ], seed = 7)
  expect_identical(sorted(shuffled$NHSE_GDPPR), sorted(gp))
  expect_identical(sorted(shuffled$NHSE_CIVREG_MORT), sorted(deaths))

  # rows follow the order of people, then date
  expect_false(is.unsorted(match(gp$SUBJECT_ID, people$SUBJECT_ID)))
  expect_false(is.unsorted(order(match(gp$SUBJECT_ID, people$SUBJECT_ID), gp$DATE_DATE)))
  expect_identical(deaths$SUBJECT_ID, people$SUBJECT_ID[!is.na(people$death_date)])

  # each table is the same whether or not the other, or the background, is written
  expect_identical(react_signal_records(people, onsets, codes, tables = "deaths", seed = 7)$NHSE_CIVREG_MORT,
                   deaths)
  quiet <- react_signal_records(people, onsets, codes, tables = "gp", gp_activity = 0, seed = 7)$NHSE_GDPPR
  expect_identical(sorted(quiet), sorted(gp[gp$CODE %in% snomed$code, ]))
})

test_that("SNOMED codes of 18 digits survive as character", {
  expect_type(gp$CODE, "character")
  long <- c("900000000000000111", "900000000000000122", "900000000000000213", "900000000000000329")
  expect_true(all(c(long, "900000310") %in% gp$CODE))
  expect_true(all(nchar(gp$CODE[gp$CODE %in% long]) == 18))
  expect_true(all(gp$CODE %in% c(snomed$code, .sigrec_background_codes)))

  numeric_codes <- data.frame(outcome_id = "mi", coding_system = "SNOMED", code = 900000000000000111)
  expect_error(react_signal_records(people, onsets[0, ], numeric_codes), "must be character")
  mangled <- data.frame(outcome_id = "mi", coding_system = "SNOMED", code = "9.00000000000000e+17")
  expect_error(react_signal_records(people, onsets[0, ], mangled), "1 to 18 digits")
})

test_that("background records scale with activity, age and gp_activity", {
  background <- gp[gp$CODE %in% .sigrec_background_codes, ]
  alive <- people[is.na(people$death_date), ]
  alive$n <- as.numeric(table(factor(background$SUBJECT_ID, levels = alive$SUBJECT_ID)))
  by_activity <- tapply(alive$n, alive$activity, mean)
  expect_lt(abs(by_activity[["2"]] / by_activity[["1"]] - 2), 0.15)
  expect_lt(abs(by_activity[["0.5"]] / by_activity[["1"]] - 0.5), 0.05)
  by_age <- tapply(alive$n / alive$activity, alive$age, mean)
  expect_false(is.unsorted(by_age))
  expect_gt(by_age[["84"]] / by_age[["22"]], 2)

  # about gp_activity records a year at age 50 with activity 1
  years <- as.numeric(as.Date("2023-03-31") - as.Date("2018-01-01") + 1) / 365.25
  reference <- alive$n[alive$age == 51 & alive$activity == 1] / years
  expect_lt(abs(mean(reference) - 6), 0.6)

  none <- react_signal_records(people, onsets, codes, tables = "gp", gp_activity = 0, seed = 7)$NHSE_GDPPR
  expect_false(any(none$CODE %in% .sigrec_background_codes))
  thin <- react_signal_records(people, onsets, codes, tables = "gp", gp_activity = 1, seed = 7)$NHSE_GDPPR
  expect_lt(abs(sum(thin$CODE %in% .sigrec_background_codes) / nrow(background) - 1 / 6), 0.02)

  # people with no age can still have records when the background is off
  expect_error(react_signal_records(people["SUBJECT_ID"], onsets[0, ], codes, tables = "gp"), "age")
  expect_identical(nrow(react_signal_records(people["SUBJECT_ID"], NULL, NULL, tables = "gp",
                                             gp_activity = 0)$NHSE_GDPPR), 0L)

  custom <- react_signal_records(people, onsets, codes, tables = "gp", background_codes = "900000999",
                                 seed = 7)$NHSE_GDPPR
  expect_true(all(custom$CODE %in% c(snomed$code, "900000999")))
  expect_error(react_signal_records(people, onsets, codes, background_codes = "900000310"), "also in `codes`")
  expect_error(react_signal_records(people, onsets, codes, background_codes = 75367002), "as character")
})

test_that("each death has one registration, with the cause in the documented order", {
  expect_identical(nrow(deaths), 40L)
  expect_false(anyDuplicated(deaths$SUBJECT_ID) > 0)
  expect_identical(as_day(deaths$REG_DATE_OF_DEATH), people$death_date[1:40])
  expect_identical(deaths$S_COD_CODE_1, deaths$S_UNDERLYING_COD_ICD10)
  underlying <- deaths$S_UNDERLYING_COD_ICD10
  expect_true(all(nchar(underlying) == 4))

  # an onset first recorded at death gives the cause: the first outcome in
  # outcome_id order is the underlying cause, the next a contributing cause
  expect_identical(underlying[1], "J44X")
  expect_true(deaths$S_COD_CODE_2[1] %in% c("I21X", "I22X"))
  expect_true(all(underlying[2:5] %in% c("I21X", "I22X")))
  expect_true(all(c("I21X", "I22X") %in% deaths$S_UNDERLYING_COD_ICD10))
  expect_true(all(underlying[6:10] == "J44X"))
  expect_true(all(is.na(deaths$S_COD_CODE_2[-1])))
  expect_true(all(is.na(deaths[paste0("S_COD_CODE_", 3:15)])))

  # otherwise the supplied cause, without its dot and X-padded
  expect_true(all(underlying[11:20] == "C349"))
  expect_true(all(underlying[21:25] == "J18X"))
  # a supplied cause that is a simulated outcome's code stays only after an onset
  expect_true(all(underlying[26:30] == "R99X"))
  expect_true(all(underlying[31:35] == "I219"))
  # otherwise the ill-defined cause
  expect_true(all(underlying[36:40] == "R99X"))

  # no death has a simulated outcome's code without an onset of it
  with_mi <- deaths$SUBJECT_ID[grepl("^I2[12]", underlying) | grepl("^I2[12]", deaths$S_COD_CODE_2)]
  expect_true(all(with_mi %in% onsets$SUBJECT_ID[onsets$outcome_id == "mi"]))

  no_deaths <- react_signal_records(people[c("SUBJECT_ID", "age")], NULL, NULL, tables = "deaths")
  expect_identical(nrow(no_deaths$NHSE_CIVREG_MORT), 0L)
  expect_identical(names(no_deaths$NHSE_CIVREG_MORT), names(deaths))
  expect_s3_class(no_deaths$NHSE_CIVREG_MORT$REG_DATE_OF_DEATH, "POSIXct")

  unspecified <- rbind(codes, data.frame(outcome_id = "ill_defined", coding_system = "ICD10", code = "R99"))
  expect_error(react_signal_records(people, onsets, unspecified, tables = "deaths"), "R99X")
})

test_that("the reactAtlas code list layout is read as it is", {
  atlas_like <- data.frame(
    outcome_id = codes$outcome_id, record_type = "diagnosis", subtype = "", source_group = "gp",
    coding_system = codes$coding_system, code = codes$code, code_description = "", match_type = "exact",
    active = "TRUE", present_in_gdppr = "", source_ids = "invented", notes = "", stringsAsFactors = FALSE
  )
  expect_identical(react_signal_records(people, onsets, atlas_like, seed = 7), records)

  # an inactive code is never written
  atlas_like$active[atlas_like$code %in% c("900000000000000122", "I22")] <- "FALSE"
  active_only <- react_signal_records(people, onsets, atlas_like, seed = 7)
  expect_false("900000000000000122" %in% active_only$NHSE_GDPPR$CODE)
  expect_true("900000000000000111" %in% active_only$NHSE_GDPPR$CODE)
  expect_false("I22X" %in% active_only$NHSE_CIVREG_MORT$S_UNDERLYING_COD_ICD10)
})

test_that("ICD-10 causes are written with four characters", {
  expect_identical(.sigrec_icd4(c("I21.9", "i21", "J44X", "I", "G93.31", "", NA)),
                   c("I219", "I21X", "J44X", "I99X", "G933", NA, NA))
})

test_that("onsets that cannot be written are listed with the reason", {
  expect_identical(attr(records, "onsets_not_written"), cbind(onsets[0, ], reason = character()))
  expect_null(attr(react_signal_records(people, NULL, NULL, seed = 7), "onsets_not_written"))

  odd <- rbind(
    data.frame(SUBJECT_ID = id(3), outcome_id = "fatigue", onset_date = people$death_date[3] + 1, source = "gp"),
    data.frame(SUBJECT_ID = id(300), outcome_id = "mi", onset_date = as.Date("2021-01-01"), source = "deaths"),
    data.frame(SUBJECT_ID = id(4), outcome_id = "copd", onset_date = people$death_date[4] - 1, source = "deaths"),
    data.frame(SUBJECT_ID = 1, outcome_id = "mi", onset_date = as.Date("2021-01-01"), source = "gp"),
    data.frame(SUBJECT_ID = id(301), outcome_id = "appendicitis", onset_date = as.Date("2021-01-01"),
               source = "gp"),
    data.frame(SUBJECT_ID = id(12), outcome_id = "unlisted", onset_date = people$death_date[12],
               source = "deaths"),
    stringsAsFactors = FALSE
  )
  mixed <- rbind(onsets, odd)
  with_odd <- react_signal_records(people, mixed[rev(seq_len(nrow(mixed))), ], codes, seed = 7)
  not_written <- attr(with_odd, "onsets_not_written")
  expect_named(not_written, c(names(onsets), "reason"))
  reason <- not_written$reason[match(paste(odd$SUBJECT_ID, odd$outcome_id),
                                     paste(not_written$SUBJECT_ID, not_written$outcome_id))]
  expect_identical(reason, c("after_death", "not_at_death", "not_at_death", "person_not_in_people",
                             "no_snomed_code", "no_icd10_code"))

  # they get no record, and everyone else's records are as they were
  expect_identical(tables_only(with_odd), tables_only(records))
})

test_that("unusable arguments are refused", {
  expect_error(react_signal_records(people, rbind(onsets, onsets[20, ]), codes), "at most one row")
  missing_date <- onsets[1:3, ]
  missing_date$onset_date[2] <- NA
  expect_error(react_signal_records(people, missing_date, codes), "in every row")
  expect_error(react_signal_records(people, onsets["SUBJECT_ID"], codes), "must be a data frame with")
  expect_error(react_signal_records(people, onsets, codes["code"]), "must be a data frame with")
  expect_error(react_signal_records(people[0, ], onsets, codes), "no rows")

  expect_error(react_signal_records(people, onsets, codes, gp_later = 1.5), "gp_later")
  expect_error(react_signal_records(people, onsets, codes, gp_activity = -1), "gp_activity")
  expect_error(react_signal_records(people, onsets, codes, gp_window = as.Date(c("2023-01-01", "2020-01-01"))),
               "gp_window")
  expect_error(react_signal_records(people, onsets, codes, columns = "ADMIDATE"), "Unknown column")
  expect_error(react_signal_records(people, onsets, codes, seed = NA), "seed")
  bad_activity <- people
  bad_activity$activity[5] <- -1
  expect_error(react_signal_records(bad_activity, onsets, codes), "activity")
  bad_cause <- people
  bad_cause$death_cause[11] <- "lung cancer"
  expect_error(react_signal_records(bad_cause, onsets, codes), "ICD-10")
})

test_that("ids match whether they are numbers or text, and keep their type", {
  text_onsets <- onsets
  text_onsets$SUBJECT_ID <- as.character(text_onsets$SUBJECT_ID)
  expect_identical(tables_only(react_signal_records(people, text_onsets, codes, seed = 7)), tables_only(records))

  text_people <- people
  text_people$SUBJECT_ID <- as.character(text_people$SUBJECT_ID)
  text_records <- react_signal_records(text_people, onsets, codes, seed = 7)
  expect_type(text_records$NHSE_GDPPR$SUBJECT_ID, "character")
  expect_type(text_records$NHSE_CIVREG_MORT$SUBJECT_ID, "character")
  expect_identical(text_records$NHSE_GDPPR$CODE, gp$CODE)
  expect_identical(text_records$NHSE_GDPPR$DATE_DATE, gp$DATE_DATE)

  # date-times and ISO text are read as their calendar date
  posix_people <- people
  posix_people$death_date <- as.POSIXct(format(people$death_date), tz = "UTC")
  text_onsets$onset_date <- format(onsets$onset_date)
  expect_identical(tables_only(react_signal_records(posix_people, text_onsets, codes, seed = 7)),
                   tables_only(records))
})

test_that("columns left out are not built", {
  kept <- react_signal_records(people, onsets, codes, seed = 7,
                               columns = c("CODE", "DATE_DATE", "RECORD_DATE", "REG_DATE_OF_DEATH",
                                           "S_UNDERLYING_COD_ICD10"))
  expect_named(kept$NHSE_GDPPR, c("SUBJECT_ID", "CODE", "DATE_DATE", "RECORD_DATE"))
  expect_named(kept$NHSE_CIVREG_MORT, c("SUBJECT_ID", "REG_DATE_OF_DEATH", "S_UNDERLYING_COD_ICD10"))
  expect_identical(kept$NHSE_GDPPR, gp[names(kept$NHSE_GDPPR)])
  expect_identical(kept$NHSE_CIVREG_MORT, deaths[names(kept$NHSE_CIVREG_MORT)])
})

test_that("a code shared with another outcome is avoided where it can be", {
  shared_codes <- data.frame(
    outcome_id = c("a", "a", "b", "b", "a", "b", "b"),
    coding_system = c("SNOMED", "SNOMED", "SNOMED", "SNOMED", "ICD10", "ICD10", "ICD10"),
    code = c("900000401", "900000499", "900000499", "900000402", "F32", "F320", "F41"),
    stringsAsFactors = FALSE
  )
  some <- data.frame(SUBJECT_ID = id(101:300), outcome_id = rep(c("a", "b"), 100),
                     onset_date = as.Date("2020-01-01") + 1:200, source = "gp")
  some_gp <- react_signal_records(people, some, shared_codes, tables = "gp", gp_activity = 0)$NHSE_GDPPR
  expect_setequal(some_gp$CODE, c("900000401", "900000402"))

  # causes of death: "F320" is also a record of outcome a, "F32X" is not one of b
  at_death <- data.frame(SUBJECT_ID = id(1:40), outcome_id = rep(c("a", "b"), 20),
                         onset_date = people$death_date[1:40], source = "deaths")
  causes <- react_signal_records(people[setdiff(names(people), "death_cause")], at_death, shared_codes,
                                 tables = "deaths")$NHSE_CIVREG_MORT
  expect_true(all(causes$S_UNDERLYING_COD_ICD10[at_death$outcome_id == "a"] == "F32X"))
  expect_true(all(causes$S_UNDERLYING_COD_ICD10[at_death$outcome_id == "b"] == "F41X"))

  # an outcome with nothing else keeps its shared codes, with a warning
  only_shared <- shared_codes[!shared_codes$code %in% c("900000401", "F32"), ]
  expect_warning(
    all_gp <- react_signal_records(people, some, only_shared, tables = "gp", gp_activity = 0)$NHSE_GDPPR,
    "also a record of another"
  )
  expect_true("900000499" %in% all_gp$CODE)
})

test_that("records line up with the way reactAtlas reads the tables", {
  # GP event date: DATE_DATE unless it is after RECORD_DATE, which never happens here
  expect_true(all(gp$DATE_DATE >= as.POSIXct("1900-01-02", tz = "UTC") & gp$DATE_DATE <= gp$RECORD_DATE))
  # death causes are already as clean_icd10() would write them
  causes <- unlist(deaths[c("S_UNDERLYING_COD_ICD10", paste0("S_COD_CODE_", 1:15))], use.names = FALSE)
  causes <- causes[!is.na(causes)]
  expect_true(all(grepl("^[A-Z][0-9]{2}[0-9A-Z]$", causes)))
  # every simulated cause matches its outcome's list by prefix
  expect_true(all(startsWith(deaths$S_UNDERLYING_COD_ICD10[2:5], "I21") |
                    startsWith(deaths$S_UNDERLYING_COD_ICD10[2:5], "I22")))
})
