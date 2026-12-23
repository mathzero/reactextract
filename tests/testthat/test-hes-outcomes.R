# Hooks in synthetic HES: activity, death dates, owned outcomes and planted
# records. Every value here is invented.

source <- react_synthetic(n_per_round = c(REACT1_R08 = 10L), seed = 1L)

# a checksum that changes with any value, its position or a missing value
hes_checksum <- function(d) {
  total <- 0
  for (j in seq_along(d)) {
    x <- d[[j]]
    w <- seq_along(x) %% 97 + 1
    if (inherits(x, "POSIXct")) x <- as.numeric(x) / 86400
    if (is.numeric(x)) {
      v <- round(x * 1000)
      v[is.na(v)] <- -7
      part <- sum(v * w)
    } else {
      x <- as.character(x)
      x[is.na(x)] <- "<NA>"
      part <- sum(vapply(x, function(s) sum(utf8ToInt(s)), numeric(1), USE.NAMES = FALSE) * w)
    }
    total <- (total + (part %% 1000000007) * j) %% 1000000007
  }
  total
}

# every diagnosis code of every record, from the list that holds them all
long_codes <- function(d, date_column) {
  parts <- strsplit(d$DIAG_4_CONCAT, ",", fixed = TRUE)
  data.frame(
    id = rep(d$SUBJECT_ID, lengths(parts)),
    day = rep(as.Date(d[[date_column]]), lengths(parts)),
    row = rep(seq_len(nrow(d)), lengths(parts)),
    position = sequence(lengths(parts)),
    code = unlist(parts),
    stringsAsFactors = FALSE
  )
}

plain_people <- data.frame(
  SUBJECT_ID = sprintf("P%05d", 1:600),
  sex = rep(c("Male", "Female", NA), 200),
  age = rep(c(8, 25, 47, 66, 88), 120),
  ethnicity = rep(c("Indian", "English / Welsh / Scottish / Northern Irish / British", NA), 200),
  stringsAsFactors = FALSE
)

test_that("records are unchanged when no hook is used", {
  # Row counts and checksums of these calls, so that a change to the options
  # can't alter the default records unnoticed. Recorded on macOS arm64 (R
  # 4.6.1) when specialties and one-sex codes began to follow age and sex;
  # record them again only when the default records are meant to change.
  full <- react_hes(source, plain_people, seed = 11)
  apc <- full$NHSE_HES_ADMITTED_PATIENTS
  op <- full$NHSE_HES_OUTPATIENTS
  expect_null(attr(full, "onsets_not_written"))
  expect_identical(dim(apc), c(2111L, 239L))
  expect_identical(dim(op), c(15255L, 147L))
  expect_equal(hes_checksum(apc), 670507301)
  expect_equal(hes_checksum(op), 13112236)
  expect_identical(apc$EPIKEY[c(1, 2051)], c("758387722180", "758387716545"))
  expect_identical(apc$DIAG_4_CONCAT[c(1, 2051)],
                   c("Z713", "R296,I678,R418,I500,I489"))
  expect_identical(format(apc$ADMIDATE[c(1, 2051)], "%Y-%m-%d"), c("2016-12-04", "2019-05-20"))
  expect_identical(op$ATTENDKEY[c(1, 14675)], c("861055586197", "861055595811"))
  expect_identical(op$LSOA11[c(1, 14675)], c("E01014581", "E01008766"))

  chunked <- react_hes(source, plain_people, seed = 11, chunk_size = 250L)
  expect_identical(nrow(chunked$NHSE_HES_ADMITTED_PATIENTS), 2051L)
  expect_identical(nrow(chunked$NHSE_HES_OUTPATIENTS), 14609L)
  expect_equal(hes_checksum(chunked$NHSE_HES_ADMITTED_PATIENTS), 213269744)
  expect_equal(hes_checksum(chunked$NHSE_HES_OUTPATIENTS), 93027639)

  kept <- react_hes(source, plain_people, seed = 11, chunk_size = 250L,
                    columns = c("EPIKEY", "ADMIDATE", "DISDATE", "DIAG_4_CONCAT", "APPTDATE", "NODIAGS"))
  expect_named(kept$NHSE_HES_ADMITTED_PATIENTS, c("SUBJECT_ID", "ADMIDATE", "DIAG_4_CONCAT", "DISDATE", "EPIKEY"))
  expect_named(kept$NHSE_HES_OUTPATIENTS, c("SUBJECT_ID", "APPTDATE", "DIAG_4_CONCAT", "NODIAGS"))
  expect_equal(hes_checksum(kept$NHSE_HES_ADMITTED_PATIENTS), 912724608)
  expect_equal(hes_checksum(kept$NHSE_HES_OUTPATIENTS), 545018904)
  # keeping columns chunk by chunk gives the same records as keeping them at the end
  for (table in names(kept)) {
    expect_identical(kept[[table]], chunked[[table]][names(kept[[table]])])
  }

  op_only <- react_hes(source, plain_people, tables = "op", seed = 7, chunk_size = 250L,
                       columns = c("APPTDATE", "DIAG_4_01", "ATTENDKEY"))
  expect_identical(dim(op_only$NHSE_HES_OUTPATIENTS), c(14618L, 4L))
  expect_equal(hes_checksum(op_only$NHSE_HES_OUTPATIENTS), 531343116)

  numeric_people <- data.frame(SUBJECT_ID = 900000001:900000400, sex = rep(c("F", "M"), 200),
                               age = rep(c(19, 33, 52, 71, 84, 95, 0, 3), 50),
                               age_date = as.Date("2020-06-15") + rep(0:199, 2))
  numeric_ids <- react_hes(source, numeric_people, seed = 3, chunk_size = 150L)
  expect_identical(nrow(numeric_ids$NHSE_HES_ADMITTED_PATIENTS), 1373L)
  expect_identical(nrow(numeric_ids$NHSE_HES_OUTPATIENTS), 9580L)
  expect_equal(hes_checksum(numeric_ids$NHSE_HES_ADMITTED_PATIENTS), 680443834)
  # Apple-silicon macOS and x86-64 Linux round a few floating-point results
  # differently, so these people get a few different appointments on each,
  # and the checksum is compared only where it was recorded
  if (grepl("darwin", R.version$platform) && R.version$arch == "aarch64") {
    expect_equal(hes_checksum(numeric_ids$NHSE_HES_OUTPATIENTS), 574541173)
  }

  # columns that say "nothing special" leave the records as they were
  neutral <- plain_people
  neutral$activity <- 1
  neutral$death_date <- as.Date(NA)
  expect_identical(react_hes(source, neutral, seed = 11), full)
})

# People with owned outcomes ------------------------------------------------------

n <- 2400L
people <- data.frame(
  SUBJECT_ID = 700000000 + seq_len(n),
  sex = rep(c("Male", "Female"), n / 2),
  age = rep(c(35, 52, 66, 78, 86, 71), n / 6),
  stringsAsFactors = FALSE
)
# "stroke" lies inside "any_stroke"; "Q" is a one-character prefix; U09.9 is
# not a code the generator writes; "fall" is an external cause; "cough" has no
# ICD-10 list; the "death" row must be ignored
codes <- data.frame(
  outcome_id = c("stroke", "stroke", "any_stroke", "heart_attack", "depression", "post_covid",
                 "congenital", "fall", "cough", "circulatory_death", "depression"),
  coding_system = c(rep("ICD10", 8), "SNOMED", "ICD10", "ICD10"),
  code = c("I63", "I64", "I6", "I21", "F32.", "U09.9", "Q", "W19", "49727002", "I", "F33"),
  source_group = c(rep("hes_death", 8), "gp", "death", "hes_death"),
  active = c(rep("TRUE", 10), "FALSE"),
  stringsAsFactors = FALSE
)
lists <- list(stroke = c("I63", "I64"), any_stroke = "I6", heart_attack = "I21", depression = "F32",
              post_covid = "U099", congenital = "Q", fall = "W19")
make_onsets <- function(ids, outcome, first_day, span, sources) {
  i <- seq_along(ids)
  data.frame(
    SUBJECT_ID = ids, outcome_id = outcome,
    onset_date = as.Date(first_day) + (i * 37L + nchar(outcome) * 11L) %% span,
    source = sources[(i + nchar(outcome)) %% length(sources) + 1L],
    stringsAsFactors = FALSE
  )
}
id <- people$SUBJECT_ID
onsets <- rbind(
  make_onsets(id[1:500], "any_stroke", "2012-01-01", 4380L, c("hes_apc", "hes_op", "gp", "deaths")),
  make_onsets(id[301:800], "stroke", "2012-01-01", 4380L, c("hes_apc", "hes_op", "gp")),
  make_onsets(id[701:1300], "heart_attack", "2016-01-01", 2500L, c("hes_apc", "hes_op")),
  make_onsets(id[1201:1800], "depression", "2016-01-01", 2500L, c("hes_apc", "gp")),
  make_onsets(id[1701:2000], "post_covid", "2020-06-01", 900L, c("hes_apc", "hes_op")),
  make_onsets(id[1901:2200], "congenital", "2016-01-01", 2500L, c("hes_apc", "hes_op")),
  make_onsets(id[1:1200], "fall", "2015-04-01", 1200L, c("gp", "hes_apc")),
  make_onsets(999, "heart_attack", "2019-01-01", 10L, "hes_apc"),
  make_onsets(id[5:6], "cough", "2019-01-01", 10L, c("hes_apc", "gp"))
)
hes <- react_hes(source, people, seed = 3, chunk_size = 1000L, onsets = onsets, codes = codes)
apc <- hes$NHSE_HES_ADMITTED_PATIENTS
op <- hes$NHSE_HES_OUTPATIENTS
not_written <- attr(hes, "onsets_not_written")
onset_key <- function(d) paste(d$SUBJECT_ID, d$outcome_id)
# onsets the generator counts as reached: all but those dropped before generation
dropped <- not_written[!not_written$reason %in% c("after_death", "table_not_requested"), ]
standing <- onsets[!onset_key(onsets) %in% onset_key(dropped), ]
written <- onsets[!onset_key(onsets) %in% onset_key(not_written), ]
apc_codes <- long_codes(apc, "ADMIDATE")
op_codes <- long_codes(op, "APPTDATE")

test_that("onsets that cannot be written are returned with a reason", {
  expect_named(not_written, c(names(onsets), "reason"))
  expect_true(all(onset_key(not_written) %in% onset_key(onsets)))
  expect_false(anyDuplicated(onset_key(not_written)) > 0)
  reasons <- table(not_written$reason)
  expect_setequal(names(reasons), c("after_death", "after_window", "before_window", "code_conflict",
                                    "no_icd10_code", "person_not_in_people"))
  plantable <- not_written$source %in% c("hes_apc", "hes_op")
  window <- as.Date(c("2015-04-01", "2023-03-31"))
  expect_true(all(not_written$onset_date[not_written$reason == "before_window"] < window[1]))
  expect_true(all(not_written$onset_date[not_written$reason == "after_window"] > window[2]))
  expect_true(all(plantable[not_written$reason %in% c("before_window", "after_window", "code_conflict")]))
  expect_identical(not_written$SUBJECT_ID[not_written$reason == "person_not_in_people"], 999)
  expect_identical(not_written$outcome_id[not_written$reason == "no_icd10_code"], "cough")
  # every hospital onset outside the window is listed
  outside <- onsets$source %in% c("hes_apc", "hes_op") & onsets$SUBJECT_ID != 999 & onsets$outcome_id != "cough" &
    (onsets$onset_date < window[1] | onsets$onset_date > window[2])
  expect_true(all(onset_key(onsets[outside, ]) %in% onset_key(not_written)))
  # a "stroke" onset conflicts exactly when "any_stroke" has not been reached by then
  conflict <- not_written[not_written$reason == "code_conflict", ]
  expect_true(all(conflict$outcome_id == "stroke"))
  wider <- standing[standing$outcome_id == "any_stroke", ]
  wider_day <- wider$onset_date[match(conflict$SUBJECT_ID, wider$SUBJECT_ID)]
  expect_true(all(is.na(wider_day) | wider_day > conflict$onset_date))
  # after a death: the person died in hospital before the onset
  late <- not_written[not_written$reason == "after_death", ]
  died <- apc$DISMETH == "4"
  death <- tapply(as.numeric(as.Date(apc$DISDATE[died])), apc$SUBJECT_ID[died], min)
  expect_true(all(as.numeric(late$onset_date) > death[as.character(late$SUBJECT_ID)]))
})

test_that("codes of owned outcomes never appear before the onset, and can appear after", {
  after <- 0L
  for (outcome in names(lists)) {
    pattern <- paste0("^(", paste(lists[[outcome]], collapse = "|"), ")")
    reached <- standing[standing$outcome_id == outcome, ]
    for (records in list(apc_codes, op_codes)) {
      hit <- records[grepl(pattern, records$code), ]
      onset <- reached$onset_date[match(hit$id, reached$SUBJECT_ID)]
      expect_false(anyNA(onset), label = paste(outcome, "code in someone with no onset"))
      expect_true(all(hit$day >= onset), label = paste(outcome, "codes on or after the onset"))
      after <- after + sum(hit$day > onset)
    }
  }
  expect_gt(after, 100L)
  # the same holds for the numbered columns and the three-character columns
  for (j in 1:12) {
    for (table in list(list(apc, "ADMIDATE"), list(op, "APPTDATE"))) {
      d <- table[[1]]
      value <- d[[sprintf("DIAG_4_%02d", j)]]
      hit <- which(grepl("^I21", value))
      reached <- standing[standing$outcome_id == "heart_attack", ]
      onset <- reached$onset_date[match(d$SUBJECT_ID[hit], reached$SUBJECT_ID)]
      expect_true(all(!is.na(onset) & as.Date(d[[table[[2]]]][hit]) >= onset))
      expect_identical(grepl("^I21", d[[sprintf("DIAG_3_%02d", j)]]), grepl("^I21", value))
    }
  }
  # outcomes that are not owned keep their codes: the "death" row and the
  # inactive row were ignored
  expect_gt(sum(grepl("^I[1-5]", apc_codes$code) & !grepl("^I21", apc_codes$code)), 1000L)
  no_depression <- !apc_codes$id %in% standing$SUBJECT_ID[standing$outcome_id == "depression"]
  expect_gt(sum(grepl("^F33", apc_codes$code[no_depression])), 0L)
  expect_false(any(grepl("^F32", apc_codes$code[no_depression])))
})

test_that("external cause columns follow the same rule", {
  reached <- standing[standing$outcome_id == "fall", ]
  onset <- reached$onset_date[match(apc$SUBJECT_ID, reached$SUBJECT_ID)]
  early <- is.na(onset) | as.Date(apc$ADMIDATE) < onset
  for (column in c("CAUSE", "CAUSE_3", "CAUSE_4")) {
    expect_false(any(grepl("^W19", apc[[column]][early])))
  }
  expect_gt(sum(grepl("^W19", apc$CAUSE_4[!early])), 0L)
  expect_gt(sum(!is.na(apc$CAUSE_4[early])), 100L)
})

test_that("planted admissions and appointments are on the onset date with a listed code", {
  expect_gt(sum(written$source == "hes_apc"), 500L)
  expect_gt(sum(written$source == "hes_op"), 400L)
  first_episode <- apc[apc$EPIORDER == 1, ]
  later_episode <- apc[apc$EPIORDER > 1 & apc$EPISTART == apc$ADMIDATE, ]
  for (outcome in names(lists)) {
    pattern <- paste0("^(", paste(lists[[outcome]], collapse = "|"), ")")
    admission <- written[written$outcome_id == outcome & written$source == "hes_apc", ]
    primary <- c(paste(first_episode$SUBJECT_ID, as.Date(first_episode$ADMIDATE))[grepl(pattern, first_episode$DIAG_4_01)],
                 paste(later_episode$SUBJECT_ID, as.Date(later_episode$ADMIDATE))[grepl(pattern, later_episode$DIAG_4_01)])
    expect_true(all(paste(admission$SUBJECT_ID, admission$onset_date) %in% primary), label = paste(outcome, "admissions"))
    appointment <- written[written$outcome_id == outcome & written$source == "hes_op", ]
    with_code <- paste(op$SUBJECT_ID, as.Date(op$APPTDATE))[grepl(pattern, op$DIAG_4_01)]
    expect_true(all(paste(appointment$SUBJECT_ID, appointment$onset_date) %in% with_code),
                label = paste(outcome, "appointments"))
  }
  # one outcome planted alone on a day is the primary diagnosis of the first episode
  alone <- written[written$source == "hes_apc" &
                     !duplicated(paste(written$SUBJECT_ID, written$onset_date)) &
                     !duplicated(paste(written$SUBJECT_ID, written$onset_date), fromLast = TRUE), ]
  at <- match(paste(alone$SUBJECT_ID, alone$onset_date), paste(first_episode$SUBJECT_ID, as.Date(first_episode$ADMIDATE)))
  expect_false(anyNA(at))
  starts <- mapply(function(code, outcome) any(startsWith(code, lists[[outcome]])),
                   first_episode$DIAG_4_01[at], alone$outcome_id)
  expect_true(all(starts))
  # a code the generator does not know is written as listed
  expect_true(all(grepl("^U099", apc_codes$code[grepl("^U09", apc_codes$code)])))
  expect_gt(sum(apc$DIAG_4_01 == "U099"), 50L)
  # planted codes follow the national mix: several codes of a list are used
  expect_gt(length(unique(grep("^I21", apc$DIAG_4_01, value = TRUE))), 2L)
})

test_that("diagnosis columns stay coherent after codes are removed", {
  d4 <- as.matrix(apc[sprintf("DIAG_4_%02d", 1:12)])
  d3 <- as.matrix(apc[sprintf("DIAG_3_%02d", 1:12)])
  n_codes <- lengths(strsplit(apc$DIAG_4_CONCAT, ",", fixed = TRUE))
  expect_false(anyNA(apc$DIAG_4_01))
  expect_true(all(grepl("^[A-Z][0-9]{2}[0-9A-Z]$", d4[!is.na(d4)])))
  expect_identical(is.na(d4), is.na(d3), ignore_attr = TRUE)
  expect_true(all(substr(d4, 1, 3) == d3, na.rm = TRUE))
  expect_equal(n_codes, apc$DIAG_COUNT)
  expect_equal(rowSums(!is.na(d4)), pmin(apc$DIAG_COUNT, 12), ignore_attr = TRUE)
  # codes fill the columns from the left, in the order of the list
  expect_true(all(!is.na(d4[cbind(seq_len(nrow(d4)), pmin(apc$DIAG_COUNT, 12))])))
  in_columns <- apc_codes[apc_codes$position <= 12, ]
  expect_identical(d4[cbind(in_columns$row, in_columns$position)], in_columns$code)
  expect_identical(apc$DIAG_3_CONCAT, gsub("([A-Z][0-9]{2})[0-9A-Z]", "\\1", apc$DIAG_4_CONCAT))
  expect_false(any(duplicated(apc_codes[c("row", "code")])))
  expect_true(all(apc$DIAG_COUNT[apc$DIAG_4_CONCAT == "R69X"] == 1))

  e4 <- as.matrix(op[sprintf("DIAG_4_%02d", 1:12)])
  e3 <- as.matrix(op[sprintf("DIAG_3_%02d", 1:12)])
  e0 <- as.matrix(op[sprintf("DIAG_%02d", 1:12)])
  none <- op$NODIAGS == 0
  expect_true(all(op$DIAG_4_01[none] == "R69X" & op$DIAG_01[none] == "R69X6" & op$DIAG_4_CONCAT[none] == "R69X"))
  expect_equal(rowSums(!is.na(e4)), pmax(pmin(op$NODIAGS, 12), 1), ignore_attr = TRUE)
  expect_equal(lengths(strsplit(op$DIAG_4_CONCAT, ",", fixed = TRUE)), pmax(op$NODIAGS, 1))
  expect_identical(is.na(e4), is.na(e3), ignore_attr = TRUE)
  expect_identical(is.na(e4), is.na(e0), ignore_attr = TRUE)
  expect_true(all(substr(e4, 1, 3) == e3, na.rm = TRUE))
  expect_true(all(ifelse(e4 == "R69X", "R69X6", e4) == e0, na.rm = TRUE))
  expect_true(all(startsWith(op$DIAG_4_CONCAT, op$DIAG_4_01)))
  expect_identical(op$DIAG_3_CONCAT, gsub("([A-Z][0-9]{2})[0-9A-Z]", "\\1", op$DIAG_4_CONCAT))
})

test_that("records with planted admissions still form valid spells", {
  spell <- paste(apc$SUBJECT_ID, apc$ADMIDATE)
  expect_true(all(tapply(apc$EPIORDER, spell, function(x) identical(sort(x), as.numeric(seq_along(x))))))
  expect_true(all(apc$ADMIDATE <= apc$EPISTART & apc$EPISTART <= apc$EPIEND & apc$EPIEND <= apc$DISDATE))
  window <- as.POSIXct(c("2015-04-01", "2023-03-31"), tz = "UTC")
  expect_true(all(apc$ADMIDATE >= window[1] & apc$DISDATE <= window[2]))
  expect_true(all(op$APPTDATE >= window[1] & op$APPTDATE <= window[2]))
  expect_true(all(apc$EPIORDER[apc$CLASSPAT %in% c("2", "3")] == 1))
  # no two spells of a person overlap
  spells <- unique(data.frame(id = apc$SUBJECT_ID, admitted = as.Date(apc$ADMIDATE), discharged = as.Date(apc$DISDATE)))
  spells <- spells[order(spells$id, spells$admitted, spells$discharged), ]
  rows <- nrow(spells)
  expect_false(any(spells$id[-1] == spells$id[-rows] & spells$admitted[-1] <= spells$discharged[-rows]))
  # nothing after an in-hospital death
  died <- apc$DISMETH == "4"
  death <- tapply(as.numeric(as.Date(apc$DISDATE[died])), apc$SUBJECT_ID[died], min)
  expect_false(any(as.numeric(as.Date(apc$ADMIDATE)) > death[as.character(apc$SUBJECT_ID)], na.rm = TRUE))
  expect_false(any(as.numeric(as.Date(op$APPTDATE)) > death[as.character(op$SUBJECT_ID)], na.rm = TRUE))
  expect_false(anyDuplicated(apc$EPIKEY) > 0)
  expect_false(anyDuplicated(op$ATTENDKEY) > 0)
  expect_identical(names(apc), .hes_profile()$schema$apc$column)
  expect_identical(names(op), .hes_profile()$schema$op$column)
})

test_that("owned outcomes are deterministic for a seed and leave the global RNG alone", {
  set.seed(42)
  before <- .Random.seed
  again <- react_hes(source, people, seed = 3, chunk_size = 1000L, onsets = onsets, codes = codes)
  expect_identical(.Random.seed, before)
  expect_identical(again, hes)
  # the order of the onsets and of the code lists does not matter
  shuffled <- react_hes(source, people, seed = 3, chunk_size = 1000L,
                        onsets = onsets[rev(seq_len(nrow(onsets))), ], codes = codes[rev(seq_len(nrow(codes))), ])
  expect_identical(shuffled$NHSE_HES_ADMITTED_PATIENTS, apc)
  expect_identical(shuffled$NHSE_HES_OUTPATIENTS, op)
  expect_setequal(onset_key(attr(shuffled, "onsets_not_written")), onset_key(not_written))
  # unwritten onsets come back in the order they were supplied
  expect_identical(onset_key(not_written), onset_key(onsets)[onset_key(onsets) %in% onset_key(not_written)])
  other <- react_hes(source, people, seed = 4, chunk_size = 1000L, onsets = onsets, codes = codes)
  expect_false(identical(other$NHSE_HES_ADMITTED_PATIENTS, apc))
  # keeping a few columns gives the same records
  kept <- react_hes(source, people, seed = 3, chunk_size = 1000L, onsets = onsets, codes = codes,
                    columns = c("EPIKEY", "ADMIDATE", "DIAG_4_CONCAT", "DISMETH", "APPTDATE", "DIAG_4_01"))
  expect_identical(kept$NHSE_HES_ADMITTED_PATIENTS, apc[names(kept$NHSE_HES_ADMITTED_PATIENTS)])
  expect_identical(kept$NHSE_HES_OUTPATIENTS, op[names(kept$NHSE_HES_OUTPATIENTS)])
  expect_identical(attr(kept, "onsets_not_written"), not_written)
})

test_that("a table that is not requested is reported, and codes without onsets vanish", {
  apc_only <- react_hes(source, people, tables = "apc", seed = 3, chunk_size = 1000L,
                        onsets = onsets, codes = codes, columns = "ADMIDATE")
  skipped <- attr(apc_only, "onsets_not_written")
  skipped <- skipped[skipped$reason == "table_not_requested", ]
  expect_gt(nrow(skipped), 400L)
  expect_true(all(skipped$source == "hes_op"))
  expect_true(all(onset_key(skipped) %in% onset_key(standing[standing$source == "hes_op", ])))

  cleared <- react_hes(source, people[1:600, ], seed = 3, codes = codes, columns = "DIAG_4_CONCAT")
  expect_null(attr(cleared, "onsets_not_written"))
  owned <- "(^|,)(I6|I21|F32|U09|Q|W19)"
  expect_false(any(grepl(owned, cleared$NHSE_HES_ADMITTED_PATIENTS$DIAG_4_CONCAT)))
  expect_false(any(grepl(owned, cleared$NHSE_HES_OUTPATIENTS$DIAG_4_CONCAT)))
  usual <- react_hes(source, people[1:600, ], seed = 3, columns = "DIAG_4_CONCAT")
  expect_true(any(grepl(owned, usual$NHSE_HES_ADMITTED_PATIENTS$DIAG_4_CONCAT)))
  # an episode that lost every code has the generator's "no diagnosis" code
  expect_gt(sum(cleared$NHSE_HES_ADMITTED_PATIENTS$DIAG_4_CONCAT == "R69X"),
            sum(usual$NHSE_HES_ADMITTED_PATIENTS$DIAG_4_CONCAT == "R69X"))
  # removing codes changes no other draw: the same episodes and appointments exist
  expect_identical(nrow(cleared$NHSE_HES_ADMITTED_PATIENTS), nrow(usual$NHSE_HES_ADMITTED_PATIENTS))
  expect_identical(nrow(cleared$NHSE_HES_OUTPATIENTS), nrow(usual$NHSE_HES_OUTPATIENTS))
})

test_that("planted records need no background activity", {
  quiet <- data.frame(SUBJECT_ID = 1:50, sex = "Female", age = 40:89, activity = 0)
  few <- data.frame(
    SUBJECT_ID = c(1, 1, 2, 3, 4), outcome_id = c("heart_attack", "depression", "heart_attack", "depression", "heart_attack"),
    onset_date = as.Date(c("2019-05-01", "2019-05-01", "2020-01-01", "2023-03-31", "2015-04-01")),
    source = c("hes_apc", "hes_apc", "hes_op", "hes_apc", "hes_op")
  )
  expect_identical(vapply(react_hes(source, quiet, seed = 1), nrow, integer(1), USE.NAMES = FALSE), c(0L, 0L))
  planted <- react_hes(source, quiet, seed = 1, onsets = few, codes = codes)
  a <- planted$NHSE_HES_ADMITTED_PATIENTS
  o <- planted$NHSE_HES_OUTPATIENTS
  expect_identical(nrow(attr(planted, "onsets_not_written")), 0L)
  expect_setequal(paste(a$SUBJECT_ID, as.Date(a$ADMIDATE)), c("1 2019-05-01", "3 2023-03-31"))
  expect_identical(paste(o$SUBJECT_ID, as.Date(o$APPTDATE), substr(o$DIAG_4_01, 1, 3)),
                   c("2 2020-01-01 I21", "4 2015-04-01 I21"))
  # two outcomes planted on one day share a spell: one episode each, both that day
  one <- a[a$SUBJECT_ID == 1, ]
  same_day <- one[one$EPISTART == one$ADMIDATE, ]
  expect_setequal(substr(same_day$DIAG_4_01[1:2], 1, 3), c("I21", "F32"))
  # an admission on the last day of coverage ends that day
  expect_true(all(as.Date(a$DISDATE[a$SUBJECT_ID == 3]) == as.Date("2023-03-31")))
  expect_true(all(o$FIRSTATT %in% c("1", "3")))
  expect_true(all(o$NODIAGS >= 1))
})

# Activity and death dates --------------------------------------------------------

test_that("activity raises the volume of contact in proportion", {
  busy <- data.frame(SUBJECT_ID = 1:6000, sex = c("Male", "Female"), age = rep(30:79, 120),
                     activity = rep(c(1, 1, 3), each = 100))
  # nobody dies, so the comparison is not cut short for the busier people
  busy$death_date <- as.Date("2100-01-01")
  records <- react_hes(source, busy, seed = 8, columns = c("ADMIDATE", "EPIORDER", "FIRSTATT"))
  a <- records$NHSE_HES_ADMITTED_PATIENTS
  o <- records$NHSE_HES_OUTPATIENTS
  rate <- function(ids) tapply(ids, busy$activity[match(ids, busy$SUBJECT_ID)], length) / c(4000, 2000)
  spells <- rate(a$SUBJECT_ID[a$EPIORDER == 1])
  appointments <- rate(o$SUBJECT_ID)
  expect_equal(unname(spells[["3"]] / spells[["1"]]), 3, tolerance = 0.1)
  expect_equal(unname(appointments[["3"]] / appointments[["1"]]), 3, tolerance = 0.1)
  expect_error(react_hes(source, data.frame(SUBJECT_ID = 1, sex = "F", age = 30, activity = -1)), "activity")
  expect_error(react_hes(source, data.frame(SUBJECT_ID = 1, sex = "F", age = 30, activity = "high")), "activity")
})

test_that("nothing is recorded after a death date", {
  mortal <- data.frame(SUBJECT_ID = 1:3000, sex = c("Female", "Male"), age = rep(60:89, 100))
  mortal$death_date <- as.Date(NA)
  mortal$death_date[1:1000] <- as.Date("2019-06-30") + rep(0:99, 10)
  mortal$death_date[1001:2000] <- as.Date("2100-01-01")
  records <- react_hes(source, mortal, seed = 2)
  a <- records$NHSE_HES_ADMITTED_PATIENTS
  o <- records$NHSE_HES_OUTPATIENTS
  death_a <- mortal$death_date[match(a$SUBJECT_ID, mortal$SUBJECT_ID)]
  death_o <- mortal$death_date[match(o$SUBJECT_ID, mortal$SUBJECT_ID)]
  expect_gt(sum(a$SUBJECT_ID <= 1000), 500L)
  expect_false(any(as.Date(a$ADMIDATE) > death_a, na.rm = TRUE))
  expect_false(any(as.Date(a$EPIEND) > death_a, na.rm = TRUE))
  expect_false(any(as.Date(a$DISDATE) > death_a, na.rm = TRUE))
  expect_false(any(as.Date(o$APPTDATE) > death_o, na.rm = TRUE))
  for (j in 1:24) {
    expect_false(any(as.Date(a[[sprintf("OPDATE_%02d", j)]]) > death_a, na.rm = TRUE))
  }
  # a stay in progress ends on the death date as an in-hospital death
  died <- a$DISMETH == "4"
  expect_gt(sum(died & a$SUBJECT_ID <= 1000), 0L)
  expect_true(all(as.Date(a$DISDATE[died & a$SUBJECT_ID <= 1000]) == death_a[died & a$SUBJECT_ID <= 1000]))
  expect_true(all(a$DISDEST[died] == "79" & a$SPELEND[died] == "Y"))
  expect_true(all(a$SPELDUR[died] == as.numeric(a$DISDATE[died] - a$ADMIDATE[died], units = "days")))
  # with a death date the generator draws no death of its own; without one it still does
  expect_identical(sum(died & a$SUBJECT_ID > 1000 & a$SUBJECT_ID <= 2000), 0L)
  expect_gt(sum(died & a$SUBJECT_ID > 2000), 0L)

  # an onset after the death date is not written, and is returned
  late <- data.frame(SUBJECT_ID = c(1, 2, 1500), outcome_id = "heart_attack",
                     onset_date = as.Date(c("2021-01-01", "2019-01-01", "2021-01-01")),
                     source = c("hes_apc", "hes_op", "hes_apc"))
  with_onsets <- react_hes(source, mortal, seed = 2, onsets = late, codes = codes,
                           columns = c("ADMIDATE", "APPTDATE", "DIAG_4_01"))
  missed <- attr(with_onsets, "onsets_not_written")
  expect_identical(missed$SUBJECT_ID, 1)
  expect_identical(missed$reason, "after_death")
  a <- with_onsets$NHSE_HES_ADMITTED_PATIENTS
  o <- with_onsets$NHSE_HES_OUTPATIENTS
  expect_identical(sum(a$SUBJECT_ID == 1 & as.Date(a$ADMIDATE) > mortal$death_date[1]), 0L)
  expect_true(any(o$SUBJECT_ID == 2 & as.Date(o$APPTDATE) == as.Date("2019-01-01") & grepl("^I21", o$DIAG_4_01)))
  expect_true(any(a$SUBJECT_ID == 1500 & as.Date(a$ADMIDATE) == as.Date("2021-01-01") & grepl("^I21", a$DIAG_4_01)))
})

# Inputs ----------------------------------------------------------------------------

test_that("code lists are read as prefixes in the reactAtlas layout", {
  read <- .hes_outcome_lists(codes)
  expect_setequal(paste(read$outcome_id, read$prefix),
                  c("stroke I63", "stroke I64", "any_stroke I6", "heart_attack I21", "depression F32",
                    "post_covid U099", "congenital Q", "fall W19"))
  long <- .hes_outcome_lists(data.frame(outcome_id = "x", coding_system = "icd10", code = c("m08.00", " i10 ")))
  expect_setequal(long$prefix, c("M080", "I10"))
  expect_error(.hes_outcome_lists(codes[codes$coding_system == "SNOMED", ]), "no ICD10 rows")
  expect_error(.hes_outcome_lists(codes["code"]), "missing column")
  # the generator's own "no diagnosis" code cannot be owned
  expect_warning(
    kept <- react_hes(source, people[1:30, ], seed = 1, columns = "DIAG_4_01",
                      codes = data.frame(outcome_id = "unknown", coding_system = "ICD10", code = "R69")),
    "R69X"
  )
  expect_true(any(kept$NHSE_HES_OUTPATIENTS$DIAG_4_01 == "R69X"))
})

test_that("unusable arguments are refused", {
  expect_error(react_hes(source, people, onsets = onsets), "needs `codes`")
  expect_error(react_hes(source, people, onsets = rbind(onsets, onsets), codes = codes), "at most one row")
  expect_error(react_hes(source, people, onsets = onsets["SUBJECT_ID"], codes = codes), "missing column")
  no_date <- onsets[1:3, ]
  no_date$onset_date[2] <- NA
  expect_error(react_hes(source, people, onsets = no_date, codes = codes), "every row")
  oracle <- structure(list(), class = c("react_oracle_source", "react_source"))
  expect_error(react_hes(oracle, people, codes = codes), "synthetic records only")
  # onsets with no source only lift the removal
  unsourced <- react_hes(source, people[1:200, ], seed = 3, codes = codes, columns = "DIAG_4_CONCAT",
                         onsets = onsets[onsets$SUBJECT_ID %in% people$SUBJECT_ID[1:200], c("SUBJECT_ID", "outcome_id", "onset_date")])
  # (an onset after a death in hospital can't be written, whatever its source)
  expect_true(all(attr(unsourced, "onsets_not_written")$reason == "after_death"))
  # character IDs in the onsets match numeric IDs in the people
  as_text <- onsets[onsets$SUBJECT_ID %in% people$SUBJECT_ID[1:200], ]
  with_numbers <- react_hes(source, people[1:200, ], seed = 3, onsets = as_text, codes = codes, columns = "DIAG_4_CONCAT")
  as_text$SUBJECT_ID <- as.character(as_text$SUBJECT_ID)
  with_text <- react_hes(source, people[1:200, ], seed = 3, onsets = as_text, codes = codes, columns = "DIAG_4_CONCAT")
  expect_identical(with_text$NHSE_HES_ADMITTED_PATIENTS, with_numbers$NHSE_HES_ADMITTED_PATIENTS)
})

# Scale -----------------------------------------------------------------------------

test_that("20,000 people with 100 owned outcomes run in reasonable time", {
  skip_on_cran()
  many <- 20000L
  crowd <- data.frame(SUBJECT_ID = 500000000 + seq_len(many), sex = rep(c("Male", "Female"), many / 2),
                      age = rep(18:90, length.out = many), stringsAsFactors = FALSE)
  # 100 invented outcomes of three three-character prefixes each
  universe <- sort(setdiff(unique(substr(.hes_profile()$diagnosis$codes, 1, 3)), "R69"))
  prefixes <- universe[seq(1, length(universe), length.out = 300)]
  crowd_codes <- data.frame(outcome_id = sprintf("outcome_%03d", rep(1:100, each = 3)),
                            coding_system = "ICD10", code = prefixes, stringsAsFactors = FALSE)
  # about 3% of people have each outcome
  cell <- seq(7, many * 100, by = 33)
  crowd_onsets <- data.frame(
    SUBJECT_ID = crowd$SUBJECT_ID[(cell - 1) %/% 100 + 1],
    outcome_id = sprintf("outcome_%03d", (cell - 1) %% 100 + 1),
    onset_date = as.Date("2015-04-01") + (cell * 13) %% 2900,
    source = c("gp", "gp", "hes_apc", "hes_op", "deaths", "hes_apc")[cell %% 6 + 1],
    stringsAsFactors = FALSE
  )
  elapsed <- system.time(
    big <- react_hes(source, crowd, seed = 9, onsets = crowd_onsets, codes = crowd_codes,
                     columns = c("EPIKEY", "ADMIDATE", "EPISTART", "EPIEND", "DISDATE", "EPIORDER", "ADMIMETH",
                                 "DISMETH", "DIAG_4_CONCAT", "OPERTN_4_CONCAT", "ATTENDKEY", "APPTDATE",
                                 "FIRSTATT", "TRETSPEF", "DIAG_4_01", "NODIAGS"))
  )[["elapsed"]]
  expect_lt(elapsed, 120)
  expect_gt(nrow(big$NHSE_HES_ADMITTED_PATIENTS), 60000L)
  expect_gt(nrow(big$NHSE_HES_OUTPATIENTS), 400000L)
  missed <- attr(big, "onsets_not_written")
  expect_true(all(missed$reason %in% c("after_death", "code_conflict")))
  expect_lt(nrow(missed), 0.02 * nrow(crowd_onsets))
  # spot check: no owned code before its onset among the admissions
  records <- long_codes(big$NHSE_HES_ADMITTED_PATIENTS, "ADMIDATE")
  owner <- crowd_codes$outcome_id[match(substr(records$code, 1, 3), crowd_codes$code)]
  owned <- !is.na(owner)
  onset <- crowd_onsets$onset_date[match(paste(records$id[owned], owner[owned]),
                                         paste(crowd_onsets$SUBJECT_ID, crowd_onsets$outcome_id))]
  expect_false(anyNA(onset))
  expect_true(all(records$day[owned] >= onset))
})
