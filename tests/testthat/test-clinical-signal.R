# Supplied anchors and onset dates, and planted signal, in the synthetic
# Clinical Study. The fixture is the invented candidate of
# test-clinical-synthetic.R; every score, loading and date here is invented.
fixture <- test_path("fixtures", "clinical-candidate")
profile <- react_clinical_profile(fixture)
source <- react_synthetic(n_per_round = c(REACT1_R08 = 400L, REACT2_S5_R05 = 300L), seed = 3L)
has_bundled <- nzchar(system.file("extdata", "clinical-profile.rds", package = "reactextract"))

# n invented adults, with reproducible covariates that don't touch the
# global random number state
invented_people <- function(n, seed = 42L) {
  .hes_with_seed(seed, data.frame(
    SUBJECT_ID = sprintf("SYN-SUBJECT-REACT1-R08-%07d", seq_len(n)),
    sex = sample(c("Male", "Female"), n, replace = TRUE),
    age = sample(18:85, n, replace = TRUE),
    stringsAsFactors = FALSE
  ))
}
invented_scores <- function(people, seed = 7L) {
  n <- nrow(people)
  .hes_with_seed(seed, {
    first <- stats::rnorm(n)
    # the second score is correlated 0.5 with the first
    second <- 0.5 * first + sqrt(0.75) * stats::rnorm(n)
    data.frame(SUBJECT_ID = people$SUBJECT_ID, first = first, second = second, stringsAsFactors = FALSE)
  })
}
# Spearman correlation of a table's column with a score of the row's person
score_rho <- function(data, column, scores, score, id = "subject_id") {
  s <- scores[[score]][match(as.numeric(data[[id]]), react_clinical_subject_id(scores$SUBJECT_ID))]
  value <- data[[column]]
  ok <- !is.na(value) & !is.na(s)
  stats::cor(value[ok], s[ok], method = "spearman")
}
# Spearman's rho of two normal scores whose Pearson correlation is r
spearman_of <- function(r) 6 / pi * asin(r / 2)
# within an absolute distance (expect_equal()'s tolerance is relative)
expect_near <- function(actual, expected, within) expect_lt(abs(actual - expected), within)
# a compact checksum of a nested list of tables: structure, names, classes
# and values (numbers to 7 significant digits)
signature <- function(x, path = "") {
  if (is.list(x) && !inherits(x, "POSIXct")) {
    return(unlist(lapply(seq_along(x), function(i) signature(x[[i]], paste0(path, "/", names(x)[[i]])))))
  }
  value <- if (is.numeric(x) || inherits(x, c("Date", "POSIXct"))) {
    formatC(as.numeric(x), digits = 7, format = "g")
  } else {
    as.character(x)
  }
  c(paste(path, class(x)[[1L]], length(x)), value)
}
checksum <- function(x) {
  file <- tempfile()
  on.exit(unlink(file))
  writeBin(charToRaw(enc2utf8(paste(signature(x), collapse = "\n"))), file)
  unname(tools::md5sum(file))
}

n <- 2000L
people <- invented_people(n)
scores <- invented_scores(people)
plain <- react_clinical(source, profile = profile, n = n, people = people)
plain_omics <- react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                                    progress = FALSE)

test_that("the subject ID accessor gives the tables' key", {
  expect_identical(react_clinical_subject_id(c("SYN-SUBJECT-REACT1-R01-0000002", "200000017")),
                   c(101000002, 200000017))
  expect_setequal(plain$registration_data$subject_id, react_clinical_subject_id(people$SUBJECT_ID))
  expect_error(react_clinical_subject_id("not an id"), "SUBJECT_ID")
})

test_that("everyone is a registrant when people holds exactly n adults", {
  expect_identical(nrow(plain$registration_data), n)
  expect_identical(sort(plain$registration_data$subject_id), sort(react_clinical_subject_id(people$SUBJECT_ID)))
  # children and people without a sex don't count
  extra <- rbind(people, data.frame(SUBJECT_ID = sprintf("SYN-SUBJECT-REACT1-R09-%07d", 1:3),
                                    sex = c("Male", NA, "Female"), age = c(12, 40, NA), stringsAsFactors = FALSE))
  with_extra <- react_clinical(source, "registration_data", profile = profile, n = n, people = extra)
  expect_setequal(with_extra$registration_data$subject_id, react_clinical_subject_id(people$SUBJECT_ID))
})

test_that("supplied anchors replace the drawn ones, person by person", {
  supplied <- people
  k <- seq_len(n)
  supplied$lc_group <- c("None", "Short", "Persistent", NA)[k %% 4L + 1L]
  supplied$route <- c("Swab", "Antibody", NA)[k %% 3L + 1L]
  supplied$study <- ifelse(k %% 5L == 0L, NA, "REACT-1")
  supplied$ethnicity_group <- c("Asian", NA)[k %% 2L + 1L]
  # the label react_hes() reads is left alone
  supplied$ethnicity <- "White"
  out <- react_clinical(source, profile = profile, n = n, people = supplied)
  reg <- out$registration_data
  at <- match(reg$subject_id, react_clinical_subject_id(supplied$SUBJECT_ID))
  base <- plain$registration_data[match(reg$subject_id, plain$registration_data$subject_id), ]
  columns <- c(lc_group = "lc_status", route = "route_reg", study = "study_src", ethnicity_group = "ethnic_grp")
  for (anchor in names(columns)) {
    given <- supplied[[anchor]][at]
    value <- reg[[columns[[anchor]]]]
    # an anchor column is missing at its released rate, so compare where it has a value
    expect_identical(value[!is.na(given) & !is.na(value)], given[!is.na(given) & !is.na(value)])
    expect_gt(sum(!is.na(given) & !is.na(value)), 500L)
    # people without a supplied value keep the draw they had
    expect_identical(value[is.na(given)], base[[columns[[anchor]]]][is.na(given)])
    expect_true(all(stats::na.omit(value) %in% .clinical_stratum_labels(profile, sub("_group$", "", anchor)) |
                      anchor == "lc_group"))
  }
  expect_true(all(stats::na.omit(reg$lc_status) %in% .clinical_stratum_labels(profile, "lc_group")))
  # sex and age group still come from the person
  expect_identical(reg$sex_reg, base$sex_reg)
  expect_identical(reg$age_band, base$age_band)
  # the anchor is the person's wherever it is mirrored
  survey <- out$health_survey$survey_t0
  expect_identical(survey$sex_reg, reg$sex_reg[match(survey$subject_id, reg$subject_id)])
  records <- out$react_records
  if ("lc_status" %in% names(records)) {
    expect_true(all(records$lc_status == reg$lc_status[match(records$subject_id, reg$subject_id)], na.rm = TRUE))
  }
  # omics use the same cohort and anchors
  omics <- react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = supplied,
                                progress = FALSE)
  expect_true(all(as.numeric(omics$panel$df_panel_a$subject_id) %in% reg$subject_id))
})

test_that("supplied anchors must be levels of the profile's anchors", {
  bad <- people
  bad$lc_group <- "Long COVID"
  expect_error(react_clinical(source, "registration_data", profile = profile, n = n, people = bad),
               "people\\$lc_group.*Long COVID.*Levels are: None, Short, Persistent")
  bad <- people
  bad$ethnicity_group <- "white"
  expect_error(react_clinical_omics(source, "panel", profile = profile, n = n, people = bad, progress = FALSE),
               "people\\$ethnicity_group.*Levels are: White, Asian, Other")
  bad <- people
  bad$onset_date <- "2020-10-01"
  expect_error(react_clinical(source, "registration_data", profile = profile, n = n, people = bad),
               "onset_date` must be a Date")
})

test_that("a supplied onset date is the person's onset date, and later dates follow it", {
  supplied <- people
  k <- seq_len(n)
  supplied$onset_date <- as.Date("2020-03-01") + (k * 37L) %% 600L
  supplied$onset_date[k %% 4L == 0L] <- NA
  out <- react_clinical(source, profile = profile, n = n, people = supplied)
  key <- react_clinical_subject_id(supplied$SUBJECT_ID)
  log <- out$infection_log
  given <- supplied$onset_date[match(log$subject_id, key)]
  has <- !is.na(given)
  # never missing, and its source is recorded
  expect_identical(log$onset_date[has], given[has])
  expect_false(anyNA(log$onset_source[has]))
  # people without one keep the dates they had
  base_log <- plain$infection_log[match(log$subject_id, plain$infection_log$subject_id), ]
  expect_identical(log$onset_date[!has], base_log$onset_date[!has])

  reg <- out$registration_data
  given_reg <- supplied$onset_date[match(reg$subject_id, key)]
  has_reg <- !is.na(given_reg)
  expect_true(all(reg$reg_date[has_reg] >= given_reg[has_reg]))
  base_reg <- plain$registration_data[match(reg$subject_id, plain$registration_data$subject_id), ]
  expect_identical(reg$reg_date[!has_reg], base_reg$reg_date[!has_reg])
  # registration falls in the months registration was released for where an
  # interval allows it: here for every onset at least 40 days before their end
  window <- .clinical_date_window(profile, .clinical_tables(profile), "registration_data:reg_date")
  reachable <- has_reg & given_reg >= window[[1L]] - 290 & given_reg <= window[[2L]] - 40
  expect_gt(sum(reachable), 100L)
  expect_true(all(reg$reg_date[reachable] >= window[[1L]] & reg$reg_date[reachable] <= window[[2L]]))

  t0 <- out$clinic_data$clinical_tests$tests_t0
  t1 <- out$clinic_data$clinical_tests$tests_t1
  has_t0 <- !is.na(supplied$onset_date[match(t0$subject_id, key)])
  registered <- reg$reg_date[match(t0$subject_id, reg$subject_id)]
  expect_true(all(t0$visit_date[has_t0] >= registered[has_t0]))
  # a date of the visit that no interval sets is never before registration
  expect_true(all(as.Date(t0$sample_time[has_t0]) >= registered[has_t0], na.rm = TRUE))
  has_t1 <- !is.na(supplied$onset_date[match(t1$subject_id, key)])
  expect_true(all(t1$visit_date[has_t1] >= t0$visit_date[match(t1$subject_id, t0$subject_id)][has_t1]))
  # values that aren't dates are untouched
  expect_identical(t0$sys_bp, plain$clinic_data$clinical_tests$tests_t0$sys_bp)
  expect_identical(reg$lc_status, plain$registration_data$lc_status)
})

test_that("a supplied onset date also applies to people who didn't register", {
  supplied <- invented_people(600L)
  supplied$onset_date <- as.Date("2020-06-01") + seq_len(600L) %% 300L
  out <- react_clinical(source, c("registration_data", "infection_log"), profile = profile, n = 200L,
                        people = supplied)
  log <- out$infection_log
  expect_identical(nrow(log), 600L)
  expect_identical(log$onset_date,
                   supplied$onset_date[match(log$subject_id, react_clinical_subject_id(supplied$SUBJECT_ID))])
  expect_identical(nrow(out$registration_data), 200L)
})

test_that("a column that records an anchor agrees with it", {
  rows <- data.frame(
    column = "gender",
    stratum_var = c("all", "all", "all", "sex", "sex", "age_group", "age_group", "age_group"),
    stratum = c("all", "all", "all", "Female", "Male", "18-34", "18-34", "35-54"),
    level = c("Female", "Male", "Other", "Female", "Male", "Female", "Male", "Female"),
    level_order = c(1, 2, 3, 1, 2, 1, 2, 1),
    n_rows = c(600, 390, 10, 600, 390, 200, 150, 400),
    stringsAsFactors = FALSE
  )
  strata <- list(sex = rep(c("Female", "Male"), each = 2000L),
                 age_group = rep(c("18-34", "35-54"), 2000L))
  u <- .hes_with_seed(5L, stats::runif(4000L))
  drawn <- .clinical_draw_levels(rows, strata, u)
  # nobody of one sex has the other's label, whatever the other anchors say;
  # a level that is no anchor label (a suppressed cell) keeps its overall share
  expect_false(any(drawn[strata$sex == "Female"] == "Male"))
  expect_false(any(drawn[strata$sex == "Male"] == "Female"))
  expect_gt(sum(drawn == "Other"), 10L)
  expect_lt(mean(drawn == "Other"), 0.03)

  # a column with an off-diagonal cell isn't a mirror: its blank cells keep
  # the level's overall share, as before
  open <- rbind(rows, data.frame(column = "gender", stratum_var = "sex", stratum = "Female", level = "Other",
                                 level_order = 3, n_rows = 10, stringsAsFactors = FALSE))
  expect_false(any(.clinical_mirror_zeros(matrix(c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE), 2L,
                                                dimnames = list(c("Female", "Male"),
                                                                c("Female", "Male", "Other"))))))
  drawn_open <- .clinical_draw_levels(open, strata, u)
  expect_gt(mean(drawn_open[strata$sex == "Female"] == "Male"), 0.2)
  mirror <- .clinical_mirror_zeros(matrix(c(TRUE, FALSE, FALSE, TRUE, FALSE, FALSE), 2L,
                                          dimnames = list(c("Female", "Male"), c("Female", "Male", "Other"))))
  expect_identical(unname(mirror), matrix(c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE), 2L))
  # one anchor level alone, or labels that aren't levels, is no mirror
  expect_false(any(.clinical_mirror_zeros(matrix(c(TRUE, FALSE), 1L, dimnames = list("Female", c("Female", "Male"))))))
  expect_false(any(.clinical_mirror_zeros(matrix(c(TRUE, FALSE, FALSE, TRUE), 2L,
                                                dimnames = list(c("GE", "LC"), c("Yes", "No"))))))
})

test_that("a planted signal reaches every table of an omics measurement group", {
  loadings <- data.frame(table = "panel", feature = c("f1", "f3"), score = c("first", "second"),
                         loading = c(0.6, -0.4), stringsAsFactors = FALSE)
  signal <- list(scores = scores, loadings = loadings)
  out <- react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                              progress = FALSE, signal = signal)
  wide <- out$panel$df_panel_a
  wide0 <- plain_omics$panel$df_panel_a
  # same samples, and unloaded features are untouched
  expect_identical(wide[setdiff(names(wide), c("f1", "f3"))], wide0[setdiff(names(wide0), c("f1", "f3"))])
  expect_false(identical(wide$f1, wide0$f1))

  first_visit <- !duplicated(wide$subject_id)
  expect_gt(sum(first_visit), 800L)
  expect_near(score_rho(wide[first_visit, ], "f1", scores, "first"), spearman_of(0.6), 0.07)
  expect_near(score_rho(wide[first_visit, ], "f3", scores, "second"), spearman_of(-0.4), 0.07)
  # an unloaded feature follows no score
  expect_lt(abs(score_rho(wide[first_visit, ], "f2", scores, "first")), 0.08)
  expect_lt(abs(score_rho(wide0[first_visit, ], "f1", scores, "first")), 0.08)
  # the same scores apply at the second visit
  expect_gt(score_rho(wide[!first_visit, ], "f1", scores, "first"), 0.35)

  # long and stacked tables hold the same values under their own feature names
  lookup <- out$panel$names_lookup
  long_name <- lookup$common_name[lookup$native_name == "f1"]
  long <- out$panel$df_panel_long
  long <- long[long$protein == long_name & !duplicated(paste(long$protein, long$subject_id)), ]
  expect_near(score_rho(long, "value", scores, "first"), spearman_of(0.6), 0.07)
  expect_near(score_rho(long, "value_norm", scores, "first"), spearman_of(0.6), 0.07)
  stack <- out$panel$df_stack
  stack <- stack[stack$protein == long_name & !duplicated(paste(stack$protein, stack$subject_id)), ]
  expect_near(score_rho(stack, "value", scores, "first"), spearman_of(0.6), 0.07)
  # a feature can be named as any of its tables names it
  renamed <- loadings
  renamed$feature[[1L]] <- long_name
  expect_identical(react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                                        progress = FALSE, signal = list(scores = scores, loadings = renamed)),
                   out)

  # the released distribution of a loaded feature is unchanged
  probs <- c(0.05, 0.25, 0.5, 0.75, 0.95)
  spread <- diff(stats::quantile(wide0$f1, c(0.05, 0.95), na.rm = TRUE))
  expect_lt(max(abs(stats::quantile(wide$f1, probs, na.rm = TRUE) - stats::quantile(wide0$f1, probs, na.rm = TRUE))),
            0.08 * spread)
  expect_identical(is.na(wide$f1), is.na(wide0$f1))

  # the visit correlation of a loaded feature stays about as it was
  visit_rho <- function(data) {
    both <- merge(data[!duplicated(data$subject_id), c("subject_id", "f1")],
                  data[duplicated(data$subject_id), c("subject_id", "f1")], by = "subject_id")
    stats::cor(both[[2L]], both[[3L]], method = "spearman", use = "complete.obs")
  }
  expect_equal(visit_rho(wide), visit_rho(wide0), tolerance = 0.12)
})

test_that("correlated scores are allowed for, so a loaded feature keeps unit variance", {
  # f1 loads on both scores, whose correlation is 0.5: the normal score's
  # variance before rescaling is 1 - 0.34 + 0.25 + 0.09 + 2 * 0.5 * 0.3 * 0.5
  loadings <- data.frame(table = "panel", feature = "f1", score = c("first", "second"), loading = c(0.5, 0.3),
                         stringsAsFactors = FALSE)
  out <- react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                              progress = FALSE, signal = list(scores = scores, loadings = loadings))
  wide <- out$panel$df_panel_a
  first_visit <- !duplicated(wide$subject_id)
  total <- sqrt(1 - 0.34 + 0.25 + 0.09 + 2 * 0.5 * 0.3 * 0.5)
  expect_near(score_rho(wide[first_visit, ], "f1", scores, "first"), spearman_of((0.5 + 0.3 * 0.5) / total), 0.07)
  expect_near(score_rho(wide[first_visit, ], "f1", scores, "second"), spearman_of((0.3 + 0.5 * 0.5) / total), 0.07)
  wide0 <- plain_omics$panel$df_panel_a
  probs <- c(0.05, 0.25, 0.5, 0.75, 0.95)
  spread <- diff(stats::quantile(wide0$f1, c(0.05, 0.95), na.rm = TRUE))
  expect_lt(max(abs(stats::quantile(wide$f1, probs, na.rm = TRUE) - stats::quantile(wide0$f1, probs, na.rm = TRUE))),
            0.08 * spread)
})

test_that("a planted signal reaches clinic columns at both visits", {
  loadings <- data.frame(
    table = c("clinic_data/clinical_tests/tests_t0", "clinic_data/clinical_tests/tests_t1",
              "clinic_data/clinical_tests/tests_t0", "panel"),
    feature = c("sys_bp", "sys_bp", "o2_sat", "f1"),
    score = c("first", "first", "second", "first"),
    loading = c(0.5, 0.5, -0.4, 0.6), stringsAsFactors = FALSE
  )
  signal <- list(scores = scores, loadings = loadings)
  # rows for omics tables are ignored here, so one signal serves both functions
  out <- react_clinical(source, profile = profile, n = n, people = people, signal = signal)
  t0 <- out$clinic_data$clinical_tests$tests_t0
  t1 <- out$clinic_data$clinical_tests$tests_t1
  base0 <- plain$clinic_data$clinical_tests$tests_t0
  base1 <- plain$clinic_data$clinical_tests$tests_t1
  expect_gt(nrow(t0), 1200L)
  expect_near(score_rho(t0, "sys_bp", scores, "first"), spearman_of(0.5), 0.07)
  expect_near(score_rho(t1, "sys_bp", scores, "first"), spearman_of(0.5), 0.15)
  # a coded column drawn from levels follows its score too
  expect_lt(score_rho(t0, "o2_sat", scores, "second"), -0.2)
  expect_lt(abs(score_rho(t0, "dia_bp", scores, "first")), 0.08)
  expect_lt(abs(score_rho(base0, "sys_bp", scores, "first")), 0.08)
  # other columns and other tables are untouched
  expect_identical(t0[setdiff(names(t0), c("sys_bp", "o2_sat"))], base0[setdiff(names(base0), c("sys_bp", "o2_sat"))])
  expect_identical(t1[setdiff(names(t1), "sys_bp")], base1[setdiff(names(base1), "sys_bp")])
  expect_identical(out$registration_data, plain$registration_data)
  expect_identical(out$health_survey, plain$health_survey)
  # the released distribution is unchanged: the same values at other people
  expect_equal(sort(t0$sys_bp), sort(base0$sys_bp), tolerance = 0.02)
  expect_equal(as.vector(table(t0$o2_sat)), as.vector(table(base0$o2_sat)), tolerance = 0.15)
  expect_identical(is.na(t0$sys_bp), is.na(base0$sys_bp))
  # and the visit correlation stays about as released (0.8)
  both <- merge(t0[c("subject_id", "sys_bp")], t1[c("subject_id", "sys_bp")], by = "subject_id")
  expect_gt(stats::cor(both[[2L]], both[[3L]], method = "spearman", use = "complete.obs"), 0.65)
})

test_that("scores can be keyed by clinical subject_id, and absent people count as zero", {
  loadings <- data.frame(table = "panel", feature = "f1", score = "first", loading = 0.6, stringsAsFactors = FALSE)
  by_name <- react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                                  progress = FALSE, signal = list(scores = scores, loadings = loadings))
  numbered <- scores
  numbered$SUBJECT_ID <- react_clinical_subject_id(scores$SUBJECT_ID)
  expect_identical(react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                                        progress = FALSE, signal = list(scores = numbered, loadings = loadings)),
                   by_name)
  # a missing score and a missing row are the same as a score of zero
  half <- scores
  half$first[seq(1L, n, by = 2L)] <- NA
  zeroed <- scores
  zeroed$first[seq(1L, n, by = 2L)] <- 0
  dropped <- scores[-seq(1L, n, by = 2L), ]
  run <- function(s) {
    react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                         progress = FALSE, signal = list(scores = s, loadings = loadings))
  }
  expect_identical(run(half), run(zeroed))
  expect_identical(run(dropped), run(zeroed))
  strangers <- scores
  strangers$SUBJECT_ID <- sprintf("SYN-SUBJECT-REACT1-R09-%07d", seq_len(n))
  expect_error(run(strangers), "None of `signal\\$scores\\$SUBJECT_ID`")
})

test_that("a signal is checked before anything is generated", {
  loadings <- data.frame(table = "panel", feature = "f1", score = "first", loading = 0.6, stringsAsFactors = FALSE)
  run <- function(loadings, scores. = scores) {
    react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people, progress = FALSE,
                         signal = list(scores = scores., loadings = loadings))
  }
  expect_error(run(transform(loadings, loading = 1)), "sum to less than 1")
  expect_error(run(rbind(loadings, transform(loadings, score = "second", loading = 0.85))), "sum to less than 1.*f1")
  expect_error(run(transform(loadings, table = "panel_b")), "Unknown table.*panel_b.*Tables are: panel, ")
  expect_error(run(transform(loadings, feature = "zz9")), "Unknown feature.*zz9.*such as: f1")
  expect_error(run(transform(loadings, score = "third")), "Unknown score.*third.*first, second")
  expect_error(run(rbind(loadings, loadings)), "more than once")
  # the same feature under two of its names is one feature
  expect_error(run(rbind(loadings, transform(loadings, feature = "P6"))), "more than once")
  expect_error(run(transform(loadings, loading = NA_real_)), "no missing values")
  expect_error(run(loadings[c("table", "feature", "score")]), "table, feature, score and loading")
  expect_error(run(loadings, scores[c("first", "second")]), "SUBJECT_ID")
  expect_error(run(loadings, rbind(scores, scores[1L, ])), "one row per SUBJECT_ID")
  expect_error(react_clinical(source, profile = profile, n = n, people = people, signal = scores),
               "list with `scores` and `loadings`")
  # the wrangled function checks omics rows too, and the other way round
  expect_error(react_clinical(source, "registration_data", profile = profile, n = n, people = people,
                              signal = list(scores = scores, loadings = transform(loadings, feature = "zz9"))),
               "Unknown feature")
  real <- react_wrangled(plain)
  expect_error(react_clinical(real, signal = list(scores = scores, loadings = loadings)), "synthetic sources only")
})

test_that("the targets list what a signal can load on", {
  targets <- react_clinical_signal_targets(profile)
  expect_named(targets, c("table", "feature", "kind"))
  expect_setequal(targets$feature[targets$table == "panel"], c(paste0("f", 1:6), paste0("P", 1:6)))
  expect_true(all(targets$kind[targets$table == "panel"] == "omics"))
  expect_setequal(targets$feature[targets$table == "clinic_data/clinical_tests/tests_t1"], c("sys_bp", "dia_bp"))
  # identifiers, anchors, dates and text can't be loaded, nor can unlinked samples
  expect_false(any(c("subject_id", "sex_reg", "visit_date", "grip_hand") %in% targets$feature))
  expect_false(any(grepl("rnaseq|outsiders", targets$table)))
})

test_that("without a signal or supplied columns, output is what it was before these options existed", {
  # checksums of what the package gave before the options were added (commit
  # 607dedd, on Apple-silicon macOS) for this file's invented people. The
  # people are supplied, so the checksums don't move when the synthetic survey
  # generator changes. x86-64 Linux rounds a few floating-point results
  # differently, so `plain` has a second checksum there, recorded on CI.
  expect_true(checksum(plain) %in% c("bd29387d35ec562b0e577be19e1371b4", "d48165cf65b591418d49398bf6a2c681"))
  all_omics <- react_clinical_omics(source, profile = profile, n = n, people = people, progress = FALSE)
  expect_identical(checksum(all_omics), "8c73185978c412366c72247e9178775d")
  expect_identical(all_omics$panel, plain_omics$panel)
  # an empty signal, and a signal for other tables, change nothing
  none <- list(scores = scores, loadings = data.frame(table = character(), feature = character(),
                                                      score = character(), loading = numeric()))
  expect_identical(react_clinical(source, profile = profile, n = n, people = people, signal = none), plain)
  expect_identical(react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                                        progress = FALSE, signal = none), plain_omics)
  other <- list(scores = scores, loadings = data.frame(table = "clinic_data/clinical_tests/tests_t0",
                                                       feature = "sys_bp", score = "first", loading = 0.5))
  expect_identical(react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = people,
                                        progress = FALSE, signal = other), plain_omics)
  # supplied columns that are all missing change nothing either
  blank <- people
  blank$lc_group <- NA_character_
  blank$route <- NA_character_
  blank$onset_date <- as.Date(NA)
  expect_identical(react_clinical(source, profile = profile, n = n, people = blank), plain)
})

test_that("a signal is deterministic and leaves the random number state alone", {
  loadings <- data.frame(
    table = c("clinic_data/clinical_tests/tests_t0", "panel"), feature = c("sys_bp", "f1"),
    score = "first", loading = 0.5, stringsAsFactors = FALSE
  )
  signal <- list(scores = scores, loadings = loadings)
  supplied <- people
  supplied$lc_group <- c("None", "Short", "Persistent")[seq_len(n) %% 3L + 1L]
  supplied$onset_date <- as.Date("2020-05-01") + seq_len(n) %% 400L
  set.seed(99L)
  expected <- stats::runif(1L)
  set.seed(99L)
  first <- react_clinical(source, profile = profile, n = n, people = supplied, signal = signal)
  first_omics <- react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = supplied,
                                      progress = FALSE, signal = signal)
  expect_identical(stats::runif(1L), expected)
  expect_identical(react_clinical(source, profile = profile, n = n, people = supplied, signal = signal), first)
  expect_identical(react_clinical_omics(source, sources = "panel", profile = profile, n = n, people = supplied,
                                        progress = FALSE, signal = signal), first_omics)
  # whichever tables are requested, and whatever the order of the rows given
  alone <- react_clinical(source, "clinic_data/clinical_tests/tests_t1", profile = profile, n = n,
                          people = supplied[rev(seq_len(n)), ],
                          signal = list(scores = scores[rev(seq_len(n)), ], loadings = loadings[2:1, ]))
  expect_identical(alone$clinic_data$clinical_tests$tests_t1, first$clinic_data$clinical_tests$tests_t1)
  # a different seed gives different values
  other <- react_clinical(source, "clinic_data/clinical_tests/tests_t0", profile = profile, n = n,
                          people = supplied, signal = signal, seed = 8L)
  expect_false(identical(other$clinic_data$clinical_tests$tests_t0$sys_bp,
                         first$clinic_data$clinical_tests$tests_t0$sys_bp))
})

test_that("the bundled profile takes supplied anchors, onset dates and a signal", {
  skip_if(!has_bundled, "No bundled clinical profile")
  bundled <- react_clinical_profile("")
  m <- 3000L
  cohort <- invented_people(m, seed = 11L)
  k <- seq_len(m)
  cohort$lc_group <- c("Asymptomatic", "Long COVID", "Non-persistent symptoms", NA)[k %% 4L + 1L]
  cohort$route <- c("GE", "LC")[k %% 2L + 1L]
  cohort$study <- c("REACT-1", "REACT-2", NA)[k %% 3L + 1L]
  cohort$ethnicity_group <- c("asian", "white", NA)[k %% 3L + 1L]
  cohort$onset_date <- as.Date("2020-02-01") + (k * 53L) %% 750L
  cohort$onset_date[k %% 5L == 0L] <- NA
  cohort_scores <- invented_scores(cohort, seed = 12L)
  loadings <- data.frame(
    table = c("proteomics/LCMS", "proteomics/LCMS", "proteomics/Olink", "proteomics/Alamar",
              "metabolomics_rpos", "lipids", "clinic_data/assay/assay_t0", "clinic_data/assay/assay_t1",
              "clinic_data/clinical_tests/clinical_tests_t0"),
    feature = c("crp", "apob", "il6", "gfap", "5", "BSL_11_HETE", "hba1c", "hba1c", "mean_systolic_bp"),
    score = c("first", "second", "first", "first", "second", "first", "second", "second", "second"),
    loading = c(0.5, 0.4, 0.4, -0.4, 0.4, 0.4, 0.5, 0.5, 0.3), stringsAsFactors = FALSE
  )
  signal <- list(scores = cohort_scores, loadings = loadings)
  src <- react_synthetic(n_per_round = 10L, seed = 11L)
  wanted <- c("registration_data", "clinic_data", "infection_dates", "nhs_record_age_gender_ethnicity")
  out <- react_clinical(src, wanted, profile = bundled, n = m, people = cohort, signal = signal)
  base <- react_clinical(src, wanted, profile = bundled, n = m, people = cohort)
  key <- react_clinical_subject_id(cohort$SUBJECT_ID)

  # everyone registers, with the anchors given
  reg <- out$registration_data
  person <- cohort[match(reg$subject_id, key), ]
  expect_identical(nrow(reg), m)
  expect_setequal(reg$subject_id, key)
  given <- !is.na(person$lc_group)
  expect_identical(reg$lc_categorical[given], person$lc_group[given])
  expect_identical(reg$registered_under, person$route)
  expect_setequal(unique(reg$lc_categorical[!given]), c("Asymptomatic", "Long COVID", "Non-persistent symptoms"))

  # gender agrees with the person's sex, here and in the NHS record table
  expect_identical(reg$gender, person$sex)
  expect_true(all(reg$gender_group == person$sex | !reg$gender_group %in% c("Female", "Male")))
  expect_gt(mean(reg$gender_group == person$sex), 0.98)

  # the supplied date is the onset date and the infection date wherever they are recorded
  has <- !is.na(person$onset_date)
  expect_identical(reg$onset_date_harmonised[has], person$onset_date[has])
  expect_false(anyNA(reg$onset_date_source[has]))
  for (column in c("symptom_onset", "onset_date_combined", "onset_date_combined_clean",
                   "onset_date_harmonised_raw", "react_infection_date", "react_infection_date_raw")) {
    expect_true(all(reg[[column]][has] == person$onset_date[has], na.rm = TRUE), info = column)
  }
  expect_true(all(reg$registration_date[has] >= person$onset_date[has]))
  days <- reg$days_since_symptom_onset
  expect_true(all(days[has] == as.numeric(reg$registration_date - person$onset_date)[has], na.rm = TRUE))
  infection <- out$infection_dates
  infected <- cohort$onset_date[match(infection$subject_id, key)]
  expect_identical(infection$onset_date_harmonised[!is.na(infected)], infected[!is.na(infected)])
  expect_true(all(infection$react_infection_date == infected, na.rm = TRUE))
  # visits come after registration, in order
  t0 <- out$clinic_data$clinical_tests$clinical_tests_t0
  t1 <- out$clinic_data$clinical_tests$clinical_tests_t1
  a0 <- out$clinic_data$assay$assay_t0
  has0 <- !is.na(cohort$onset_date[match(t0$subject_id, key)])
  expect_true(all(t0$clinic_date[has0] >= reg$registration_date[match(t0$subject_id, reg$subject_id)][has0]))
  has1 <- !is.na(cohort$onset_date[match(t1$subject_id, key)])
  expect_true(all(t1$clinic_date[has1] >= t0$clinic_date[match(t1$subject_id, t0$subject_id)][has1]))
  hasa <- !is.na(cohort$onset_date[match(a0$subject_id, key)])
  expect_true(all(as.Date(a0$sample_collected)[hasa] >=
                    reg$registration_date[match(a0$subject_id, reg$subject_id)][hasa], na.rm = TRUE))

  # clinic columns: missing codes are negative, so keep measured values
  measured <- function(data, column) data[!is.na(data[[column]]) & data[[column]] >= 0, ]
  expect_near(score_rho(measured(a0, "hba1c"), "hba1c", cohort_scores, "second"), spearman_of(0.5), 0.07)
  expect_near(score_rho(measured(out$clinic_data$assay$assay_t1, "hba1c"), "hba1c", cohort_scores, "second"), spearman_of(0.5), 0.15)
  expect_near(score_rho(measured(t0, "mean_systolic_bp"), "mean_systolic_bp", cohort_scores, "second"), spearman_of(0.3), 0.07)
  expect_lt(abs(score_rho(measured(a0, "cholesterol"), "cholesterol", cohort_scores, "second")), 0.07)
  base_a0 <- base$clinic_data$assay$assay_t0
  expect_identical(a0[setdiff(names(a0), "hba1c")], base_a0[setdiff(names(base_a0), "hba1c")])
  probs <- c(0.01, 0.1, 0.25, 0.5, 0.75, 0.9, 0.99)
  expect_equal(unname(stats::quantile(measured(a0, "hba1c")$hba1c, probs)),
               unname(stats::quantile(measured(base_a0, "hba1c")$hba1c, probs)), tolerance = 0.03)

  # omics: wide, long and stacked LC-MS tables, the other platforms, and a metabolomics table
  platforms <- c("proteomics", "metabolomics_rpos", "lipids")
  omics <- react_clinical_omics(src, platforms, profile = bundled, n = m, people = cohort, progress = FALSE,
                                signal = signal)
  omics0 <- react_clinical_omics(src, platforms, profile = bundled, n = m, people = cohort, progress = FALSE)
  wide <- omics$proteomics$df_lcms
  wide0 <- omics0$proteomics$df_lcms
  first_visit <- wide$timepoint == "First visit"
  expect_gt(sum(first_visit), 2000L)
  expect_near(score_rho(wide[first_visit, ], "crp", cohort_scores, "first"), spearman_of(0.5), 0.06)
  expect_near(score_rho(wide[first_visit, ], "apob", cohort_scores, "second"), spearman_of(0.4), 0.06)
  # crp loads only on the first score, which is correlated 0.5 with the second
  expect_near(score_rho(wide[first_visit, ], "crp", cohort_scores, "second"), spearman_of(0.25), 0.06)
  expect_lt(abs(score_rho(wide[first_visit, ], "alb", cohort_scores, "first")), 0.06)
  expect_gt(score_rho(wide[!first_visit, ], "crp", cohort_scores, "first"), 0.3)
  expect_identical(wide[setdiff(names(wide), c("crp", "apob"))], wide0[setdiff(names(wide0), c("crp", "apob"))])
  expect_equal(unname(stats::quantile(wide$crp, probs)), unname(stats::quantile(wide0$crp, probs)), tolerance = 0.02)

  long <- omics$proteomics$df_lcms_long
  long <- long[long$protein_cleaned == "crp" & long$timepoint == "First visit", ]
  expect_identical(nrow(long), sum(first_visit))
  expect_near(score_rho(long, "value", cohort_scores, "first"), spearman_of(0.5), 0.06)
  expect_near(score_rho(long, "value_normalised", cohort_scores, "first"), spearman_of(0.5), 0.06)
  stacked <- omics$proteomics$df_allplats
  in_stack <- function(platform, protein) {
    stacked[stacked$platform == platform & stacked$protein_cleaned == protein & stacked$timepoint == "First visit", ]
  }
  expect_near(score_rho(in_stack("LCMS", "crp"), "value", cohort_scores, "first"), spearman_of(0.5), 0.06)
  expect_near(score_rho(in_stack("Olink", "il6"), "value", cohort_scores, "first"), spearman_of(0.4), 0.15)
  expect_near(score_rho(in_stack("Alamar", "gfap"), "value", cohort_scores, "first"), spearman_of(-0.4), 0.12)
  # a protein measured on two platforms is loaded only where it was named
  expect_lt(abs(score_rho(in_stack("Alamar", "il6"), "value", cohort_scores, "first")), 0.12)

  rpos <- omics$metabolomics_rpos
  rpos_first <- !duplicated(rpos[["Subject ID"]])
  expect_near(score_rho(rpos[rpos_first, ], "5", cohort_scores, "second", id = "Subject ID"), spearman_of(0.4), 0.06)
  expect_lt(abs(score_rho(rpos[rpos_first, ], "6", cohort_scores, "second", id = "Subject ID")), 0.06)
  expect_identical(rpos[setdiff(names(rpos), "5")],
                   omics0$metabolomics_rpos[setdiff(names(omics0$metabolomics_rpos), "5")])
  lipids <- omics$lipids
  expect_gt(score_rho(lipids[lipids$timepoint == "t0", ], "BSL_11_HETE", cohort_scores, "first"), 0.2)

  # the targets name every group and table used above
  targets <- react_clinical_signal_targets(bundled)
  expect_true(all(c("proteomics/LCMS", "proteomics/Olink", "proteomics/Alamar", "metabolomics_rpos",
                    "metabolomics_rneg", "lipids", "clinic_data/assay/assay_t0") %in% targets$table))
  expect_true(all(paste(loadings$table, loadings$feature) %in% paste(targets$table, targets$feature)))
})

test_that("registration follows a supplied survey date", {
  skip_if(!has_bundled, "No bundled clinical profile")
  bundled <- react_clinical_profile("")
  m <- 2000L
  cohort <- invented_people(m, seed = 13L)
  k <- seq_len(m)
  cohort$onset_date <- as.Date("2020-03-01") + (k * 53L) %% 330L
  src <- react_synthetic(n_per_round = 10L, seed = 11L)
  wanted <- c("registration_data", "clinic_data/clinical_tests")
  before <- react_clinical(src, wanted, profile = bundled, n = m, people = cohort)
  cohort$survey_date <- as.Date("2020-06-20") + (k * 31L) %% 400L
  cohort$survey_date[k %% 7L == 0L] <- NA
  after <- react_clinical(src, wanted, profile = bundled, n = m, people = cohort)
  reg <- after$registration_data
  survey <- cohort$survey_date[match(reg$subject_id, react_clinical_subject_id(cohort$SUBJECT_ID))]
  has <- !is.na(survey)
  expect_true(all(reg$registration_date[has] > survey[has]))
  # inside the released registration period, and unchanged where no survey
  # date was given or the survey came before that period
  expect_true(all(format(reg$registration_date, "%Y") == "2021"))
  same <- !has | survey < as.Date("2021-01-01")
  expect_identical(reg$registration_date[same], before$registration_data$registration_date[same])
  visit <- after$clinic_data$clinical_tests$clinical_tests_t0
  registered <- reg$registration_date[match(visit$subject_id, reg$subject_id)]
  expect_true(all(visit$clinic_date >= registered, na.rm = TRUE))
  cohort$survey_date <- as.character(cohort$survey_date)
  expect_error(react_clinical(src, wanted, profile = bundled, n = m, people = cohort), "survey_date` must be a Date")
})

test_that("lipids add up, and height and dominant hand stay the same between visits", {
  skip_if(!has_bundled, "No bundled clinical profile")
  bundled <- react_clinical_profile("")
  src <- react_synthetic(n_per_round = 10L, seed = 11L)
  out <- react_clinical(src, "clinic_data", profile = bundled, n = 4000L, people = invented_people(4000L, seed = 14L))
  for (visit in c("assay_t0", "assay_t1")) {
    d <- out$clinic_data$assay[[visit]]
    expect_true(all(d$hdl + d$ldl <= d$cholesterol + 1e-8, na.rm = TRUE), label = visit)
    # LDL keeps its place: strongly related to total cholesterol, not to HDL
    expect_gt(stats::cor(d$ldl, d$cholesterol, use = "complete.obs", method = "spearman"), 0.8)
    expect_lt(abs(stats::cor(d$ldl, d$hdl, use = "complete.obs", method = "spearman")), 0.2)
  }
  released <- unlist(bundled$numeric[bundled$numeric$table == "clinic_data/assay/assay_t0" &
                                       bundled$numeric$column == "ldl" & bundled$numeric$stratum_var == "all",
                                     .clinical_quantile_columns])
  made <- stats::quantile(out$clinic_data$assay$assay_t0$ldl, .clinical_quantile_probs, na.rm = TRUE)
  expect_lt(max(abs(made - released)), 0.3)
  tests <- out$clinic_data$clinical_tests
  both <- merge(tests$clinical_tests_t0, tests$clinical_tests_t1, by = "subject_id")
  expect_gt(nrow(both), 100L)
  expect_lt(max(abs(both$height_cm.x - both$height_cm.y), na.rm = TRUE), 3)
  hands <- !is.na(both$grip_dominant_hand.x) & !is.na(both$grip_dominant_hand.y)
  expect_identical(both$grip_dominant_hand.x[hands], both$grip_dominant_hand.y[hands])
  # a table without lipids is left alone, and a missing one is allowed for
  expect_identical(.clinical_calculated_ldl(data.frame(hdl = 1)), data.frame(hdl = 1))
  some <- data.frame(cholesterol = c(5, 4, NA), hdl = c(1, 2.5, 1), ldl = c(3, 3.5, 2), triglycerides = c(1, NA, 1))
  fixed <- .clinical_calculated_ldl(some)
  expect_true(all(fixed$hdl + fixed$ldl <= fixed$cholesterol, na.rm = TRUE))
  expect_identical(fixed$ldl[3], 2)
})
