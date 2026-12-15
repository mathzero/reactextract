# The fixture is an invented candidate in the inventory kit's layout; see
# fixtures/make-clinical-candidate.R
fixture <- test_path("fixtures", "clinical-candidate")
profile <- react_clinical_profile(fixture)
source <- react_synthetic(n_per_round = c(REACT1_R08 = 400L, REACT2_S5_R05 = 300L), seed = 3L)
gelc <- react_clinical(source, profile = profile)
reg <- gelc$registration_data
t0 <- gelc$clinic_data$clinical_tests$tests_t0
t1 <- gelc$clinic_data$clinical_tests$tests_t1
survey <- gelc$health_survey$survey_t0

leaf <- function(x, path) Reduce(function(node, name) node[[name]], strsplit(path, "/")[[1]], x)

test_that("the profile reads the kit's files, including empty ones", {
  expect_s3_class(profile, "react_clinical_profile")
  expect_identical(profile$status, "local_candidate")
  expect_identical(profile$version, "clinical-inventory-v1.2")
  expect_identical(nrow(profile$source_columns), 12L)
  expect_identical(unname(profile$anchors[["lc_group"]]), "lc_status")
  expect_identical(nrow(profile$availability_pairs), 0L)
  expect_identical(nrow(profile$visit_pairs), 2L)
  expect_identical(nrow(profile$availability), 0L)
  expect_true(is.numeric(profile$numeric$p50))
  expect_true(is.logical(profile$tables$has_persons))
  # shapes and levels stay text even when they look like numbers
  expect_type(profile$id_shapes$level, "character")
  expect_true("999999999" %in% profile$id_shapes$level)
})

test_that("the bundled profile loads only when approved and its checksum matches", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "clinical-profile.rds")
  saveRDS(list(version = "test"), path)
  sha <- .sha256_file(path)
  approval <- file.path(dir, "approval.csv")
  write_approval <- function(status, sha256 = sha) {
    utils::write.csv(data.frame(profile_release = "clinical-profile-v1", profile_sha256 = sha256,
                                approval_status = status), approval, row.names = FALSE)
  }
  load <- function(pinned = sha, at = path) {
    .clinical_bundled_profile(refresh = TRUE, path = at, approval_path = approval, pinned = pinned)
  }
  write_approval("pending_review")
  expect_error(load(), "isn't approved for release yet \\(status: pending_review\\)")
  expect_error(load(), "REACTEXTRACT_CLINICAL_PROFILE")
  write_approval("formally_approved")
  expect_identical(load()$version, "test")
  expect_error(load(pinned = strrep("0", 64)), "checksum mismatch")
  write_approval("formally_approved", strrep("0", 64))
  expect_error(load(), "approval record is invalid")
  expect_error(load(at = ""), "No Clinical Study profile is bundled")
  .reactextract_env$clinical_profile <- NULL
})

test_that("files changed since the candidate was written are refused", {
  copy <- file.path(withr::local_tempdir(), "candidate")
  dir.create(copy)
  file.copy(list.files(fixture, full.names = TRUE), copy, recursive = TRUE)
  utils::write.csv(data.frame(file = "inventory/03_tables.csv", md5 = "0"),
                   file.path(copy, "manifest.csv"), row.names = FALSE)
  expect_error(react_clinical_profile(copy), "changed since the candidate was written")
  md5 <- unname(tools::md5sum(file.path(copy, "inventory/03_tables.csv")))
  utils::write.csv(data.frame(file = "inventory/03_tables.csv", md5 = md5),
                   file.path(copy, "manifest.csv"), row.names = FALSE)
  expect_identical(nrow(react_clinical_profile(copy)$sources), 1L)
})

test_that("tables have the inventory's paths, column names, order and classes", {
  expect_named(gelc, c("registration_data", "clinic_data", "health_survey", "react_records", "infection_log",
                       "date_rules", "test_log", "outsiders"))
  wrangled <- profile$structure[profile$structure$source == "wrangled" &
                                  grepl("data.frame", profile$structure$class), ]
  for (i in seq_len(nrow(wrangled))) {
    path <- wrangled$path[[i]]
    data <- leaf(gelc, path)
    expected <- profile$columns[profile$columns$table == path, ]
    expected <- expected[order(expected$position), ]
    expect_identical(names(data), expected$column, info = path)
    classes <- vapply(data, function(x) class(x)[[1]], character(1))
    expect_identical(unname(classes), expected$class, info = path)
  }
  expect_identical(class(reg), c("tbl_df", "tbl", "data.frame"))
  expect_identical(class(t1), "data.frame")
  # a data.table can't be made in base R, so it becomes a data.frame
  expect_identical(class(gelc$react_records), "data.frame")
  expect_identical(attr(t0$sample_time, "tzone"), "UTC")
})

test_that("tables have the profile's numbers of people and rows", {
  expect_identical(nrow(reg), 400L)
  expect_false(anyDuplicated(reg$subject_id) > 0)
  expect_identical(nrow(t0), 300L)
  expect_identical(nrow(t1), 60L)
  expect_identical(nrow(survey), 280L)
  expect_identical(nrow(gelc$health_survey$dictionary), 50L)
  records <- gelc$react_records
  expect_identical(length(unique(records$subject_id)), 390L)
  expect_gt(nrow(records), 400L)
})

test_that("tables of a visit nest, and follow-up people are in the main cohort", {
  expect_true(all(t0$subject_id %in% reg$subject_id))
  expect_true(all(t1$subject_id %in% t0$subject_id))
  main_in_survey <- survey$subject_id %in% t0$subject_id
  expect_identical(sum(main_in_survey), 270L)
  expect_true(all(gelc$react_records$subject_id %in% reg$subject_id))
})

test_that("subject_id is a nine-digit number made from the synthetic SUBJECT_ID", {
  expect_true(all(reg$subject_id >= 1e8 & reg$subject_id < 1e9))
  expect_identical(.clinical_subject_id("SYN-SUBJECT-REACT1-R08-0000012"), 1e8 + 8e6 + 12)
  expect_identical(.clinical_subject_id(c("123456789", "42")), c(123456789, 42))
  expect_error(.clinical_subject_id("P0001"), "whole numbers or reactextract synthetic IDs")
  people <- react_extract(source, families = "people-households/demographics", progress = FALSE)
  expect_true(all(reg$subject_id %in% .clinical_subject_id(people$data$SUBJECT_ID)))
})

test_that("a person's anchors and identifiers agree across tables", {
  both <- merge(as.data.frame(reg)[c("subject_id", "sex_reg", "reg_code")],
                as.data.frame(t0)[c("subject_id", "reg_code")], by = "subject_id")
  expect_identical(both$reg_code.x, both$reg_code.y)
  sexes <- merge(as.data.frame(reg)[c("subject_id", "sex_reg")],
                 as.data.frame(survey)[c("subject_id", "sex_reg")], by = "subject_id")
  expect_identical(sexes$sex_reg.x, sexes$sex_reg.y)
  expect_true(all(grepl("^[A-Z]{2}[0-9]{4}$", reg$reg_code)))
  expect_false(anyDuplicated(reg$reg_code) > 0)
  expect_setequal(stats::na.omit(unique(reg$age_band)), c("18-34", "35-54", "55-74", "75+"))
})

test_that("suppressed levels are never generated and blank counts are zero", {
  expect_false("Rarely" %in% reg$fatigue)
  expect_setequal(stats::na.omit(unique(reg$fatigue)), c("Never", "Sometimes", "Often"))
  expect_false(93 %in% t0$o2_sat)
})

test_that("values follow the profile's distributions and anchors", {
  expect_lt(abs(stats::median(t0$sys_bp, na.rm = TRUE) - 128), 6)
  expect_true(all(t0$sys_bp >= 105 - 2, na.rm = TRUE))
  # sex shifts blood pressure; long COVID group shifts fatigue and symptom counts
  male <- reg$sex_reg[match(t0$subject_id, reg$subject_id)] == "Male"
  expect_gt(stats::median(t0$sys_bp[male], na.rm = TRUE), stats::median(t0$sys_bp[!male], na.rm = TRUE))
  persistent <- reg$lc_status %in% "Persistent"
  expect_gt(mean(reg$fatigue[persistent] %in% "Often"), mean(reg$fatigue[reg$lc_status %in% "None"] %in% "Often"))
  expect_gt(stats::median(reg$symptom_count[persistent], na.rm = TRUE),
            stats::median(reg$symptom_count[reg$lc_status %in% "None"], na.rm = TRUE))
  # missing codes, decimals and integer classes
  expect_true(-77 %in% t0$o2_sat)
  expect_true(all(abs(t0$body_weight * 10 - round(t0$body_weight * 10)) < 1e-8, na.rm = TRUE))
  expect_type(survey$sleep_hours, "integer")
  # missingness at the inventory's rate
  expect_gt(mean(is.na(reg$free_comment)), 0.6)
  expect_true(all(reg$free_comment %in% c(NA, "Synthetic free text")))
  expect_true(all(is.na(reg$dob)))
  expect_true(all(is.na(reg$blank_col)))
})

test_that("dates come from released months or month quantiles", {
  log <- gelc$infection_log
  # (plus counted placeholders, tested below)
  expect_true(all(format(log$onset_date, "%Y-%m") %in%
                    c(NA, "1582-10", "2020-04", "2020-06", "2020-10", "2020-12", "2021-01")))
  summary <- profile$date_summary
  dates <- .hes_with_seed(1L, .clinical_draw_dates(profile$date_months[0, ], summary, 200L))
  expect_true(all(format(dates, "%Y-%m") %in% c("2021-10", "2021-11", "2021-12")))
})

test_that("dates in different tables follow the timing intervals", {
  linked <- merge(as.data.frame(reg)[c("subject_id", "reg_date")], as.data.frame(t0)[c("subject_id", "visit_date")])
  real <- linked$reg_date > as.Date("1900-01-01")
  days <- as.numeric(linked$visit_date - linked$reg_date)[real]
  expect_true(all(days >= 4 & days <= 58))
  expect_lt(abs(stats::median(days) - 20), 6)
  visits <- merge(as.data.frame(t0)[c("subject_id", "visit_date")], as.data.frame(t1)[c("subject_id", "visit_date")],
                  by = "subject_id")
  later <- as.numeric(visits$visit_date.y - visits$visit_date.x)
  expect_true(all(later >= 157 & later <= 248))
  onset <- merge(as.data.frame(gelc$infection_log)[c("subject_id", "onset_date")],
                 as.data.frame(reg)[c("subject_id", "reg_date")])
  onset <- onset[!is.na(onset$onset_date) & onset$reg_date > as.Date("1900-01-01"), ]
  expect_true(all(onset$reg_date - onset$onset_date >= 0))
})

test_that("placeholder dates are kept, but don't start intervals", {
  expect_true(as.Date("1582-10-14") %in% reg$reg_date)
  expect_true(all(t0$visit_date > as.Date("1900-01-01")))
  # a 9999 month gives its placeholder date
  expect_true(any(format(gelc$react_records$record_date, "%Y-%m-%d") == "9999-12-31"))
  # placeholders only counted in the summary (their months suppressed) still appear, at about that share
  onset <- gelc$infection_log$onset_date
  share <- mean(onset[!is.na(onset)] == as.Date("1582-10-14"))
  expect_gt(share, 0.03)
  expect_lt(share, 0.2)
  expect_identical(.clinical_placeholder_month(c("1582-10", "1900-01", "1900-02", "9999-12", NA)),
                   c(TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(.clinical_placeholder_date(c("1582-10", "1899-12", "9999-12")),
                   as.Date(c("1582-10-14", "1899-12-01", "9999-12-31")))
})

test_that("follow-up values are correlated with the same person's baseline values", {
  visits <- merge(as.data.frame(t0)[c("subject_id", "sys_bp")], as.data.frame(t1)[c("subject_id", "sys_bp")],
                  by = "subject_id")
  expect_gt(stats::cor(visits$sys_bp.x, visits$sys_bp.y, method = "spearman", use = "complete.obs"), 0.4)
  expect_identical(names(.clinical_visit_pairs(profile, .clinical_tables(profile))), "clinic_data/clinical_tests/tests_t1")
})

test_that("population tables cover the whole synthetic population", {
  log <- gelc$infection_log
  population <- react_extract(source, families = "people-households/demographics", progress = FALSE)
  expect_identical(nrow(log), length(unique(population$data$SUBJECT_ID)))
  expect_true(all(reg$subject_id %in% log$subject_id))
  expect_true(.clinical_tables(profile)$population[.clinical_tables(profile)$table == "infection_log"])
})

test_that("branches have their own people and borrow the profile they mirror", {
  outsiders <- gelc$outsiders$registration_data
  expect_identical(nrow(outsiders), 10L)
  expect_true(all(outsiders$subject_id > 9e8))
  expect_false(any(outsiders$subject_id %in% reg$subject_id))
  expect_true(all(outsiders$fatigue %in% c(NA, "Never", "Sometimes", "Often")))
  expect_true(any(!is.na(outsiders$symptom_count)))
  # a table whose row count is suppressed has no rows
  expect_identical(nrow(gelc$outsiders$clinic_data$clinical_tests$tests_t1), 0L)
  expect_identical(names(gelc$outsiders$clinic_data$clinical_tests$tests_t1), c("subject_id", "visit_date", "sys_bp", "dia_bp"))
})

test_that("leaves that aren't tables, and many rows per person", {
  expect_identical(gelc$date_rules$min_date, as.Date("2020-04-01"))
  expect_identical(gelc$date_rules$max_date, as.Date("2021-09-30"))
  log <- gelc$test_log
  expect_identical(length(unique(log$subject_id)), 200L)
  expect_lt(abs(nrow(log) - 4000) / 4000, 0.15)
  expect_gt(max(table(log$subject_id)), 20L)
})

test_that("availability flags follow the released patterns", {
  cohort <- .hes_with_seed(3L, .clinical_cohort(source, NULL, profile, .clinical_tables(profile), NULL))
  people <- cohort$people
  flags <- attr(people, "flags")
  expect_setequal(colnames(flags), c("has_bloods_t0", "has_panel_t0", "has_genome", "has_rnaseq_t0",
                                     "has_bloods_t1", "has_panel_t1"))
  expect_true(all(flags[people$main, "has_bloods_t0"]))
  expect_false(any(flags[!people$main, ]))
  # follow-up flags only in the follow-up group; the suppressed pattern never appears
  expect_false(any(flags[!people$followup, c("has_bloods_t1", "has_panel_t1")]))
  expect_false(any(flags[, "has_genome"] & !flags[, "has_panel_t0"]))
  expect_identical(sum(people$followup), 60L)
})

test_that("columns of a table follow its rank correlations", {
  rho <- stats::cor(t0$sys_bp, t0$dia_bp, method = "spearman", use = "complete.obs")
  expect_gt(rho, 0.5)
  expect_lt(stats::cor(as.numeric(survey$mood_score > 0), survey$sleep_hours,
                       method = "spearman", use = "complete.obs"), 0)
})

test_that("the same seed gives the same tables whichever are requested", {
  set.seed(99)
  before <- .Random.seed
  again <- react_clinical(source, tables = "clinic_data", profile = profile)
  expect_identical(.Random.seed, before)
  expect_named(again, "clinic_data")
  expect_identical(again$clinic_data$clinical_tests$tests_t0, t0)
  other <- react_clinical(source, tables = "clinic_data/clinical_tests/tests_t1", profile = profile, seed = 4L)
  expect_false(identical(other$clinic_data$clinical_tests$tests_t1, t1))
  expect_error(react_clinical(source, tables = "bloods", profile = profile), "Unknown Clinical Study table")
})

test_that("n scales people and a small pool is refused", {
  small <- react_clinical(source, tables = c("registration_data", "clinic_data"), profile = profile, n = 100L)
  expect_identical(nrow(small$registration_data), 100L)
  expect_identical(nrow(small$clinic_data$clinical_tests$tests_t0), 75L)
  expect_identical(nrow(small$clinic_data$clinical_tests$tests_t1), 15L)
  expect_error(react_clinical(source, profile = profile, n = 5000L), "fewer than the 5000 registrants")
})

test_that("people can be supplied as a data frame", {
  people <- data.frame(SUBJECT_ID = as.character(200000000 + 1:500), sex = rep(c("Female", "Male"), 250),
                       age = rep(c(17, 30, 45, 60, 80), 100), stringsAsFactors = FALSE)
  result <- react_clinical(source, tables = "registration_data", profile = profile, people = people, n = 300L)
  ids <- result$registration_data$subject_id
  expect_true(all(ids %in% as.numeric(people$SUBJECT_ID)))
  expect_false(any(ids %in% as.numeric(people$SUBJECT_ID[people$age < 18])))
})

test_that("partial tables are generated with a warning", {
  partial <- profile
  partial$tables$n_cols[partial$tables$table == "react_records"] <- 10
  expect_warning(react_clinical(source, tables = "react_records", profile = partial),
                 "lists only some columns of: react_records")
})

test_that("the real list is read and checked against the profile", {
  path <- file.path(withr::local_tempdir(), "ge_lc_wrangled.rds")
  saveRDS(gelc, path)
  real <- react_clinical(react_wrangled(path), tables = c("registration_data", "health_survey/survey_t0"))
  expect_identical(real$registration_data, reg)
  expect_named(real$health_survey, "survey_t0")
  changed <- gelc
  changed$registration_data$extra <- 1
  expect_warning(react_clinical(react_wrangled(changed), profile = profile),
                 "registration_data: column names or order differ")
  expect_silent(react_clinical(react_wrangled(gelc), profile = profile))
  expect_error(react_wrangled(file.path(tempdir(), "missing.rds")), "RDS file")
  files <- structure(list(kind = "files"), class = c("react_file_source", "react_source"))
  expect_error(react_clinical(files), "react_synthetic\\(\\)` or `react_wrangled")
})

test_that("omics scores follow the low-rank structure", {
  platform <- profile$omics_platform[profile$omics_platform$platform == "panel_a", ]
  u <- .hes_with_seed(5L, .clinical_omics_scores(profile, platform, 3000L))
  rho <- stats::cor(u, method = "spearman")
  expect_gt(rho[1, 2], 0.45)
  expect_lt(rho[1, 2], 0.75)
  expect_lt(abs(rho[1, 4]), 0.1)
  bad <- platform
  bad$platform <- "panel_z"
  expect_error(.clinical_omics_scores(profile, bad, 10L), "no features for platform panel_z")
})

omics <- react_clinical_omics(source, profile = profile)
panel <- omics$panel

test_that("omics files have the structure of the real files", {
  expect_named(omics, c("panel", "rnaseq_t0", "gene"))
  # a table the kit didn't inventory is left out; reference tables are kept
  expect_named(panel, c("df_panel_a", "df_panel_long", "df_stack", "names_lookup", "protein_summary", "qc_record"))
  wide <- panel$df_panel_a
  expect_identical(class(wide), c("tbl_df", "tbl", "data.frame"))
  expect_identical(names(wide), c("subject_id", "sample_id", "timepoint", paste0("f", 1:6)))
  expect_identical(nrow(wide), 240L)
  expect_true(all(grepl("^S[0-9]{5}$", wide$sample_id)))
  long <- panel$df_panel_long
  expect_identical(nrow(long), 240L * 6L)
  # long tables take the source file's column order and classes (04b_source_columns.csv)
  expect_identical(names(long), c("protein", "subject_id", "value", "sample_ref", "value_norm", "assay_group", "lod"))
  expect_s3_class(long$assay_group, "factor")
  expect_identical(names(panel$df_stack), c("platform", "sample_id", "protein", "value", "subject_id"))
  # a column with no more values than features describes the feature
  expect_identical(nrow(unique(long[c("protein", "assay_group")])), 6L)
  expect_identical(unique(panel$df_stack$platform), "A")
  tx <- omics$rnaseq_t0
  expect_named(tx, c("abundance", "counts", "length", "countsFromAbundance"))
  expect_identical(dim(tx$counts), c(5L, 50L))
  expect_identical(rownames(tx$abundance), paste0("G", 1:5))
  expect_identical(colnames(tx$counts), colnames(tx$abundance))
  expect_true(all(colSums(tx$counts) > 1e7))
})

test_that("omics samples belong to flagged people of the same cohort", {
  wide <- panel$df_panel_a
  ids <- as.numeric(wide$subject_id)
  expect_true(all(ids %in% t0$subject_id))
  # 40 follow-up samples, from the follow-up group; the samples table's 220
  # people with 240 samples means 20 people have samples at both visits
  expect_identical(sum(duplicated(ids)), 20L)
  expect_identical(length(unique(ids)), 220L)
  expect_true(all(ids[duplicated(ids)] %in% t1$subject_id))
  carriers <- omics$gene
  expect_identical(nrow(carriers), 45L)
  # identifiers shared with the wrangled list link the files
  expect_true(all(carriers$REG_CODE %in% reg$reg_code))
})

test_that("tables holding the same measurements agree", {
  wide <- as.data.frame(panel$df_panel_a)
  long <- as.data.frame(panel$df_panel_long)
  first <- long[long$sample_ref == wide$sample_id[[1]], ]
  # P1-P6 are f1-f6 in reverse order (matched by their identical quantiles)
  expect_equal(first$value[first$protein == "P6"], wide$f1[[1]])
  expect_equal(first$value[first$protein == "P2"], wide$f5[[1]])
  expect_equal(first$value_norm, first$value - 10)
  stack <- as.data.frame(panel$df_stack)
  expect_equal(stack$value, long$value)
  expect_identical(stack$sample_id, long$sample_ref)
})

test_that("reference tables hold the generated protein names", {
  lookup <- as.data.frame(panel$names_lookup)
  expect_identical(nrow(lookup), 12L)
  # each platform's own name with the stacked table's name for the same protein
  expect_identical(lookup$common_name[lookup$native_name == "f1"], "P6")
  expect_identical(lookup$common_name[lookup$native_name == "P3"], "P3")
  # the platform column takes the platforms' names in the column's own spelling
  expect_identical(lookup$origin[lookup$native_name == "f1"], "Panel_A")
  expect_identical(lookup$origin[lookup$native_name == "P3"], "Panel_Long")
  summary <- as.data.frame(panel$protein_summary)
  expect_setequal(summary$common_name, paste0("P", 1:6))
  expect_true(all(summary$common_name %in% panel$df_stack$protein))
  # a structure-only table has its columns and no rows
  expect_identical(nrow(panel$qc_record), 0L)
  expect_identical(names(panel$qc_record), c("step", "n_removed"))
})

test_that("follow-up omics samples are correlated with baseline samples", {
  wide <- as.data.frame(panel$df_panel_a)
  repeat_ids <- wide$subject_id[duplicated(wide$subject_id)]
  base <- wide[wide$subject_id %in% repeat_ids & !duplicated(wide$subject_id), ]
  later <- wide[duplicated(wide$subject_id), ]
  later <- later[match(base$subject_id, later$subject_id), ]
  expect_gt(stats::cor(base$f3, later$f3, method = "spearman"), 0.4)
  expect_error(react_clinical_omics(source, sources = "bloods", profile = profile), "Unknown or unprofiled omics source")
})

test_that("a sample's visit column holds its own visit", {
  wide <- as.data.frame(panel$df_panel_a)
  expect_identical(as.vector(table(wide$timepoint)), c(200L, 40L))
  second <- duplicated(wide$subject_id)
  # rows hold the baseline samples first, so a person's second row is their follow-up
  expect_true(all(wide$timepoint[second] == "followup"))
  expect_true(all(wide$timepoint[wide$subject_id %in% wide$subject_id[second] & !second] == "baseline"))
  expect_identical(.clinical_omics_paired(profile, profile$omics_platform[1L, ], 0.5), 10)
  rna <- profile$omics_platform[profile$omics_platform$platform == "rna_seq", ]
  expect_true(is.na(.clinical_omics_paired(profile, rna, 1)))
})

test_that("visit columns are found by their counts, not their names", {
  level_rows <- function(column, levels, counts) {
    data.frame(source = "s", table = "t/samples", column = column, stratum_var = "all", stratum = NA,
               level = levels, level_order = seq_along(levels), n_rows = counts, stringsAsFactors = FALSE)
  }
  mini <- list(
    columns = data.frame(source = "s", table = "t/samples", column = c("visit", "round", "arm", "site"),
                         role = c("categorical", "coded_numeric", "categorical", "identifier"),
                         stringsAsFactors = FALSE),
    categorical = rbind(level_rows("visit", c("V1", "V2"), c(200, 40)),
                        level_rows("round", c("1", "2"), c(40, 200)),
                        level_rows("arm", c("A", "B"), c(120, 120)),
                        level_rows("site", c("X", "Y"), c(200, 40)))
  )
  platform <- data.frame(n_samples_t0 = 198, n_samples_t1 = 42)
  found <- .clinical_omics_visit_columns(mini, "s", "t/samples", platform)
  expect_identical(found, list(visit = c(t0 = "V1", t1 = "V2"), round = c(t0 = "2", t1 = "1")))
  # equal counts: the first level in the kit's order is the baseline
  mini$categorical <- level_rows("arm", c("Later", "Earlier"), c(120, 120))
  even <- data.frame(n_samples_t0 = 120, n_samples_t1 = 120)
  expect_identical(.clinical_omics_visit_columns(mini, "s", "t/samples", even),
                   list(arm = c(t0 = "Later", t1 = "Earlier")))
  expect_identical(.clinical_omics_visit_columns(mini, "s", "t/samples", data.frame(n_samples_t0 = 240, n_samples_t1 = NA)),
                   list())
})

test_that("long proteomics tables keep one name per protein, and repeated identifiers repeat", {
  skip_if(!nzchar(system.file("extdata", "clinical-profile.rds", package = "reactextract")),
          "No bundled clinical profile")
  bundled <- react_clinical_profile("")
  proteomics <- react_clinical_omics(source, sources = "proteomics", profile = bundled, n = 200L)$proteomics
  most <- function(x, by) max(tapply(x, by, function(v) length(unique(v[!is.na(v)]))))
  olink <- as.data.frame(proteomics$df_olink)
  for (name in c("uni_prot", "assay", "uniprot_id", "protein_original_name")) {
    expect_identical(most(olink[[name]], olink$olink_id), 1L, info = name)
  }
  samples <- olink[!duplicated(olink$sample_id), ]
  expect_lt(length(unique(samples$plate_id)), nrow(samples))
  # a code with as many values as people stays with the person
  expect_identical(most(samples$u_passcode, samples$subject_id), 1L)
  # every Olink follow-up sample has a baseline sample, as in the real file
  expect_identical(2L * sum(duplicated(samples$subject_id)), nrow(samples))
  expect_identical(unique(samples$timepoint[duplicated(samples$subject_id)]), "Second visit")
  stacked <- as.data.frame(proteomics$df_allplats)
  protein <- paste(stacked$platform, stacked$protein_cleaned)
  for (name in c("protein_original_name", "gene_name", "uniprot_id")) {
    expect_identical(most(stacked[[name]], protein), 1L, info = name)
  }
  # a plate is a sample's, not a row's
  expect_lte(most(stacked$plate_id, paste(stacked$platform, stacked$sample_id)), 1L)
})

test_that("omics generation reports progress only when asked, without changing the files", {
  expect_silent(quiet <- react_clinical_omics(source, sources = "gene", profile = profile, progress = FALSE))
  expect_identical(quiet, omics["gene"])
  messages <- testthat::capture_messages(
    loud <- react_clinical_omics(source, sources = c("panel", "gene"), profile = profile, progress = TRUE)
  )
  expect_identical(loud, omics[c("panel", "gene")])
  expect_true(all(startsWith(messages, "[reactextract] ")))
  expect_match(messages, "Stage: drawing the Clinical Study cohort", all = FALSE, fixed = TRUE)
  expect_match(messages, "Stage complete: drawing the Clinical Study cohort | stage", all = FALSE, fixed = TRUE)
  expect_match(messages, "Omics source 1/2: panel", all = FALSE, fixed = TRUE)
  expect_match(messages, "panel 1/7: df_panel_a", all = FALSE, fixed = TRUE)
  expect_match(messages, "Omics source complete: panel | 6 objects | source [0-9.]+ s | elapsed [0-9.]+ s", all = FALSE)
  expect_match(messages, "Omics source complete: gene | 45 rows x 2 columns", all = FALSE, fixed = TRUE)
  # a source holding one object announces no objects
  expect_false(any(grepl("gene 1/", messages, fixed = TRUE)))
  expect_error(react_clinical_omics(source, profile = profile, progress = NA), "`progress` must be TRUE or FALSE")
  expect_error(react_clinical_omics(source, sources = character(), profile = profile), "`sources` must be")
  expect_error(react_clinical_omics(source, sources = 1, profile = profile), "`sources` must be")
})

test_that("omics size descriptions name rows, matrices and objects", {
  expect_identical(.clinical_omics_size(data.frame(a = 1:3, b = 1:3)), "3 rows x 2 columns")
  expect_identical(.clinical_omics_size(matrix(0, 60610, 2)), "60,610 x 2 matrix")
  expect_identical(.clinical_omics_size(list(a = 1)), "1 object")
  expect_identical(.clinical_omics_size("no"), "1 value")
})

test_that("shapes fill letters and digits by position and stay unique when asked", {
  rows <- data.frame(stratum_var = "all", level = c("AA-99", "9A"), n_rows = c(30, 10), stringsAsFactors = FALSE)
  value <- .hes_with_seed(1L, .clinical_draw_shapes(rows, 500L, unique = TRUE))
  expect_length(value, 500L)
  expect_true(all(grepl("^([A-Z]{2}-[0-9]{2}|[0-9][A-Z])$", value)))
  expect_false(anyDuplicated(value[nchar(value) == 5L]) > 0L)
  expect_identical(value, .hes_with_seed(1L, .clinical_draw_shapes(rows, 500L, unique = TRUE)))
})

test_that("the release profile keeps only what the generator reads, and generates the same data", {
  sources <- data.frame(file = "inventory/00_sources.csv", origin = "invented", sha256 = "0")
  release <- .clinical_profile_release(profile, "clinical-profile-test", sources)
  expect_s3_class(release, "react_clinical_profile")
  expect_identical(release$version, "clinical-profile-test")
  expect_identical(release$kit, "clinical-inventory-v1.2")
  expect_identical(release$sources, sources)
  dropped <- c("source_issues", "context", "id_sets", "availability", "availability_pairs", "omics_r2",
               "omics_tokens", "path")
  expect_false(any(dropped %in% names(release)))
  expect_false("n_persons" %in% names(release$categorical))
  expect_false(anyNA(release$categorical$n_rows))
  expect_false(anyNA(release$date_months$n_rows))
  # from combined_data_set only the anchors' counts and the availability patterns
  master <- release$categorical[release$categorical$source == "master", ]
  expect_true(all(master$column %in% profile$anchors))
  expect_false(".rows_per_person" %in% release$numeric$column)
  expect_identical(release$omics_samples$stat, "library_size")
  expect_identical(react_clinical(source, profile = release), gelc)
  expect_identical(react_clinical_omics(source, profile = release), omics)
})

test_that("labels can be made neutral everywhere they appear", {
  coarse <- .clinical_neutral_levels(profile, c(grip_hand = "Hand %02d"))
  before <- profile$categorical[profile$categorical$column == "grip_hand", ]
  after <- coarse$categorical[coarse$categorical$column == "grip_hand", ]
  expect_true(all(grepl("^Hand [0-9]{2}$", after$level)))
  expect_identical(length(unique(after$level)), length(unique(before$level)))
  expect_false(any(after$level %in% before$level))
  # numbered by descending count, with the counts kept
  overall <- after[after$stratum_var == "all", ]
  expect_identical(overall$level[which.max(overall$n_rows)], "Hand 01")
  expect_identical(sort(overall$n_rows), sort(before$n_rows[before$stratum_var == "all"]))
  expect_identical(coarse$categorical[coarse$categorical$column != "grip_hand", ],
                   profile$categorical[profile$categorical$column != "grip_hand", ])
  generated <- react_clinical(source, tables = "clinic_data/clinical_tests/tests_t0", profile = coarse)
  expect_true(all(generated$clinic_data$clinical_tests$tests_t0$grip_hand %in% c(NA, "Hand 01", "Hand 02")))
})

test_that("the built profile holds only neutral labels for the coarsened columns", {
  path <- test_path("..", "..", "inst", "extdata", "clinical-profile.rds")
  if (!file.exists(path)) path <- system.file("extdata", "clinical-profile.rds", package = "reactextract")
  skip_if(!nzchar(path) || !file.exists(path), "No built clinical profile")
  built <- readRDS(path)
  expected <- list(site_name = c("^Site [0-9]{2}$", 8L), clinic_location = c("^LC site [0-9]{2}$", 23L),
                   sending_org_code = c("^ORG[0-9]{2}$", 7L), panel_lot_nr = c("^LOT[0-9]{2}$", 1L))
  for (column in names(expected)) {
    levels <- unique(built$categorical$level[built$categorical$column == column])
    expect_true(all(grepl(expected[[column]][[1L]], levels)), info = column)
    expect_identical(length(levels), as.integer(expected[[column]][[2L]]), info = column)
  }
})

test_that("the approved bundled profile loads by default and generates tables", {
  skip_if(!nzchar(system.file("extdata", "clinical-profile.rds", package = "reactextract")),
          "No bundled clinical profile")
  bundled <- react_clinical_profile("", refresh = TRUE)
  expect_s3_class(bundled, "react_clinical_profile")
  expect_identical(bundled$version, "clinical-profile-v1")
  expect_identical(bundled$kit, "clinical-inventory-v1.2")
  small <- react_clinical(source, tables = "registration_data", profile = bundled, n = 200L)
  expected <- bundled$columns[bundled$columns$source == "wrangled" & bundled$columns$table == "registration_data", ]
  expected <- expected[order(expected$position), ]
  expect_identical(names(small$registration_data), expected$column)
  expect_identical(nrow(small$registration_data), 200L)
})
