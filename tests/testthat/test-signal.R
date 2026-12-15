# Invented people, rates and effects throughout: nothing here comes from REACT.

signal_people <- function(n, seed = 11L) {
  .hes_with_seed(seed, {
    data.frame(
      SUBJECT_ID = sprintf("P%06d", seq_len(n)),
      change = as.Date("2020-06-01") + sample(0:500, n, replace = TRUE),
      end = as.Date("2023-03-31"),
      exposed = stats::rbinom(n, 1L, 0.5),
      sex = sample(c("Female", "Male"), n, replace = TRUE),
      age_band = sample(c("18-44", "45-64", "65+"), n, replace = TRUE),
      stringsAsFactors = FALSE
    )
  })
}

# Events over person-years at risk in the after-window, for the people in `keep`.
signal_after_rate <- function(people, onsets, keep) {
  onset <- onsets$onset_date[match(people$SUBJECT_ID, onsets$SUBJECT_ID)]
  period <- onsets$period[match(people$SUBJECT_ID, onsets$SUBJECT_ID)]
  at_risk <- keep & !(period %in% "before")
  event <- at_risk & period %in% "after"
  stop_date <- people$end
  stop_date[event] <- onset[event]
  sum(event) / (sum(as.numeric(stop_date - people$change)[at_risk]) / 365.25)
}

test_that("predictors add up the paths into each node", {
  data <- data.frame(
    age_z = c(-1, 0, 1, 2),
    smoker = c(TRUE, FALSE, TRUE, NA),
    count = c(1L, 2L, 3L, 4L),
    group = c("a", "b", "a", "b"),
    stringsAsFactors = FALSE
  )
  paths <- data.frame(
    from = c("age_z", "count", "age_z", "age_z", "inflammation"),
    to = c("inflammation", "inflammation", "airway", "inflammation", "fatigue"),
    effect = c(0.4, 0.5, -0.2, 0.1, 1),
    note = "ignored",
    stringsAsFactors = FALSE
  )
  out <- react_signal_predictor(data, paths, to = c("inflammation", "airway"))
  expect_identical(dim(out), c(4L, 2L))
  expect_identical(colnames(out), c("inflammation", "airway"))
  expect_equal(out[, "inflammation"], 0.5 * data$age_z + 0.5 * data$count)
  expect_equal(out[, "airway"], -0.2 * data$age_z)

  # default nodes, in order of first appearance, once the next layer's input exists
  data$inflammation <- out[, "inflammation"]
  all_nodes <- react_signal_predictor(data, paths)
  expect_identical(colnames(all_nodes), c("inflammation", "airway", "fatigue"))
  expect_equal(all_nodes[, "fatigue"], data$inflammation)

  # a node with no path into it is a column of zeros
  expect_identical(unname(react_signal_predictor(data, paths, to = c("neuro", "airway"))[, "neuro"]),
                   rep(0, 4))

  logical_path <- data.frame(from = "smoker", to = "airway", effect = 2)
  expect_error(react_signal_predictor(data, logical_path), "missing values")
  expect_equal(react_signal_predictor(data, logical_path, missing = "zero")[, 1], c(2, 0, 2, 0))

  expect_error(react_signal_predictor(data, data.frame(from = "group", to = "x", effect = 1)),
               "not numeric or logical: group")
  expect_error(react_signal_predictor(data, data.frame(from = "absent", to = "x", effect = 1)),
               "not in `data`: absent")
  expect_error(react_signal_predictor(data, data.frame(from = "age_z", to = "x")), "effect")
  expect_error(react_signal_predictor(data, data.frame(from = "age_z", to = "x", effect = NA_real_)),
               "effect")
  expect_error(react_signal_predictor(as.list(data), paths), "data frame")
  # paths into nodes that were not asked for are not read
  expect_silent(react_signal_predictor(data[c("age_z", "count")], paths, to = "airway"))
})

test_that("latent scores are standardised and carry the chosen share", {
  n <- 60000L
  predictor <- .hes_with_seed(3L, cbind(
    inflammation = 5 + 3 * stats::rexp(n),
    airway = stats::rnorm(n, 0, 0.01),
    neuro = stats::rbinom(n, 1L, 0.2),
    constant = rep(2, n)
  ))
  share <- c(0.3, 0.6, 0, 0.9)
  latent <- react_signal_latent(predictor, share = share, seed = 5L)
  expect_identical(dim(latent), dim(predictor))
  expect_identical(colnames(latent), colnames(predictor))
  expect_lt(max(abs(colMeans(latent))), 0.02)
  expect_lt(max(abs(apply(latent, 2, stats::var) - 1)), 0.03)
  achieved <- vapply(1:3, function(j) stats::cor(latent[, j], predictor[, j])^2, numeric(1))
  expect_lt(max(abs(achieved - share[1:3])), 0.01)

  # a predictor that does not vary gives pure noise
  expect_lt(abs(stats::var(latent[, "constant"]) - 1), 0.03)
  expect_lt(abs(stats::cor(latent[, "constant"], latent[, "inflammation"])), 0.02)

  # share 1 returns the standardised predictor
  exact <- react_signal_latent(predictor[, "inflammation"], share = 1)
  expect_equal(exact, as.numeric(scale(predictor[, "inflammation"])))

  # the columns' noise terms are independent of each other
  noise <- react_signal_latent(matrix(0, n, 3, dimnames = list(NULL, c("a", "b", "c"))), seed = 5L)
  expect_lt(max(abs(stats::cor(noise)[upper.tri(diag(3))])), 0.02)

  # a column keeps its draws whichever columns come with it; a vector keeps its shape
  alone <- react_signal_latent(predictor[, "airway", drop = FALSE], share = 0.6, seed = 5L)
  expect_identical(alone[, 1], latent[, "airway"])
  vector <- react_signal_latent(stats::setNames(predictor[1:10, 1], letters[1:10]), seed = 5L)
  expect_null(dim(vector))
  expect_named(vector, letters[1:10])
  expect_identical(latent, react_signal_latent(predictor, share = share, seed = 5L))
  expect_false(identical(latent, react_signal_latent(predictor, share = share, seed = 6L)))

  expect_error(react_signal_latent(predictor, share = 1.2), "between 0 and 1")
  expect_error(react_signal_latent(predictor, share = c(0.1, 0.2)), "one per column")
  expect_error(react_signal_latent(c(1, NA, 3)), "missing values")
  expect_error(react_signal_latent(letters), "numeric")
  expect_error(react_signal_latent(predictor, seed = 1.5), "whole number")
})

test_that("binary draws hit the target prevalence under a strong skewed predictor", {
  n <- 200000L
  predictor <- .hes_with_seed(4L, cbind(
    rare = 2.5 * stats::rexp(n),
    common = -3 * stats::rexp(n) + 4 * stats::rbinom(n, 1L, 0.1),
    flat = rep(0, n)
  ))
  prevalence <- c(rare = 0.03, common = 0.6, flat = 0.25)
  drawn <- react_signal_binary(predictor, prevalence, seed = 9L)
  expect_type(drawn, "integer")
  expect_identical(dim(drawn), dim(predictor))
  expect_identical(colnames(drawn), colnames(predictor))
  expect_true(all(drawn %in% 0:1))
  intercept <- attr(drawn, "intercept")
  expect_named(intercept, colnames(predictor))
  expect_equal(unname(intercept[["flat"]]), stats::qlogis(0.25))
  for (j in seq_along(prevalence)) {
    probability <- stats::plogis(intercept[[j]] + predictor[, j])
    expect_equal(mean(probability), prevalence[[j]], tolerance = 1e-8)
    standard_error <- sqrt(sum(probability * (1 - probability))) / n
    expect_lt(abs(mean(drawn[, j]) - prevalence[[j]]), 4 * standard_error)
  }
  # the predictor still decides who: higher offsets, more often drawn
  top <- predictor[, "rare"] > stats::quantile(predictor[, "rare"], 0.9)
  expect_gt(mean(drawn[top, "rare"]), 5 * mean(drawn[!top, "rare"]))

  # one prevalence for every column; named prevalences are matched by name
  expect_identical(react_signal_binary(predictor, prevalence[c("flat", "rare", "common")], seed = 9L),
                   drawn)
  same <- react_signal_binary(predictor, 0.2, seed = 9L)
  expect_lt(max(abs(colMeans(same) - 0.2)), 0.004)

  # people who cannot, or always, have the variable
  offsets <- c(rep(-Inf, 20000), rep(Inf, 10000), predictor[1:70000, "rare"])
  fixed <- react_signal_binary(offsets, 0.3, seed = 9L)
  expect_null(dim(fixed))
  expect_true(all(fixed[1:20000] == 0L))
  expect_true(all(fixed[20001:30000] == 1L))
  expect_lt(abs(mean(fixed) - 0.3), 0.005)
  expect_error(react_signal_binary(offsets, 0.05), "cannot be reached")

  expect_identical(drawn, react_signal_binary(predictor, prevalence, seed = 9L))
  expect_identical(react_signal_binary(predictor[, "rare", drop = FALSE], 0.03, seed = 9L)[, 1],
                   drawn[, "rare"])
  expect_error(react_signal_binary(predictor, 0), "strictly between 0 and 1")
  expect_error(react_signal_binary(predictor, 1), "strictly between 0 and 1")
  expect_error(react_signal_binary(predictor, c(0.1, 0.2)), "one per column")
  expect_error(react_signal_binary(c(0, NA), 0.1), "missing values")
})

test_that("the signal functions leave the global random number state alone", {
  set.seed(99)
  state <- .Random.seed
  react_signal_latent(1:10, seed = 2L)
  react_signal_binary(rep(0, 10), 0.5, seed = 2L)
  react_signal_onsets(signal_people(50L), data.frame(outcome_id = "a", rate = 0.1), seed = 2L)
  expect_identical(.Random.seed, state)
})

test_that("onsets recover the planted prevalence, rate and hazard ratios", {
  n <- 200000L
  people <- signal_people(n)
  start <- as.Date("2000-01-01")
  rates <- data.frame(outcome_id = "asthma", rate = 0.02, prevalence = 0.10)
  effect <- cbind(asthma = people$exposed)
  onsets <- react_signal_onsets(people, rates, before = log(1.5) * effect, after = log(2) * effect,
                                start = start, seed = 21L)
  expect_named(onsets, c("SUBJECT_ID", "outcome_id", "onset_date", "period", "source"))
  expect_s3_class(onsets$onset_date, "Date")
  expect_type(onsets$SUBJECT_ID, "character")
  expect_true(all(is.na(onsets$source)))
  expect_false(any(duplicated(onsets$SUBJECT_ID)))
  expect_true(all(onsets$period %in% c("before", "after")))

  # dates: inside [start, end], before-onsets before the change date, after-onsets from it
  row <- match(onsets$SUBJECT_ID, people$SUBJECT_ID)
  expect_true(all(onsets$onset_date >= start & onsets$onset_date <= people$end[row]))
  is_before <- onsets$period == "before"
  expect_true(all(onsets$onset_date[is_before] < people$change[row][is_before]))
  expect_true(all(onsets$onset_date[!is_before] >= people$change[row][!is_before]))

  # prevalence at the change date: reference people, then the planted hazard ratio
  had_before <- people$SUBJECT_ID %in% onsets$SUBJECT_ID[is_before]
  reference <- people$exposed == 0
  expect_lt(abs(mean(had_before[reference]) - 0.10), 0.004)
  expect_lt(abs(mean(had_before[!reference]) - (1 - 0.9^1.5)), 0.005)
  # before-onsets follow a constant hazard over the window: for reference people
  # the mean position in the window is 1 / H - 1 / (exp(H) - 1), H = -log(0.9)
  position <- (as.numeric(onsets$onset_date - start) / as.numeric(people$change[row] - start))[
    is_before & people$exposed[row] == 0]
  cumulative <- -log(0.9)
  expect_lt(abs(mean(position) - (1 / cumulative - 1 / expm1(cumulative))), 0.008)
  # a common outcome puts that mean well below the 0.5 of evenly spread dates
  common <- react_signal_onsets(
    people, data.frame(outcome_id = "common", rate = 0.02, prevalence = 0.60), start = start, seed = 21L)
  common <- common[common$period == "before", ]
  common_row <- match(common$SUBJECT_ID, people$SUBJECT_ID)
  common_position <- as.numeric(common$onset_date - start) / as.numeric(people$change[common_row] - start)
  cumulative <- -log(0.4)
  expect_lt(abs(mean(common_position) - (1 / cumulative - 1 / expm1(cumulative))), 0.004)
  expect_lt(mean(common_position), 0.45)

  # rate after the change date: events over person-years at risk
  rate_reference <- signal_after_rate(people, onsets, reference)
  rate_exposed <- signal_after_rate(people, onsets, !reference)
  expect_lt(abs(rate_reference / 0.02 - 1), 0.06)
  expect_lt(abs(log(rate_exposed / rate_reference) - log(2)), 0.08)

  # no after-effect given: the same rate in both groups
  plain <- react_signal_onsets(people, rates, start = start, seed = 21L)
  ratio <- signal_after_rate(people, plain, !reference) / signal_after_rate(people, plain, reference)
  expect_lt(abs(log(ratio)), 0.08)
})

test_that("without a prevalence the rate also applies before the change date", {
  n <- 100000L
  people <- signal_people(n, seed = 12L)
  start <- as.Date("2015-01-01")
  onsets <- react_signal_onsets(people, data.frame(outcome_id = "copd", rate = 0.03),
                                before = cbind(copd = log(0.5) * people$exposed),
                                start = start, seed = 4L)
  onset <- onsets$onset_date[match(people$SUBJECT_ID, onsets$SUBJECT_ID)]
  period <- onsets$period[match(people$SUBJECT_ID, onsets$SUBJECT_ID)]
  early <- period %in% "before"
  stop_date <- people$change
  stop_date[early] <- onset[early]
  years <- as.numeric(stop_date - start) / 365.25
  rate <- function(keep) sum(early & keep) / sum(years[keep])
  expect_lt(abs(rate(people$exposed == 0) / 0.03 - 1), 0.04)
  expect_lt(abs(rate(people$exposed == 1) / 0.015 - 1), 0.05)
  expect_lt(abs(signal_after_rate(people, onsets, rep(TRUE, n)) / 0.03 - 1), 0.05)
})

test_that("onsets are the same for a seed, whatever the order of rates and sources", {
  people <- signal_people(20000L, seed = 13L)
  rates <- expand.grid(outcome_id = c("asthma", "stroke", "gout"), sex = c("Female", "Male"),
                       stringsAsFactors = FALSE)
  rates$rate <- c(0.02, 0.01, 0.03, 0.04, 0.02, 0.01)
  rates$prevalence <- c(0.10, 0.02, 0.05, 0.06, 0.04, 0.08)
  sources <- data.frame(
    outcome_id = c("asthma", "asthma", "stroke", "stroke", "stroke", "unused"),
    source = c("gp", "hes_op", "hes_apc", "deaths", "gp", "gp"),
    share = c(3, 1, 5, 2, 3, 1),
    stringsAsFactors = FALSE
  )
  after <- cbind(stroke = 0.7 * people$exposed, asthma = -0.3 * people$exposed)
  onsets <- react_signal_onsets(people, rates, after = after, sources = sources, seed = 8L)
  expect_identical(onsets, react_signal_onsets(people, rates, after = after, sources = sources, seed = 8L))
  shuffled <- react_signal_onsets(people, rates[c(4, 2, 6, 1, 5, 3), ], after = after[, 2:1],
                                  sources = sources[c(5, 3, 6, 1, 4, 2), ], seed = 8L)
  expect_identical(onsets, shuffled)
  expect_false(identical(onsets, react_signal_onsets(people, rates, after = after, sources = sources,
                                                     seed = 9L)))
  expect_identical(unique(onsets$outcome_id), c("asthma", "gout", "stroke"))
  expect_false(any(duplicated(onsets[c("SUBJECT_ID", "outcome_id")])))
  expect_false(is.unsorted(match(onsets$SUBJECT_ID[onsets$outcome_id == "gout"], people$SUBJECT_ID)))

  # an outcome's onsets do not depend on which other outcomes are simulated
  stroke_only <- react_signal_onsets(people, rates[rates$outcome_id == "stroke", ],
                                     after = after[, "stroke", drop = FALSE], sources = sources, seed = 8L)
  expect_equal(stroke_only, onsets[onsets$outcome_id == "stroke", ], ignore_attr = TRUE)
  # adding sources changes no date
  no_sources <- react_signal_onsets(people, rates, after = after, seed = 8L)
  expect_identical(no_sources[1:4], onsets[1:4])

  # sources follow the shares; an outcome with no source row has none
  expect_true(all(is.na(onsets$source[onsets$outcome_id == "gout"])))
  expect_setequal(onsets$source[onsets$outcome_id == "asthma"], c("gp", "hes_op"))
  stroke <- onsets$source[onsets$outcome_id == "stroke"]
  expect_gt(length(stroke), 800)
  observed <- as.numeric(table(factor(stroke, c("hes_apc", "deaths", "gp")))) / length(stroke)
  expect_lt(max(abs(observed - c(0.5, 0.2, 0.3))), 4 * sqrt(0.25 / length(stroke)))
})

test_that("rates are matched by stratum, with a fallback row", {
  n <- 60000L
  people <- signal_people(n, seed = 14L)
  people$age_band[1:6000] <- NA
  rates <- data.frame(
    outcome_id = c("a", "a", "a", "b", "b", "c"),
    sex = c("Female", "Male", NA, "Female", NA, "Male"),
    age_band = c("65+", NA, NA, NA, NA, "18-44"),
    rate = 0,
    prevalence = c(0.50, 0.20, 0.05, 0.30, 0.10, 0.40),
    extra = "not in people",
    stringsAsFactors = FALSE
  )
  onsets <- react_signal_onsets(people, rates, seed = 3L)
  share <- function(outcome, keep) {
    mean(people$SUBJECT_ID[keep] %in% onsets$SUBJECT_ID[onsets$outcome_id == outcome])
  }
  female <- people$sex == "Female"
  old <- people$age_band %in% "65+"
  # the most specific row wins, then the less specific, then the unstratified one
  expect_lt(abs(share("a", female & old) - 0.50), 0.02)
  expect_lt(abs(share("a", !female) - 0.20), 0.01)
  expect_lt(abs(share("a", female & !old) - 0.05), 0.01)
  expect_lt(abs(share("b", female) - 0.30), 0.01)
  expect_lt(abs(share("b", !female) - 0.10), 0.01)
  # no row for the stratum and no fallback: no onset
  young_men <- !female & people$age_band %in% "18-44"
  expect_lt(abs(share("c", young_men) - 0.40), 0.02)
  expect_identical(share("c", !young_men), 0)

  # strata are compared as text, so numbers and factors match their labels
  coded <- data.frame(SUBJECT_ID = 1:4000, change = as.Date("2021-01-01"), end = as.Date("2023-01-01"),
                      band = factor(rep(c(1, 2), 2000)))
  by_band <- react_signal_onsets(coded, data.frame(outcome_id = "a", band = c(1L, 2L), rate = 0,
                                                   prevalence = c(0, 0.5)))
  expect_true(all(by_band$SUBJECT_ID %% 2 == 0))
  expect_type(by_band$SUBJECT_ID, "integer")
  expect_lt(abs(nrow(by_band) / 2000 - 0.5), 0.05)

  expect_error(react_signal_onsets(people, rbind(rates, rates[2, ])), "same stratum")
  expect_error(react_signal_onsets(people[c("SUBJECT_ID", "change", "end")], rates[1:2, ]),
               "no stratifying column")
})

test_that("onsets respect the edges of each person's windows", {
  start <- as.Date("2010-01-01")
  n <- 3000L
  group <- rep(c("usual", "change_at_start", "change_before_start", "no_change", "end_before_change",
                 "end_before_start"), each = n)
  people <- data.frame(
    SUBJECT_ID = seq_along(group),
    change = rep(as.Date(c("2020-01-01", "2010-01-01", "2005-01-01", NA, "2020-01-01", "2020-01-01")),
                 each = n),
    end = rep(as.Date(c("2023-01-01", "2023-01-01", "2023-01-01", "2023-01-01", "2015-01-01",
                        "2009-01-01")), each = n)
  )
  rates <- data.frame(outcome_id = "a", rate = 0.2, prevalence = 0.6)
  onsets <- react_signal_onsets(people, rates, start = start, seed = 6L)
  row <- match(onsets$SUBJECT_ID, people$SUBJECT_ID)
  onsets$group <- group[row]
  expect_true(all(onsets$onset_date >= start & onsets$onset_date <= people$end[row]))
  periods <- table(factor(onsets$group, unique(group)), factor(onsets$period, c("before", "after")))

  # change on or before start: no before-window, and the after-window runs from start
  expect_identical(unname(periods["change_at_start", "before"]), 0L)
  expect_identical(unname(periods["change_before_start", "before"]), 0L)
  expected_after <- 1 - exp(-0.2 * as.numeric(as.Date("2023-01-01") - start) / 365.25)
  expect_lt(abs(periods["change_at_start", "after"] / n - expected_after), 0.03)
  expect_lt(abs(periods["change_before_start", "after"] / n - expected_after), 0.03)

  # no change date: the whole of [start, end] is a before-window
  expect_identical(unname(periods["no_change", "after"]), 0L)
  expect_lt(abs(periods["no_change", "before"] / n - 0.6), 0.03)
  expect_true(any(onsets$onset_date[onsets$group == "no_change"] > as.Date("2020-01-01")))

  # end before change: no after-window, and before-onsets only up to the end
  expect_identical(unname(periods["end_before_change", "after"]), 0L)
  expect_lt(abs(periods["end_before_change", "before"] / n - (1 - 0.4^0.5)), 0.03)
  expect_identical(sum(onsets$group == "end_before_start"), 0L)
  expect_lt(abs(periods["usual", "before"] / n - 0.6), 0.03)

  # log hazard ratios of -Inf switch a window off
  off <- matrix(-Inf, nrow(people), 1, dimnames = list(NULL, "a"))
  expect_identical(nrow(react_signal_onsets(people, rates, before = off, after = off, start = start)), 0L)
  only_after <- react_signal_onsets(people, rates, before = off, start = start)
  expect_true(all(only_after$period == "after"))

  # nobody has an onset: an empty table with the same columns
  none <- react_signal_onsets(people, data.frame(outcome_id = "a", rate = 0, prevalence = 0),
                              start = start)
  expect_identical(nrow(none), 0L)
  expect_named(none, c("SUBJECT_ID", "outcome_id", "onset_date", "period", "source"))
  expect_s3_class(none$onset_date, "Date")
})

test_that("onset inputs are checked", {
  people <- signal_people(20L)
  rates <- data.frame(outcome_id = c("a", "b"), rate = c(0.1, 0.2))
  expect_error(react_signal_onsets(people, rates, seed = 1e10), "integer range")
  expect_error(react_signal_latent(1:5, seed = Inf), "integer range")
  # two equally specific rows that both apply to someone
  tied <- data.frame(outcome_id = "a", sex = c(people$sex[1], NA), age_band = c(NA, people$age_band[1]),
                     rate = 0.1, stringsAsFactors = FALSE)
  expect_error(react_signal_onsets(people, tied), "equally specific")
  expect_error(react_signal_onsets(people[c("SUBJECT_ID", "change")], rates), "needs column\\(s\\): end")
  expect_error(react_signal_onsets(people, rates["rate"]), "outcome_id")
  expect_error(react_signal_onsets(rbind(people, people[1, ]), rates), "one row per SUBJECT_ID")
  as_time <- people
  as_time$change <- as.POSIXct(as_time$change)
  expect_error(react_signal_onsets(as_time, rates), "`people\\$change` must be a Date")
  as_text <- people
  as_text$end <- as.character(as_text$end)
  expect_error(react_signal_onsets(as_text, rates), "`people\\$end` must be a Date")
  no_end <- people
  no_end$end[2] <- NA
  expect_error(react_signal_onsets(no_end, rates), "missing values")
  expect_error(react_signal_onsets(people, rates, start = "2000-01-01"), "one Date")

  expect_error(react_signal_onsets(people, data.frame(outcome_id = "a", rate = -1)), "0 or more")
  expect_error(react_signal_onsets(people, data.frame(outcome_id = "a", rate = NA_real_)), "0 or more")
  expect_error(react_signal_onsets(people, data.frame(outcome_id = "a", rate = 1, prevalence = 1)),
               "below 1")
  expect_error(react_signal_onsets(people, rbind(rates, rates[1, ])), "more than one row for outcome a")

  effect <- matrix(0, 20, 2, dimnames = list(NULL, c("a", "zzz")))
  expect_error(react_signal_onsets(people, rates, before = effect), "not an outcome_id in `rates`: zzz")
  expect_error(react_signal_onsets(people, rates, after = effect), "not an outcome_id in `rates`: zzz")
  expect_error(react_signal_onsets(people, rates, after = effect[1:5, 1, drop = FALSE]), "5 row")
  expect_error(react_signal_onsets(people, rates, after = unname(effect)), "column names")
  expect_error(react_signal_onsets(people, rates, after = c(a = 1)), "numeric matrix")
  gap <- effect[, "a", drop = FALSE]
  gap[3, 1] <- NA
  expect_error(react_signal_onsets(people, rates, before = gap), "missing values or Inf")

  expect_error(react_signal_onsets(people, rates, sources = data.frame(outcome_id = "a", source = "gp")),
               "share")
  expect_error(react_signal_onsets(people, rates, sources = data.frame(
    outcome_id = "a", source = c("gp", "gp"), share = 1)), "one row per outcome_id and source")
  expect_error(react_signal_onsets(people, rates, sources = data.frame(
    outcome_id = "a", source = "gp", share = 0)), "adds up to 0")

  # no people: an empty table
  expect_identical(nrow(react_signal_onsets(people[0, ], rates)), 0L)
})

test_that("onsets for many outcomes are generated quickly", {
  skip_on_cran()
  n <- 50000L
  people <- signal_people(n, seed = 15L)
  outcomes <- sprintf("outcome_%03d", 1:100)
  rates <- expand.grid(outcome_id = outcomes, sex = c("Female", "Male"),
                       age_band = c("18-44", "45-64", "65+"), stringsAsFactors = FALSE)
  rates$rate <- 0.001 + 0.00001 * seq_len(nrow(rates))
  rates$prevalence <- 0.01 + 0.0001 * seq_len(nrow(rates))
  after <- matrix(0.4 * people$exposed, n, 100, dimnames = list(NULL, outcomes))
  elapsed <- system.time(onsets <- react_signal_onsets(people, rates, after = after, seed = 2L))[["elapsed"]]
  expect_lt(elapsed, 20)
  expect_gt(nrow(onsets), n)
  expect_false(any(duplicated(onsets[c("SUBJECT_ID", "outcome_id")])))
})
