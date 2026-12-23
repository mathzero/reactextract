# Smoking by age and sex, and the oldest ages, in the default synthetic profile

test_that("smoking follows the published age pattern and keeps each round's level", {
  source <- react_synthetic(n_per_round = c(REACT1_R10 = 30000L, REACT2_S5_R05 = 30000L), seed = 4L)
  result <- react_extract(source, concepts = unname(.smoking_concepts), rounds = c("REACT1_R10", "REACT2_S5_R05"),
                          progress = FALSE)
  raw <- result$raw_data
  all_fields <- react_dictionary()$occurrences
  for (round in c("react1.r10", "react2.r05")) {
    d <- raw[raw$round_id == round, ]
    suffix <- if (round == "react2.r05") "W2" else ""
    now <- d[[paste0("SMOKENOW", suffix)]]
    ever <- d[[paste0("SMOKECIG", suffix)]]
    # people who smoke now were not asked whether they ever smoked
    expect_true(all(is.na(ever[now %in% 1]) | ever[now %in% 1] == -91), label = round)
    expect_false(any(ever[now %in% c(2, 3)] %in% -91), label = round)
    # the approved share of "Yes" is kept
    occurrence <- all_fields[all_fields$round_id == round & all_fields$variable == paste0("SMOKENOW", suffix), ]
    support <- .synthetic_support(source, occurrence)
    yes <- support$probability[support$values == "1"] / sum(support$probability[support$values %in% c("1", "2")])
    answered <- now %in% c(1, 2)
    expect_lt(abs(mean(now[answered] == 1) - yes), 0.01, label = round)
  }
})

test_that("current smoking falls and past smoking rises with age", {
  source <- react_synthetic(n_per_round = c(REACT2_S5_R05 = 40000L), seed = 5L)
  fields <- react_dictionary()$occurrences
  wanted <- unique(fields$primary_concept_id[fields$variable %in% c("SMOKENOWW2", "SMOKECIGW2", "U_AGE", "U_GENDER")])
  raw <- react_extract(source, concepts = wanted, rounds = "REACT2_S5_R05", progress = FALSE)$raw_data
  young <- raw$U_AGE %in% 25:34
  old <- raw$U_AGE %in% 75:120
  yes <- function(value, keep) mean(value[keep & value %in% c(1, 2)] == 1)
  expect_gt(yes(raw$SMOKENOWW2, young), 2 * yes(raw$SMOKENOWW2, old))
  expect_gt(yes(raw$SMOKECIGW2, old), 1.5 * yes(raw$SMOKECIGW2, young))
  # men smoke more than women in middle age
  middle <- raw$U_AGE %in% 45:54
  expect_gt(yes(raw$SMOKENOWW2, middle & raw$U_GENDER %in% 1), yes(raw$SMOKENOWW2, middle & raw$U_GENDER %in% 2))
  # the oldest band thins out: about 36% of people aged 85 or over are 90 or over, and under 1% are 100 or over
  oldest <- raw$U_AGE[raw$U_AGE %in% 85:120]
  expect_gt(mean(oldest >= 90), 0.25)
  expect_lt(mean(oldest >= 90), 0.47)
  expect_lt(mean(oldest >= 100), 0.05)
  # the same answers whether or not age is asked for
  alone <- react_extract(source, concepts = unname(.smoking_concepts), rounds = "REACT2_S5_R05", progress = FALSE)
  expect_identical(alone$raw_data$SMOKENOWW2, raw$SMOKENOWW2)
  expect_identical(alone$raw_data$SMOKECIGW2, raw$SMOKECIGW2)
})

test_that("the published smoking shares are looked up by age and sex", {
  expect_equal(.smoking_share("now", c(20, 80), c("male", "female")), c(0.2277, 0.0556))
  expect_equal(.smoking_share("now", 12, "male"), 0.2277)
  expect_equal(.smoking_share("now", 30, NA), (0.2794 + 0.2180) / 2)
  expect_equal(.smoking_share("ever", 80, "male"), 0.5104 / (1 - 0.063))
  expect_true(is.na(.smoking_share("now", NA, "male")))
  weights <- .oldest_age_weights(85:120)
  expect_true(all(weights >= 0))
  expect_equal(sum(weights[6:36]) / sum(weights), 0.36, tolerance = 0.03)
  expect_lt(sum(weights[16:36]) / sum(weights), 0.012)
})
