# Cigarette smoking by age and sex -------------------------------------------------

# Percentage of men and women in each age band who smoke cigarettes now, and
# who used to smoke them regularly. Source: Health Survey for England 2019,
# Adults' health-related behaviours, Table 2, 2019 column (NHS Digital, 15
# December 2020; Open Government Licence v3.0),
# https://files.digital.nhs.uk/2E/B925DF/HSE19-Adult-health-behaviours-tab.xlsx.
# The values are the unrounded cells, to 2 decimal places. Only the differences
# between ages and sexes are used: each round keeps its own approved level.
.smoking_figures <- data.frame(
  sex = rep(c("male", "female"), each = 7L),
  age_lower = rep(c(16, 25, 35, 45, 55, 65, 75), 2L),
  current = c(22.77, 27.94, 20.67, 19.86, 14.79, 9.19, 6.30,
              19.00, 21.80, 15.96, 11.75, 14.54, 11.26, 5.56),
  former = c(4.82, 13.35, 23.30, 25.01, 34.52, 45.75, 51.04,
             2.05, 11.96, 19.95, 23.33, 27.81, 29.07, 31.17)
)

.smoking_concepts <- c(
  now = "behaviours_mobility.behaviours.current_cigarette_smoking",
  ever = "behaviours_mobility.behaviours.ever_smoked_cigarettes"
)

# The published share (0 to 1) who smoke now ("now"), or who used to smoke
# among people who don't smoke now ("ever"), at each age and sex. Ages under 16
# take the youngest band's figure, an unknown sex the mean of men and women, and
# an unknown age stays missing.
.smoking_share <- function(question, age, sex) {
  figures <- .smoking_figures
  share <- if (question == "now") figures$current / 100 else figures$former / (100 - figures$current)
  lookup <- function(which) {
    rows <- figures$sex == which
    share[rows][pmax(findInterval(age, figures$age_lower[rows]), 1L)]
  }
  male <- lookup("male")
  female <- lookup("female")
  ifelse(is.na(sex), (male + female) / 2, ifelse(sex == "male", male, female))
}

# Synthetic smoking depends on age and sex, so both questions are generated
# with that context whichever fields were selected
.smoking_context_occurrences <- function(dictionary, selected, requested_rounds) {
  rounds <- intersect(selected$round_id[selected$primary_concept_id %in% .smoking_concepts], requested_rounds)
  occurrences <- dictionary$occurrences[dictionary$occurrences$round_id %in% rounds, , drop = FALSE]
  occurrences[occurrences$primary_concept_id %in% .smoking_concepts |
                occurrences$variable %in% c("U_AGE", "U_GENDER"), , drop = FALSE]
}

# Redraw one round's "Yes" (1) and "No" (2) answers to the two smoking questions
# so that they depend on age and sex. Each keeps its share of "Yes", and the
# published odds ratios between ages and sexes hold. People who smoke now were
# not asked whether they ever smoked: the approved "not applicable" counts of
# that question equal the current smokers of every REACT-2 round. They get that
# code, and everyone who was asked gets an answer in its place.
.apply_smoking_gradient <- function(data, occurrences, source) {
  field <- lapply(.smoking_concepts, function(concept) {
    rows <- occurrences[occurrences$primary_concept_id %in% concept & occurrences$variable %in% names(data), ,
                        drop = FALSE]
    if (nrow(rows)) rows[1L, , drop = FALSE]
  })
  if (is.null(field$now)) return(data)
  n <- nrow(data)
  age <- if ("U_AGE" %in% names(data)) suppressWarnings(as.numeric(data$U_AGE)) else rep(NA_real_, n)
  age[!is.na(age) & age < 0] <- NA
  gender <- if ("U_GENDER" %in% names(data)) as.character(data$U_GENDER) else rep(NA_character_, n)
  sex <- ifelse(gender %in% "1", "male", ifelse(gender %in% "2", "female", NA_character_))

  # "Yes" (1) or "No" (2) for `rows`, with the approved share of "Yes"
  draw <- function(question, rows) {
    support <- .synthetic_support(source, field[[question]])
    answers <- match(c("1", "2"), support$values)
    if (!length(rows) || anyNA(answers)) return(NULL)
    target <- support$probability[answers[[1L]]] / sum(support$probability[answers])
    share <- .smoking_share(question, age[rows], sex[rows])
    share[is.na(share)] <- if (all(is.na(share))) target else mean(share, na.rm = TRUE)
    cells <- unique(share)
    fit <- .calibrate_condition_block(
      matrix(stats::qlogis(cells), ncol = 1L), tabulate(match(share, cells), length(cells)), target
    )
    u <- .with_stream_seed(source$seed, field[[question]]$round_id[[1L]],
                           paste0(field[[question]]$occurrence_id[[1L]], "::age_gradient"), stats::runif(n))
    ifelse(u[rows] < stats::plogis(fit$logits[match(share, cells), 1L]), 1, 2)
  }

  now <- field$now$variable[[1L]]
  rows <- which(data[[now]] %in% c(1, 2))
  value <- draw("now", rows)
  if (!is.null(value)) data[[now]][rows] <- .coerce_like(value, data[[now]])
  if (is.null(field$ever)) return(data)

  ever <- field$ever$variable[[1L]]
  asked <- data[[now]] %in% c(2, 3)
  rows <- which(asked & data[[ever]] %in% c(1, 2, -91))
  value <- draw("ever", rows)
  if (!is.null(value)) data[[ever]][rows] <- .coerce_like(value, data[[ever]])
  data[[ever]][data[[now]] %in% 1] <- .coerce_like(-91, data[[ever]])
  data
}
