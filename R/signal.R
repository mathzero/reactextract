# Planted signal for synthetic data ---------------------------------------------
#
# Four small building blocks for writing a known signal into synthetic data:
# a linear predictor from a table of paths, a latent score with a chosen share
# of explained variance, a binary variable with a chosen prevalence, and onset
# dates of outcomes with a chosen hazard ratio before and after a date.
# Nothing here reads REACT data or holds a REACT-derived number.

# One whole-number seed, as the other generators take it.
.signal_seed <- function(seed) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) || seed != floor(seed) ||
      abs(seed) > .Machine$integer.max) {
    stop("`seed` must be one whole number within the integer range.", call. = FALSE)
  }
  as.integer(seed)
}

# Run `code` in a named random stream. The stream's seed depends only on
# `seed` and `stream`, so a draw does not depend on what was drawn before it,
# and the global random number state is left unchanged.
.signal_with_seed <- function(seed, stream, code) {
  .hes_with_seed(.stable_stream_seed(seed, "react_signal", stream), code)
}

.signal_need_columns <- function(x, columns, name) {
  if (!is.data.frame(x)) stop("`", name, "` must be a data frame.", call. = FALSE)
  absent <- setdiff(columns, names(x))
  if (length(absent) > 0L) {
    stop("`", name, "` needs column(s): ", paste(absent, collapse = ", "), call. = FALSE)
  }
  invisible(x)
}

# A numeric vector or matrix as a matrix, with what is needed to give the
# result the shape of the input. Each column has a stream name: its column
# name when the matrix has column names, otherwise its position.
.signal_columns <- function(x, name) {
  if (is.data.frame(x)) x <- as.matrix(x)
  is_vector <- is.null(dim(x))
  if (!(is.numeric(x) || is.logical(x)) || length(dim(x)) > 2L) {
    stop("`", name, "` must be a numeric vector or matrix.", call. = FALSE)
  }
  labels <- if (is_vector) names(x) else rownames(x)
  values <- if (is_vector) matrix(as.numeric(x), ncol = 1L) else x
  storage.mode(values) <- "double"
  if (nrow(values) == 0L || ncol(values) == 0L) {
    stop("`", name, "` has no values.", call. = FALSE)
  }
  if (anyNA(values)) stop("`", name, "` has missing values.", call. = FALSE)
  columns <- colnames(values)
  if (!is.null(columns) && (anyNA(columns) || any(!nzchar(columns)) || anyDuplicated(columns))) {
    stop("Column names of `", name, "` must be unique and not empty.", call. = FALSE)
  }
  streams <- if (is.null(columns)) as.character(seq_len(ncol(values))) else columns
  list(values = values, is_vector = is_vector, labels = labels, columns = columns, streams = streams)
}

# One value per column from a scalar or a vector with one value per column.
.signal_per_column <- function(x, columns, name, lower, upper, open) {
  count <- length(columns$streams)
  if (!is.numeric(x) || !length(x) %in% c(1L, count) || anyNA(x)) {
    stop("`", name, "` must be one number, or one per column of `predictor`.", call. = FALSE)
  }
  outside <- if (open) x <= lower | x >= upper else x < lower | x > upper
  if (any(outside)) {
    stop("`", name, "` must be ", if (open) "strictly " else "", "between ", lower, " and ", upper, ".",
         call. = FALSE)
  }
  if (!is.null(names(x)) && !is.null(columns$columns) && length(x) == count) {
    if (!setequal(names(x), columns$columns)) {
      stop("Names of `", name, "` do not match the column names of `predictor`.", call. = FALSE)
    }
    x <- x[columns$columns]
  }
  rep_len(as.numeric(x), count)
}

# Give a result matrix the shape and names of the input it was made from.
.signal_reshape <- function(values, columns) {
  if (columns$is_vector) {
    out <- values[, 1L]
    names(out) <- columns$labels
    return(out)
  }
  dimnames(values) <- list(columns$labels, columns$columns)
  values
}

#' Linear predictors from a table of paths
#'
#' Adds up, for each node of a signal model, the effects of the variables
#' that point into it. With paths `age_z -> inflammation` (effect 0.4) and
#' `smoker -> inflammation` (effect 0.3), the predictor of `inflammation` is
#' `0.4 * age_z + 0.3 * smoker` for each person.
#'
#' One call works out one layer of a model. A `from` that is itself a node
#' (for example a latent score that feeds a symptom) must already be a column
#' of `data`: make it with [react_signal_latent()] or [react_signal_binary()],
#' add it to `data`, then call again for the next layer. Only paths into the
#' requested `to` nodes are read, so one table can hold every layer.
#'
#' See `inst/SIGNAL.md` for the whole model. **Synthetic data are for learning
#' and writing code, not for findings.**
#'
#' @param data A data frame with one row per person.
#' @param paths A data frame with one row per path and columns `from` (a
#'   numeric or logical column of `data`), `to` (the node the path points
#'   into) and `effect` (the coefficient). Other columns are ignored. Paths
#'   that repeat a `from` and `to` are added together.
#' @param to Nodes to return. Defaults to every `to` in `paths`, in order of
#'   first appearance. A node with no path into it is a column of zeros.
#' @param missing What to do with a missing value in a `from` column:
#'   `"error"` (default) stops, `"zero"` counts it as 0.
#'
#' @return A numeric matrix with one row per row of `data` and one column per
#'   node, named by `to`.
#' @examples
#' people <- data.frame(age_z = c(-1, 0, 1), smoker = c(TRUE, FALSE, TRUE))
#' paths <- data.frame(
#'   from = c("age_z", "smoker", "age_z"),
#'   to = c("inflammation", "inflammation", "airway"),
#'   effect = c(0.4, 0.3, -0.2)
#' )
#' react_signal_predictor(people, paths)
#' @export
react_signal_predictor <- function(data, paths, to = NULL, missing = c("error", "zero")) {
  missing <- match.arg(missing)
  if (!is.data.frame(data)) stop("`data` must be a data frame.", call. = FALSE)
  .signal_need_columns(paths, c("from", "to", "effect"), "paths")
  from <- as.character(paths$from)
  node <- as.character(paths$to)
  effect <- paths$effect
  if (anyNA(from) || anyNA(node)) stop("`paths$from` and `paths$to` must not be missing.", call. = FALSE)
  if (!is.numeric(effect) || any(!is.finite(effect))) {
    stop("`paths$effect` must be numeric, with no missing or infinite values.", call. = FALSE)
  }
  if (is.null(to)) {
    to <- unique(node)
  } else {
    to <- as.character(to)
    if (anyNA(to) || anyDuplicated(to)) stop("`to` must be unique node names.", call. = FALSE)
  }

  used <- which(node %in% to)
  sources <- unique(from[used])
  absent <- setdiff(sources, names(data))
  if (length(absent) > 0L) {
    stop("`paths$from` names column(s) not in `data`: ", paste(absent, collapse = ", "), call. = FALSE)
  }
  wrong <- sources[!vapply(sources, function(column) {
    is.numeric(data[[column]]) || is.logical(data[[column]])
  }, logical(1L))]
  if (length(wrong) > 0L) {
    stop("`paths$from` column(s) are not numeric or logical: ", paste(wrong, collapse = ", "),
         ". Recode them first, for example as 0/1 columns.", call. = FALSE)
  }

  out <- matrix(0, nrow = nrow(data), ncol = length(to), dimnames = list(NULL, to))
  for (column in sources) {
    x <- as.numeric(data[[column]])
    gaps <- is.na(x)
    if (any(gaps)) {
      if (missing == "error") {
        stop("`data$", column, "` has missing values. Fill them, or use `missing = \"zero\"`.",
             call. = FALSE)
      }
      x[gaps] <- 0
    }
    for (path in used[from[used] == column]) {
      target <- match(node[[path]], to)
      out[, target] <- out[, target] + effect[[path]] * x
    }
  }
  out
}

#' Latent scores with a chosen share of explained variance
#'
#' Turns a linear predictor into a standardised latent score:
#' `sqrt(share) * z(predictor) + sqrt(1 - share) * noise`, where `z()`
#' standardises to mean 0 and standard deviation 1 and the noise is standard
#' normal. The score has mean 0 and variance about 1, and the predictor
#' explains `share` of that variance. A predictor that does not vary gives
#' pure noise, whatever `share` is.
#'
#' Each column has its own random stream, named by its column name (or by its
#' position when there are no column names). A column therefore gets the same
#' noise whichever other columns are passed with it. Two calls with the same
#' seed and the same column name (or two vectors) share their noise: give
#' separate calls separate seeds, or pass one matrix with named columns.
#'
#' @param predictor A numeric vector, or a matrix with one row per person and
#'   one column per latent, such as [react_signal_predictor()] returns.
#' @param share Share of the score's variance explained by the predictor,
#'   between 0 and 1: one number, or one per column.
#' @param seed Random seed. The same predictor, share and seed always give the
#'   same scores, and the global random number state is left unchanged.
#'
#' @return Scores in the shape of `predictor`, with its names.
#' @examples
#' predictor <- cbind(inflammation = c(0.2, -0.4, 1.1, 0.3), airway = c(0, 1, 0, 1))
#' react_signal_latent(predictor, share = c(0.3, 0.1), seed = 7)
#' @export
react_signal_latent <- function(predictor, share = 0.3, seed = 1L) {
  seed <- .signal_seed(seed)
  columns <- .signal_columns(predictor, "predictor")
  if (any(!is.finite(columns$values))) stop("`predictor` has infinite values.", call. = FALSE)
  share <- .signal_per_column(share, columns, "share", 0, 1, open = FALSE)
  out <- columns$values
  n <- nrow(out)
  for (j in seq_len(ncol(out))) {
    noise <- .signal_with_seed(seed, paste0("latent\r", columns$streams[[j]]), stats::rnorm(n))
    x <- out[, j]
    centre <- mean(x)
    spread <- if (n > 1L) stats::sd(x) else 0
    out[, j] <- if (spread <= 1e-12 * max(1, abs(centre))) {
      noise
    } else {
      sqrt(share[[j]]) * (x - centre) / spread + sqrt(1 - share[[j]]) * noise
    }
  }
  .signal_reshape(out, columns)
}

# The intercept that gives log-odds offsets `x` the mean probability
# `prevalence`. Offsets of -Inf and Inf are people who never and always have
# the variable.
.signal_intercept <- function(x, prevalence) {
  finite <- x[is.finite(x)]
  always <- sum(x == Inf)
  target <- (prevalence * length(x) - always) / length(finite)
  if (length(finite) == 0L || target <= 0 || target >= 1) {
    stop("`prevalence` cannot be reached with these infinite values of `predictor`.", call. = FALSE)
  }
  bounds <- stats::qlogis(target) - rev(range(finite))
  if (bounds[[2L]] - bounds[[1L]] < 1e-12) return(bounds[[1L]])
  gap <- function(a) mean(stats::plogis(a + finite)) - target
  stats::uniroot(gap, bounds + c(-1, 1), tol = 1e-12)$root
}

#' Binary variables with a chosen prevalence
#'
#' Draws a 0/1 variable from log-odds offsets. For each column, an intercept
#' `a` is solved so that the mean of `plogis(a + predictor)` over the people
#' equals `prevalence`; each person is then drawn with their own probability.
#' The offsets set who is more likely to have the variable, and `prevalence`
#' sets how many do.
#'
#' An offset of `-Inf` marks someone who cannot have the variable and `Inf`
#' someone who always has it; `prevalence` still refers to all the people.
#' To calibrate within a subgroup, pass only that subgroup's rows.
#'
#' Random streams are named as in [react_signal_latent()]: one per column, by
#' column name or position, so separate calls with the same seed and column
#' name share their random numbers.
#'
#' @param predictor A numeric vector, or a matrix with one row per person and
#'   one column per variable, of log-odds offsets.
#' @param prevalence Target mean probability, strictly between 0 and 1: one
#'   number, or one per column.
#' @param seed Random seed. The same input and seed always give the same
#'   draws, and the global random number state is left unchanged.
#'
#' @return Integer 0/1 values in the shape of `predictor`, with its names. The
#'   attribute `"intercept"` holds the solved intercept of each column.
#' @examples
#' offsets <- cbind(fatigue = c(0, 0.5, 1, -0.5), cough = c(0.2, 0, 0, 0.4))
#' drawn <- react_signal_binary(offsets, prevalence = c(0.4, 0.2), seed = 7)
#' attr(drawn, "intercept")
#' @export
react_signal_binary <- function(predictor, prevalence, seed = 1L) {
  seed <- .signal_seed(seed)
  columns <- .signal_columns(predictor, "predictor")
  prevalence <- .signal_per_column(prevalence, columns, "prevalence", 0, 1, open = TRUE)
  x <- columns$values
  n <- nrow(x)
  out <- matrix(0L, nrow = n, ncol = ncol(x))
  intercept <- numeric(ncol(x))
  for (j in seq_len(ncol(x))) {
    intercept[[j]] <- .signal_intercept(x[, j], prevalence[[j]])
    uniform <- .signal_with_seed(seed, paste0("binary\r", columns$streams[[j]]), stats::runif(n))
    out[, j] <- as.integer(uniform < stats::plogis(intercept[[j]] + x[, j]))
  }
  out <- .signal_reshape(out, columns)
  attr(out, "intercept") <- stats::setNames(intercept, columns$columns)
  out
}

.signal_onset_reserved <- c("SUBJECT_ID", "change", "end", "outcome_id", "rate", "prevalence")

.signal_onset_people <- function(people) {
  .signal_need_columns(people, c("SUBJECT_ID", "change", "end"), "people")
  if (anyNA(people$SUBJECT_ID)) stop("`people$SUBJECT_ID` has missing values.", call. = FALSE)
  if (anyDuplicated(people$SUBJECT_ID)) {
    stop("`people` must have one row per SUBJECT_ID.", call. = FALSE)
  }
  for (column in c("change", "end")) {
    if (!inherits(people[[column]], "Date")) {
      stop("`people$", column, "` must be a Date (use `as.Date()`).", call. = FALSE)
    }
  }
  if (anyNA(people$end)) stop("`people$end` has missing values.", call. = FALSE)
  people
}

.signal_onset_rates <- function(rates) {
  .signal_need_columns(rates, c("outcome_id", "rate"), "rates")
  if (nrow(rates) == 0L) stop("`rates` has no rows.", call. = FALSE)
  rates$outcome_id <- as.character(rates$outcome_id)
  if (anyNA(rates$outcome_id) || any(!nzchar(rates$outcome_id))) {
    stop("`rates$outcome_id` must not be missing or empty.", call. = FALSE)
  }
  if (!is.numeric(rates$rate) || any(!is.finite(rates$rate)) || any(rates$rate < 0)) {
    stop("`rates$rate` must be numeric, 0 or more, with no missing or infinite values.", call. = FALSE)
  }
  if ("prevalence" %in% names(rates)) {
    known <- rates$prevalence[!is.na(rates$prevalence)]
    if (!(is.numeric(rates$prevalence) || all(is.na(rates$prevalence))) || any(known < 0 | known >= 1)) {
      stop("`rates$prevalence` must be numeric, at least 0 and below 1 (or NA to use `rate`).",
           call. = FALSE)
    }
    rates$prevalence <- as.numeric(rates$prevalence)
  } else {
    rates$prevalence <- NA_real_
  }
  rates
}

# Log hazard ratios as a matrix with one row per person and one named column
# per outcome, or NULL.
.signal_onset_effects <- function(x, name, n, outcomes) {
  if (is.null(x)) return(NULL)
  if (is.data.frame(x)) x <- as.matrix(x)
  if (!is.matrix(x) || !is.numeric(x)) {
    stop("`", name, "` must be a numeric matrix with one row per person.", call. = FALSE)
  }
  if (nrow(x) != n) {
    stop("`", name, "` has ", nrow(x), " row(s), but `people` has ", n, ".", call. = FALSE)
  }
  columns <- colnames(x)
  if (ncol(x) > 0L && (is.null(columns) || anyNA(columns) || anyDuplicated(columns))) {
    stop("`", name, "` needs unique column names: the outcome_id of each column.", call. = FALSE)
  }
  unknown <- setdiff(columns, outcomes)
  if (length(unknown) > 0L) {
    stop("`", name, "` has column(s) that are not an outcome_id in `rates`: ",
         paste(utils::head(unknown, 10L), collapse = ", "),
         if (length(unknown) > 10L) ", ..." else "", call. = FALSE)
  }
  if (anyNA(x) || any(x == Inf)) {
    stop("`", name, "` must not have missing values or Inf.", call. = FALSE)
  }
  x
}

# Sources that first record each outcome: for each outcome the source names in
# sorted order and the cumulative shares, so the draw does not depend on the
# row order of `sources`.
.signal_onset_sources <- function(sources) {
  if (is.null(sources)) return(NULL)
  .signal_need_columns(sources, c("outcome_id", "source", "share"), "sources")
  outcome <- as.character(sources$outcome_id)
  source <- as.character(sources$source)
  share <- sources$share
  if (anyNA(outcome) || anyNA(source)) {
    stop("`sources$outcome_id` and `sources$source` must not be missing.", call. = FALSE)
  }
  if (!is.numeric(share) || any(!is.finite(share)) || any(share < 0)) {
    stop("`sources$share` must be numeric, 0 or more, with no missing or infinite values.",
         call. = FALSE)
  }
  if (anyDuplicated(paste(outcome, source, sep = "\r"))) {
    stop("`sources` must have one row per outcome_id and source.", call. = FALSE)
  }
  lapply(split(seq_along(outcome), outcome), function(rows) {
    rows <- rows[order(source[rows], method = "radix")]
    if (sum(share[rows]) <= 0) {
      stop("`sources$share` adds up to 0 for outcome ", outcome[[rows[[1L]]]], ".", call. = FALSE)
    }
    rows <- rows[share[rows] > 0]
    list(source = source[rows], upper = cumsum(share[rows]) / sum(share[rows]))
  })
}

# Match each person to a row of `rates`, one outcome at a time. `strata` are
# the columns that `people` and `rates` share. A row of `rates` applies to a
# person when each of its stratifying values equals the person's (compared as
# text); NA in a row means "any". Among the rows that apply, the one with the
# most stratifying values wins. Returns a function that takes the rows of one
# outcome and gives each person's row of `rates`, or NA.
.signal_onset_matcher <- function(people, rates, strata) {
  n <- nrow(people)
  if (length(strata) == 0L) {
    duplicated_outcome <- rates$outcome_id[duplicated(rates$outcome_id)]
    if (length(duplicated_outcome) > 0L) {
      stop("`rates` has more than one row for outcome ", duplicated_outcome[[1L]],
           ", and no stratifying column that is also in `people`.", call. = FALSE)
    }
    return(function(rows) rep_len(rows, n))
  }
  as_text <- function(x) {
    x <- as.character(x)
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  }
  rate_values <- lapply(rates[strata], as_text)
  people_values <- lapply(people[strata], as_text)
  given <- !vapply(rate_values, is.na, logical(nrow(rates)))
  dim(given) <- c(nrow(rates), length(strata))
  pattern <- apply(given, 1L, function(row) paste(as.integer(row), collapse = ""))
  detail <- rowSums(given)
  key_of <- function(values, columns, rows) {
    if (length(columns) == 0L) return(rep_len("", length(rows)))
    do.call(paste, c(lapply(values[columns], `[`, rows), sep = "\r"))
  }
  row_key <- character(nrow(rates))
  for (one in unique(pattern)) {
    rows <- which(pattern == one)
    row_key[rows] <- key_of(rate_values, which(given[rows[[1L]], ]), rows)
  }
  clash <- duplicated(paste(rates$outcome_id, pattern, row_key, sep = "\r"))
  if (any(clash)) {
    stop("`rates` has more than one row for outcome ", rates$outcome_id[which(clash)[[1L]]],
         " in the same stratum (stratifying columns: ", paste(strata, collapse = ", "), ").",
         call. = FALSE)
  }

  # Each person's stratum under one pattern, as a position in `levels`; worked
  # out once per pattern and reused for every outcome.
  cache <- new.env(parent = emptyenv())
  people_code <- function(one) {
    if (!is.null(cache[[one]])) return(cache[[one]])
    columns <- which(strsplit(one, "", fixed = TRUE)[[1L]] == "1")
    key <- key_of(people_values, columns, seq_len(n))
    for (column in columns) key[is.na(people_values[[column]])] <- NA_character_
    levels <- unique(key[!is.na(key)])
    cache[[one]] <- list(levels = levels, code = match(key, levels))
    cache[[one]]
  }

  function(rows) {
    matched <- rep_len(NA_integer_, n)
    matched_detail <- rep_len(NA_integer_, n)
    patterns <- unique(pattern[rows])
    patterns <- patterns[order(-detail[rows][match(patterns, pattern[rows])], patterns, method = "radix")]
    for (one in patterns) {
      rows_one <- rows[pattern[rows] == one]
      detail_one <- detail[rows_one[[1L]]]
      open <- is.na(matched)
      # A person already matched at this level of detail could also match here;
      # two equally specific rows must not both apply to one person.
      tied <- !open & matched_detail == detail_one
      if (!any(open) && !any(tied)) next
      coded <- people_code(one)
      lookup <- rep_len(NA_integer_, length(coded$levels))
      position <- match(row_key[rows_one], coded$levels)
      lookup[position[!is.na(position)]] <- rows_one[!is.na(position)]
      found <- lookup[coded$code]
      if (any(tied & !is.na(found))) {
        stop("`rates` has two equally specific rows for outcome ", rates$outcome_id[rows_one[[1L]]],
             " that both apply to the same person (stratifying columns: ",
             paste(strata, collapse = ", "), "). Fill in the other column in one of them.",
             call. = FALSE)
      }
      matched_detail[open & !is.na(found)] <- detail_one
      matched[open] <- found[open]
    }
    matched
  }
}

#' Onset dates of outcomes with a planted hazard ratio
#'
#' Draws, for each person and each outcome, at most one onset date from a
#' piecewise-exponential model: a baseline rate, a log hazard ratio that
#' applies before the person's `change` date (their infection, say) and
#' another that applies from it. Written into records so that the first record
#' of an outcome is on its onset date, the hazard ratios planted here are the
#' hazard ratios for "first record of the outcome".
#'
#' @section Model:
#' For one person and one outcome, with `rate` and `prevalence` from the
#' person's row of `rates` and log hazard ratios `b` (before) and `a` (after):
#'
#' - **Before**, over `[start, change)`: the chance of an onset is
#'   `1 - (1 - prevalence)^exp(b)`, and its date follows a constant hazard over
#'   the window. So `prevalence` is the chance that a reference person
#'   (`b = 0`) has had the onset by `change`, however long their window is.
#'   Without a `prevalence`, the hazard before `change` is `rate * exp(b)`.
#' - **After**, over `[change, end)`, for people with no earlier onset: the
#'   time to onset is exponential with hazard `rate * exp(a)` per year, kept
#'   if it falls before `end`. A person is at risk for `end - change` days,
#'   and an onset can fall on `change` itself but not on `end`.
#'
#' A year is 365.25 days and dates are whole days. No onset is dated before
#' `start` or after `end`.
#'
#' - `change` on or before `start`: no before-window; the after-window runs
#'   from `start`.
#' - `change` missing: the whole of `[start, end]` is a before-window
#'   (`prevalence`, if given, is then the chance over that window).
#' - `end` before `change`: no after-window, and a before-onset dated after
#'   `end` is dropped.
#'
#' @section Rates by stratum:
#' Columns that `people` and `rates` share, other than the ones named here,
#' are stratifying columns (for example `age_band` and `sex`). A row of
#' `rates` applies to a person when each of its stratifying values equals the
#' person's, compared as text; a missing value in a row of `rates` means
#' "any". Where several rows apply, the one with the most stratifying values
#' is used, so an outcome's row with every stratifying column missing is its
#' fallback. Two equally specific rows that both apply to one person (one
#' giving only `sex` and one giving only `age_band`, say) are an error. A
#' person with no applicable row for an outcome has no onset of
#' it. Strata are fixed for a person: nobody changes age band during
#' follow-up, and ages are not cut into bands for you.
#'
#' @param people A data frame with one row per person: `SUBJECT_ID`, `change`
#'   (Date on which the hazard may change; may be missing), `end` (Date on
#'   which follow-up ends), and any stratifying columns.
#' @param rates A data frame with `outcome_id`, `rate` (onsets per person-year
#'   from `change` for a reference person; 12 per 1,000 person-years is
#'   `0.012`), optionally `prevalence` (chance that a reference person has the
#'   onset in `[start, change)`; where absent or missing, `rate` also applies
#'   before `change`), and any stratifying columns.
#' @param before,after Numeric matrices of log hazard ratios, one row per row
#'   of `people` in the same order and one column per outcome, named by
#'   `outcome_id`. A missing matrix or column means 0; `-Inf` means the person
#'   cannot have the onset in that window.
#' @param sources Optional data frame with `outcome_id`, `source` and `share`:
#'   the sources that can record an outcome first (for example `gp`,
#'   `hes_apc`, `hes_op`, `deaths`) and their relative shares. Each onset is
#'   given one of its outcome's sources at random with those shares.
#' @param start Date from which onsets can happen.
#' @param seed Random seed. The result depends on the seed, the order of the
#'   rows of `people` and each `outcome_id`, and not on the order of the rows
#'   of `rates` or `sources` or on which other outcomes are simulated. The
#'   global random number state is left unchanged.
#'
#' @return A data frame with one row per onset: `SUBJECT_ID`, `outcome_id`,
#'   `onset_date` (Date), `period` (`"before"` or `"after"`) and `source`
#'   (missing when `sources` is `NULL` or has no row for the outcome). Rows are
#'   in order of `outcome_id`, then of `people`.
#' @examples
#' people <- data.frame(
#'   SUBJECT_ID = 1:500,
#'   change = as.Date("2021-01-01") + 0:499,
#'   end = as.Date("2023-03-31"),
#'   sex = rep(c("Female", "Male"), 250)
#' )
#' rates <- data.frame(
#'   outcome_id = c("asthma", "asthma", "stroke"),
#'   sex = c("Female", "Male", NA),
#'   rate = c(0.012, 0.008, 0.004),
#'   prevalence = c(0.10, 0.08, 0.01)
#' )
#' after <- cbind(stroke = rep(c(0, log(2)), each = 250))
#' sources <- data.frame(
#'   outcome_id = c("asthma", "stroke", "stroke"),
#'   source = c("gp", "hes_apc", "deaths"),
#'   share = c(1, 0.8, 0.2)
#' )
#' onsets <- react_signal_onsets(people, rates, after = after, sources = sources, seed = 7)
#' table(onsets$outcome_id, onsets$period)
#' @export
react_signal_onsets <- function(people, rates, before = NULL, after = NULL, sources = NULL,
                                start = as.Date("2000-01-01"), seed = 1L) {
  seed <- .signal_seed(seed)
  if (!inherits(start, "Date") || length(start) != 1L || is.na(start)) {
    stop("`start` must be one Date.", call. = FALSE)
  }
  people <- .signal_onset_people(people)
  rates <- .signal_onset_rates(rates)
  n <- nrow(people)
  outcomes <- sort(unique(rates$outcome_id), method = "radix")
  before <- .signal_onset_effects(before, "before", n, outcomes)
  after <- .signal_onset_effects(after, "after", n, outcomes)
  sources <- .signal_onset_sources(sources)
  strata <- setdiff(intersect(names(rates), names(people)), .signal_onset_reserved)
  matcher <- .signal_onset_matcher(people, rates, strata)

  # Whole days since 1970. The before-window has `before_days` days from
  # `start`; the after-window runs for `after_days` days from `origin`.
  start_day <- floor(as.numeric(start))
  change_day <- floor(as.numeric(people$change))
  end_day <- floor(as.numeric(people$end))
  no_change <- is.na(change_day)
  before_days <- pmax(ifelse(no_change, end_day - start_day + 1, change_day - start_day), 0)
  origin <- pmax(change_day, start_day)
  after_days <- ifelse(no_change, -1, end_day - origin)

  rows_by_outcome <- split(seq_len(nrow(rates)), rates$outcome_id)
  found <- vector("list", length(outcomes))
  for (k in seq_along(outcomes)) {
    outcome <- outcomes[[k]]
    row <- matcher(rows_by_outcome[[outcome]])
    rate <- rates$rate[row]
    prevalence <- rates$prevalence[row]
    draws <- .signal_with_seed(seed, paste0("onset\r", outcome), {
      list(before = stats::rexp(n), after = stats::rexp(n))
    })

    # Before: the cumulative hazard over the window, and the onset as a
    # fraction of the window (an onset needs a fraction below 1).
    hazard <- 0 - log1p(-prevalence)
    by_rate <- is.na(prevalence)
    hazard[by_rate] <- rate[by_rate] * before_days[by_rate] / 365.25
    if (outcome %in% colnames(before)) hazard <- hazard * exp(before[, outcome])
    fraction <- draws$before / hazard
    early <- !is.na(fraction) & hazard > 0 & fraction < 1 & before_days > 0
    early_day <- start_day + pmin(floor(fraction * before_days), before_days - 1)
    keep_early <- which(early & early_day <= end_day)

    # After: exponential time from the change date, for people with no
    # earlier onset, kept within follow-up.
    hazard <- rate
    if (outcome %in% colnames(after)) hazard <- hazard * exp(after[, outcome])
    wait <- draws$after / hazard * 365.25
    keep_late <- which(!early & !is.na(wait) & hazard > 0 & wait <= after_days)

    index <- c(keep_early, keep_late)
    if (length(index) == 0L) next
    period <- rep(c("before", "after"), c(length(keep_early), length(keep_late)))
    day <- c(early_day[keep_early], origin[keep_late] + floor(wait[keep_late]))
    source <- rep_len(NA_character_, length(index))
    if (!is.null(sources[[outcome]])) {
      uniform <- .signal_with_seed(seed, paste0("source\r", outcome), stats::runif(n))
      choice <- findInterval(uniform[index], sources[[outcome]]$upper) + 1L
      source <- sources[[outcome]]$source[pmin(choice, length(sources[[outcome]]$source))]
    }
    order_people <- order(index)
    found[[k]] <- list(index = index[order_people], outcome = rep_len(k, length(index)),
                       day = day[order_people], period = period[order_people],
                       source = source[order_people])
  }

  pick <- function(name) unlist(lapply(found, `[[`, name), use.names = FALSE)
  index <- pick("index")
  if (is.null(index)) index <- integer()
  data.frame(
    SUBJECT_ID = people$SUBJECT_ID[index],
    outcome_id = outcomes[as.integer(pick("outcome"))],
    onset_date = structure(as.numeric(pick("day")), class = "Date"),
    period = as.character(pick("period")),
    source = as.character(pick("source")),
    stringsAsFactors = FALSE
  )
}
