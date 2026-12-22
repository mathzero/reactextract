# Supplied anchors, onset dates and planted signal for the synthetic Clinical Study --

# Supplied anchors and onset dates ---------------------------------------------------

# Columns of a `people` data frame that fix a registrant's anchors, by anchor.
# The ethnicity anchor has its own column because `ethnicity` already holds
# the reactextract label or HES code that react_hes() reads.
.clinical_supplied_columns <- c(lc_group = "lc_group", route = "route", study = "study",
                                ethnicity = "ethnicity_group")

# Attach the supplied anchors (as `supplied_<anchor>`, NA where none),
# `onset_date` and `survey_date` to the population by SUBJECT_ID. .hes_people() keeps only the
# columns react_hes() reads, so they are taken from `people` again here.
.clinical_attach_supplied <- function(population, people) {
  n <- nrow(population)
  supplied <- is.data.frame(people) && "SUBJECT_ID" %in% names(people)
  at <- if (supplied) match(population$SUBJECT_ID, people$SUBJECT_ID) else rep(NA_integer_, n)
  for (anchor in names(.clinical_supplied_columns)) {
    column <- .clinical_supplied_columns[[anchor]]
    value <- rep(NA_character_, n)
    if (supplied && column %in% names(people)) value <- as.character(people[[column]])[at]
    population[[paste0("supplied_", anchor)]] <- value
  }
  for (column in c("onset_date", "survey_date")) {
    value <- rep(as.Date(NA), n)
    if (supplied && column %in% names(people)) {
      if (!inherits(people[[column]], "Date")) {
        stop("`people$", column, "` must be a Date column.", call. = FALSE)
      }
      value <- people[[column]][at]
    }
    population[[column]] <- value
  }
  population
}

# Supplied anchor values must be levels of the profile's anchors
.clinical_check_supplied <- function(population, profile) {
  for (anchor in names(.clinical_supplied_columns)) {
    value <- population[[paste0("supplied_", anchor)]]
    value <- unique(value[!is.na(value)])
    if (length(value) == 0L) next
    column <- .clinical_supplied_columns[[anchor]]
    levels <- if (anchor %in% names(profile$anchors)) .clinical_stratum_labels(profile, anchor) else character()
    unknown <- setdiff(value, levels)
    if (length(unknown) > 0L) {
      stop("`people$", column, "` has value(s) that aren't levels of the clinical profile's ", anchor,
           " anchor: ", paste(utils::head(unknown, 10L), collapse = ", "), ". Levels are: ",
           if (length(levels) == 0L) "(none: the profile has no such anchor)" else paste(levels, collapse = ", "),
           ".", call. = FALSE)
    }
  }
  invisible(population)
}

# The supplied values of the people at `index` of `pool`, by anchor (NULL
# where the pool has none, as for a branch's invented people)
.clinical_supplied_rows <- function(pool, index) {
  out <- list()
  for (anchor in names(.clinical_supplied_columns)) {
    value <- pool[[paste0("supplied_", anchor)]]
    if (!is.null(value)) out[[anchor]] <- value[index]
  }
  for (column in c("onset_date", "survey_date")) {
    out[[column]] <- if (is.null(pool[[column]])) rep(as.Date(NA), length(index)) else pool[[column]][index]
  }
  out
}

# The first and last day a date column was released for: its months with a
# count (or else its month quantiles), placeholders left out. NULL when the
# profile gives neither.
.clinical_date_window <- function(profile, tables, key) {
  table <- tables$profile_table[tables$table == sub(":[^:]*$", "", key)][1L]
  column <- sub("^.*:", "", key)
  months <- .clinical_rows(profile$date_months, table, column)
  months <- months[months$stratum_var == "all" & !is.na(months$level) & !is.na(months$n_rows) &
                     months$n_rows > 0, , drop = FALSE]
  level <- months$level
  if (length(level) == 0L) {
    summary <- .clinical_rows(profile$date_summary, table, column)
    if (nrow(summary) > 0L) level <- unlist(summary[1L, .clinical_quantile_columns], use.names = FALSE)
  }
  level <- level[!is.na(level) & !.clinical_placeholder_month(level)]
  first <- as.Date(paste0(level, "-01"), optional = TRUE)
  first <- first[!is.na(first)]
  if (length(first) == 0L) return(NULL)
  c(min(first), as.Date(format(max(first) + 31, "%Y-%m-01")) - 1)
}

# End dates of an interval for people whose onset date was supplied: the
# start date plus an interval read from the released quantiles at `u`, with
# `u` squeezed into the part of the interval's distribution that puts the end
# date inside `window` (the dates the end date was released for). Where no
# interval does that (an onset too late or too early for the window), the
# nearest 1% of intervals is used, so an end date is never before its start.
# `after` (one date per person, or NULL) is a date the end date must follow,
# such as the REACT survey a person was recruited from.
.clinical_onset_interval <- function(start, u, values, window, after = NULL) {
  knots <- .clinical_quantile_knots(values)
  if (is.null(knots)) return(start + NA_real_)
  if (!is.null(after) && !is.null(window)) {
    first <- rep(window[[1L]], length(start))
    later <- !is.na(after) & after + 1 > first
    first[later] <- after[later] + 1
    window <- list(first, window[[2L]])
  }
  low <- rep(0, length(start))
  high <- rep(1, length(start))
  if (!is.null(window)) {
    share <- function(days) {
      stats::approx(knots$x, knots$p, xout = days, rule = 2, ties = list("ordered", mean))$y
    }
    low <- share(as.numeric(window[[1L]] - start))
    high <- share(as.numeric(window[[2L]] - start))
    narrow <- high - low < 0.01
    centre <- (low + high) / 2
    low[narrow] <- pmin(pmax(centre[narrow] - 0.005, 0), 0.99)
    high[narrow] <- low[narrow] + 0.01
  }
  end <- start + round(stats::approx(knots$p, knots$x, xout = low + u * (high - low), ties = "ordered")$y)
  if (!is.null(after)) {
    early <- !is.na(after) & !is.na(end) & end <= after
    end[early] <- after[early] + 1
  }
  end
}

# What the timing intervals say about onset, kept with the dates for
# .clinical_table(): the root dates (those that only start intervals: the
# onset date), the first date after onset (the end of the root's shortest
# interval: registration) and each visit's date (the first interval end in a
# table of that visit)
.clinical_onset_meta <- function(timing, roots, tables) {
  from_root <- timing[timing$from_key %in% roots, , drop = FALSE]
  median <- from_root$p50
  median[is.na(median)] <- Inf
  anchor <- if (nrow(from_root) == 0L) NA_character_ else from_root$to_key[[which.min(median)]]
  visit_of <- tables$visit[match(sub(":[^:]*$", "", timing$to_key), tables$table)]
  visits <- unique(visit_of[!is.na(visit_of)])
  visit <- stats::setNames(vapply(visits, function(v) timing$to_key[which(visit_of == v)[1L]], character(1L)),
                           visits)
  list(roots = roots, anchor = anchor, visit = visit)
}

# The earliest a visit's dates can be for people with a supplied onset date:
# the first date after onset (registration) for the first visit, the previous
# visit's date for a later one
.clinical_onset_floor <- function(dates, meta, visit) {
  earlier <- names(meta$visit)[seq_len(match(visit, names(meta$visit)) - 1L)]
  if (length(earlier) > 0L) return(dates[[meta$visit[[earlier[[length(earlier)]]]]]])
  if (is.na(meta$anchor)) NULL else dates[[meta$anchor]]
}

# Interval dates in the order of events for people with a supplied onset
# date (`fixed`): a visit's date is never before its floor, and another
# interval date in a table of that visit (such as a blood sample's) that
# falls before the floor becomes the visit's date
.clinical_onset_order <- function(dates, meta, tables, fixed) {
  visit_of <- tables$visit[match(sub(":[^:]*$", "", names(dates)), tables$table)]
  for (visit in names(meta$visit)) {
    floor <- .clinical_onset_floor(dates, meta, visit)
    own_key <- meta$visit[[visit]]
    own <- dates[[own_key]]
    if (is.null(floor) || is.null(own)) next
    late <- fixed & !is.na(own) & !is.na(floor) & own < floor
    own[late] <- floor[late]
    dates[[own_key]] <- own
    for (key in setdiff(names(dates)[visit_of %in% visit], own_key)) {
      value <- dates[[key]]
      early <- fixed & !is.na(value) & !is.na(floor) & !is.na(own) & value < floor
      value[early] <- own[early]
      dates[[key]] <- value
    }
  }
  dates
}

# How a table's columns follow the supplied onset dates of its rows' people,
# or NULL when none of them has one:
# - root: the onset column, set to the supplied date and never missing;
# - same: the table's other date columns named after onset or after the
#   infection date (such as a raw or self-reported onset date, or the
#   infection date taken from REACT-1/2), set to the supplied date where they
#   have a value;
# - present: columns exactly as complete as the onset column (such as the
#   onset date's source), which keep a value;
# - days: numeric "days since ... onset" columns, the first date after onset
#   (registration) less the supplied date;
# - floor: in a visit's table, date columns that no interval sets; a value
#   before the person's registration date (baseline tables) or baseline visit
#   date (follow-up tables) becomes the person's date of that visit.
.clinical_onset_plan <- function(table, columns, people, rows, dates) {
  meta <- attr(dates, "onset")
  if (is.null(meta) || is.null(rows) || is.null(people$onset_date)) return(NULL)
  date <- people$onset_date[rows]
  fixed <- !is.na(date)
  if (!any(fixed)) return(NULL)
  plan <- list(fixed = fixed, date = date, root = character(), same = character(), present = character(),
               days = character(), floor = character())
  is_date <- columns$role %in% "date" & columns$class %in% c("Date", "POSIXct")
  holds <- columns$column %in% sub("^.*:", "", meta$roots)
  anchor <- if (is.na(meta$anchor)) NULL else dates[[meta$anchor]]
  if (any(holds)) {
    plan$root <- columns$column[holds]
    plan$same <- columns$column[is_date & !holds &
                                  grepl("onset|infection_date", columns$column, ignore.case = TRUE)]
    counted <- !is.na(columns$n_nonmissing) & !is.na(columns$n_missing) & columns$n_missing > 0
    for (i in which(holds & counted)) {
      alike <- counted & columns$n_nonmissing == columns$n_nonmissing[[i]] &
        columns$n_missing == columns$n_missing[[i]]
      plan$present <- union(plan$present, setdiff(columns$column[alike], plan$root))
    }
    if (!is.null(anchor)) {
      plan$days <- columns$column[columns$class %in% c("numeric", "integer", "double") &
                                    grepl("^days_since.*onset", columns$column, ignore.case = TRUE)]
      plan$since <- as.numeric(anchor[rows] - date)
    }
  }
  visit <- table$visit
  if (!is.null(visit) && !is.na(visit) && visit %in% names(meta$visit)) {
    floor <- .clinical_onset_floor(dates, meta, visit)
    own <- dates[[meta$visit[[visit]]]]
    if (!is.null(floor) && !is.null(own)) {
      keyed <- sub("^.*:", "", names(dates)[startsWith(names(dates), paste0(table$table, ":"))])
      plan$floor <- setdiff(columns$column[is_date], c(keyed, plan$root, plan$same))
      plan$floor_date <- floor[rows]
      plan$visit_date <- own[rows]
    }
  }
  if (length(c(plan$root, plan$same, plan$present, plan$days, plan$floor)) == 0L) return(NULL)
  plan
}

# A column's drawn values with the supplied onset dates put in, before the
# column's class and missing values are applied
.clinical_onset_values <- function(plan, name, value, n) {
  fixed <- plan$fixed
  if (name %in% plan$root) {
    if (is.null(value)) value <- rep(as.Date(NA), n)
    value[fixed] <- plan$date[fixed]
  } else if (name %in% plan$same && !is.null(value)) {
    at <- fixed & !is.na(value)
    value[at] <- plan$date[at]
  } else if (name %in% plan$days && !is.null(value)) {
    at <- fixed & !is.na(value) & !is.na(plan$since)
    value[at] <- plan$since[at]
  } else if (name %in% plan$floor && inherits(value, "Date")) {
    at <- fixed & !is.na(value) & !is.na(plan$floor_date) & !is.na(plan$visit_date) & value < plan$floor_date
    value[at] <- plan$visit_date[at]
  }
  value
}

# Planted signal ------------------------------------------------------------------------

# `signal` as the user gave it: a list with `scores` (SUBJECT_ID and one
# numeric column per latent score) and `loadings` (table, feature, score,
# loading). Returns it with plain columns, or NULL.
.clinical_signal_check <- function(signal) {
  if (is.null(signal)) return(NULL)
  if (!is.list(signal) || is.data.frame(signal) || !all(c("scores", "loadings") %in% names(signal))) {
    stop("`signal` must be a list with `scores` and `loadings`.", call. = FALSE)
  }
  scores <- signal$scores
  loadings <- signal$loadings
  if (!is.data.frame(scores) || !"SUBJECT_ID" %in% names(scores)) {
    stop("`signal$scores` must be a data frame with SUBJECT_ID and one numeric column per score.", call. = FALSE)
  }
  if (anyNA(scores$SUBJECT_ID) || anyDuplicated(scores$SUBJECT_ID) > 0L) {
    stop("`signal$scores` must have one row per SUBJECT_ID.", call. = FALSE)
  }
  needed <- c("table", "feature", "score", "loading")
  if (!is.data.frame(loadings) || !all(needed %in% names(loadings))) {
    stop("`signal$loadings` must be a data frame with columns table, feature, score and loading.", call. = FALSE)
  }
  loadings <- data.frame(table = as.character(loadings$table), feature = as.character(loadings$feature),
                         score = as.character(loadings$score), loading = loadings$loading,
                         stringsAsFactors = FALSE)
  if (!is.numeric(loadings$loading) || anyNA(loadings) || any(!is.finite(loadings$loading))) {
    stop("`signal$loadings` must have no missing values, and finite numeric loadings.", call. = FALSE)
  }
  available <- setdiff(names(scores)[vapply(scores, is.numeric, logical(1L))], "SUBJECT_ID")
  unknown <- setdiff(loadings$score, available)
  if (length(unknown) > 0L) {
    stop("Unknown score(s) in `signal$loadings`: ", paste(unknown, collapse = ", "),
         ". Numeric columns of `signal$scores` are: ", paste(available, collapse = ", "), ".", call. = FALSE)
  }
  list(scores = scores, loadings = loadings)
}

# Measurement groups of the omics sources that a signal can load on: the
# groups of platforms whose samples belong to people. A source with one such
# group is named by the source ("lipids"); in a source with several, each is
# "<source>/<name>", the name being the group's value in the stacked table's
# split column ("proteomics/Olink") or else its first platform's name.
.clinical_signal_groups <- function(profile) {
  out <- list()
  for (source in .clinical_omics_sources(profile)) {
    platforms <- profile$omics_platform[profile$omics_platform$source == source, , drop = FALSE]
    if (nrow(platforms) == 0L) next
    groups <- .clinical_omics_groups(platforms)
    lead <- platforms[!duplicated(groups), , drop = FALSE]
    samples <- rowSums(cbind(lead$n_samples_t0, lead$n_samples_t1), na.rm = TRUE)
    linked <- samples > 0 & !lead$layout %in% "tximport"
    if (!any(linked)) next
    label <- vapply(unique(groups), function(group) {
      split <- if ("split" %in% names(platforms)) platforms$split[groups == group] else NA_character_
      split <- split[!is.na(split)]
      if (length(split) > 0L) sub("^.* = ", "", split[[1L]]) else sub(":.*", "", platforms$platform[groups == group][1L])
    }, character(1L))
    table <- if (sum(linked) == 1L) rep(source, length(label)) else make.unique(paste(source, label, sep = "/"))
    out[[source]] <- data.frame(table = table[linked], source = source, group = unique(groups)[linked],
                                stringsAsFactors = FALSE)
  }
  if (length(out) == 0L) return(data.frame(table = character(), source = character(), group = integer()))
  do.call(rbind, unname(out))
}

# Every table and feature a signal can load on. Omics: each measurement
# group's features under every name its tables use, with `lead` the group's
# feature they stand for. Wrangled list: numeric columns of the main cohort's
# person tables that are drawn from a released distribution.
.clinical_signal_targets <- function(profile) {
  out <- list()
  groups <- .clinical_signal_groups(profile)
  for (i in seq_len(nrow(groups))) {
    platforms <- profile$omics_platform[profile$omics_platform$source == groups$source[[i]], , drop = FALSE]
    platforms <- platforms[.clinical_omics_groups(platforms) == groups$group[[i]], , drop = FALSE]
    features <- .clinical_omics_features(profile, platforms[1L, , drop = FALSE])$feature
    maps <- .clinical_omics_maps(profile, platforms, features)
    lead <- unlist(unname(maps))
    lead <- lead[!duplicated(names(lead))]
    out[[length(out) + 1L]] <- data.frame(table = groups$table[[i]], feature = names(lead), kind = "omics",
                                          source = groups$source[[i]], group = groups$group[[i]],
                                          lead = unname(lead), stringsAsFactors = FALSE)
  }
  schema <- .clinical_tables(profile)
  schema <- schema[schema$kind == "table" & schema$branch == "" & schema$has_persons %in% TRUE, , drop = FALSE]
  columns <- profile$columns[profile$columns$source == .clinical_release_source &
                               profile$columns$table %in% schema$table, , drop = FALSE]
  columns <- columns[columns$role %in% c("continuous", "coded_numeric") &
                       columns$class %in% c("numeric", "integer", "double") &
                       !.clinical_is_person_key(columns$column) & !columns$column %in% profile$anchors, ,
                     drop = FALSE]
  from <- schema$profile_table[match(columns$table, schema$table)]
  key <- paste(from, columns$column, sep = "\r")
  numeric <- profile$numeric[profile$numeric$source == .clinical_release_source &
                               profile$numeric$stratum_var == "all", , drop = FALSE]
  numeric <- numeric[rowSums(!is.na(numeric[.clinical_quantile_columns])) >= 2L, , drop = FALSE]
  categorical <- profile$categorical[profile$categorical$source == .clinical_release_source &
                                       profile$categorical$stratum_var == "all" &
                                       !is.na(profile$categorical$n_rows) & profile$categorical$n_rows > 0, ,
                                     drop = FALSE]
  drawn <- key %in% paste(numeric$table, numeric$column, sep = "\r") |
    (columns$role == "coded_numeric" & key %in% paste(categorical$table, categorical$column, sep = "\r"))
  columns <- columns[drawn, , drop = FALSE]
  if (nrow(columns) > 0L) {
    columns <- columns[order(match(columns$table, schema$table), columns$position), , drop = FALSE]
    out[[length(out) + 1L]] <- data.frame(table = columns$table, feature = columns$column, kind = "wrangled",
                                          source = .clinical_release_source, group = NA_integer_,
                                          lead = NA_integer_, stringsAsFactors = FALSE)
  }
  if (length(out) == 0L) {
    return(data.frame(table = character(), feature = character(), kind = character(), source = character(),
                      group = integer(), lead = integer(), stringsAsFactors = FALSE))
  }
  do.call(rbind, out)
}

#' Tables and features that a planted signal can load on
#'
#' Lists every value that the `table` and `feature` columns of
#' `signal$loadings` can take in [react_clinical()] and
#' [react_clinical_omics()].
#'
#' @param profile A profile from [react_clinical_profile()]; defaults to
#'   `react_clinical_profile()`.
#' @return A data frame with one row per table and feature:
#'   - `table`: for omics, the measurement group (the omics source, or
#'     `"<source>/<platform>"` where a source holds several platforms, such
#'     as `"proteomics/Olink"`); for the wrangled list, the table's path
#'     (such as `"clinic_data/assay/assay_t0"`);
#'   - `feature`: the feature's name as it appears in the returned tables (an
#'     omics feature can have more than one name, such as a protein's name
#'     and its Olink ID), or the numeric column;
#'   - `kind`: `"omics"` or `"wrangled"`.
#' @export
#' @examples
#' \dontrun{
#' targets <- react_clinical_signal_targets()
#' table(targets$table)
#' targets$feature[targets$table == "proteomics/LCMS"]
#' }
react_clinical_signal_targets <- function(profile = NULL) {
  profile <- .clinical_check_profile(if (is.null(profile)) react_clinical_profile() else profile)
  targets <- .clinical_signal_targets(profile)[c("table", "feature", "kind")]
  rownames(targets) <- NULL
  targets
}

# Loadings matched to the profile's targets: each row gains its kind, omics
# source and group, and (for omics) the group's feature it loads on. Unknown
# tables and features, a feature loaded twice on one score, and loadings whose
# squares sum to one or more for a feature are errors.
.clinical_signal_resolve <- function(signal, profile) {
  targets <- .clinical_signal_targets(profile)
  loadings <- signal$loadings
  unknown <- setdiff(loadings$table, targets$table)
  if (length(unknown) > 0L) {
    stop("Unknown table(s) in `signal$loadings`: ", paste(unknown, collapse = ", "), ". Tables are: ",
         paste(unique(targets$table), collapse = ", "), ".", call. = FALSE)
  }
  at <- match(paste(loadings$table, loadings$feature, sep = "\r"), paste(targets$table, targets$feature, sep = "\r"))
  if (anyNA(at)) {
    table <- loadings$table[is.na(at)][[1L]]
    bad <- unique(loadings$feature[is.na(at) & loadings$table == table])
    known <- targets$feature[targets$table == table]
    stop("Unknown feature(s) for table ", table, " in `signal$loadings`: ",
         paste(utils::head(bad, 10L), collapse = ", "), ". It has ", length(known), " feature(s), such as: ",
         paste(utils::head(known, 12L), collapse = ", "),
         ". react_clinical_signal_targets() lists them all.", call. = FALSE)
  }
  loadings$kind <- targets$kind[at]
  loadings$source <- targets$source[at]
  loadings$group <- targets$group[at]
  loadings$lead <- targets$lead[at]
  target <- ifelse(loadings$kind == "omics", paste(loadings$table, loadings$lead, sep = "\r"),
                   paste(loadings$table, loadings$feature, sep = "\r"))
  twice <- duplicated(paste(target, loadings$score, sep = "\r"))
  if (any(twice)) {
    stop("`signal$loadings` loads a feature more than once on the same score: ",
         paste(utils::head(unique(paste(loadings$table, loadings$feature)[twice]), 10L), collapse = ", "), ".",
         call. = FALSE)
  }
  squares <- tapply(loadings$loading^2, target, sum)
  if (any(squares >= 1)) {
    over <- names(squares)[squares >= 1]
    stop("The squared loadings of a feature must sum to less than 1. Too large for: ",
         paste(utils::head(unique(paste(loadings$table, loadings$feature)[target %in% over]), 10L), collapse = ", "),
         ".", call. = FALSE)
  }
  loadings
}

# The scores of each person of the cohort frame: a people x scores matrix in
# the frame's row order. People without a row in `scores`, and missing
# scores, get 0.
.clinical_signal_scores <- function(signal, people, used) {
  ids <- tryCatch(.clinical_subject_id(signal$scores$SUBJECT_ID), error = function(e) {
    stop("`signal$scores$SUBJECT_ID` must hold whole numbers or reactextract synthetic IDs.", call. = FALSE)
  })
  at <- match(people$subject_id, ids)
  if (all(is.na(at))) {
    stop("None of `signal$scores$SUBJECT_ID` is one of the synthetic people. Use the people's reactextract ",
         "SUBJECT_ID, or their clinical subject_id as a whole number.", call. = FALSE)
  }
  out <- matrix(0, nrow(people), length(used), dimnames = list(NULL, used))
  for (score in used) {
    value <- as.numeric(signal$scores[[score]])[at]
    value[is.na(value)] <- 0
    out[, score] <- value
  }
  out
}

# The signal for each omics measurement group, keyed "<source>\r<group>":
# the people's scores, the group's loaded features (`at`, indices of its
# first platform's features) and their loadings (features x scores)
.clinical_signal_omics <- function(loadings, scores) {
  loadings <- loadings[loadings$kind == "omics", , drop = FALSE]
  out <- list()
  for (key in unique(paste(loadings$source, loadings$group, sep = "\r"))) {
    part <- loadings[paste(loadings$source, loadings$group, sep = "\r") == key, , drop = FALSE]
    at <- sort(unique(part$lead))
    b <- matrix(0, length(at), ncol(scores), dimnames = list(NULL, colnames(scores)))
    b[cbind(match(part$lead, at), match(part$score, colnames(scores)))] <- part$loading
    out[[key]] <- list(scores = scores, at = at, b = b)
  }
  out
}

# The signal part of each loaded feature's normal score for some rows:
# `g` (rows x features), the loadings times the rows' scores, centred on
# their mean; `noise`, the weight sqrt(1 - sum of squared loadings) left for
# the feature's own normal score; and `total`, the standard deviation of the
# two together given the covariance of the rows' scores, which the blend is
# divided by so that the normal score keeps variance one.
.clinical_signal_mix <- function(scores, b) {
  centred <- scores - rep(colMeans(scores), each = nrow(scores))
  covariance <- if (nrow(scores) > 1L) crossprod(centred) / (nrow(scores) - 1L) else crossprod(centred) * 0
  noise <- sqrt(1 - rowSums(b^2))
  list(g = centred %*% t(b), noise = noise, total = sqrt(noise^2 + rowSums((b %*% covariance) * b)))
}

# z' = (noise * z + g) / total, and its inverse
.clinical_signal_blend <- function(z, g, noise, total) (noise * z + g) / total
.clinical_signal_unblend <- function(z, g, noise, total) (z * total - g) / noise

# The correlation the two visits' own normal scores need for the blended
# scores to keep the visit correlation `r`: both visits share the signal
# part, which alone would raise it
.clinical_signal_visit_r <- function(r, noise, total) {
  pmin(pmax((r * total^2 - (total^2 - noise^2)) / noise^2, -1), 1)
}

# Probabilities as normal scores, kept finite
.clinical_signal_z <- function(u) stats::qnorm(pmin(pmax(u, 1e-12), 1 - 1e-12))
