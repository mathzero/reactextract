# Planted outcomes in synthetic HES -----------------------------------------------
#
# `react_hes(onsets =, codes =)` lets the caller decide when each person first
# has a record of chosen ("owned") outcomes. The helpers here turn the code
# lists and onsets into a plan before any record is generated:
#
# - which ICD-10 codes the generator can write belong to which owned outcomes;
# - which onsets are reached, and from which day, for each person;
# - which onsets become an admission or an appointment, and with which code.
#
# While records are generated, `.hes_outcome_keep()` drops a diagnosis code
# from a record dated before the person's onset of any owned outcome the code
# belongs to.

# the onset sources this generator writes a record for
.hes_outcome_sources <- c(apc = "hes_apc", op = "hes_op")

# The generator's own "no diagnosis" code. It is written whenever a record has
# no other code, so no outcome can own it.
.hes_no_diagnosis <- "R69X"

# ICD-10 prefixes of each owned outcome, cleaned as HES writes codes (upper
# case, no dot, at most four characters: a longer code is cut to four, because
# the diagnosis fields hold no more). The reactAtlas codes.csv layout can be
# passed as it is: only ICD10 rows are used, rows marked inactive are dropped,
# and so are rows whose source_group is "death" (codes that count only on a
# death certificate).
.hes_outcome_lists <- function(codes) {
  if (!is.data.frame(codes)) stop("`codes` must be a data frame.", call. = FALSE)
  missing_cols <- setdiff(c("outcome_id", "coding_system", "code"), names(codes))
  if (length(missing_cols) > 0) {
    stop("`codes` is missing column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  use <- toupper(trimws(as.character(codes$coding_system))) %in% "ICD10"
  if ("active" %in% names(codes)) {
    use <- use & !toupper(trimws(as.character(codes$active))) %in% c("FALSE", "F", "0")
  }
  if ("source_group" %in% names(codes)) {
    use <- use & !tolower(trimws(as.character(codes$source_group))) %in% "death"
  }
  lists <- data.frame(
    outcome_id = as.character(codes$outcome_id[use]),
    prefix = substr(gsub("[^A-Z0-9]", "", toupper(as.character(codes$code[use]))), 1, 4),
    stringsAsFactors = FALSE
  )
  lists <- lists[!is.na(lists$outcome_id) & !is.na(lists$prefix) & nzchar(lists$prefix), , drop = FALSE]
  lists <- unique(lists)
  if (nrow(lists) == 0) stop("`codes` has no ICD10 rows to use.", call. = FALSE)
  # in a fixed order, so the records do not depend on the order of the rows
  lists <- lists[order(lists$outcome_id, lists$prefix, method = "radix"), , drop = FALSE]
  rownames(lists) <- NULL
  lists
}

# Onsets as supplied by the caller, checked: one row per person and outcome.
.hes_check_onsets <- function(onsets) {
  if (!is.data.frame(onsets)) stop("`onsets` must be a data frame.", call. = FALSE)
  missing_cols <- setdiff(c("SUBJECT_ID", "outcome_id", "onset_date"), names(onsets))
  if (length(missing_cols) > 0) {
    stop("`onsets` is missing column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (nrow(onsets) > 0) {
    if (anyNA(onsets$SUBJECT_ID) || anyNA(onsets$outcome_id) || anyNA(as.Date(onsets$onset_date))) {
      stop("`onsets` needs a SUBJECT_ID, outcome_id and onset_date in every row.", call. = FALSE)
    }
    if (anyDuplicated(paste(.hes_id_text(onsets$SUBJECT_ID), onsets$outcome_id, sep = "\r")) > 0) {
      stop("`onsets` must have at most one row per SUBJECT_ID and outcome_id.", call. = FALSE)
    }
  }
  onsets
}

# IDs as text, so that numeric and character IDs can be compared
.hes_id_text <- function(id) {
  if (is.numeric(id)) trimws(format(id, scientific = FALSE)) else as.character(id)
}

# position of each onset's person in `people`, whatever types the two IDs have
.hes_match_ids <- function(x, table) {
  if (is.numeric(x) && is.numeric(table)) return(match(x, table))
  match(.hes_id_text(x), .hes_id_text(table))
}

# every (code, outcome) pair in which the code starts with one of the outcome's
# prefixes; `code` and `outcome` are positions in `code` and in the outcomes
.hes_outcome_match <- function(code, lists) {
  out_code <- integer()
  out_outcome <- integer()
  for (len in sort(unique(nchar(lists$prefix)))) {
    of_length <- lists[nchar(lists$prefix) == len, , drop = FALSE]
    by_prefix <- split(of_length$outcome, of_length$prefix)
    start <- substr(code, 1, len)
    hit <- which(start %in% names(by_prefix))
    matched <- by_prefix[start[hit]]
    out_code <- c(out_code, rep(hit, lengths(matched)))
    out_outcome <- c(out_outcome, unlist(matched, use.names = FALSE))
  }
  unique(data.frame(code = as.integer(out_code), outcome = as.integer(out_outcome)))
}

# For a code the profile has no admission pattern for, the profile code it
# borrows one from: the commonest code sharing its first three characters, then
# two, then one, then the commonest code of all.
.hes_outcome_proxy <- function(code, dx) {
  vapply(code, function(x) {
    for (len in 3:1) {
      same <- which(substr(dx$codes, 1, len) == substr(x, 1, len))
      if (length(same) > 0) return(same[which.max(dx$fce[same])])
    }
    which.max(dx$fce)
  }, integer(1), USE.NAMES = FALSE)
}

# The plan for one call: code ownership, the onsets each person reaches, the
# records to plant and the onsets that cannot be written. `people` is the
# standardised people with `female`, `birth` and, when supplied, `death_day`.
# Runs inside the seeded block: the code of each planted record is drawn here.
.hes_outcome_plan <- function(people, onsets, codes, profile) {
  lists <- .hes_outcome_lists(codes)
  outcomes <- unique(lists$outcome_id)
  lists$outcome <- match(lists$outcome_id, outcomes)
  n_outcomes <- length(outcomes)
  dx <- profile$diagnosis
  secondary <- profile$secondary

  # 1. the codes the generator can write, and the owned outcomes each belongs to
  universe <- unique(c(dx$codes, secondary$codes, names(profile$covid$code_share)))
  pairs <- .hes_outcome_match(universe, lists)
  # an outcome with no code in the profile is written with its listed codes,
  # padded to four characters with X
  absent <- setdiff(seq_len(n_outcomes), pairs$outcome)
  if (length(absent) > 0) {
    listed <- lists$prefix[lists$outcome %in% absent]
    padded <- setdiff(unique(substr(paste0(listed, "XXX"), 1, 4)), universe)
    extra <- .hes_outcome_match(padded, lists)
    extra$code <- extra$code + length(universe)
    universe <- c(universe, padded)
    pairs <- rbind(pairs, extra)
  }
  none <- match(.hes_no_diagnosis, universe)
  if (any(pairs$code == none)) {
    warning("`codes` covers ", .hes_no_diagnosis, ", which synthetic HES writes when a record has no ",
            "diagnosis. It is left in place.", call. = FALSE)
    pairs <- pairs[pairs$code != none, , drop = FALSE]
  }
  pairs <- pairs[order(pairs$code, pairs$outcome), , drop = FALSE]
  n_match <- tabulate(pairs$code, nbins = length(universe))
  first <- cumsum(c(1L, n_match))[seq_along(universe)]

  # 2. the codes each outcome can be planted with: codes with a primary
  # diagnosis profile if it has any, else secondary-only codes, else padded ones
  matched <- split(pairs$code, factor(pairs$outcome, levels = seq_len(n_outcomes)))
  candidates <- vector("list", n_outcomes)
  candidate_type <- character(n_outcomes)
  for (k in seq_len(n_outcomes)) {
    u <- matched[[k]]
    in_dx <- universe[u] %in% dx$codes
    in_secondary <- universe[u] %in% secondary$codes
    if (any(in_dx)) {
      candidates[[k]] <- u[in_dx]
      candidate_type[k] <- "primary"
    } else if (any(in_secondary)) {
      candidates[[k]] <- u[in_secondary]
      candidate_type[k] <- "secondary"
    } else {
      candidates[[k]] <- u
      candidate_type[k] <- "listed"
    }
  }
  # the other owned outcomes each candidate code belongs to ("" when none)
  patterns <- lapply(seq_len(n_outcomes), function(k) {
    vapply(candidates[[k]], function(u) {
      others <- pairs$outcome[first[u] + seq_len(n_match[u]) - 1L]
      paste(others[others != k], collapse = ",")
    }, character(1))
  })

  # the onsets in a fixed order, so the records do not depend on the order of
  # the rows supplied; `row` is each onset's place in the caller's data frame
  onset_row <- integer()
  if (!is.null(onsets) && nrow(onsets) > 0) {
    onset_row <- order(.hes_id_text(onsets$SUBJECT_ID), as.character(onsets$outcome_id), method = "radix")
    onsets <- onsets[onset_row, , drop = FALSE]
  }
  plan <- list(
    outcomes = outcomes, n_outcomes = n_outcomes, universe = universe,
    n_match = n_match, first = first, pair_outcome = pairs$outcome,
    lists = lists[c("prefix", "outcome")], onsets = onsets, row = onset_row
  )
  empty_plant <- data.frame(id = integer(), person = integer(), day = numeric(), code = character(),
                            proxy = integer(), table = character(), stringsAsFactors = FALSE)
  if (is.null(onsets) || nrow(onsets) == 0) {
    plan$reason <- character()
    plan$onset <- data.frame(person = integer(), outcome = integer(), day = numeric())
    plan$known <- data.frame(id = integer(), person = integer(), day = numeric())
    plan$plant <- empty_plant
    return(plan)
  }

  # 3. onsets that cannot be written, for reasons known before any record exists
  n_onsets <- nrow(onsets)
  person <- .hes_match_ids(onsets$SUBJECT_ID, people$SUBJECT_ID)
  outcome <- match(as.character(onsets$outcome_id), outcomes)
  day <- as.numeric(as.Date(onsets$onset_date))
  onset_source <- if ("source" %in% names(onsets)) as.character(onsets$source) else rep(NA_character_, n_onsets)
  to_plant <- onset_source %in% .hes_outcome_sources
  window_start <- as.numeric(profile$window[["start"]])
  window_end <- as.numeric(profile$window[["end"]])
  reason <- rep(NA_character_, n_onsets)
  reason[is.na(person)] <- "person_not_in_people"
  no_code <- to_plant & (is.na(outcome) | lengths(candidates)[pmax(outcome, 1L, na.rm = TRUE)] == 0L)
  reason[is.na(reason) & no_code] <- "no_icd10_code"
  reason[is.na(reason) & to_plant & day < window_start] <- "before_window"
  reason[is.na(reason) & to_plant & day > window_end] <- "after_window"
  reason[is.na(reason) & to_plant & day < ceiling(people$birth[person])] <- "before_birth"
  if (!is.null(people$death_day)) {
    reason[is.na(reason) & day > people$death_day[person] & !is.na(people$death_day[person])] <- "after_death"
  }
  # an onset counts as reached only if it is written, here or by another source
  valid <- is.na(reason) & !is.na(outcome)

  # 4. a code shared with another owned outcome can be planted only once the
  # person has reached that outcome too. An onset left with no code it can use
  # is not written, which can in turn free or block other onsets: repeat until
  # nothing changes.
  plant_rows <- split(which(valid & to_plant), outcome[valid & to_plant])
  reached_all <- function(rows, pattern, key, key_day) {
    ok <- rep(TRUE, length(rows))
    for (j in as.integer(strsplit(pattern, ",", fixed = TRUE)[[1]])) {
      d <- key_day[match((person[rows] - 1) * n_outcomes + j, key)]
      ok <- ok & !is.na(d) & d <= day[rows]
    }
    ok
  }
  shared_only <- as.integer(names(plant_rows))
  shared_only <- shared_only[vapply(shared_only, function(k) all(nzchar(patterns[[k]])), logical(1))]
  repeat {
    changed <- FALSE
    key <- (person[valid] - 1) * n_outcomes + outcome[valid]
    key_day <- day[valid]
    for (k in shared_only) {
      rows <- plant_rows[[as.character(k)]]
      rows <- rows[valid[rows]]
      if (length(rows) == 0) next
      any_ok <- rep(FALSE, length(rows))
      for (pattern in unique(patterns[[k]])) {
        any_ok <- any_ok | reached_all(rows, pattern, key, key_day)
      }
      if (!all(any_ok)) {
        reason[rows[!any_ok]] <- "code_conflict"
        valid[rows[!any_ok]] <- FALSE
        changed <- TRUE
      }
    }
    if (!changed) break
  }

  # 5. the code of each planted record: the national mix for the person's age
  # and sex, restricted to the outcome's codes the person may have by then
  key <- (person[valid] - 1) * n_outcomes + outcome[valid]
  key_day <- day[valid]
  chosen <- rep(NA_integer_, n_onsets)
  for (k in as.integer(names(plant_rows))) {
    rows <- plant_rows[[as.character(k)]]
    rows <- rows[valid[rows]]
    if (length(rows) == 0) next
    cand <- candidates[[k]]
    pattern <- patterns[[k]]
    distinct <- unique(pattern)
    ok <- matrix(TRUE, length(rows), length(distinct))
    for (j in seq_along(distinct)) {
      if (nzchar(distinct[j])) ok[, j] <- reached_all(rows, distinct[j], key, key_day)
    }
    band <- findInterval((day[rows] - people$birth[person[rows]]) / 365.25, profile$age_bands)
    female <- people$female[person[rows]] == 1
    allowed_key <- if (length(distinct) == 1L) "" else {
      do.call(paste0, lapply(seq_along(distinct), function(j) as.integer(ok[, j])))
    }
    code_row <- match(universe[cand], if (candidate_type[k] == "primary") dx$codes else secondary$codes)
    for (g in split(seq_along(rows), paste(band, female, allowed_key))) {
      allowed <- ok[g[1], match(pattern, distinct)]
      weight <- switch(candidate_type[k],
                       primary = dx$age[code_row, band[g[1]]] *
                         .hes_sex_weight(dx$female_share[code_row], female[g[1]]),
                       secondary = secondary$prob[code_row],
                       rep(1, length(cand)))
      weight <- weight * allowed
      if (!any(weight > 0) && candidate_type[k] == "primary") weight <- dx$fce[code_row] * allowed
      if (!any(weight > 0)) weight <- as.numeric(allowed)
      chosen[rows[g]] <- cand[sample.int(length(cand), length(g), replace = TRUE, prob = weight)]
    }
  }

  planted <- which(!is.na(chosen))
  code <- universe[chosen[planted]]
  proxy <- match(code, dx$codes)
  unknown <- unique(code[is.na(proxy)])
  proxy[is.na(proxy)] <- .hes_outcome_proxy(unknown, dx)[match(code[is.na(proxy)], unknown)]
  plan$reason <- reason
  plan$onset <- data.frame(person = person[valid], outcome = outcome[valid], day = day[valid])
  known <- which(!is.na(person) & is.na(reason))
  plan$known <- data.frame(id = known, person = person[known], day = day[known])
  plan$plant <- if (length(planted) == 0) empty_plant else data.frame(
    id = planted, person = person[planted], day = day[planted], code = code, proxy = proxy,
    table = names(.hes_outcome_sources)[match(onset_source[planted], .hes_outcome_sources)],
    stringsAsFactors = FALSE
  )
  plan
}

# The part of the plan one chunk of people needs. `idx` is the chunk's rows of
# `people`, which are consecutive; people are renumbered from 1 within it.
.hes_outcome_chunk <- function(plan, idx) {
  lo <- idx[1]
  hi <- idx[length(idx)]
  own <- plan[c("n_outcomes", "universe", "n_match", "first", "pair_outcome", "lists")]
  inside <- plan$onset$person >= lo & plan$onset$person <= hi
  own$onset_key <- (plan$onset$person[inside] - lo) * plan$n_outcomes + plan$onset$outcome[inside]
  own$onset_day <- plan$onset$day[inside]
  plant <- plan$plant[plan$plant$person >= lo & plan$plant$person <= hi, , drop = FALSE]
  plant$person <- plant$person - lo + 1L
  known <- plan$known[plan$known$person >= lo & plan$known$person <= hi, , drop = FALSE]
  known$person <- known$person - lo + 1L
  list(own = own, apc = plant[plant$table == "apc", , drop = FALSE],
       op = plant[plant$table == "op", , drop = FALSE], known = known)
}

# Which diagnosis codes stay on their records. A code of an owned outcome
# stays only if the person has reached the onset of every owned outcome it
# belongs to by the record's date; a person with no onset never has the code.
# `person` is the position within the chunk and `day` the record's date.
.hes_outcome_keep <- function(own, person, day, code) {
  keep <- rep(TRUE, length(code))
  u <- match(code, own$universe)
  n_owned <- own$n_match[u]
  n_owned[is.na(n_owned)] <- 0L
  hit <- which(n_owned > 0L)
  if (length(hit) == 0) return(keep)
  entry <- rep(hit, n_owned[hit])
  outcome <- own$pair_outcome[own$first[u[entry]] + sequence(n_owned[hit]) - 1L]
  onset <- own$onset_day[match((person[entry] - 1) * own$n_outcomes + outcome, own$onset_key)]
  keep[entry[is.na(onset) | day[entry] < onset]] <- FALSE
  keep
}

# Other ICD-10 columns (the external cause fields of admitted care) are filled
# independently of the diagnoses and can hold any code. A value that is a code
# of an owned outcome is blanked on records dated before the person's onset,
# by the same rule as `.hes_outcome_keep()`.
.hes_outcome_blank <- function(own, person, day, value) {
  code <- gsub("[^A-Z0-9]", "", toupper(as.character(value)))
  code[is.na(value)] <- NA_character_
  values <- unique(code[!is.na(code)])
  if (length(values) == 0) return(value)
  pairs <- .hes_outcome_match(values, own$lists)
  if (nrow(pairs) == 0) return(value)
  pairs <- pairs[order(pairs$code, pairs$outcome), , drop = FALSE]
  local <- own[c("n_outcomes", "onset_key", "onset_day")]
  local$universe <- values
  local$n_match <- tabulate(pairs$code, nbins = length(values))
  local$first <- cumsum(c(1L, local$n_match))[seq_along(values)]
  local$pair_outcome <- pairs$outcome
  value[!.hes_outcome_keep(local, person, day, code)] <- NA
  value
}

# Onsets of one chunk that fall after the person's death: every onset dated
# after it, and any planted admission that was not written. Returns their
# positions in the onsets supplied.
.hes_outcome_after_death <- function(part, death_day, written_apc) {
  late <- part$known$id[part$known$day > death_day[part$known$person]]
  unique(c(late, setdiff(part$apc$id, written_apc)))
}

# The onsets not written, as supplied, with the reason in a `reason` column.
# An onset to be written in a table the caller did not ask for is listed too.
.hes_outcome_not_written <- function(plan, after_death, tables) {
  reason <- plan$reason
  after_death <- after_death[is.na(reason[after_death])]
  reason[after_death] <- "after_death"
  skipped <- plan$plant$id[!plan$plant$table %in% tables]
  skipped <- skipped[is.na(reason[skipped])]
  reason[skipped] <- "table_not_requested"
  out <- plan$onsets[!is.na(reason), , drop = FALSE]
  out$reason <- reason[!is.na(reason)]
  # in the order the caller supplied them
  out <- out[order(plan$row[!is.na(reason)]), , drop = FALSE]
  rownames(out) <- NULL
  out
}

# Spells in admission order with no two overlapping, when some are planted. A
# planted admission keeps its date: an earlier spell still open ends the day
# before, and other spells that clash start after it. A person has at most one
# planted spell a day, and it sorts first on its day.
.hes_place_planted <- function(sp) {
  for (pass in 1:200) {
    sp <- sp[order(sp$person, sp$admit, !sp$planted), ]
    n_sp <- nrow(sp)
    if (n_sp < 2) break
    prev_end <- c(-Inf, (sp$admit + sp$duration)[-n_sp])
    clash <- c(FALSE, sp$person[-1] == sp$person[-n_sp]) & sp$admit <= prev_end
    cut <- which(clash & sp$planted)
    if (length(cut) > 0) {
      sp$duration[cut - 1L] <- sp$admit[cut] - sp$admit[cut - 1L] - 1
      next
    }
    move <- which(clash & !sp$planted)
    if (length(move) == 0) break
    sp$admit[move] <- prev_end[move] + 1 + stats::rgeom(length(move), 0.1)
  }
  sp
}
