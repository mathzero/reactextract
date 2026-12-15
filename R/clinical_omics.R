# Synthetic Clinical Study omics files ----------------------------------------------

#' REACT Clinical Study omics files (synthetic)
#'
#' Returns synthetic versions of the Clinical Study's omics files for the same
#' synthetic cohort as [react_clinical()] (the same source, profile, `n`,
#' `people` and `seed` give the same people). Each file comes back shaped like
#' the object read from the real file: a data frame for a CSV or a single
#' table, a named list for an RDS holding several objects (such as the
#' proteomics tables, or a tximport list of RNA-seq matrices).
#'
#' Samples go to people with the matching availability flag, drawn from the
#' profile's availability patterns. As many people as in the real file have
#' samples at both visits, and a column recording the visit (such as
#' `timepoint`) holds each sample's own visit. Values come from each
#' platform's low-rank structure and feature quantiles; tables that hold the
#' same measurements (such as raw and normalised values, or one platform's
#' rows in a table that stacks several) share samples and values. A follow-up
#' sample is correlated with the same person's baseline sample feature by
#' feature. In long tables, columns describing a protein (names, gene names,
#' UniProt IDs) have one value per protein, and identifiers such as plates
#' repeat across samples.
#'
#' At the profile's full size, all sources together take about half a minute
#' and 7 GB of memory (proteomics 3.8 GB, the RNA-seq matrices 3 GB), and
#' about 10 GB while they are generated. Use `n` or `sources` for less. Each
#' call first extracts the source's synthetic people; to generate sources in
#' separate calls, extract them once with
#' `react_extract(source, families = "people-households/demographics")` and
#' pass the result as `people`.
#'
#' Long tables take the source files' column order and classes, and reference
#' tables without people (such as the proteomics name lookup) are generated
#' from their profiles. Known gaps are listed in `inst/CLINICAL_SYNTHETIC.md`:
#' for example, RNA-seq matrices have only the profiled genes, and their
#' samples aren't linked to people because the sequencing manifests aren't
#' generated. There is no real-data path: in the secure environment, read the
#' files themselves. **Synthetic data are for learning and writing code, not
#' for findings.**
#'
#' A `signal` can be planted in the features of a measurement group whose
#' samples belong to people; [react_clinical_signal_targets()] lists the
#' groups (`table`) and their feature names. In `signal$loadings`, `table`
#' is the omics source (`"metabolomics_rpos"`, `"lipids"`) or, where a source
#' holds several platforms, `"<source>/<platform>"` (`"proteomics/LCMS"`,
#' `"proteomics/Olink"`, `"proteomics/Alamar"`), and `feature` is the
#' feature's name in any of the group's tables. Every table of the group
#' (wide, long and stacked, raw and normalised values) then carries the same
#' blended values, at both visits, with each feature's released distribution
#' unchanged.
#'
#' @inheritParams react_clinical
#' @param source A source from [react_synthetic()].
#' @param sources `"all"`, or the inventory kit's source names (such as
#'   `"proteomics"` or `"metabolomics_rpos"`).
#' @param progress Show progress: the cohort, then each source and each of
#'   its objects, with elapsed time. Defaults to on in interactive R sessions
#'   and off in scripts.
#' @return A named list by source.
#' @export
react_clinical_omics <- function(source, sources = "all", profile = NULL, n = NULL, people = NULL,
                                 seed = NULL, progress = interactive(), signal = NULL) {
  if (!inherits(source, "react_synthetic_source")) {
    stop("Synthetic omics files come from a `react_synthetic()` source.", call. = FALSE)
  }
  if (!is.character(sources) || length(sources) == 0L || anyNA(sources)) {
    stop("`sources` must be \"all\" or omics source names.", call. = FALSE)
  }
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress)) {
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  }
  profile <- .clinical_check_profile(if (is.null(profile)) react_clinical_profile() else profile)
  available <- .clinical_omics_sources(profile)
  if (identical(sources, "all")) sources <- available
  unknown <- setdiff(sources, available)
  if (length(unknown) > 0L) {
    stop("Unknown or unprofiled omics source(s): ", paste(unknown, collapse = ", "), ". Sources are: ",
         paste(available, collapse = ", "), ".", call. = FALSE)
  }
  sources <- unique(sources)
  schema <- .clinical_tables(profile)
  if (is.null(seed)) seed <- source$seed
  signal <- .clinical_signal_check(signal)
  loadings <- NULL
  if (!is.null(signal)) {
    loadings <- .clinical_signal_resolve(signal, profile)
    loadings <- loadings[loadings$kind == "omics", , drop = FALSE]
  }
  total_started <- .extract_clock()

  .hes_with_seed(seed, {
    stage_started <- .extract_clock()
    .progress_stage_start(progress, "drawing the Clinical Study cohort")
    people <- .clinical_cohort(source, people, profile, schema, n)$people
    planted <- if (NROW(loadings) > 0L) {
      .clinical_signal_omics(loadings, .clinical_signal_scores(signal, people, unique(loadings$score)))
    }
    # identifiers shared with the wrangled list (such as a barcode) take the
    # person's value from there, so the files link; each column has its own
    # random stream, so these are made once for every source
    ids <- .clinical_person_ids(profile, schema$table[schema$branch == ""], people, seed)
    names(ids) <- tolower(names(ids))
    .progress_stage_done(progress, "drawing the Clinical Study cohort", .elapsed_seconds(stage_started),
                         total_started)
    out <- list()
    for (i in seq_along(sources)) {
      name <- sources[[i]]
      stage_started <- .extract_clock()
      .progress_message(progress, "Omics source ", i, "/", length(sources), ": ", name)
      out[name] <- list(.with_stream_seed(seed, "clinical-omics", name,
                                          .clinical_omics_source(profile, name, people, ids, progress, planted)))
      .progress_message(progress, "Omics source complete: ", name, " | ", .clinical_omics_size(out[[name]]),
                        " | source ", .format_seconds(.elapsed_seconds(stage_started)),
                        " | elapsed ", .format_seconds(.elapsed_seconds(total_started)))
    }
    out
  })
}

# A short description of a generated object for progress messages
.clinical_omics_size <- function(x) {
  if (is.data.frame(x)) return(paste(.format_records(nrow(x)), "rows x", .format_records(ncol(x)), "columns"))
  if (is.matrix(x)) return(paste(.format_records(nrow(x)), "x", .format_records(ncol(x)), "matrix"))
  if (is.list(x)) return(paste(length(x), if (length(x) == 1L) "object" else "objects"))
  paste(.format_records(length(x)), if (length(x) == 1L) "value" else "values")
}

# Omics sources with something to generate (platforms, or person-level
# tables) held in data frames or matrices; workbook folders are left out
.clinical_omics_sources <- function(profile) {
  omics <- profile$source_status$source[profile$source_status$group %in% "omics"]
  with_platforms <- unique(profile$omics_platform$source)
  with_tables <- unique(profile$tables$source[profile$tables$has_persons %in% TRUE])
  readable <- unique(profile$structure$source[grepl("data.frame|matrix", profile$structure$class)])
  omics[omics %in% c(with_platforms, with_tables) & omics %in% readable]
}

# The objects of one source, named by their paths in the file. `ids` holds
# the people's identifiers shared with the wrangled list, named in lower case.
# `signal` holds the planted signal of each measurement group, keyed
# "<source>\r<group>" (see .clinical_signal_omics()).
.clinical_omics_source <- function(profile, source, people, ids, progress = FALSE, signal = NULL) {
  structure <- profile$structure[profile$structure$source == source, , drop = FALSE]
  platforms <- profile$omics_platform[profile$omics_platform$source == source, , drop = FALSE]
  tables <- profile$tables[profile$tables$source == source, , drop = FALSE]
  scale <- attr(people, "scale")
  groups <- .clinical_omics_groups(platforms)
  generated <- list()
  measure <- function(group) {
    key <- as.character(group)
    if (is.null(generated[[key]])) {
      generated[[key]] <<- .clinical_omics_measure(profile, platforms[groups == group, , drop = FALSE],
                                                   people, scale, signal[[paste(source, group, sep = "\r")]])
    }
    generated[[key]]
  }

  out <- list()
  single <- nrow(structure) == 1L
  if (any(platforms$layout %in% "tximport")) {
    return(.clinical_tximport(profile, platforms[platforms$layout == "tximport", , drop = FALSE][1L, ],
                              structure, measure(groups[platforms$layout == "tximport"][1L])))
  }
  for (i in seq_len(nrow(structure))) {
    path <- structure$path[[i]]
    if (!single) .progress_message(progress, "  ", source, " ", i, "/", nrow(structure), ": ", path)
    stem <- tolower(tools::file_path_sans_ext(basename(path)))
    base <- tolower(sub(":.*", "", platforms$platform))
    matched <- platforms[endsWith(stem, base) | (single & nrow(platforms) > 0L), , drop = FALSE]
    if (nrow(matched) > 0L) {
      value <- .clinical_omics_object(profile, source, matched, groups[match(matched$platform, platforms$platform)],
                                      measure, structure[i, , drop = FALSE], people, ids)
      out[path] <- list(value)
      next
    }
    table <- tables[tables$table == tools::file_path_sans_ext(path) | tables$table == path, , drop = FALSE]
    if (nrow(table) != 1L) next
    if (isTRUE(table$has_persons)) {
      out[path] <- list(.clinical_omics_person_table(profile, source, table, structure[i, , drop = FALSE],
                                                     people, scale, ids))
    } else {
      names <- .clinical_omics_names(platforms, groups, measure, table$table)
      out[path] <- list(.clinical_omics_reference(profile, source, table, structure[i, , drop = FALSE], names))
    }
  }
  if (single && length(out) == 1L) out[[1L]] else out
}

# Platforms of a source that hold the same measurements (same samples and
# features), such as raw and normalised values or a platform's rows in a
# stacked table, share one group
.clinical_omics_groups <- function(platforms) {
  key <- paste(platforms$n_samples_source, platforms$n_features, sep = "x")
  match(key, unique(key))
}

# Samples and probabilities for one group of platforms: which people (and
# visits) have a sample, and each sample's probability for each feature of
# the group's first platform. Follow-up samples are drawn first; the profile's
# number of people with samples at both visits then take their baseline
# samples from among them, and the other baseline samples go to people
# without a follow-up sample. `signal` is the group's planted signal, if any.
.clinical_omics_measure <- function(profile, platforms, people, scale, signal = NULL) {
  lead <- platforms[1L, , drop = FALSE]
  flags <- attr(people, "flags")
  wanted <- c(t0 = lead$n_samples_t0, t1 = lead$n_samples_t1)
  wanted[is.na(wanted)] <- 0
  wanted <- round(wanted * scale)
  # who can have a sample at a visit: people with the visit's flag first
  eligible <- function(v) {
    base <- if (v == "t1") which(people$followup) else which(people$main)
    flag <- .clinical_omics_flag(lead$platform, v, flags, wanted[[v]])
    flagged <- if (is.na(flag)) base else intersect(base, which(flags[, flag]))
    list(flagged = flagged, other = setdiff(base, flagged))
  }
  t1 <- if (wanted[["t1"]] > 0) .clinical_omics_pick(eligible("t1"), wanted[["t1"]]) else integer()
  t0 <- integer()
  if (wanted[["t0"]] > 0) {
    pools <- eligible("t0")
    both <- .clinical_omics_paired(profile, lead, scale)
    if (is.na(both)) {
      t0 <- .clinical_omics_pick(pools, wanted[["t0"]])
    } else {
      both <- min(both, length(t1), wanted[["t0"]])
      paired <- .clinical_omics_pick(list(flagged = intersect(t1, pools$flagged),
                                          other = setdiff(t1, pools$flagged)), both)
      rest <- lapply(pools, setdiff, t1)
      t0 <- sort(c(paired, .clinical_omics_pick(rest, wanted[["t0"]] - length(paired))))
    }
  }
  sample_rows <- c(t0, t1)
  visit <- rep(c("t0", "t1"), c(length(t0), length(t1)))
  unlinked <- length(sample_rows) == 0L
  n <- if (unlinked) round(lead$n_samples_profiled * scale) else length(sample_rows)
  u <- .clinical_omics_scores(profile, lead, n, if (unlinked) NULL else sample_rows, visit, signal)
  features <- .clinical_omics_features(profile, lead)$feature
  list(rows = if (unlinked) NULL else sample_rows, visit = visit, u = u, lead = lead, platforms = platforms,
       features = features, maps = .clinical_omics_maps(profile, platforms, features),
       ids = .clinical_omics_sample_ids(profile, lead$source, lead, n))
}

# `wanted` people at random from `pools$flagged`, then from `pools$other` if
# the flagged are too few, in increasing order
.clinical_omics_pick <- function(pools, wanted) {
  flagged <- pools$flagged
  other <- pools$other
  take <- min(wanted, length(flagged))
  out <- flagged[sample.int(length(flagged), take)]
  more <- min(wanted - take, length(other))
  if (more > 0L) out <- c(out, other[sample.int(length(other), more)])
  sort(out)
}

# The platform's samples table (such as "olink/samples") in the profile, or NA
.clinical_omics_samples_table <- function(profile, platform) {
  name <- unique(c(paste0(platform$platform, "/samples"), paste0(sub(":.*", "", platform$platform), "/samples")))
  name[name %in% profile$tables$table[profile$tables$source == platform$source]][1L]
}

# People with samples at both visits, scaled: the samples table's baseline and
# follow-up samples less its people (one sample per person and visit). NA
# when the profile doesn't give the table's people.
.clinical_omics_paired <- function(profile, platform, scale) {
  table <- .clinical_omics_samples_table(profile, platform)
  if (is.na(table)) return(NA_real_)
  n_persons <- profile$tables$n_persons[profile$tables$source == platform$source & profile$tables$table == table][1L]
  t0 <- platform$n_samples_t0
  t1 <- platform$n_samples_t1
  if (is.na(n_persons) || is.na(t0) || is.na(t1)) return(NA_real_)
  round(min(max(t0 + t1 - n_persons, 0), t0, t1) * scale)
}

# The sample table's columns that record the visit: categorical columns with
# two released levels whose counts are the platform's baseline and follow-up
# sample counts (to the kit's rounding). Returns a list by column of the
# levels for "t0" and "t1"; where both visits have the same count, the first
# level in the kit's order is the baseline.
.clinical_omics_visit_columns <- function(profile, source, table, platform) {
  target <- c(platform$n_samples_t0, platform$n_samples_t1)
  if (anyNA(target) || any(target <= 0)) return(list())
  columns <- .clinical_rows(profile$columns, table, source = source)
  columns <- columns$column[columns$role %in% c("categorical", "coded_numeric")]
  levels <- .clinical_rows(profile$categorical, table, source = source)
  levels <- levels[levels$stratum_var == "all" & !is.na(levels$level) & !is.na(levels$n_rows) &
                     levels$n_rows > 0 & levels$column %in% columns, , drop = FALSE]
  close <- function(count, n) abs(count - n) <= 5
  out <- list()
  for (name in unique(levels$column)) {
    rows <- levels[levels$column == name, , drop = FALSE]
    if (nrow(rows) != 2L) next
    rows <- rows[order(rows$level_order), , drop = FALSE]
    if (all(close(rows$n_rows, target))) {
      out[[name]] <- c(t0 = rows$level[[1L]], t1 = rows$level[[2L]])
    } else if (all(close(rows$n_rows, rev(target)))) {
      out[[name]] <- c(t0 = rows$level[[2L]], t1 = rows$level[[1L]])
    }
  }
  out
}

# For each platform of a group, the group's (first platform's) feature that
# each of its features stands for: by name (including names already matched
# for an earlier platform of the group), then by identical quantiles (a
# stacked table can name proteins differently but holds the same values),
# then by position
.clinical_omics_maps <- function(profile, platforms, features) {
  signature <- function(f) do.call(paste, c(lapply(f[.clinical_quantile_columns], format), sep = "|"))
  lead <- .clinical_omics_features(profile, platforms[1L, , drop = FALSE])
  known <- stats::setNames(seq_along(features), features)
  maps <- list()
  for (i in seq_len(nrow(platforms))) {
    rows <- .clinical_omics_features(profile, platforms[i, , drop = FALSE])
    at <- unname(known[rows$feature])
    if (anyNA(at)) {
      by_quantiles <- match(signature(rows), signature(lead))
      at[is.na(at)] <- by_quantiles[is.na(at)]
    }
    at[is.na(at)] <- ((seq_along(at) - 1L) %% length(features) + 1L)[is.na(at)]
    new <- !rows$feature %in% names(known)
    known <- c(known, stats::setNames(at[new], rows$feature[new]))
    maps[[platforms$platform[[i]]]] <- stats::setNames(at, rows$feature)
  }
  maps
}

# The availability flag for a platform at a visit: the flag (ending _t0 or
# _t1) sharing a word with the platform's name, otherwise the flag with the
# fewest people that still covers the samples wanted. Flags are matched by
# their names in the profile, so none is written here.
.clinical_omics_flag <- function(platform, visit, flags, wanted) {
  if (is.null(flags) || ncol(flags) == 0L) return(NA_character_)
  names <- colnames(flags)
  candidates <- names[grepl(paste0("_", visit, "$"), names)]
  if (length(candidates) == 0L) candidates <- names
  words <- function(x) setdiff(strsplit(tolower(x), "[^a-z0-9]+")[[1L]], c("", "has", visit, "data"))
  mine <- words(sub(":.*", "", platform))
  overlap <- vapply(candidates, function(flag) length(intersect(words(flag), mine)), integer(1L))
  if (any(overlap > 0L)) return(candidates[which.max(overlap)])
  # synthetic flag counts vary around the profile's, hence the 10% margin
  counts <- colSums(flags[, candidates, drop = FALSE])
  covering <- candidates[counts >= 0.9 * wanted]
  if (length(covering) == 0L) return(NA_character_)
  covering[which.min(counts[covering])]
}

.clinical_omics_features <- function(profile, platform) {
  profile$omics_features[profile$omics_features$source == platform$source &
                           profile$omics_features$platform == platform$platform, , drop = FALSE]
}

# Probabilities for each sample and feature: normal scores from the
# platform's components (33_omics_eigen.csv, 34_omics_loadings.csv), with a
# follow-up sample correlated feature by feature with the same person's
# baseline sample (36_omics_visit.csv). A planted `signal` (the people's
# scores, the loaded features `at` and their loadings `b`) then moves the
# loaded features' normal scores towards the scores of each sample's person,
# at both visits, keeping variance one and the visit correlation.
.clinical_omics_scores <- function(profile, platform, n, rows = NULL, visit = character(), signal = NULL) {
  features <- .clinical_omics_features(profile, platform)
  if (nrow(features) == 0L) {
    stop("The clinical profile has no features for platform ", platform$platform, ".", call. = FALSE)
  }
  pick <- function(data) data[data$source == platform$source & data$platform == platform$platform, , drop = FALSE]
  eigen_rows <- pick(profile$omics_eigen)
  eigen_rows <- eigen_rows[order(eigen_rows$pc), , drop = FALSE]
  loadings <- pick(profile$omics_loadings)
  n_features <- nrow(features)
  # dim<- on the fresh draws, which matrix() would copy
  z <- stats::rnorm(n * n_features)
  dim(z) <- c(n, n_features)
  pcs <- intersect(paste0("pc", eigen_rows$pc), names(loadings))
  if (length(pcs) > 0L) {
    lambda <- eigen_rows$eigenvalue[match(pcs, paste0("pc", eigen_rows$pc))]
    lambda[is.na(lambda) | lambda < 0] <- 0
    l <- as.matrix(loadings[match(features$feature, loadings$feature), pcs, drop = FALSE])
    l[is.na(l)] <- 0
    weighted <- l * rep(sqrt(lambda), each = n_features)
    common_variance <- rowSums(weighted^2)
    residual_sd <- sqrt(pmax(1 - common_variance, 0.01))
    scores <- matrix(stats::rnorm(n * length(pcs)), n, length(pcs))
    total_sd <- sqrt(common_variance + residual_sd^2)
    # a block of features at a time, in place, so that a platform with tens of
    # thousands of features needs no full-size temporaries
    for (block in split(seq_len(n_features), (seq_len(n_features) - 1L) %/% 1000L)) {
      z[, block] <- (scores %*% t(weighted[block, , drop = FALSE]) +
                       z[, block, drop = FALSE] * rep(residual_sd[block], each = n)) /
        rep(total_sd[block], each = n)
    }
  }
  mix <- NULL
  if (!is.null(signal) && !is.null(rows) && length(signal$at) > 0L) {
    mix <- .clinical_signal_mix(signal$scores[rows, , drop = FALSE], signal$b)
  }
  stability <- pick(profile$omics_visit)
  if (!is.null(rows) && nrow(stability) > 0L && any(visit == "t1")) {
    rho <- stability$rho[match(features$feature, stability$feature)]
    r <- 2 * sin(pi * rho / 6)
    r[is.na(r)] <- 0
    # both visits carry the same signal, which alone would raise the visit
    # correlation of a loaded feature
    if (!is.null(mix)) r[signal$at] <- .clinical_signal_visit_r(r[signal$at], mix$noise, mix$total)
    later <- which(visit == "t1")
    earlier <- match(rows[later], rows[visit == "t0"])
    has <- !is.na(earlier)
    base <- which(visit == "t0")[earlier[has]]
    z[later[has], ] <- z[base, , drop = FALSE] * rep(r, each = sum(has)) +
      z[later[has], , drop = FALSE] * rep(sqrt(1 - r^2), each = sum(has))
  }
  if (!is.null(mix)) {
    for (k in seq_along(signal$at)) {
      j <- signal$at[[k]]
      z[, j] <- .clinical_signal_blend(z[, j], mix$g[, k], mix$noise[[k]], mix$total[[k]])
    }
  }
  stats::pnorm(z)
}

# Values of one platform's features at the group's probabilities (through
# the group's feature map): samples by features, or (for RNA-seq matrices)
# features by samples with missing values as zero
.clinical_omics_values <- function(profile, platform, measure, genes_by_samples = FALSE) {
  features <- .clinical_omics_features(profile, platform)
  at <- unname(measure$maps[[platform$platform]])
  n <- nrow(measure$u)
  out <- if (genes_by_samples) {
    matrix(0, nrow(features), n, dimnames = list(features$feature, NULL))
  } else {
    matrix(NA_real_, n, nrow(features), dimnames = list(NULL, features$feature))
  }
  quantiles <- unname(as.matrix(features[.clinical_quantile_columns]))
  for (j in seq_len(nrow(features))) {
    quantile <- .clinical_quantile_fun(quantiles[j, ])
    if (is.null(quantile)) next
    # the kit's feature quantiles are of the raw values (its transform is only
    # for the low-rank summary, which uses ranks)
    value <- quantile(measure$u[, at[[j]]])
    missing <- features$share_missing[[j]]
    if (!is.na(missing) && missing > 0) value[stats::runif(n) < missing] <- NA
    if (genes_by_samples) {
      value[is.na(value)] <- 0
      out[j, ] <- value
    } else {
      out[, j] <- value
    }
  }
  out
}

# The sample-level columns of a platform's table, with the sample column
# holding the group's sample IDs and any visit column the sample's visit
.clinical_omics_samples <- function(profile, source, platform, measure, people, ids) {
  table_name <- .clinical_omics_samples_table(profile, platform)
  n <- nrow(measure$u)
  if (is.na(table_name)) return(data.frame(row.names = seq_len(n)))
  table <- data.frame(table = table_name, profile_table = table_name, class = "data.frame", n_rows = n,
                      stringsAsFactors = FALSE)
  linked <- .clinical_ids_for(profile, source, table_name, ids)
  data <- .clinical_table(profile, table, people, measure$rows, ids = linked, source = source, n = n)
  data <- as.data.frame(data, stringsAsFactors = FALSE, optional = TRUE)
  data <- .clinical_omics_repeated_ids(profile, source, table_name, data, measure$rows,
                                       c(platform$sample_column, names(linked)))
  if (!is.na(platform$sample_column) && platform$sample_column %in% names(data)) {
    data[[platform$sample_column]] <- .clinical_as_class(measure$ids, class(data[[platform$sample_column]])[1L])
  }
  # a column recording the visit holds each sample's own visit
  if (!is.null(measure$rows)) {
    visits <- .clinical_omics_visit_columns(profile, source, table_name, platform)
    for (name in intersect(names(visits), names(data))) {
      data[[name]] <- .clinical_as_class(unname(visits[[name]][measure$visit]), class(data[[name]])[1L])
    }
  }
  data
}

# Identifiers of a samples table that repeat across its samples (such as a
# plate or well) are drawn unique by .clinical_table(). Where the profile
# gives about as many distinct values as people, each person keeps their
# first sample's value; where it gives fewer, the values are drawn from a
# pool of that many. The person key and the columns in `skip` (the sample ID
# and identifiers linked to the wrangled list) are left alone.
.clinical_omics_repeated_ids <- function(profile, source, table_name, data, rows, skip) {
  info <- profile$tables[profile$tables$source == source & profile$tables$table == table_name, , drop = FALSE]
  columns <- .clinical_rows(profile$columns, table_name, source = source)
  columns <- columns[columns$role == "identifier" & !is.na(columns$n_distinct) &
                       !.clinical_is_person_key(columns$column) & !columns$column %in% skip &
                       columns$column %in% names(data), , drop = FALSE]
  n <- nrow(data)
  if (nrow(info) == 0L || is.na(info$n_rows[[1L]]) || n == 0L) return(data)
  for (i in seq_len(nrow(columns))) {
    name <- columns$column[[i]]
    distinct <- columns$n_distinct[[i]]
    if (distinct >= info$n_rows[[1L]] - 5) next
    if (!is.null(rows) && !is.na(info$n_persons[[1L]]) && abs(distinct - info$n_persons[[1L]]) <= 5) {
      data[[name]] <- data[[name]][match(rows, rows)]
    } else {
      k <- as.integer(max(1, min(distinct, n)))
      data[[name]] <- data[[name]][sample.int(k, n, replace = TRUE)]
    }
  }
  data
}

# One object of a source built from one or more platforms: wide (samples by
# features), long (one row per sample and feature), or a stack of several
# platforms' long rows (split by a column such as "platform = Olink")
.clinical_omics_object <- function(profile, source, platforms, groups, measure, structure, people, ids) {
  classes <- strsplit(structure$class, "/", fixed = TRUE)[[1L]]
  if ("data.table" %in% classes) classes <- "data.frame"
  stacked <- "split" %in% names(platforms) && any(!is.na(platforms$split))
  # features of the whole table (every platform of a stack), for telling
  # which long-table columns describe the feature
  firsts <- platforms[!duplicated(groups), , drop = FALSE]
  n_table_features <- sum(vapply(seq_len(nrow(firsts)), function(i) {
    nrow(.clinical_omics_features(profile, firsts[i, , drop = FALSE]))
  }, integer(1L)))
  parts <- list()
  for (group in unique(groups)) {
    in_group <- platforms[groups == group, , drop = FALSE]
    m <- measure(group)
    lead <- in_group[1L, , drop = FALSE]
    samples <- .clinical_omics_samples(profile, source, lead, m, people, ids)
    if (identical(lead$layout, "wide")) {
      values <- .clinical_omics_values(profile, lead, m)
      wide <- c(as.list(samples), lapply(seq_len(ncol(values)), function(j) values[, j]))
      names(wide) <- c(names(samples), colnames(values))
      rm(values)
      parts[[length(parts) + 1L]] <- structure(wide, class = "data.frame", row.names = .set_row_names(nrow(samples)))
      next
    }
    parts[[length(parts) + 1L]] <- .clinical_omics_long(profile, source, in_group, m, samples, n_table_features)
  }
  data <- if (length(parts) == 1L) parts[[1L]] else .clinical_bind_rows(.clinical_align(parts))
  rownames(data) <- NULL
  order <- profile$source_columns[profile$source_columns$source == source &
                                    profile$source_columns$table == sub(":.*", "", platforms$platform[[1L]]), ,
                                  drop = FALSE]
  if (nrow(order) > 0L) data <- .clinical_source_order(data, order)
  class(data) <- classes
  data
}

# A table's columns in the source file's order and classes
# (04b_source_columns.csv); a column the kit's tables don't hold is missing
.clinical_source_order <- function(data, order) {
  order <- order[order(order$position), , drop = FALSE]
  out <- lapply(seq_len(nrow(order)), function(i) {
    name <- order$column[[i]]
    if (name %in% names(data)) .clinical_as_class(data[[name]], order$class[[i]]) else
      .clinical_na(order$class[[i]], nrow(data))
  })
  names(out) <- order$column
  data <- as.data.frame(out, stringsAsFactors = FALSE, optional = TRUE)
  names(data) <- order$column
  data
}

# Protein names for a source's reference tables (such as a name lookup):
# each platform's own names, with the name the group's stacked table uses
# for the same protein. Platforms whose names share a word with the table's
# are used if there are any.
.clinical_omics_names <- function(platforms, groups, measure, table) {
  if (nrow(platforms) == 0L) return(data.frame(own = character(), clean = character(), platform = character()))
  words <- function(x) strsplit(tolower(x), "[^a-z0-9]+")[[1L]]
  mine <- vapply(platforms$platform, function(p) length(intersect(words(sub(":.*", "", p)), words(table))) > 0L,
                 logical(1L))
  out <- list()
  for (group in unique(groups)) {
    m <- measure(group)
    stacked <- m$platforms$platform[!is.na(m$platforms$split)]
    clean <- if (length(stacked) > 0L) {
      map <- m$maps[[stacked[[1L]]]]
      names(map)[match(seq_along(m$features), map)]
    } else m$features
    for (platform in m$platforms$platform) {
      if (platform %in% stacked || (any(mine) && !platform %in% platforms$platform[mine])) next
      map <- m$maps[[platform]]
      out[[length(out) + 1L]] <- data.frame(own = names(map), clean = clean[map], platform = sub(":.*", "", platform),
                                            group = group, stringsAsFactors = FALSE)
    }
  }
  names <- if (length(out) == 0L) data.frame(own = character(), clean = character(), platform = character(),
                                             group = integer()) else do.call(rbind, out)
  # one row per protein name and group: tables of the same measurements (wide
  # and long) share their names
  names <- names[!duplicated(names[c("own", "group")]), , drop = FALSE]
  attr(names, "matched") <- any(mine)
  names
}

# A reference table of an omics source (no people): generated from its
# profile, with its name columns (high cardinality text) holding the
# source's protein names: a platform's own name in the first, the stacked
# table's name for the same protein in the others. A single name column
# holds the matched platforms' own names, or else the stacked table's names.
.clinical_omics_reference <- function(profile, source, table, structure, names) {
  table$profile_table <- table$table
  table$class <- if (grepl("data.frame", structure$class, fixed = TRUE)) structure$class else "data.frame"
  data <- .clinical_table(profile, table, NULL, NULL, source = source)
  columns <- .clinical_rows(profile$columns, table$table, source = source)
  name_columns <- columns$column[columns$role == "high_cardinality" & columns$class == "character"]
  n <- nrow(data)
  if (n == 0L || length(name_columns) == 0L || nrow(names) == 0L) return(data)
  if (length(name_columns) == 1L) {
    distinct <- unique(if (isTRUE(attr(names, "matched"))) names$own else names$clean)
    data[[name_columns]] <- distinct[(seq_len(n) - 1L) %% length(distinct) + 1L]
    return(data)
  }
  pick <- (seq_len(n) - 1L) %% nrow(names) + 1L
  data[[name_columns[[1L]]]] <- names$own[pick]
  for (name in name_columns[-1L]) data[[name]] <- names$clean[pick]
  # a categorical column whose levels are the platforms' names records the platform
  categorical <- .clinical_rows(profile$categorical, table$table, source = source)
  for (name in columns$column[columns$role == "categorical" & columns$class == "character"]) {
    levels <- unique(categorical$level[categorical$column == name & categorical$stratum_var == "all"])
    at <- match(tolower(names$platform[pick]), tolower(levels))
    if (length(levels) > 0L && !anyNA(at)) data[[name]] <- levels[at]
  }
  data
}

# A long table: the sample columns repeated for each feature, then the
# row-level columns, each of which (other than the feature and value columns,
# which come from the platforms):
# - keeps the sample's value where the sample columns hold it;
# - describes the sample (one value per sample) where a samples table of the
#   source holds a column of that name, such as a plate;
# - describes the feature (one value per feature) where it has no more
#   distinct values than the whole table has features (every platform of a
#   stack), allowing for the kit's rounding of counts to 5;
# - otherwise varies by row.
# Identifiers and names that describe samples or vary by row are drawn from
# as many distinct values as the profile gives, not one per row.
.clinical_omics_long <- function(profile, source, platforms, measure, samples,
                                 n_table_features = nrow(.clinical_omics_features(profile, platforms[1L, ]))) {
  lead <- platforms[1L, , drop = FALSE]
  n_samples <- nrow(measure$u)
  features <- .clinical_omics_features(profile, lead)$feature
  n <- n_samples * length(features)
  sample_index <- rep(seq_len(n_samples), each = length(features))
  feature_index <- rep(seq_along(features), times = n_samples)
  # each sample's columns repeated, column by column (indexing the data frame
  # by row would make millions of unique row names)
  out <- lapply(samples, `[`, sample_index)
  out <- structure(out, names = names(samples), class = "data.frame", row.names = .set_row_names(n))
  base <- sub(":.*", "", lead$platform)
  long_name <- c(paste0(base, "/long_rows"), paste0(sub(":.*", "", base), "/long_rows"))
  long_name <- long_name[long_name %in% profile$tables$table[profile$tables$source == source]][1L]
  if (is.na(long_name) && grepl(":", lead$platform)) {
    stacks <- profile$tables$table[profile$tables$source == source & endsWith(profile$tables$table, "/long_rows")]
    long_name <- stacks[startsWith(lead$platform, sub("/long_rows$", "", stacks))][1L]
  }
  if (!is.na(long_name)) {
    columns <- .clinical_rows(profile$columns, long_name, source = source)
    columns <- columns[order(columns$position), , drop = FALSE]
    columns <- columns[!columns$column %in% c(lead$feature_column, platforms$value_column, names(samples)), ,
                       drop = FALSE]
    sample_tables <- profile$columns[profile$columns$source == source &
                                       endsWith(profile$columns$table, "/samples") &
                                       !profile$columns$role %in% "empty", , drop = FALSE]
    describes_sample <- columns$column %in% sample_tables$column
    describes_feature <- !describes_sample & !is.na(columns$n_distinct) &
      columns$n_distinct <= 5 * ceiling(n_table_features / 5)
    by_sample <- .clinical_omics_long_columns(profile, source, long_name, columns[describes_sample, , drop = FALSE],
                                              n_samples, pooled = TRUE)
    by_feature <- .clinical_omics_long_columns(profile, source, long_name, columns[describes_feature, , drop = FALSE],
                                               length(features), pooled = FALSE)
    by_row <- .clinical_omics_long_columns(profile, source, long_name,
                                           columns[!describes_sample & !describes_feature, , drop = FALSE], n,
                                           pooled = TRUE)
    for (name in columns$column) {
      out[[name]] <- if (name %in% names(by_sample)) {
        by_sample[[name]][sample_index]
      } else if (name %in% names(by_feature)) {
        by_feature[[name]][feature_index]
      } else {
        by_row[[name]]
      }
    }
  }
  if (!is.na(lead$feature_column)) out[[lead$feature_column]] <- features[feature_index]
  for (i in seq_len(nrow(platforms))) {
    platform <- platforms[i, , drop = FALSE]
    if (is.na(platform$value_column)) next
    values <- .clinical_omics_values(profile, platform, measure)
    out[[platform$value_column]] <- as.vector(t(values))
    if ("split" %in% names(platform) && !is.na(platform$split)) {
      split <- strsplit(platform$split, " = ", fixed = TRUE)[[1L]]
      if (length(split) == 2L) out[[split[[1L]]]] <- split[[2L]]
    }
  }
  out
}

# `n` values of some columns of a long table. With `pooled`, identifier and
# name columns take their values from a pool of as many distinct values as the
# column has (at most `n`), drawn like the column's other values.
.clinical_omics_long_columns <- function(profile, source, table_name, columns, n, pooled) {
  table <- function(n) {
    data.frame(table = table_name, profile_table = table_name, class = "data.frame", n_rows = n,
               stringsAsFactors = FALSE)
  }
  pool <- if (pooled) columns$column[columns$role %in% c("identifier", "high_cardinality")] else character()
  out <- as.list(.clinical_table(profile, table(n), NULL, NULL, source = source, n = n,
                                 only = setdiff(columns$column, pool)))
  for (name in pool) {
    k <- columns$n_distinct[columns$column == name][1L]
    k <- as.integer(max(1, min(if (is.na(k)) n else k, n)))
    if (n == 0L) k <- 0L
    values <- .clinical_table(profile, table(k), NULL, NULL, source = source, n = k, only = name)[[name]]
    out[[name]] <- values[sample.int(k, n, replace = TRUE)]
  }
  out
}

# Unique sample IDs for a group, from the sample column's shapes
.clinical_omics_sample_ids <- function(profile, source, platform, n) {
  column <- platform$sample_column
  shapes <- profile$id_shapes[profile$id_shapes$source == source & profile$id_shapes$column %in% column, , drop = FALSE]
  shapes <- shapes[shapes$stratum_var == "all", , drop = FALSE]
  value <- .clinical_draw_shapes(shapes[!duplicated(shapes$level), , drop = FALSE], n, unique = TRUE)
  if (is.null(value)) value <- sprintf("SYN-%s-%06d", toupper(gsub("[^A-Za-z0-9]+", "", platform$platform)), seq_len(n))
  value
}

# Bind tables whose columns differ, filling absent columns with NA
.clinical_align <- function(parts) {
  columns <- unique(unlist(lapply(parts, names)))
  lapply(parts, function(part) {
    for (name in setdiff(columns, names(part))) part[[name]] <- rep(NA, nrow(part))
    part[columns]
  })
}

# rbind() for data frames with the same columns, one column at a time (much
# faster for millions of rows). Factors get the union of their levels in order
# of appearance, as rbind() gives them; columns whose classes differ between
# tables fall back to rbind().
.clinical_bind_rows <- function(parts) {
  columns <- names(parts[[1L]])
  same <- all(vapply(parts, function(part) identical(names(part), columns), logical(1L))) &&
    all(vapply(columns, function(name) {
      length(unique(lapply(parts, function(part) class(part[[name]])))) == 1L
    }, logical(1L)))
  if (!same) return(do.call(rbind, parts))
  out <- lapply(columns, function(name) {
    pieces <- lapply(parts, `[[`, name)
    if (is.factor(pieces[[1L]])) {
      levels <- unique(unlist(lapply(pieces, levels), use.names = FALSE))
      return(factor(unlist(lapply(pieces, as.character), use.names = FALSE), levels = levels))
    }
    do.call(c, unname(pieces))
  })
  names(out) <- columns
  n <- sum(vapply(parts, nrow, integer(1L)))
  structure(out, class = "data.frame", row.names = .set_row_names(n))
}

# A tximport list (abundance, counts, length, countsFromAbundance) with the
# profiled genes as rows and synthetic samples as columns. Abundance follows
# the profile (TPM); counts add a library size per sample (32_omics_samples.csv)
# and a length per gene.
.clinical_tximport <- function(profile, platform, structure, measure) {
  # genes by samples, built a sample at a time so that only the returned
  # matrices take full-size memory
  abundance <- .clinical_omics_values(profile, platform, measure, genes_by_samples = TRUE)
  n_genes <- nrow(abundance)
  n_samples <- ncol(abundance)
  colnames(abundance) <- .clinical_omics_sample_ids(profile, platform$source, platform, n_samples)
  gene_length <- stats::rlnorm(n_genes, log(1500), 0.6)
  length <- matrix(0, n_genes, n_samples, dimnames = dimnames(abundance))
  for (j in seq_len(n_samples)) length[, j] <- gene_length * stats::runif(n_genes, 0.95, 1.05)
  stats_rows <- profile$omics_samples[profile$omics_samples$source == platform$source &
                                        profile$omics_samples$platform == platform$platform &
                                        profile$omics_samples$stat == "library_size", , drop = FALSE]
  quantile <- if (nrow(stats_rows) > 0L) {
    .clinical_quantile_fun(unlist(stats_rows[1L, .clinical_quantile_columns], use.names = FALSE))
  }
  library_size <- if (is.null(quantile)) rep(2e7, n_samples) else quantile(stats::runif(n_samples))
  counts <- matrix(0, n_genes, n_samples, dimnames = dimnames(abundance))
  for (j in seq_len(n_samples)) {
    weight <- abundance[, j] * length[, j]
    value <- round(weight / sum(weight) * library_size[[j]])
    value[!is.finite(value)] <- 0
    counts[, j] <- value
  }
  out <- list(abundance = abundance, counts = counts, length = length, countsFromAbundance = "no")
  out[intersect(structure$path, names(out))]
}

# A person-level table of an omics source (such as genotype carriers): its
# people are those with the matching availability flag
.clinical_omics_person_table <- function(profile, source, table, structure, people, scale, ids) {
  wanted <- round(table$n_persons * scale)
  flags <- attr(people, "flags")
  pool <- which(people$registrant)
  flag <- .clinical_omics_flag(table$table, "none", flags, wanted)
  if (!is.na(flag) && sum(flags[, flag]) < 0.9 * wanted) flag <- NA_character_
  if (!is.na(flag)) pool <- intersect(pool, which(flags[, flag]))
  rows <- sort(pool[sample.int(length(pool), min(wanted, length(pool)))])
  table$profile_table <- table$table
  table$class <- if (grepl("data.frame", structure$class, fixed = TRUE)) structure$class else "data.frame"
  .clinical_table(profile, table, people, rows, ids = .clinical_ids_for(profile, source, table$table, ids),
                  source = source)
}

# Person-level identifiers for a table's identifier columns that share a name
# (ignoring case) with one in the wrangled list
.clinical_ids_for <- function(profile, source, table, ids) {
  columns <- .clinical_rows(profile$columns, table, source = source)
  columns <- columns[columns$role == "identifier", , drop = FALSE]
  out <- list()
  for (name in columns$column) {
    if (!is.null(ids[[tolower(name)]])) out[[name]] <- ids[[tolower(name)]]
  }
  out
}
