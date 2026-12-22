# HES profile loading and cached sampling weights --------------------------------

# Checksum of the HES profile; its approval is recorded in
# inst/extdata/hes-profile-approval.csv
.hes_profile_sha256 <- "de180761b4c05d25fc26fe6e716bdefbdae61c1c8562ab1516c87a2a4549daaa"

# The aggregate profile behind synthetic HES: column layout of REACT's linked
# HES tables, admission-rate parameters calibrated to REACT's aggregate HES
# profile, national diagnosis and procedure frequencies (HES 2023-24) and value
# frequencies from NHS England's artificial HES. See inst/HES_SYNTHETIC.md.
.hes_profile <- function() {
  if (is.null(.reactextract_env$hes_profile)) {
    path <- system.file("extdata", "hes-profile.rds", package = "reactextract")
    if (!nzchar(path) || !identical(.sha256_file(path), .hes_profile_sha256)) {
      stop("HES profile checksum mismatch.", call. = FALSE)
    }
    approval_path <- system.file("extdata", "hes-profile-approval.csv", package = "reactextract")
    approval <- if (nzchar(approval_path)) .read_literal_csv(approval_path) else data.frame()
    if (nrow(approval) != 1L ||
        !all(c("profile_sha256", "approval_status") %in% names(approval)) ||
        approval$approval_status[[1L]] != "formally_approved" ||
        approval$profile_sha256[[1L]] != .hes_profile_sha256) {
      stop("The bundled HES profile approval record is invalid.", call. = FALSE)
    }
    .reactextract_env$hes_profile <- readRDS(path)
  }
  .reactextract_env$hes_profile
}

.hes_cached <- function(key, make) {
  key <- paste0("hes|", key)
  value <- .reactextract_env[[key]]
  if (is.null(value)) {
    value <- make()
    assign(key, value, envir = .reactextract_env)
  }
  value
}

# share of a code's episodes that are female, as a weight for one sex
.hes_sex_weight <- function(female_share, female) {
  w <- if (female) female_share else 1 - female_share
  w[is.na(w)] <- 0.5
  w
}

# Codes that only one sex can have. The ICD-10 lists follow the categories
# that WHO's ICD-10 instruction manual limits to one sex. The OPCS-4 lists are
# the chapters and categories for the female genital tract and pregnancy (P, Q
# and R), the outlet of the female bladder, the male genital organs (N), and
# the prostate and the outlet of the male bladder. In the HES 2023-24 tables
# over 99.9% of episodes with these codes have that sex; the rest are miscoded,
# or have a sex share that is not published.
.hes_one_sex_codes <- list(
  diagnosis = c(
    female = paste0("^(A34|B373|C5[1-8]|C796|D06|D07[0-3]|D2[5-8]|D39|E28|E894|F525|F53|I863|L292|L705|",
                    "M80[01]|M81[01]|M830|N[78]|N9[0-8]|N99[23]|O|P546|Q5[0-2]|R87|S314|S37[4-6]|T19[23]|",
                    "T833|Z014|Z124|Z30[135]|Z31[12]|Z3[2-7]|Z39|Z875|Z975)"),
    male = paste0("^(B260|C6[0-3]|D07[4-6]|D176|D29|D40|E29|E895|F524|I861|L291|N4|N5[01]|Q5[3-5]|R86|",
                  "S31[23]|Z125)")
  ),
  procedure = c(female = "^([PQR]|M5[1-8])", male = "^(N|M6[1-8]|M70)")
)

# TRUE for the codes that a person of this sex can't have
.hes_other_sex <- function(codes, female, kind = "diagnosis") {
  grepl(.hes_one_sex_codes[[kind]][[if (female) "male" else "female"]], codes)
}

# Primary diagnosis weights for one age band and sex. U codes (COVID-19 and
# other emergency-use codes) come only from the COVID-19 process, which
# follows REACT's monthly counts, so they are excluded here.
.hes_diagnosis_prob <- function(profile, band, female) {
  .hes_cached(paste(profile$version, "diagnosis", band, female, sep = "|"), function() {
    tab <- profile$diagnosis
    p <- tab$age[, band] * .hes_sex_weight(tab$female_share, female)
    p[grepl("^U", tab$codes) | .hes_other_sex(tab$codes, female)] <- 0
    p / sum(p)
  })
}

# Procedure weights for one age band, sex and admission type; "-" means no
# procedure and its odds are shifted to match REACT's share of episodes with one
.hes_procedure_prob <- function(profile, band, female, admission) {
  .hes_cached(paste(profile$version, "procedure", band, female, admission, sep = "|"), function() {
    tab <- profile$procedure
    overall <- colSums(tab$admission_share * tab$fce) / sum(tab$fce)
    p <- tab$age[, band] * .hes_sex_weight(tab$female_share, female) *
      tab$admission_share[, admission] / overall[[admission]]
    p[.hes_other_sex(tab$codes, female, "procedure")] <- 0
    p <- p / sum(p)
    none <- tab$codes == "-"
    odds <- p[none] / (1 - p[none]) / profile$procedure_multiplier
    p_none <- odds / (1 + odds)
    p[none] <- 0
    p <- p / sum(p) * (1 - p_none)
    p[none] <- p_none
    p
  })
}

# Secondary diagnoses: national frequencies, tilted towards the age band and
# sex using each code's profile as a primary diagnosis where that is reliable
.hes_secondary_prob <- function(profile, band, female) {
  .hes_cached(paste(profile$version, "secondary", band, female, sep = "|"), function() {
    tab <- profile$diagnosis
    sec <- profile$secondary
    i <- match(sec$codes, tab$codes)
    reliable <- !is.na(i) & tab$fce[pmax(i, 1)] >= 200
    all_age <- colSums(tab$age)
    age_tilt <- rep(1, length(i))
    age_tilt[reliable] <- (tab$age[i[reliable], band] / tab$fce[i[reliable]]) /
      (all_age[band] / sum(all_age))
    sex_tilt <- rep(1, length(i))
    female_overall <- sum(tab$female_share * tab$fce, na.rm = TRUE) / sum(tab$fce[!is.na(tab$female_share)])
    sex_tilt[reliable] <- .hes_sex_weight(tab$female_share[i[reliable]], female) /
      (if (female) female_overall else 1 - female_overall)
    p <- sec$prob * pmin(pmax(age_tilt, 0.02), 50) * pmin(pmax(sex_tilt, 0.02), 50)
    p[grepl("^U", sec$codes) | .hes_other_sex(sec$codes, female)] <- 0
    p / sum(p)
  })
}

# National episodes by age band and sex: the share in the given bands (by their
# lower ages) and sexes
.hes_activity_share <- function(profile, ages, sexes = c("female", "male")) {
  tab <- profile$diagnosis
  bands <- profile$age_bands %in% ages
  shares <- vapply(c(female = TRUE, male = FALSE), function(female) {
    sum(tab$age[, bands] * .hes_sex_weight(tab$female_share, female))
  }, numeric(1))
  sum(shares[sexes]) / sum(tab$age)
}

# Outpatient procedures have no age or sex breakdown, so only the codes that
# belong to one sex differ: the other sex never has them, and their frequency
# among the sex that does is raised by its share of activity
.hes_op_procedure_prob <- function(profile, female) {
  .hes_cached(paste(profile$version, "op_procedure", female, sep = "|"), function() {
    p <- profile$op_procedures$prob
    codes <- profile$op_procedures$values
    own <- .hes_other_sex(codes, !female, "procedure")
    p[own] <- p[own] / .hes_activity_share(profile, profile$age_bands, if (female) "female" else "male")
    p[.hes_other_sex(codes, female, "procedure")] <- 0
    p / sum(p)
  })
}

# Specialties (MAINSPEF, TRETSPEF) that see only some people, from the NHS Data
# Dictionary's main specialty and treatment function codes: lower and upper age
# and sex ("" = both). A specialty that is not listed sees everyone.
.hes_specialty_groups <- list(
  # obstetrics; midwifery
  obstetric = list(codes = c("501", "560"), ages = c(15, 50), sex = "female"),
  # gynaecology; gynaecological oncology
  gynaecology = list(codes = c("502", "503"), ages = c(10, Inf), sex = "female"),
  # neonatal critical care; well babies
  newborn = list(codes = c("422", "424"), ages = c(0, 1), sex = ""),
  # paediatrics and its subspecialties, and child and adolescent psychiatry
  child = list(codes = c("142", "171", 211:291, "321", "420", "421", "711"), ages = c(0, 18), sex = ""),
  # elderly medicine; old age psychiatry
  older = list(codes = c("430", "715"), ages = c(65, Inf), sex = "")
)

# Specialty weights for one age band and sex. A specialty that sees only some
# people is never given to anyone else, and its frequency among the people it
# sees is raised by their share of national activity, so that a population like
# England's keeps about the released frequencies overall.
.hes_specialty_prob <- function(profile, table, column, band, female) {
  .hes_cached(paste(profile$version, table, column, band, female, sep = "|"), function() {
    rule <- profile$fill_rules[[table]][[column]]
    p <- rule$prob
    age <- profile$age_bands[band]
    for (group in .hes_specialty_groups) {
      listed <- rule$values %in% group$codes
      sees <- age >= group$ages[1] && age < group$ages[2] && group$sex %in% c("", if (female) "female" else "male")
      ages <- profile$age_bands[profile$age_bands >= group$ages[1] & profile$age_bands < group$ages[2]]
      sexes <- if (group$sex == "") c("female", "male") else group$sex
      p[listed] <- if (sees) p[listed] / .hes_activity_share(profile, ages, sexes) else 0
    }
    p / sum(p)
  })
}

# One specialty per spell or course, by the age and sex at its first record
.hes_specialties <- function(profile, table, column, key) {
  .hes_sample_by_group(key, profile$fill_rules[[table]][[column]]$values, function(k) {
    .hes_specialty_prob(profile, table, column, k %/% 2L, k %% 2L == 1L)
  })
}
