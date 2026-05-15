# Synthetic microbiome study data generator
# Probiotic + dietary intervention study
# Designed as a teaching dataset for micropraxis tutorials
#
# Study design summary:
#   72 subjects, 2 sites, 3 arms, 4 timepoints
#   Primary driver: fiber intake (continuous)
#   Secondary drivers: age (small), probiotic arm (small, sparse)
#   Null variables: sex, weight (measured but not generative)
#   90 biological ASVs + 1 spike-in (ASV_000) as ALR reference
#   Spike-in competes for reads like any real DNA (same constant sum constraint)
#
# Missing data mechanisms:
#   - fiber/calories/protein/adherence: NA at T0 by design
#   - weight_kg at T1: NA for all Site B subjects (data collection failure)
#   - T3 dropout: probability increases with age and Control arm membership
#   - fiber/calories/protein at T3: additional NA for subjects age > 60
#
# Dear Reader: if you're finding this hard to follow (it's fairly detailed!),
# then try stepping through it with `browser()` and you can see how things are
# being generated!
#
# TODO: need to get some more of these counts down to zero

# Parameters +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

set.seed(437089)

N_SUBJECTS <- 72
N_SITES <- 2
ARMS <- c("ProbioticMealPlan", "PlaceboMealPlan", "Control")
TIMEPOINTS <- c("T0", "T1", "T2", "T3")

# Number of subjects is divisible by number of arms
stopifnot(N_SUBJECTS %% length(ARMS) == 0)

N_PHYLA <- 5
N_GENERA <- 12
N_ASVS <- 90

# Sequencing depth parameters (rlnorm)
DEPTH_MEAN_LOG <- log(20000)
DEPTH_SD_LOG <- 0.2
DEPTH_MIN <- 1000

# Baseline ALR values (community shape before any effects). Recall that ALR is
# log( ASV__i_j / ASV__i_spike) for sample i and ASV j. Given that the
# spike-in is supposed to be more or less stable across samples, and fairly
# highly abundant, that means the majority of the ASVs should have negative
# ALR values, because the log of values x, st 0 < x <= 1 is negative.
#
# mean = -4 means that on avg most ASVs will be about 4 logs less abundant
# than spike-in
#
# Try this to see the vaguely reasonable base community rank abundance curve:
#   props <-exp(c(0, rnorm(1000, mean = -4, sd = 1.5)))
#   plot(props / sum(props))
SPIKE_MEAN <- -4
SPIKE_SD <- 1.5

# Fiber intake by arm: mean daily grams (post-baseline)
FIBER_MEAN_PROBIOTIC <- 28
FIBER_MEAN_PLACEBO <- 28
FIBER_MEAN_CONTROL <- 16
FIBER_SD <- 2
FIBER_SD_CONTROL <- 4

# Calories by arm: target 2000 kcal for meal plan arms
CALORIES_MEAN_PLAN <- 2000
CALORIES_MEAN_CONTROL <- 2200
CALORIES_SD_PLAN <- 150
CALORIES_SD_CONTROL <- 300

# Protein by arm: target 80g for meal plan arms
PROTEIN_MEAN_PLAN <- 80
PROTEIN_MEAN_CONTROL <- 60
PROTEIN_SD_PLAN <- 10
PROTEIN_SD_CONTROL <- 18

# Adherence scoring weights (must sum to 1)
ADHERENCE_WEIGHT_FIBER <- 0.5
ADHERENCE_WEIGHT_CALORIES <- 0.3
ADHERENCE_WEIGHT_PROTEIN <- 0.2
stopifnot(
  sum(
    ADHERENCE_WEIGHT_FIBER,
    ADHERENCE_WEIGHT_CALORIES,
    ADHERENCE_WEIGHT_PROTEIN
  ) ==
    1
)


# Subject demographic parameters
AGE_MEAN <- 45
AGE_SD <- 12
AGE_MIN <- 22
AGE_MAX <- 70
# Weight in kg
WEIGHT_MEAN <- 75
WEIGHT_SD <- 10
WEIGHT_MIN <- 55
WEIGHT_MAX <- 105

# Weight change under intervention (kg, approximate over full study)
WEIGHT_CHANGE_PLAN <- -2.0
WEIGHT_CHANGE_CONTROL <- 0.0
WEIGHT_CHANGE_SD <- 1.5

# Dropout parameters (T3 only)
DROPOUT_BASE_PROB <- 0.20
DROPOUT_AGE_EFFECT <- 0.004
DROPOUT_AGE_PIVOT <- 45
DROPOUT_CONTROL_EXTRA <- 0.05

# Older subject food diary missingness (T3 only)
OLDER_SUBJECT_AGE_THRESHOLD <- 60
OLDER_SUBJECT_NA_PROB <- 0.30

# Generative model: random effect scales
SIGMA_PHYLUM <- 0.6
SIGMA_ASV <- 0.3


# This beta seems small, but remember that it's multiplied by age, and we don't want to
# end up with ALR values whose magnitude is like 20+.

# Probiotic is yes/no (1 or 0).

# Generative model: beta effect scales
#
# Each of these effects has a mean centered at 0, and this SD is used to see how
# much whatever it is will vary from 0.
#
# We weight them by the mean values of their covariate to keep generated ALR
# values under control, but still have the effects scaled the way we want.

BETA_FIBER_SD <- 0.8 /
  mean(c(FIBER_MEAN_CONTROL, FIBER_MEAN_PLACEBO, FIBER_MEAN_PROBIOTIC))

BETA_AGE_SD <- 0.4 / AGE_MEAN

# This is a T/F value so it's fine without the weighting.
BETA_PROBIOTIC_SD <- 0.3

# Proportion of ASVs with nonzero betas
FIBER_RESPONSIVE_PROP <- 30 / N_ASVS
AGE_RESPONSIVE_PROP <- 15 / N_ASVS
PROBIOTIC_RESPONSIVE_N <- 5

# Timepoint drift scale (small, fixed per timepoint x ASV)
SIGMA_TIMEPOINT_DRIFT <- 0.15

# T3 fiber regression toward control mean (proportion of gap closed)
T3_REGRESSION_FACTOR <- 0.40

# Proportion of T2 subjects with technical replicates
REPLICATE_PROP <- 0.20

# Taxonomy structure +++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# ASVs per phylum (must sum to N_ASVS)
ASVS_PER_PHYLUM <- c(
  Phylum_A = 35,
  Phylum_B = 20,
  Phylum_C = 15,
  Phylum_D = 12,
  Phylum_E = 8
)

# Genera per phylum (must sum to N_GENERA)
GENERA_PER_PHYLUM <- c(
  Phylum_A = 4,
  Phylum_B = 3,
  Phylum_C = 2,
  Phylum_D = 2,
  Phylum_E = 1
)

stopifnot(sum(ASVS_PER_PHYLUM) == N_ASVS)
stopifnot(sum(GENERA_PER_PHYLUM) == N_GENERA)
stopifnot(length(ASVS_PER_PHYLUM) == N_PHYLA)


# Helper functions +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# NegBin parameterized by mean and phi (variance = mean + mean^2 / phi)
rnbinom_meanphi <- function(n, mean, phi) {
  # From the R docs: An alternative parametrization (often used in ecology) is
  # by the mean mu (see above), and size, the dispersion parameter, where prob =
  # size/(size+mu). The variance is mu + mu^2/size in this parametrization.
  rnbinom(n = n, mu = mean, size = phi)
}

# Soft clamp: draws outside [lo, hi] are redrawn (up to max_tries times)
draw_clamped_normal <- function(n, mean, sd, lo, hi, max_tries = 20) {
  result <- rnorm(n = n, mean = mean, sd = sd)

  for (i in seq_len(max_tries)) {
    bad <- result < lo | result > hi

    if (!any(bad)) {
      break
    }

    how_many_bad <- sum(bad)

    result[bad] <- rnorm(n = how_many_bad, mean = mean, sd = sd)
  }

  # Clamp the result
  pmax(lo, pmin(hi, result))
}

# ALR inverse transform: given alr vector (length J, that is, J is the N_TAXA -
# 1 logratios for that sample) and spike-in log-abundance, returns proportions
# for all J+1 compositions (spike-in is reference, alr=0)
alr_inverse <- function(alr_vec) {
  # alr_vec is log(x_j / x_spike) for j = 1..J
  # prepend 0 for the spike-in (reference), then transform back
  #
  # spike-in is zero because log(x_spike / x_spike) = log(1) = 0

  # These ALR valuse shouldn't be too big so exponentiating them shouldn't lead
  # to too weird of problems.
  #
  # The spike in should be one of the biggest things in the sample, so you
  # shouldn't see too many ASVs way more abundant than it is. This is a little
  # assumption check. If this fails, then our ALR generating process is probably
  # messed up.
  stopifnot(all(-20 < alr_vec & alr_vec < 5))

  # exp( log(x_i / x_spike) ) -> x_i / x_spike
  xi_to_xspike_proportions <- exp(c(0, alr_vec))

  # Normalize to sum to 1, i.e., convert to proportions
  relative_abundances <- xi_to_xspike_proportions /
    sum(xi_to_xspike_proportions)

  relative_abundances
}


# Taxonomy table +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

build_taxonomy_table <- function() {
  phylum_names <- names(ASVS_PER_PHYLUM)

  # Assign genera labels within each phylum
  genus_labels <- unlist(lapply(phylum_names, function(ph) {
    n <- GENERA_PER_PHYLUM[ph]
    paste0(ph, "_Genus_", seq_len(n))
  }))

  # Assign each ASV to a phylum and genus
  phylum_assignments <- rep(phylum_names, times = ASVS_PER_PHYLUM)

  genus_assignments <- unlist(lapply(phylum_names, function(ph) {
    n_asvs <- ASVS_PER_PHYLUM[ph]
    n_gen <- GENERA_PER_PHYLUM[ph]
    gen_labels <- paste0(ph, "_Genus_", seq_len(n_gen))
    # Distribute ASVs roughly evenly across genera within phylum
    rep(gen_labels, length.out = n_asvs)
  }))

  asv_ids <- sprintf("ASV_%03d", seq_len(N_ASVS))

  data.frame(
    asv_id = asv_ids,
    phylum = phylum_assignments,
    genus = genus_assignments,
    stringsAsFactors = FALSE
  )
}


# Subject table ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

build_subject_table <- function() {
  subject_ids <- sprintf("S%03d", seq_len(N_SUBJECTS))

  # Block randomization: balanced arm assignment within each site
  # Site A: subjects 1-36, Site B: subjects 37-72
  subjects_per_site <- N_SUBJECTS / N_SITES
  arm_block <- rep(ARMS, times = subjects_per_site / length(ARMS))

  site_a_arms <- sample(arm_block)
  site_b_arms <- sample(arm_block)

  arms <- c(site_a_arms, site_b_arms)
  sites <- rep(c("SiteA", "SiteB"), each = subjects_per_site)

  ages <- draw_clamped_normal(
    n = N_SUBJECTS,
    mean = AGE_MEAN,
    sd = AGE_SD,
    lo = AGE_MIN,
    hi = AGE_MAX
  )
  weights <- draw_clamped_normal(
    n = N_SUBJECTS,
    mean = WEIGHT_MEAN,
    sd = WEIGHT_SD,
    lo = WEIGHT_MIN,
    hi = WEIGHT_MAX
  )
  sexes <- sample(c("Male", "Female"), size = N_SUBJECTS, replace = TRUE)

  data.frame(
    subject_id = subject_ids,
    arm = arms,
    site = sites,
    age = round(ages, digits = 1),
    sex = sexes,
    baseline_weight = round(weights, digits = 1),
    stringsAsFactors = FALSE
  )
}


# Dropout ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Returns a logical vector: TRUE means subject drops out at T3
assign_dropout <- function(subjects) {
  # Older folks more likely to drop out of our study
  age_contribution <- DROPOUT_AGE_EFFECT *
    pmax(0, subjects$age - DROPOUT_AGE_PIVOT)

  # Control folks also more likely to drop out ... maybe they don't feel the
  # benefit or whatever reason.
  control_contribution <- ifelse(
    subjects$arm == "Control",
    DROPOUT_CONTROL_EXTRA,
    0
  )

  # Weight the base dropout by our two little factors
  dropout_prob <- DROPOUT_BASE_PROB + age_contribution + control_contribution
  dropout_prob <- pmin(dropout_prob, 0.95)

  runif(N_SUBJECTS) < dropout_prob
}


# Longitudinal metadata ++++++++++++++++++++++++++++++++++++++++++++++++++++++

# Draws fiber/calories/protein for a given arm and timepoint.
#
# subject effects (subject_fiber_re) adds individual-level random variation
# (drawn once per subject)
draw_macros <- function(arm, timepoint, subject_fiber_re, fiber_t1) {
  n <- length(arm)

  fiber_mean <- ifelse(
    arm == "ProbioticMealPlan",
    FIBER_MEAN_PROBIOTIC,
    ifelse(arm == "PlaceboMealPlan", FIBER_MEAN_PLACEBO, FIBER_MEAN_CONTROL)
  )
  fiber_sd <- ifelse(arm == "Control", FIBER_SD_CONTROL, FIBER_SD)

  cal_mean <- ifelse(
    arm == "Control",
    CALORIES_MEAN_CONTROL,
    CALORIES_MEAN_PLAN
  )
  cal_sd <- ifelse(arm == "Control", CALORIES_SD_CONTROL, CALORIES_SD_PLAN)

  prot_mean <- ifelse(arm == "Control", PROTEIN_MEAN_CONTROL, PROTEIN_MEAN_PLAN)
  prot_sd <- ifelse(arm == "Control", PROTEIN_SD_CONTROL, PROTEIN_SD_PLAN)

  if (timepoint == "T1") {
    fiber <- pmax(
      0,
      rnorm(n, mean = fiber_mean, sd = fiber_sd) + subject_fiber_re
    )
    cal <- pmax(0, rnorm(n, mean = cal_mean, sd = cal_sd))
    prot <- pmax(0, rnorm(n, mean = prot_mean, sd = prot_sd))
  } else if (timepoint == "T2") {
    # Small improvement over T1 for meal plan arms
    improvement <- ifelse(arm == "Control", 0, 1.5)
    fiber <- pmax(0, fiber_t1 + improvement + rnorm(n, mean = 0, sd = 2))
    cal <- pmax(0, rnorm(n, mean = cal_mean, sd = cal_sd))
    prot <- pmax(0, rnorm(n, mean = prot_mean, sd = prot_sd))
  } else if (timepoint == "T3") {
    # Regression toward control-level fiber after intervention ends
    gap <- fiber_t1 - FIBER_MEAN_CONTROL
    fiber_t3 <- FIBER_MEAN_CONTROL + (1 - T3_REGRESSION_FACTOR) * gap
    fiber <- pmax(0, rnorm(n, mean = fiber_t3, sd = fiber_sd + 2))
    cal <- pmax(0, rnorm(n, mean = cal_mean + 50, sd = cal_sd + 50))
    prot <- pmax(0, rnorm(n, mean = prot_mean, sd = prot_sd))
  }

  list(
    fiber = round(fiber, 1),
    calories = round(cal, 0),
    protein = round(prot, 1)
  )
}

# Derives adherence category from macro values relative to arm targets.
#
# The whole idea of this is to approximate some cool scoring function that real
# diet researchers might be using.
compute_adherence <- function(arm, fiber, calories, protein) {
  # FIBER_MEAN_PROBIOTIC and FIBER_MEAN_PLACEBO should be the same
  stopifnot(FIBER_MEAN_PROBIOTIC == FIBER_MEAN_PLACEBO)

  fiber_target <- ifelse(
    arm == "Control",
    FIBER_MEAN_CONTROL,
    FIBER_MEAN_PROBIOTIC
  )
  calories_target <- ifelse(
    arm == "Control",
    CALORIES_MEAN_CONTROL,
    CALORIES_MEAN_PLAN
  )
  protein_target <- ifelse(
    arm == "Control",
    PROTEIN_MEAN_CONTROL,
    PROTEIN_MEAN_PLAN
  )

  # Normalized deviation from target (0 = perfect, higher = worse)
  fiber_dev <- abs(fiber - fiber_target) / fiber_target
  calories_dev <- abs(calories - calories_target) / calories_target
  protein_dev <- abs(protein - protein_target) / protein_target

  score <- (ADHERENCE_WEIGHT_FIBER *
    fiber_dev +
    ADHERENCE_WEIGHT_CALORIES * calories_dev +
    ADHERENCE_WEIGHT_PROTEIN * protein_dev)

  # Add small noise so adherence is not perfectly deterministic from macros
  score <- score + rnorm(length(score), mean = 0, sd = 0.02)

  # Bin by tertiles across all non-NA scores
  breaks <- quantile(score, probs = c(0, 1 / 3, 2 / 3, 1), na.rm = TRUE)

  # High adherence = low deviation score
  cut(
    score,
    breaks = breaks,
    labels = c("High", "Medium", "Low"),
    include.lowest = TRUE
  )
}

build_sample_metadata <- function(subjects, dropout) {
  rows <- vector("list", N_SUBJECTS * length(TIMEPOINTS))
  row_index <- 1

  # Per-subject random effect on fiber intake (i.e., subjects respond a bit
  # differently to the treatment)
  subject_fiber_re <- rnorm(N_SUBJECTS, mean = 0, sd = 2)

  # Weight change draws per subject (applied across timepoints)
  weight_change_total <- ifelse(
    subjects$arm == "Control",
    rnorm(N_SUBJECTS, WEIGHT_CHANGE_CONTROL, WEIGHT_CHANGE_SD),
    rnorm(N_SUBJECTS, WEIGHT_CHANGE_PLAN, WEIGHT_CHANGE_SD)
  )

  # Store T1 fiber per subject for use in T2/T3 draws
  fiber_at_t1 <- rep(NA_real_, N_SUBJECTS)

  # First pass: draw T1 macros to anchor T2/T3
  macros_t1 <- draw_macros(
    subjects$arm,
    "T1",
    subject_fiber_re,
    fiber_t1 = NULL
  )
  fiber_at_t1 <- macros_t1$fiber

  for (i in seq_len(N_SUBJECTS)) {
    for (t in TIMEPOINTS) {
      is_dropout_t3 <- t == "T3" && dropout[i]
      if (is_dropout_t3) {
        next
      }

      # Weight varies linearly from baseline to end; small noise per timepoint
      timepoint_index <- match(t, TIMEPOINTS) - 1
      weight_fraction <- timepoint_index / (length(TIMEPOINTS) - 1)
      weight <- subjects$baseline_weight[i] +
        weight_fraction * weight_change_total[i] +
        rnorm(1, mean = 0, sd = 0.5)
      weight <- round(weight, digits = 1)

      # Macros and adherence: NA at T0 by design
      fiber <- NA_real_
      calories <- NA_real_
      protein <- NA_real_
      adherence <- NA_character_

      if (t != "T0") {
        macros <- draw_macros(
          arm = subjects$arm[i],
          timepoint = t,
          subject_fiber_re = subject_fiber_re[i],
          fiber_t1 = fiber_at_t1[i]
        )
        fiber <- macros$fiber
        calories <- macros$calories
        protein <- macros$protein
      }

      rows[[row_index]] <- data.frame(
        subject_id = subjects$subject_id[i],
        timepoint = t,
        arm = subjects$arm[i],
        site = subjects$site[i],
        age = subjects$age[i],
        sex = subjects$sex[i],
        weight_kg = weight,
        fiber_g_day = fiber,
        calories_day = calories,
        protein_g_day = protein,
        adherence = adherence,
        replicate = NA_character_,
        stringsAsFactors = FALSE
      )
      row_index <- row_index + 1
    }
  }

  samples <- do.call(rbind, rows[seq_len(row_index - 1)])

  # Compute adherence from macros for all non-T0 rows
  non_t0 <- samples$timepoint != "T0"
  samples$adherence[non_t0] <- as.character(compute_adherence(
    arm = samples$arm[non_t0],
    fiber = samples$fiber_g_day[non_t0],
    calories = samples$calories_day[non_t0],
    protein = samples$protein_g_day[non_t0]
  ))

  # Site B weight NA at T1 (data collection failure)
  site_b_t1 <- samples$site == "SiteB" & samples$timepoint == "T1"
  samples$weight_kg[site_b_t1] <- NA_real_

  # Older subjects missing food diary at T3
  old_t3 <- samples$timepoint == "T3" &
    samples$age > OLDER_SUBJECT_AGE_THRESHOLD
  old_t3_missing <- old_t3 & (runif(nrow(samples)) < OLDER_SUBJECT_NA_PROB)
  samples$fiber_g_day[old_t3_missing] <- NA_real_
  samples$calories_day[old_t3_missing] <- NA_real_
  samples$protein_g_day[old_t3_missing] <- NA_real_
  samples$adherence[old_t3_missing] <- NA_character_

  # Assign technical replicates at T2 for ~20% of subjects
  t2_subject_ids <- unique(samples$subject_id[samples$timepoint == "T2"])
  n_replicates <- round(length(t2_subject_ids) * REPLICATE_PROP)
  replicate_subjects <- sample(t2_subject_ids, size = n_replicates)

  t2_rows <- samples$timepoint == "T2" &
    samples$subject_id %in% replicate_subjects
  samples$replicate[t2_rows] <- "A"

  samples
}


# Generative model parameters ++++++++++++++++++++++++++++++++++++++++++++++++

# These fixed "biological" effects on individual ASVs based on things like,
# taxonomy, fiber, etc.
#
# Unlike `build_subject_random_effects`, which does varying across subject and
# ASVs to give random subject-to-subject variation, these are the fixed effects
# by ASV.
#
# Something like, fiber affects ASV 3, age affects ASV 8, probiotics affect some
# Phylum_C ASVs. And this is _across all subjects_. (I.e., coefficients don't
# change across subjects.)
#
# Btw, most ASVs are not associated with these variables (sparse).
build_effect_parameters <- function(taxonomy) {
  asv_ids <- taxonomy$asv_id
  phyla <- taxonomy$phylum
  n <- length(asv_ids)

  baseline_alr <- rnorm(n, mean = SPIKE_MEAN, sd = SPIKE_SD)

  # Fiber betas: nonzero for ~30 ASVs concentrated in Phylum_A and Phylum_B.
  # That is, some of the ASVs respond to dietary fiber.
  fiber_eligible <- phyla %in% c("Phylum_A", "Phylum_B")
  fiber_nonzero <- logical(n)
  eligible_idx <- which(fiber_eligible)
  n_fiber <- round(N_ASVS * FIBER_RESPONSIVE_PROP)
  fiber_nonzero[sample(
    eligible_idx,
    size = min(n_fiber, length(eligible_idx))
  )] <- TRUE
  beta_fiber <- ifelse(fiber_nonzero, rnorm(n, mean = 0, sd = BETA_FIBER_SD), 0)

  # Age betas: nonzero for ~15 ASVs scattered across all phyla. That is, some of
  # the ASVs respond to age.
  age_nonzero <- logical(n)
  n_age <- round(N_ASVS * AGE_RESPONSIVE_PROP)
  age_nonzero[sample(seq_len(n), size = n_age)] <- TRUE
  beta_age <- ifelse(age_nonzero, rnorm(n, mean = 0, sd = BETA_AGE_SD), 0)

  # Probiotic betas: exactly PROBIOTIC_RESPONSIVE_N ASVs in Phylum_C only. That
  # is, some of the ASVs respond to probiotics.
  phylum_c_idx <- which(phyla == "Phylum_C")
  probiotic_nonzero <- logical(n)
  probiotic_nonzero[sample(phylum_c_idx, size = PROBIOTIC_RESPONSIVE_N)] <- TRUE
  beta_probiotic <- ifelse(
    probiotic_nonzero,
    rnorm(n, mean = 0, sd = BETA_PROBIOTIC_SD),
    0
  )

  # Sex betas: all zero (null variable). That is, no ASVs respond to sex
  # assigned at birth.
  beta_sex <- rep(0, n)

  # Timepoint drift: small fixed offset per timepoint x ASV
  # Row = timepoint (T0..T3), Col = ASV
  timepoint_drift <- matrix(
    rnorm(length(TIMEPOINTS) * n, mean = 0, sd = SIGMA_TIMEPOINT_DRIFT),
    nrow = length(TIMEPOINTS),
    ncol = n,
    dimnames = list(TIMEPOINTS, asv_ids)
  )

  list(
    baseline_alr = setNames(baseline_alr, asv_ids),
    beta_fiber = setNames(beta_fiber, asv_ids),
    beta_age = setNames(beta_age, asv_ids),
    beta_probiotic = setNames(beta_probiotic, asv_ids),
    beta_sex = setNames(beta_sex, asv_ids),
    timepoint_drift = timepoint_drift
  )
}

# Draw subject-level random effects (phylum + ASV level) for individual ASVs.
# This is so each subject gets their own deviation. Part of which is drawn from
# phylum level effects, and a smaller part from ASV specific effects.
#
# subject effect for ASV j = phylum-level effect + ASV-specific effect,
#   for every subject
#
# Imagine that Subject A tends to have elevated Firmicutes overall but within
# Firmicutes, a particular ASV is even more elevated. Then, the phylum effect
# captures the broad Firmicutes shift the ASV effect captures the extra
# ASV-specific shift. This induces correlation among ASVs within the same
# phylum.
#
# Unlike `build_effect_parameters` which is like fixed effects, these are random
# per subject effects on the ASVs, to give some subject-to-subject variation. So
# this is really modeling "biology" per se, rather noise/subject structure.
#
# Said again, imagine ASV 5 beta_fiber is 1.5. Then ASV 5 generally increases
# with increasing fiber. But some people have naturally more ASV 5, some have
# less. So these "random effects" modify individual samples. So eventually
# you'll get fixed_effects + random_effects (this combination happens outside of
# this function.)
build_subject_random_effects <- function(n_subjects, taxonomy) {
  phylum_names <- names(ASVS_PER_PHYLUM)
  asv_ids <- taxonomy$asv_id
  phyla <- taxonomy$phylum

  # Phylum-level component: n_subjects x n_phyla
  phylum_effect <- matrix(
    rnorm(n_subjects * N_PHYLA, mean = 0, sd = SIGMA_PHYLUM),
    nrow = n_subjects,
    ncol = N_PHYLA,
    dimnames = list(NULL, phylum_names)
  )

  # ASV-level component: n_subjects x n_asvs
  asv_effect <- matrix(
    rnorm(n_subjects * N_ASVS, mean = 0, sd = SIGMA_ASV),
    nrow = n_subjects,
    ncol = N_ASVS,
    dimnames = list(NULL, asv_ids)
  )

  # Combined random effect: phylum_effect for phylum + asv_effect for ASV
  subject_re <- matrix(
    0,
    nrow = n_subjects,
    ncol = N_ASVS,
    dimnames = list(NULL, asv_ids)
  )
  for (j in seq_len(N_ASVS)) {
    ph <- phyla[j]
    subject_re[, j] <- phylum_effect[, ph] + asv_effect[, j]
  }

  subject_re
}


# Count matrix generation ++++++++++++++++++++++++++++++++++++++++++++++++++++

# Generate sample depths, ensuring they stay over a floor.
sample_depth <- function(n) {
  depth <- round(rlnorm(n = n, meanlog = DEPTH_MEAN_LOG, sdlog = DEPTH_SD_LOG))
  pmax(DEPTH_MIN, depth)
}

# Generates the full count matrix (samples x ASVs including spike-in)
# Returns a matrix with rownames = sample_id, colnames = ASV_000..ASV_XYZ
generate_count_matrix <- function(
  samples,
  subjects,
  taxonomy,
  params,
  subject_re
) {
  asv_ids <- taxonomy$asv_id
  n_samples <- nrow(samples)
  all_asvs <- c("ASV_000", asv_ids)

  counts <- matrix(
    0L,
    nrow = n_samples,
    ncol = length(all_asvs),
    dimnames = list(NULL, all_asvs)
  )

  # Build a lookup from subject_id to row index in subjects/subject_re
  subject_index <- setNames(seq_len(N_SUBJECTS), subjects$subject_id)

  # Remember that samples are the subjects.
  for (s in seq_len(n_samples)) {
    subj_id <- samples$subject_id[s]
    tp <- samples$timepoint[s]
    i <- subject_index[subj_id]

    # Covariates for this sample
    fiber <- samples$fiber_g_day[s]
    age <- samples$age[s]
    is_probiotic <- samples$arm[s] == "ProbioticMealPlan"

    # Use 0 for fiber at T0 (pre-intervention baseline)
    fiber_val <- if (is.na(fiber)) 0 else fiber

    # ALR vector for biological ASVs
    alr <- params$baseline_alr +
      params$beta_fiber * fiber_val +
      params$beta_age * age +
      params$beta_probiotic * as.numeric(is_probiotic) +
      subject_re[i, ] +
      params$timepoint_drift[tp, ]

    # Convert ALR to proportions (spike-in is reference, alr = 0)
    props <- alr_inverse(alr)

    # Total sequencing depth for this sample
    depth <- sample_depth(n = 1)

    # Multinomial draw for all compositions (spike-in + biological ASVs)
    counts[s, ] <- as.integer(rmultinom(n = 1, size = depth, prob = props))
  }

  counts
}


# Replicate rows +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

# TODO: not even sure if I want replicates in this data tbh
#
# Adds replicate B rows to the samples data frame and count matrix
# Replicate B uses a new count draw from the same underlying proportions
add_replicates <- function(
  samples,
  counts,
  subjects,
  taxonomy,
  params,
  subject_re
) {
  a_rows <- which(!is.na(samples$replicate) & samples$replicate == "A")

  if (length(a_rows) == 0) {
    return(list(samples = samples, counts = counts))
  }

  asv_ids <- taxonomy$asv_id
  all_asvs <- c("ASV_000", asv_ids)
  subject_index <- setNames(seq_len(N_SUBJECTS), subjects$subject_id)

  rep_samples <- samples[a_rows, , drop = FALSE]
  rep_samples$replicate <- "B"

  rep_counts <- matrix(
    0L,
    nrow = length(a_rows),
    ncol = length(all_asvs),
    dimnames = list(NULL, all_asvs)
  )

  for (k in seq_along(a_rows)) {
    s <- a_rows[k]
    subj_id <- samples$subject_id[s]
    tp <- samples$timepoint[s]
    i <- subject_index[subj_id]

    fiber_val <- if (is.na(samples$fiber_g_day[s])) {
      0
    } else {
      samples$fiber_g_day[s]
    }

    alr <- params$baseline_alr +
      params$beta_fiber * fiber_val +
      params$beta_age * samples$age[s] +
      params$beta_probiotic *
        as.numeric(samples$arm[s] == "ProbioticMealPlan") +
      subject_re[i, ] +
      params$timepoint_drift[tp, ]

    props <- alr_inverse(alr)
    depth <- sample_depth(n = 1)
    rep_counts[k, ] <- as.integer(rmultinom(n = 1, size = depth, prob = props))
  }

  list(
    samples = rbind(samples, rep_samples),
    counts = rbind(counts, rep_counts)
  )
}


# Assemble and run +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

run_simulation <- function() {
  taxonomy <- build_taxonomy_table()
  subjects <- build_subject_table()
  dropout <- assign_dropout(subjects)
  samples <- build_sample_metadata(subjects, dropout)
  params <- build_effect_parameters(taxonomy)
  subject_re <- build_subject_random_effects(N_SUBJECTS, taxonomy)
  counts <- generate_count_matrix(
    samples,
    subjects,
    taxonomy,
    params,
    subject_re
  )

  result <- add_replicates(
    samples,
    counts,
    subjects,
    taxonomy,
    params,
    subject_re
  )
  samples <- result$samples
  counts <- result$counts

  # Attach sample_id as rownames on counts (and as column in samples)
  sample_ids <- paste0(
    samples$subject_id,
    "_",
    samples$timepoint,
    ifelse(is.na(samples$replicate), "", paste0("_", samples$replicate))
  )
  rownames(counts) <- sample_ids
  samples$sample_id <- sample_ids

  # Reorder samples columns for readability
  samples <- samples[, c(
    "sample_id",
    "subject_id",
    "timepoint",
    "arm",
    "site",
    "age",
    "sex",
    "weight_kg",
    "fiber_g_day",
    "calories_day",
    "protein_g_day",
    "adherence",
    "replicate"
  )]

  list(
    samples = samples,
    counts = counts,
    taxonomy = taxonomy,
    params = params
  )
}


# Sanity checks ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

run_sanity_checks <- function(sim) {
  samples <- sim$samples
  counts <- sim$counts
  params <- sim$params

  cat("# Sanity checks +++++++++++++++++++++++++++++++++++++++++++++++\n\n")

  cat("## Sample counts by timepoint:\n")
  print(table(samples$timepoint))
  cat("\n")

  cat("## Sample counts by arm x timepoint:\n")
  print(table(samples$arm, samples$timepoint))
  cat("\n")

  cat("## NA counts by column:\n")
  na_counts <- sapply(samples, function(col) sum(is.na(col)))
  print(na_counts[na_counts > 0])
  cat("\n")

  cat("## Mean fiber_g_day by arm and timepoint (excluding T0):\n")
  non_t0 <- samples[samples$timepoint != "T0", , drop = FALSE]
  fiber_means <- tapply(
    non_t0$fiber_g_day,
    list(non_t0$arm, non_t0$timepoint),
    mean,
    na.rm = TRUE
  )
  print(round(fiber_means, 1))
  cat("\n")

  cat("## Adherence distribution by arm (T2 only):\n")
  t2 <- samples[samples$timepoint == "T2", , drop = FALSE]
  print(table(t2$arm, t2$adherence))
  cat("\n")

  cat("## Spike-in count summary (ASV_000):\n")
  print(summary(counts[, "ASV_000"]))
  cat("\n")

  cat("## T3 dropout count by arm:\n")
  t2_subjects <- unique(samples$subject_id[samples$timepoint == "T2"])
  t3_subjects <- unique(samples$subject_id[samples$timepoint == "T3"])
  dropped <- setdiff(t2_subjects, t3_subjects)
  subj_arm <- unique(samples[, c("subject_id", "arm"), drop = FALSE])
  dropped_arm <- subj_arm$arm[subj_arm$subject_id %in% dropped]
  print(table(dropped_arm))
  cat("\n")

  # Directional check: fiber-responsive ASVs should correlate with fiber
  responsive_asvs <- names(params$beta_fiber)[params$beta_fiber != 0]
  if (length(responsive_asvs) > 0) {
    cat("Overall more should have the expected sign than shouldn't.\n")
    cat("If it's very close to zero, and wrong sign, not a big deal.\n")
    for (asv_i in seq_along(responsive_asvs)) {
      test_asv <- responsive_asvs[asv_i]
      non_t0_rows <- samples$timepoint != "T0" & !is.na(samples$fiber_g_day)
      asv_counts <- counts[non_t0_rows, test_asv]
      fiber_vals <- samples$fiber_g_day[non_t0_rows]
      cor_val <- cor(fiber_vals, asv_counts, use = "complete.obs")
      expected_sign <- sign(params$beta_fiber[test_asv])
      cat(sprintf(
        "## Fiber vs %s correlation: %.3f (beta sign: %+d)\n",
        test_asv,
        cor_val,
        expected_sign
      ))
    }
    cat("\n")
  }

  cat("## Replicate pairs:\n")
  cat(sprintf(
    "  Replicate A rows: %d\n",
    sum(!is.na(samples$replicate) & samples$replicate == "A")
  ))
  cat(sprintf(
    "  Replicate B rows: %d\n",
    sum(!is.na(samples$replicate) & samples$replicate == "B")
  ))
  cat("\n")
}


# Main +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

sim <- run_simulation()
run_sanity_checks(sim)

cat("# Objects available in 'sim':\n")
cat("  sim$samples   - sample metadata data frame\n")
cat("  sim$counts    - count matrix (samples x ASVs, rows = sample_id)\n")
cat("  sim$taxonomy  - ASV taxonomy table\n")
cat("  sim$params    - ground truth effect parameters\n")

probiotics <- sim

usethis::use_data(probiotics, overwrite = TRUE)
