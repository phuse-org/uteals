## Synthetic ADaM data generator for uteals Arrow pushdown demo
##
## ADSL schema mirrors pharmaverseadam::adsl exactly — same columns, types,
## value sets and distributions, scaled to arbitrary n_subjects.
##
## Usage:
##   source("inst/demo/simulate_adam.R")
##   datasets <- simulate_adam(n_subjects = 50000L)
##   datasets$ADSL
##   datasets$ADAE

# ── Reference values (derived from pharmaverseadam) ───────────────────────────

# Arms match real CDISCPILOT01 (Screen Failure excluded — not in safety pop)
.arm_levels <- c("Placebo", "Xanomeline Low Dose", "Xanomeline High Dose")
.armcd_map  <- c("Placebo" = "Pbo", "Xanomeline Low Dose" = "Xan_Lo",
                 "Xanomeline High Dose" = "Xan_Hi")

.ae_dict <- local({
  df <- pharmaverseadam::adae[, c("AEBODSYS", "AESOC", "AEDECOD", "AETERM")]
  unique(df[complete.cases(df), ])
})

.vs_params <- data.frame(
  PARAMCD = c("SYSBP",  "DIABP",  "PULSE", "TEMP",  "WEIGHT"),
  PARAM   = c("Systolic Blood Pressure (mmHg)", "Diastolic Blood Pressure (mmHg)",
              "Pulse Rate (beats/min)", "Temperature (C)", "Weight (kg)"),
  mean    = c(134.3,    75.8,    73.1,   36.6,   66.6),
  sd      = c(17.4,     10.2,    10.3,    0.4,   13.9),
  stringsAsFactors = FALSE
)

.visits <- data.frame(
  AVISIT  = c("Baseline", "Week 2", "Week 4", "Week 6", "Week 8",
              "Week 12", "Week 16", "Week 20", "Week 24", "Week 26",
              "End of Treatment"),
  AVISITN = c(0, 2, 4, 6, 8, 12, 16, 20, 24, 26, 99),
  stringsAsFactors = FALSE
)

# ── Main generator ─────────────────────────────────────────────────────────────

#' Simulate ADaM datasets at arbitrary scale
#'
#' @param n_subjects (`integer`) number of subjects in ADSL.
#' @param ae_per_subject (`numeric`) mean AEs per subject (Poisson lambda).
#' @param saffl_pct (`numeric`) proportion of subjects in safety population.
#' @param seed (`integer`) RNG seed for reproducibility.
#'
#' @return Named list with `ADSL` and `ADAE` data.frames.
simulate_adam <- function(n_subjects     = 5000L,
                          ae_per_subject = 4,
                          saffl_pct      = 0.83,
                          seed           = 42L) {
  set.seed(seed)
  n <- as.integer(n_subjects)

  # ── ADSL ────────────────────────────────────────────────────────────────────
  # Schema mirrors pharmaverseadam::adsl — same columns, types, value sets
  usubjid  <- sprintf("CDISCPILOT01-%06d", seq_len(n))
  arm      <- factor(
    sample(.arm_levels, n, replace = TRUE, prob = c(1/3, 1/3, 1/3)),
    levels = .arm_levels
  )
  armcd    <- unname(.armcd_map[as.character(arm)])
  age      <- as.numeric(round(rnorm(n, mean = 75.1, sd = 8.5)))
  age      <- pmax(50, pmin(89, age))
  trtsdt   <- as.Date("2013-01-01") + as.integer(runif(n, 0, 180))
  trtdurd  <- as.numeric(pmax(1, pmin(212, round(rnorm(n, 115.2, 70.7)))))
  trtedt   <- trtsdt + as.integer(trtdurd)
  dthfl    <- ifelse(runif(n) < 0.02, "Y", NA_character_)

  ADSL <- data.frame(
    STUDYID  = "CDISCPILOT01",
    USUBJID  = usubjid,
    SUBJID   = sprintf("%06d", seq_len(n)),
    SITEID   = sprintf("%03d", sample(1:50, n, replace = TRUE)),
    COUNTRY  = "USA",
    AGE      = age,
    AGEU     = "YEARS",
    AGEGR1   = ifelse(age > 64, ">64", "18-64"),
    SEX      = sample(c("F", "M"), n, replace = TRUE, prob = c(0.585, 0.415)),
    RACE     = sample(
      c("WHITE", "BLACK OR AFRICAN AMERICAN", "ASIAN",
        "AMERICAN INDIAN OR ALASKA NATIVE"),
      n, replace = TRUE, prob = c(0.893, 0.095, 0.007, 0.005)
    ),
    RACEGR1  = NA_character_,
    ETHNIC   = sample(
      c("HISPANIC OR LATINO", "NOT HISPANIC OR LATINO"),
      n, replace = TRUE, prob = c(0.056, 0.944)
    ),
    SAFFL    = sample(c("Y", "N"), n, replace = TRUE,
                      prob = c(saffl_pct, 1 - saffl_pct)),
    ARM      = arm,
    ARMCD    = armcd,
    ACTARM   = arm,
    ACTARMCD = armcd,
    TRT01P   = arm,
    TRT01A   = arm,
    TRTSDT   = trtsdt,
    TRTEDT   = trtedt,
    TRTDURD  = trtdurd,
    EOSSTT   = sample(c("COMPLETED", "DISCONTINUED"), n, replace = TRUE,
                      prob = c(0.43, 0.57)),
    EOSDT    = trtedt + as.integer(runif(n, 0, 30)),
    DTHFL    = dthfl,
    DTHDT    = as.Date(ifelse(
      !is.na(dthfl),
      format(trtedt + as.integer(runif(n, 10, 175)), "%Y-%m-%d"),
      NA_character_
    )),
    DTHCAUS  = ifelse(
      !is.na(dthfl),
      sample(c("SUDDEN DEATH", "COMPLETED SUICIDE", "MYOCARDIAL INFARCTION"),
             n, replace = TRUE),
      NA_character_
    ),
    WEIGHTBL = round(rnorm(n, 67, 14), 1),
    HEIGHTBL = round(rnorm(n, 170, 10), 1),
    BMIBL    = round(rnorm(n, 23, 4), 1),
    stringsAsFactors = FALSE
  )
  ADSL$RACEGR1 <- ifelse(ADSL$RACE == "WHITE", "White", "Non-white")

  # ── ADAE ────────────────────────────────────────────────────────────────────
  n_ae_per <- rpois(n, lambda = ae_per_subject)
  n_ae_per <- pmax(0L, n_ae_per)
  total_ae <- sum(n_ae_per)
  subj_idx <- rep(seq_len(n), times = n_ae_per)
  ae_rows  <- .ae_dict[sample(nrow(.ae_dict), total_ae, replace = TRUE), ]

  ADAE <- data.frame(
    STUDYID  = "CDISCPILOT01",
    USUBJID  = ADSL$USUBJID[subj_idx],
    AESEQ    = sequence(n_ae_per),
    ARM      = ADSL$ARM[subj_idx],
    ACTARM   = ADSL$ACTARM[subj_idx],
    AGE      = ADSL$AGE[subj_idx],
    SEX      = ADSL$SEX[subj_idx],
    RACE     = ADSL$RACE[subj_idx],
    AEBODSYS = ae_rows$AEBODSYS,
    AESOC    = ae_rows$AESOC,
    AEDECOD  = ae_rows$AEDECOD,
    AETERM   = ae_rows$AETERM,
    AESEV    = sample(c("MILD", "MODERATE", "SEVERE"), total_ae,
                      replace = TRUE, prob = c(0.60, 0.30, 0.10)),
    AESER    = sample(c("N", "Y"), total_ae, replace = TRUE,
                      prob = c(0.95, 0.05)),
    AEREL    = sample(c("NONE", "REMOTE", "POSSIBLE", "PROBABLE"), total_ae,
                      replace = TRUE, prob = c(0.30, 0.25, 0.30, 0.15)),
    AEOUT    = sample(
      c("RECOVERED/RESOLVED", "NOT RECOVERED/NOT RESOLVED", "FATAL"),
      total_ae, replace = TRUE, prob = c(0.80, 0.18, 0.02)
    ),
    ASTDY    = as.integer(runif(total_ae, 1, 365)),
    AENDY    = as.integer(runif(total_ae, 1, 400)),
    ADURN    = as.integer(runif(total_ae, 1, 60)),
    SAFFL    = ADSL$SAFFL[subj_idx],
    TRTEMFL  = sample(c("Y", "N"), total_ae, replace = TRUE,
                      prob = c(0.88, 0.12)),
    stringsAsFactors = FALSE
  )

  # ── Sort ─────────────────────────────────────────────────────────────────────
  ADSL <- ADSL[order(ADSL$USUBJID), ]
  ADAE <- ADAE[order(ADAE$USUBJID, ADAE$AESEQ), ]

  # ARM/ACTARM/TRT01P/TRT01A stay as factor — validate_arm() requires is.factor().
  # Everything else is already character (no other factors created above).
  list(ADSL = ADSL, ADAE = ADAE)
}
