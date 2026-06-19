# ============================================================
# CLPM / RI-CLPM Meta-Analytic Workflow
# ============================================================
# For each row (study), this script:
#   1. Builds a correlation matrix from the 15 r-columns
#   2. Fits CLPM-lag1 and CLPM-lag2
#   3. Fits RI-CLPM-lag1 and RI-CLPM-lag2 (3tp only)
#   4. Extracts CL effects → long-format tibble (Giletta 4-MLM structure)
#
# 4-MLM IDs:
#   studyid  = Sample or subsample ID (level 4)
#   waveid   = unique per (study × model × lag × wave) transition (level 3)
#   esid     = unique per row / individual CL estimate (level 2)
#   yi       = standardized CL effect (input is correlation matrix → std by design)
#   clvar    = se^2 from lavaan parameterEstimates()
# ============================================================

pacman::p_load(tidyverse, here, readxl, lavaan, purrr)

# ─── 0. Load Data ──────────────────────────────────────────────────────────────
data_raw <- read_excel(
  here("clpm_test/data/Data - Life Satisfaction and Domain Satisfaction.xlsx"),
  na = "NA"
)

# ─── 1. Helper: Detect 3-timepoint studies ─────────────────────────────────────
# A row has 3 timepoints if the core t3 correlations are present
has_3tp <- function(row) {
  !is.na(row$rx1x3) & !is.na(row$rx2x3) &
  !is.na(row$ry1y3) & !is.na(row$ry2y3) &
  !is.na(row$rx3y3)
}

# ─── 2. Correlation Matrix Builders ────────────────────────────────────────────

# 6×6 matrix for 3-timepoint studies
# Variables (rows/cols): t1x  t2x  t3x  t1y  t2y  t3y
make_corr_mat_3tp <- function(row) {
  vars <- c("t1x", "t2x", "t3x", "t1y", "t2y", "t3y")
  R    <- diag(1, 6)
  dimnames(R) <- list(vars, vars)

  R["t1x","t2x"] <- R["t2x","t1x"] <- row$rx1x2
  R["t1x","t3x"] <- R["t3x","t1x"] <- row$rx1x3
  R["t2x","t3x"] <- R["t3x","t2x"] <- row$rx2x3

  R["t1x","t1y"] <- R["t1y","t1x"] <- row$rx1y1
  R["t2x","t1y"] <- R["t1y","t2x"] <- row$rx2y1
  R["t3x","t1y"] <- R["t1y","t3x"] <- row$rx3y1

  R["t1x","t2y"] <- R["t2y","t1x"] <- row$rx1y2
  R["t2x","t2y"] <- R["t2y","t2x"] <- row$rx2y2
  R["t3x","t2y"] <- R["t2y","t3x"] <- row$rx3y2

  R["t1x","t3y"] <- R["t3y","t1x"] <- row$rx1y3
  R["t2x","t3y"] <- R["t3y","t2x"] <- row$rx2y3
  R["t3x","t3y"] <- R["t3y","t3x"] <- row$rx3y3

  R["t1y","t2y"] <- R["t2y","t1y"] <- row$ry1y2
  R["t1y","t3y"] <- R["t3y","t1y"] <- row$ry1y3
  R["t2y","t3y"] <- R["t3y","t2y"] <- row$ry2y3

  R
}

# 4×4 matrix for 2-timepoint studies
# Variables: t1x  t2x  t1y  t2y
make_corr_mat_2tp <- function(row) {
  vars <- c("t1x", "t2x", "t1y", "t2y")
  R    <- diag(1, 4)
  dimnames(R) <- list(vars, vars)

  R["t1x","t2x"] <- R["t2x","t1x"] <- row$rx1x2
  R["t1x","t1y"] <- R["t1y","t1x"] <- row$rx1y1
  R["t2x","t1y"] <- R["t1y","t2x"] <- row$rx2y1
  R["t1x","t2y"] <- R["t2y","t1x"] <- row$rx1y2
  R["t2x","t2y"] <- R["t2y","t2x"] <- row$rx2y2
  R["t1y","t2y"] <- R["t2y","t1y"] <- row$ry1y2

  R
}

# Extract a named submatrix (for CLPM lag2: only needs t1x t3x t1y t3y)
submat <- function(R, vars) R[vars, vars]


# ─── 3. Model Specifications ───────────────────────────────────────────────────

# --- CLPM ---

# Lag-1, 3 timepoints — two transitions: T1→T2 and T2→T3
clpm_lag1_3tp_spec <- '
  t2x + t2y ~ t1x + t1y
  t3x + t3y ~ t2x + t2y
  t1x ~~ t1y
  t2x ~~ t2y
  t3x ~~ t3y
'

# Lag-1, 2 timepoints — one transition: T1→T2
clpm_lag1_2tp_spec <- '
  t2x + t2y ~ t1x + t1y
  t1x ~~ t1y
  t2x ~~ t2y
'

# Lag-2 — skips T2; only T1→T3
# Uses 4×4 submatrix of (t1x, t3x, t1y, t3y)
clpm_lag2_spec <- '
  t3x + t3y ~ t1x + t1y
  t1x ~~ t1y
  t3x ~~ t3y
'

# --- RI-CLPM ---
# NOTE: RI-CLPM is not identified with only 2 timepoints — only run for 3tp studies

# Lag-1, 3 timepoints
riclpm_lag1_spec <- '
  # Between-person components (random intercepts)
  RIx =~ 1*t1x + 1*t2x + 1*t3x
  RIy =~ 1*t1y + 1*t2y + 1*t3y

  # Within-person components
  wt1x =~ 1*t1x
  wt2x =~ 1*t2x
  wt3x =~ 1*t3x
  wt1y =~ 1*t1y
  wt2y =~ 1*t2y
  wt3y =~ 1*t3y

  # Within-person lagged effects
  wt2x + wt2y ~ wt1x + wt1y
  wt3x + wt3y ~ wt2x + wt2y

  # Covariances between within-person components at each wave
  wt1x ~~ wt1y
  wt2x ~~ wt2y
  wt3x ~~ wt3y

  # Random intercept variances and covariance
  RIx ~~ RIx
  RIy ~~ RIy
  RIx ~~ RIy

  # Within-person (residual) variances
  wt1x ~~ wt1x
  wt1y ~~ wt1y
  wt2x ~~ wt2x
  wt2y ~~ wt2y
  wt3x ~~ wt3x
  wt3y ~~ wt3y
'

# Lag-2, 3 timepoints
# Random intercepts still use all 3 waves; regression only T1→T3
riclpm_lag2_spec <- '
  RIx =~ 1*t1x + 1*t2x + 1*t3x
  RIy =~ 1*t1y + 1*t2y + 1*t3y

  wt1x =~ 1*t1x
  wt2x =~ 1*t2x
  wt3x =~ 1*t3x
  wt1y =~ 1*t1y
  wt2y =~ 1*t2y
  wt3y =~ 1*t3y

  # Only T1→T3 lagged effects
  wt3x + wt3y ~ wt1x + wt1y

  # Covariances (no T2 residual covariance — it is free-floating)
  wt1x ~~ wt1y
  wt3x ~~ wt3y

  RIx ~~ RIx
  RIy ~~ RIy
  RIx ~~ RIy

  wt1x ~~ wt1x
  wt1y ~~ wt1y
  wt2x ~~ wt2x
  wt2y ~~ wt2y
  wt3x ~~ wt3x
  wt3y ~~ wt3y
'


# ─── 4. CL Parameter Maps ──────────────────────────────────────────────────────
# Each entry: which lavaan parameter to extract → its metadata

clpm_lag1_3tp_params <- list(
  list(lhs = "t2y", rhs = "t1x", direction = "x_to_y", lag = 1L, wave = "T1T2"),
  list(lhs = "t2x", rhs = "t1y", direction = "y_to_x", lag = 1L, wave = "T1T2"),
  list(lhs = "t3y", rhs = "t2x", direction = "x_to_y", lag = 1L, wave = "T2T3"),
  list(lhs = "t3x", rhs = "t2y", direction = "y_to_x", lag = 1L, wave = "T2T3")
)

clpm_lag1_2tp_params <- list(
  list(lhs = "t2y", rhs = "t1x", direction = "x_to_y", lag = 1L, wave = "T1T2"),
  list(lhs = "t2x", rhs = "t1y", direction = "y_to_x", lag = 1L, wave = "T1T2")
)

clpm_lag2_params <- list(
  list(lhs = "t3y", rhs = "t1x", direction = "x_to_y", lag = 2L, wave = "T1T3"),
  list(lhs = "t3x", rhs = "t1y", direction = "y_to_x", lag = 2L, wave = "T1T3")
)

riclpm_lag1_params <- list(
  list(lhs = "wt2y", rhs = "wt1x", direction = "x_to_y", lag = 1L, wave = "T1T2"),
  list(lhs = "wt2x", rhs = "wt1y", direction = "y_to_x", lag = 1L, wave = "T1T2"),
  list(lhs = "wt3y", rhs = "wt2x", direction = "x_to_y", lag = 1L, wave = "T2T3"),
  list(lhs = "wt3x", rhs = "wt2y", direction = "y_to_x", lag = 1L, wave = "T2T3")
)

riclpm_lag2_params <- list(
  list(lhs = "wt3y", rhs = "wt1x", direction = "x_to_y", lag = 2L, wave = "T1T3"),
  list(lhs = "wt3x", rhs = "wt1y", direction = "y_to_x", lag = 2L, wave = "T1T3")
)


# ─── 5. Safe Model Fitting ─────────────────────────────────────────────────────

fit_model <- function(spec, cov_mat, n, type = "sem") {
  warn_msgs <- character(0)

  withCallingHandlers(
    tryCatch(
      {
        fit <- if (type == "sem") {
          sem(spec, data = NULL, sample.cov = cov_mat, sample.nobs = n)
        } else {
          lavaan(spec, sample.cov = cov_mat, sample.nobs = n)
        }
        attr(fit, ".warnings") <- warn_msgs
        fit
      },
      error = function(e) {
        structure(
          list(converged = FALSE, error_msg = conditionMessage(e)),
          class = "fit_error"
        )
      }
    ),
    warning = function(w) {
      warn_msgs <<- c(warn_msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
}


# ─── 6. Extract CL Effects from a Fitted Model ─────────────────────────────────

extract_cl <- function(fit, model_label, param_map, studyid, n) {

  # Failed model → NA rows
  if (inherits(fit, "fit_error")) {
    return(
      map_dfr(param_map, function(p) {
        tibble(
          studyid      = studyid,
          model        = model_label,
          direction    = p$direction,
          lag          = p$lag,
          wave         = p$wave,
          yi           = NA_real_,
          clvar        = NA_real_,
          se           = NA_real_,
          converged    = FALSE,
          warning_flag = FALSE,
          flag_msg     = fit$error_msg,
          N            = n
        )
      })
    )
  }

  pe        <- parameterEstimates(fit)  # raw (= std when input is correlation matrix)
  converged <- lavInspect(fit, "converged")
  warn_msgs <- attr(fit, ".warnings")
  has_warn  <- length(warn_msgs) > 0
  warn_str  <- if (has_warn) paste(warn_msgs, collapse = "; ") else NA_character_

  map_dfr(param_map, function(p) {
    hit <- pe[pe$lhs == p$lhs & pe$op == "~" & pe$rhs == p$rhs, ]
    if (nrow(hit) == 0) {
      tibble(
        studyid      = studyid,
        model        = model_label,
        direction    = p$direction,
        lag          = p$lag,
        wave         = p$wave,
        yi           = NA_real_,
        clvar        = NA_real_,
        se           = NA_real_,
        converged    = converged,
        warning_flag = has_warn,
        flag_msg     = paste("Parameter not found:", p$lhs, "~", p$rhs),
        N            = n
      )
    } else {
      tibble(
        studyid      = studyid,
        model        = model_label,
        direction    = p$direction,
        lag          = p$lag,
        wave         = p$wave,
        yi           = hit$est,
        clvar        = hit$se^2,
        se           = hit$se,
        converged    = converged,
        warning_flag = has_warn,
        flag_msg     = warn_str,
        N            = n
      )
    }
  })
}


# ─── 7. Process One Row (One Study) ────────────────────────────────────────────

process_row <- function(row) {
  sid    <- row[["Sample or subsample ID"]]
  n      <- row[["N"]]
  row_id <- row[[".row_id"]]

  results <- list()

  if (has_3tp(row)) {

    R6 <- make_corr_mat_3tp(row)

    # Check matrix is positive definite; if not, skip to avoid degenerate models
    ev <- tryCatch(eigen(R6, symmetric = TRUE)$values, error = function(e) -1)
    if (any(ev < 1e-8)) {
      warning("Non-PD correlation matrix for studyid ", sid, " — skipping row")
      return(NULL)
    }

    # CLPM Lag 1 (3tp)
    fit <- fit_model(clpm_lag1_3tp_spec, R6, n, "sem")
    results[["clpm_lag1"]] <- extract_cl(fit, "CLPM", clpm_lag1_3tp_params, sid, n)

    # CLPM Lag 2 (uses t1x, t3x, t1y, t3y submatrix)
    R4_lag2 <- submat(R6, c("t1x", "t3x", "t1y", "t3y"))
    fit <- fit_model(clpm_lag2_spec, R4_lag2, n, "sem")
    results[["clpm_lag2"]] <- extract_cl(fit, "CLPM", clpm_lag2_params, sid, n)

    # RI-CLPM Lag 1 (full 6×6)
    fit <- fit_model(riclpm_lag1_spec, R6, n, "lavaan")
    results[["riclpm_lag1"]] <- extract_cl(fit, "RICLPM", riclpm_lag1_params, sid, n)

    # RI-CLPM Lag 2 (full 6×6; RI uses all 3 waves)
    fit <- fit_model(riclpm_lag2_spec, R6, n, "lavaan")
    results[["riclpm_lag2"]] <- extract_cl(fit, "RICLPM", riclpm_lag2_params, sid, n)

  } else {

    R4 <- make_corr_mat_2tp(row)

    ev <- tryCatch(eigen(R4, symmetric = TRUE)$values, error = function(e) -1)
    if (any(ev < 1e-8)) {
      warning("Non-PD correlation matrix for studyid ", sid, " — skipping row")
      return(NULL)
    }

    # CLPM Lag 1 only (RI-CLPM not identified with 2 timepoints)
    fit <- fit_model(clpm_lag1_2tp_spec, R4, n, "sem")
    results[["clpm_lag1"]] <- extract_cl(fit, "CLPM", clpm_lag1_2tp_params, sid, n)
  }

  bind_rows(results) |>
    mutate(.row_id = row_id)
}


# ─── 8. Run Over All Rows ──────────────────────────────────────────────────────

data_filtered <- data_raw |>
  filter(`Exclusion criteria` == 0,
         !is.na(N),
         !is.na(rx1x2), !is.na(rx1y1), !is.na(rx1y2),
         !is.na(rx2y1), !is.na(rx2y2), !is.na(ry1y2)) |>
  mutate(.row_id = row_number())  # unique row key for safe joining later

message("Processing ", nrow(data_filtered), " rows...")

cl_results_raw <- data_filtered |>
  rowwise() |>
  group_split() |>
  imap_dfr(function(row, i) {
    tryCatch(
      process_row(row),
      error = function(e) {
        message("  [row ", i, " | studyid ", row[["Sample or subsample ID"]], "] ERROR: ", e$message)
        NULL
      }
    )
  }, .progress = TRUE)


# ─── 9. Assign Global 4-MLM IDs + Join All Source Variables ───────────────────
# waveid: globally unique ID for each (studyid × model × lag × wave) combination
# esid:   globally unique row ID (one per CL effect estimate)
# All 39 columns from the original data are joined back via studyid.

cl_results <- cl_results_raw |>
  mutate(
    wave_key = paste(studyid, model, lag, wave, sep = "__"),
    waveid   = as.integer(factor(wave_key)),
    esid     = row_number()
  ) |>
  select(-wave_key) |>
  # Join ALL original variables back using the row-level key (1-to-1, no explosion)
  left_join(data_filtered, by = ".row_id") |>
  select(-.row_id) |>
  # Put 4-MLM IDs and effect columns first, everything else follows
  select(
    esid, waveid, studyid,
    model, direction, lag, wave,
    yi, clvar, se,
    converged, warning_flag, flag_msg,
    everything()
  )


# ─── 10. Save Outputs ──────────────────────────────────────────────────────────

dir.create(here("clpm_test/data/outputs"), showWarnings = FALSE, recursive = TRUE)

# Full long-format (all models, all directions)
write_csv(cl_results, here("clpm_test/data/outputs/cl_effects_long.csv"))

# Subsets by model
write_csv(
  cl_results |> filter(model == "CLPM"),
  here("clpm_test/data/outputs/cl_effects_clpm.csv")
)
write_csv(
  cl_results |> filter(model == "RICLPM"),
  here("clpm_test/data/outputs/cl_effects_riclpm.csv")
)

# Subsets by direction (for running direction-specific 4-MLMs)
write_csv(
  cl_results |> filter(direction == "x_to_y"),
  here("clpm_test/data/outputs/cl_effects_x_to_y.csv")
)
write_csv(
  cl_results |> filter(direction == "y_to_x"),
  here("clpm_test/data/outputs/cl_effects_y_to_x.csv")
)


# ─── 11. Summary ───────────────────────────────────────────────────────────────

cat("\n=== CL Effects Summary ===\n")
cl_results |>
  group_by(model, direction, lag, wave) |>
  summarise(
    n_estimates  = n(),
    n_converged  = sum(converged, na.rm = TRUE),
    n_warnings   = sum(warning_flag, na.rm = TRUE),
    n_na_yi      = sum(is.na(yi)),
    mean_yi      = round(mean(yi, na.rm = TRUE), 3),
    sd_yi        = round(sd(yi,   na.rm = TRUE), 3),
    .groups = "drop"
  ) |>
  print(n = Inf)

cat("\nOutputs written to clpm_test/data/outputs/\n")
cat("  cl_effects_long.csv    — all estimates (for custom subsetting)\n")
cat("  cl_effects_clpm.csv    — CLPM only\n")
cat("  cl_effects_riclpm.csv  — RI-CLPM only\n")
cat("  cl_effects_x_to_y.csv  — x→y direction only\n")
cat("  cl_effects_y_to_x.csv  — y→x direction only\n")

cat("\n=== Ready for 4-MLM (Giletta framework) ===\n")
cat("Example:\n")
cat("  rma.mv(\n")
cat("    yi = yi, V = clvar,\n")
cat("    random = list(~1 | esid, ~1 | waveid, ~1 | studyid),\n")
cat("    tdist = TRUE,\n")
cat("    data = cl_results |> filter(model == 'CLPM', direction == 'x_to_y')\n")
cat("  )\n")
