# config.R
# Every folder path the scripts use. here::here() finds the repo by looking for
# the .Rproj file, so scripts work from RStudio or the terminal.

ROOT       <- here::here()
DATA_DIR   <- file.path(ROOT, "data")
SCRIPT_DIR <- file.path(ROOT, "scripts")
TABLE_DIR  <- file.path(ROOT, "tables")
OUT_DIR    <- file.path(ROOT, "figures")

# data/raw: downloads. data/derived: built panels. data/results: model output.
RAW_DIR     <- file.path(DATA_DIR, "raw")
DERIVED_DIR <- file.path(DATA_DIR, "derived")
RESULTS_DIR <- file.path(DATA_DIR, "results")

# Model variant ----
# The main model drops towns whose binding cell rests on a filled-in work rate
# and gives each stack-year its own slope on the town's home stack the year
# before the increase. Each robustness variant changes one setting and writes
# to its own folder under data/results/variants. Pick one with MODEL_VARIANT.
VARIANTS <- list(
  main            = list(drop_filled = TRUE,  pre_slopes = TRUE,  cohorts = NULL),
  r1_filled       = list(drop_filled = FALSE, pre_slopes = TRUE,  cohorts = NULL),
  r2_noslopes     = list(drop_filled = TRUE,  pre_slopes = FALSE, cohorts = NULL),
  r3_balanced     = list(drop_filled = TRUE,  pre_slopes = TRUE,  cohorts = 2007:2014),  # full 5 years each side
  filled_noslopes = list(drop_filled = FALSE, pre_slopes = FALSE, cohorts = NULL))       # the earlier headline
MODEL_VARIANT <- Sys.getenv("MODEL_VARIANT", "main")
if (!MODEL_VARIANT %in% names(VARIANTS)) stop("Unknown MODEL_VARIANT: ", MODEL_VARIANT)
VARIANT <- VARIANTS[[MODEL_VARIANT]]
if (MODEL_VARIANT != "main") RESULTS_DIR <- file.path(RESULTS_DIR, "variants", MODEL_VARIANT)

# fixed effects for every stacked model; pre_level must be in the model data when slopes are on
FE_STACK <- if (VARIANT$pre_slopes) "stack_muni + stack_year[pre_level]" else "stack_muni + stack_year"
FE_VARS  <- if (VARIANT$pre_slopes) "pre_level" else character(0)

dir.create(TABLE_DIR,   showWarnings = FALSE, recursive = TRUE)
dir.create(OUT_DIR,     showWarnings = FALSE, recursive = TRUE)
dir.create(DERIVED_DIR, showWarnings = FALSE, recursive = TRUE)
dir.create(RESULTS_DIR, showWarnings = FALSE, recursive = TRUE)

cat(sprintf("[config] ROOT = %s  variant = %s\n", ROOT, MODEL_VARIANT))
