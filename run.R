# ------------------------------------------------------------------------------
# Headless runner for the papers in this repository.
#
# Usage (from the repository root, e.g. inside tmux):
#
#   Rscript run.R                       # = paper1-models paper2
#   Rscript run.R paper1-models         # fit Paper 1's property models only
#   Rscript run.R paper2                # knit Paper 2 (needs the Paper 1 models)
#   Rscript run.R paper2-all            # knit Paper 2 with all land models and checks
#   Rscript run.R paper2-matched        # Paper 2's matched experiment and standard house (Sections 11 and 12)
#   Rscript run.R paper2-overlap        # overlap checks on top of the matched experiment (Section 13)
#   Rscript run.R paper2-extended       # extended land model and teardown sales (not used in Paper 2)
#   Rscript run.R paper2-further        # further checks for Paper 2 (after paper2-matched)
#   Rscript run.R paper2-comparison     # residual, hybrid and vacant-lot models compared (after paper2-matched)
#   Rscript run.R paper1                # knit the full Paper 1 notebook (slow)
#   Rscript run.R paper1-models paper2 --force   # refit even if models exist
#
# Targets
#   paper1-models  Fits only the four municipality-type GAMs (models_gam2) that
#                  Paper 2 needs, using the code chunks of paper1-gam/analysis.Rmd,
#                  and saves them with the fold assignment to output/paper1/saved_files/.
#                  Skipped if models_gam2.rds already exists (unless --force).
#   paper1         Knits paper1-gam/analysis.Rmd in full (all three model sets,
#                  figures, diagnostics and the basis-dimension study).
#   paper2         Knits paper2-land/analysis.Rmd to output/paper2/.
#   paper2-all     The same, with PAPER2_RUN_MODELS, PAPER2_RUN_TEMPORAL and
#                  PAPER2_RUN_BUFFER set to TRUE (slow; cached results from
#                  earlier runs are reused). The combined and builder's models
#                  (A4, A5, A6) stay out of the learning curve and temporal CV,
#                  where they would add weeks; set PAPER2_LEARNING_ALL or
#                  PAPER2_TEMPORAL_ALL to include them. The builder's models with
#                  a log land price stay off, because they do not converge.
#   paper2-matched Runs only Sections 11 and 12 of paper2-land/analysis.Rmd and the setup it
#                  needs, without knitting. Needs Paper 1's models to check the
#                  cached standardized values (ev_lots__*.rds).
#   paper2-overlap Runs Section 13 (repeated lot sales and later house sales on the
#                  same property) after the chunks of Section 11.1 it builds on.
#
#   paper2-extended Runs paper2-land/land_model_extended.R: an extended land model and
#                  the teardown sales. Not part of Paper 2 and changes none of its
#                  files. Writes to output/paper2/extended.
#
#   paper2-further Runs paper2-land/further_checks.R: accuracy weighted to the housing
#                  stock, interpolated residuals, a pooled model, sampling error in
#                  the standard-house price. Adds further_*.csv to Paper 2's tables
#                  and changes none of the others. PAPER2_FURTHER_PARTS selects parts.
#
#   paper2-comparison Runs paper2-land/model_comparison.R: residual, hybrid and vacant-lot
#                  models on the same held-out lots, implied building values, and the
#                  stability of the land values. Adds comparison_*.csv to Paper 2's tables
#                  and changes none of the others. PAPER2_COMPARISON_PARTS selects parts.
#
# Environment variables
#   AVM_WORKERS         Number of folds fitted in parallel (default 4). Each fold
#                       of the Paper 1 GAM needs a lot of memory; see README.
#   PAPER2_CV_WORKERS   Number of folds of the Paper 2 lot-only models fitted in
#                       parallel (default 1). Each worker can need as much memory
#                       as the main R process.
#   AVM_FORMAT          "html" (default) or "pdf" (needs LaTeX).
#   PAPER2_OUTPUT       Output folder of Paper 2 below output/paper2 (default
#                       saved_files_v2), for example saved_files_v3 for a rerun
#                       from an empty cache. The cache is in its cache/ folder.
#   PAPER2_RUN_MODELS   "TRUE" to fit the exploratory Paper 2 land models (Sections 5-10b).
#   PAPER2_RUN_MATCHED  "TRUE" to include the matched experiment (Section 11) when
#                       knitting Paper 2.
#   PAPER2_RUN_OVERLAP  "TRUE" to include the overlap checks (Section 13) when
#                       knitting Paper 2.
#   PAPER2_MATCHED_WORKERS, PAPER2_MATCHED_PROPERTY_WORKERS  Parallel processes for
#                       the lot models (default 4) and for the refits of the
#                       property model (default 2) in Section 11.
#   PAPER2_LEARNING_ALL "TRUE" to include A4, A5 and A6 in the learning curve.
#   PAPER2_TEMPORAL_ALL "TRUE" to include A4, A5 and A6 in temporal CV.
#   PAPER2_RUN_BUILDER_LOG "TRUE" to also fit the builder's models with a
#                       positive land price (does not converge on the real data).
#   PAPER2_RUN_TEMPORAL "TRUE" to also run temporal validation (refits Paper 1's
#                       GAM at each cut-off; slow).
#   PAPER2_RUN_BUFFER   "TRUE" to also run buffer validation (slow).
# ------------------------------------------------------------------------------

args <- commandArgs(trailingOnly = TRUE)
force <- "--force" %in% args
targets <- setdiff(args, "--force")
if (length(targets) == 0) targets <- c("paper1-models", "paper2")

valid <- c("paper1-models", "paper1", "paper2", "paper2-all", "paper2-matched", "paper2-overlap", "paper2-extended", "paper2-further", "paper2-comparison")
if (!all(targets %in% valid)) stop("Unknown target(s): ", paste(setdiff(targets, valid), collapse = ", "),
                                   ". Valid targets: ", paste(valid, collapse = ", "))

if (!file.exists("vurdst-avm-extension.Rproj")) stop("Run this script from the repository root.")
root <- normalizePath(".")

# The data contain Danish characters (e.g. the reference municipality Køge).
if (!isTRUE(l10n_info()[["UTF-8"]])) {
  stop("R is not running in a UTF-8 locale. Start it with, for example,\n",
       "  LANG=C.UTF-8 LC_ALL=C.UTF-8 Rscript run.R ...")
}

if (!file.exists(file.path(root, "data", "model_dataset.rds"))) {
  stop("data/model_dataset.rds not found. Copy it into data/ (see data/README.md).")
}

workers <- as.integer(Sys.getenv("AVM_WORKERS", "4"))
format <- match.arg(Sys.getenv("AVM_FORMAT", "html"), c("html", "pdf"))
output_format <- if (format == "html") "html_document" else "pdf_document"

log_step <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S] "), ...)

# ------------------------------------------------------------------------------
# Run selected chunks of a notebook, by chunk label, in the global environment
# ------------------------------------------------------------------------------

run_chunks <- function(rmd, labels) {
  purled <- tempfile(fileext = ".R")
  knitr::purl(rmd, output = purled, quiet = TRUE, documentation = 1)
  code <- readLines(purled, encoding = "UTF-8")
  starts <- grep("^## ----", code)
  chunk_labels <- sub(",.*$", "", sub("^## ----(.*?)-*$", "\\1", code[starts], perl = TRUE))
  chunk_labels <- trimws(chunk_labels)
  ends <- c(starts[-1] - 1, length(code))
  for (label in labels) {
    j <- which(chunk_labels == label)
    if (length(j) != 1) stop("Chunk '", label, "' not found in ", rmd)
    log_step("Running chunk '", label, "'")
    eval(parse(text = code[starts[j]:ends[j]], encoding = "UTF-8"), envir = globalenv())
  }
}

# ------------------------------------------------------------------------------
# Targets
# ------------------------------------------------------------------------------

fit_paper1_models <- function() {
  dir_paper1 <- file.path(root, "output", "paper1")
  model_file <- file.path(dir_paper1, "saved_files", "models_gam2.rds")
  if (file.exists(model_file) && !force) {
    log_step("Paper 1 property models exist (", model_file, "); skipping. Use --force to refit.")
    return(invisible())
  }

  dir.create(dir_paper1, recursive = TRUE, showWarnings = FALSE)
  old_wd <- setwd(dir_paper1)  # the notebook writes to saved_files/ and checkpoints/
  on.exit(setwd(old_wd), add = TRUE)

  rmd <- file.path(root, "paper1-gam", "analysis.Rmd")
  run_chunks(rmd, c("paths", "setup", "Load dataset", "Variable conversion and imputation",
                    "Cross-validation", "GAM 2"))

  future::plan(future::multisession, workers = workers)
  source(file.path(root, "R", "fit.R"), local = globalenv())

  log_step("Fitting the municipality-type GAM for ", N, " folds with ", workers, " worker(s)")
  models_gam2 <- fit_ensemble(data = dataset_property_sales_cv,
                              formula = gam2_formula,
                              N = N,
                              fraction = 1.0,
                              checkpoint_prefix = "gam2")
  saveRDS(models_gam2, "saved_files/models_gam2.rds")
  log_step("Saved ", file.path(dir_paper1, "saved_files", "models_gam2.rds"))
  future::plan(future::sequential)
}

# Output folder of Paper 2 below output/paper2 (see PAPER2_OUTPUT)
paper2_output <- Sys.getenv("PAPER2_OUTPUT", "saved_files_v2")

# The standardized values are cached under a fingerprint of Paper 1's property
# models, so the models are loaded whenever they exist. Without them the
# notebook reads the newest cached values, with a warning.
load_property_models <- function() {
  if (file.exists(file.path(root, "output", "paper1", "saved_files", "models_gam2.rds"))) return(TRUE)
  warning("output/paper1/saved_files/models_gam2.rds not found: the cached standardized values are used unchecked")
  FALSE
}

run_paper2_matched <- function() {
  Sys.setenv(PAPER2_RUN_MATCHED = "TRUE")
  dir_paper2 <- file.path(root, "output", "paper2")
  dir.create(dir_paper2, recursive = TRUE, showWarnings = FALSE)
  old_wd <- setwd(dir_paper2)
  on.exit(setwd(old_wd), add = TRUE)
  rmd <- file.path(root, "paper2-land", "analysis.Rmd")
  run_chunks(rmd, c("paths", "setup", "Load and preprocess", "Cross-validation folds"))
  if (load_property_models()) run_chunks(rmd, "Load property model")
  need_rescaling <- !file.exists(file.path(dir_paper2, paper2_output, "check_rescaling_by_house.csv"))
  if (need_rescaling) run_chunks(rmd, c("Load property model", "Prediction helpers", "Standardization", "Standardization checks"))
  run_chunks(rmd, c("Prediction helpers", "Standardization", "Standardized values", "Matched setup", "Matched outer folds", "Matched buffers", "Matched random removal", "Matched information",
                    "Matched tuning", "Matched refitting", "Matched forward", "Matched residual", "Matched ratio study",
                    "House setup", "House changes", "House centring", "House expensive", "House stock", "House cost"))
}

# Section 13: overlap checks on top of the matched experiment. The matched
# chunks are rerun first; with a warm cache they only read their results.
run_paper2_overlap <- function() {
  Sys.setenv(PAPER2_RUN_MATCHED = "TRUE", PAPER2_RUN_OVERLAP = "TRUE")
  dir_paper2 <- file.path(root, "output", "paper2")
  dir.create(dir_paper2, recursive = TRUE, showWarnings = FALSE)
  old_wd <- setwd(dir_paper2)
  on.exit(setwd(old_wd), add = TRUE)
  rmd <- file.path(root, "paper2-land", "analysis.Rmd")
  run_chunks(rmd, c("paths", "setup", "Load and preprocess", "Cross-validation folds"))
  if (load_property_models()) run_chunks(rmd, "Load property model")
  run_chunks(rmd, c("Prediction helpers", "Standardization", "Standardized values", "Matched setup", "Matched outer folds",
                    "Overlap setup", "Overlap strata", "Overlap parcel folds", "Overlap house exclusion",
                    "Overlap buffers", "Overlap views"))
}

# Extended land model and teardown sales. Not part of Paper 2: it has its own
# output folder and cache, and fits its own fast property model.
run_paper2_extended <- function() {
  # Put PAPER2_OUTPUT back afterwards, so that a later Paper 2 target in the same
  # call does not write to this folder
  old_output <- Sys.getenv("PAPER2_OUTPUT", NA)
  on.exit(if (is.na(old_output)) Sys.unsetenv("PAPER2_OUTPUT") else Sys.setenv(PAPER2_OUTPUT = old_output), add = TRUE)
  Sys.setenv(PAPER2_OUTPUT = Sys.getenv("PAPER2_EXTENDED_OUTPUT", "extended"))
  dir_paper2 <- file.path(root, "output", "paper2")
  dir.create(dir_paper2, recursive = TRUE, showWarnings = FALSE)
  old_wd <- setwd(dir_paper2)
  on.exit(setwd(old_wd), add = TRUE)
  run_chunks(file.path(root, "paper2-land", "analysis.Rmd"),
             c("paths", "setup", "Load and preprocess", "Cross-validation folds", "Prediction helpers", "Standardization"))
  sys.source(file.path(root, "paper2-land", "land_model_extended.R"), envir = globalenv())
}

# Scripts that build on the lots and standardized values of Section 11
run_paper2_script <- function(script) {
  Sys.setenv(PAPER2_RUN_MATCHED = "TRUE")
  dir_paper2 <- file.path(root, "output", "paper2")
  dir.create(dir_paper2, recursive = TRUE, showWarnings = FALSE)
  old_wd <- setwd(dir_paper2)
  on.exit(setwd(old_wd), add = TRUE)
  rmd <- file.path(root, "paper2-land", "analysis.Rmd")
  run_chunks(rmd, c("paths", "setup", "Load and preprocess", "Cross-validation folds"))
  if (load_property_models()) run_chunks(rmd, "Load property model")
  run_chunks(rmd, c("Prediction helpers", "Standardization", "Standardized values", "Matched setup"))
  sys.source(file.path(root, "paper2-land", script), envir = globalenv())
}

knit_notebook <- function(rmd, paper) {
  out_dir <- file.path(root, "output", paper)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  log_step("Knitting ", rmd, " to ", out_dir)
  rmarkdown::render(file.path(root, rmd),
                    output_format = output_format,
                    output_dir = out_dir,
                    intermediates_dir = out_dir,
                    envir = new.env(parent = globalenv()),
                    quiet = FALSE)
}

t0 <- Sys.time()
for (target in targets) {
  log_step("=== Target: ", target)
  switch(target,
         "paper1-models" = fit_paper1_models(),
         "paper1" = knit_notebook("paper1-gam/analysis.Rmd", "paper1"),
         "paper2-matched" = run_paper2_matched(),
         "paper2-overlap" = run_paper2_overlap(),
         "paper2-extended" = run_paper2_extended(),
         "paper2-further" = run_paper2_script("further_checks.R"),
         "paper2-comparison" = run_paper2_script("model_comparison.R"),
         "paper2" = ,
         "paper2-all" = {
           if (!file.exists(file.path(root, "output", "paper1", "saved_files", "models_gam2.rds"))) {
             stop("Paper 2 needs output/paper1/saved_files/models_gam2.rds. Run the paper1-models target first.")
           }
           if (target == "paper2-all") {
             Sys.setenv(PAPER2_RUN_MODELS = "TRUE", PAPER2_RUN_TEMPORAL = "TRUE",
                        PAPER2_RUN_BUFFER = "TRUE")
           }
           knit_notebook("paper2-land/analysis.Rmd", "paper2")
         })
}
log_step("All targets done in ", format(round(difftime(Sys.time(), t0, units = "hours"), 2)))
