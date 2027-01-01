# vurdst-avm-extension-AI

AI-assisted working copy of
[skat/vurdst-avm-extension](https://github.com/skat/vurdst-avm-extension), a
simplified and extended version of the Danish Public Valuation Agency's
(Vurderingsstyrelsen) property and land valuation models.

- **Source:** copied from `skat/vurdst-avm-extension` `main` at commit
  [`7882c29`](https://github.com/skat/vurdst-avm-extension/commit/7882c297a714a048bd4422aca688534a95fd3168)
  (10 December 2026), with a fresh history. The original repository is
  maintained by hand and is not changed from here.
- **Data.** The analysis dataset `data/model_dataset.rds` is included, so
  the papers run straight after cloning (see [data/README.md](data/README.md)).

## Layout

```
R/                       shared code, sourced by the notebooks
  paths.R                  here()-based paths, Zenodo download, data loaders
  preprocess.R             transformation, imputation, sample split
  cv.R                     cross-validation folds
  fit.R                    fit_fold(), fit_ensemble()
  noise.R                  noise estimators for Paper III
  matched_experiment.R     Paper II: folds, lot models, paired comparisons, local weighting
  standard_house.R         Paper II: other standard houses, values of the housing stock
  overlap_checks.R         Paper II: repeated lot sales and later house sales
  local_kriging.R          residual kriging in space and time
  land_model_extended.R    extended land model (not used in Paper II)
data-raw/                dataset construction (scripts only)
  01_extract.R             internal extraction (= load_data.R)
  02_build_dataset.Rmd     builds data/model_dataset.rds (= Datasets.Rmd)
  experimental/            v2 extraction and build (writes *_ny.rds)
data/                    local data, gitignored except README and lookups
paper1-gam/              Paper I: GAMs for mass appraisal
  analysis.Rmd             Sections 1-3 of the original Analysis.Rmd
  make_figures.R           paper figures (= prepare_figures.R)
paper2-land/             Paper II: land mass appraisal (see its README for what each table comes from)
  analysis.Rmd             main notebook; Sections 11 to 13 hold the results of the paper
  model_comparison.R       residual, hybrid and vacant-lot models on the same lots
  further_checks.R         robustness checks for the appendix
  land_model_extended.R    extended land model and teardown sales (not part of Paper II)
  freeze_run.R, compare_runs.R   freeze a run, and compare the tables of two runs
paper3-accuracy/         Paper III: accuracy of hedonic models (work in progress)
  predictions.R            out-of-fold predictions of Paper I's GAM (fast fit)
  learning_curve.py        boosted trees on the GAM's variables, by sample size
  noise.Rmd                noise in sale prices and the ceiling on accuracy
  ml/                      boosted trees and a delta model against the GAM (Python, see its README)
  analysis.Rmd             setup/data + Section 5 of the original Analysis.Rmd
paper4-property-types/   Paper IV: apartments and summer houses (see its README)
paper5-uncertainty/      Paper V: how sure is a valuation, and the price of caution (outline)
paper6-revaluation/      Paper VI: fresh, indexed or averaged values (outline, first script)
paper7-explanation/      Paper VII: a valuation an owner can check (outline)
paper8-equity/           Paper VIII: who pays the land tax (outline)
paper9-teardowns/        Paper IX: buying a house for the land (outline)
run.R                    headless runner (Rscript run.R <targets>)
install_packages.R       installs the CRAN packages used
tests/                   tests of Paper II's functions on simulated data (Rscript tests/test_paper2.R)
output/                  gitignored; one folder per paper (saved_files, checkpoints, cache, figures)
```

The outlines state questions and designs, without results. Suggested order of
writing: III, VI, IV, V, IX, VII, VIII.

The old Paper II section (Section 4 of `Analysis.Rmd`) is not carried over. It
is still in the initial commit of this repository and in the original repo.

## How to reproduce

### Quick start (headless, e.g. in tmux on an RStudio server)

```bash
git clone https://github.com/Augustmikkelsen/vurdst-avm-extension-AI.git
cd vurdst-avm-extension-AI
Rscript install_packages.R          # once: installs missing CRAN packages

tmux new -s avm                      # detach with Ctrl-b d, reattach with: tmux attach -t avm
mkdir -p output
LANG=C.UTF-8 LC_ALL=C.UTF-8 Rscript run.R paper1-models paper2 2>&1 | tee output/run.log
```

`run.R` targets:

| Target | What it does | Output |
|---|---|---|
| `paper1-models` | Fits only Paper I's four municipality-type GAMs (`models_gam2`), which Paper II needs. Skipped if they already exist (add `--force` to refit). | `output/paper1/saved_files/` |
| `paper1` | Knits the full Paper I notebook (all three model sets, figures, diagnostics, basis study). Slow. | `output/paper1/` |
| `paper2` | Knits the Paper II notebook. By default only setup and data diagnostics run. | `output/paper2/` |
| `paper2-all` | Knits the Paper II notebook with all land models and with temporal and buffer validation. Slow; cached results are reused. | `output/paper2/` |
| `paper2-matched` | Runs only Sections 11 and 12 of the Paper II notebook: lot models with and without the standardized value, compared on held-out lot sales, and the effect of the choice of standard house on the land values of the housing stock. Several hours; every fit is cached, so an interrupted run resumes. | `output/paper2/saved_files_v2/matched_*.csv` and `house_*.csv` |
| `paper2-overlap` | Runs Section 13 after the chunks of Section 11.1: the gains from house prices split by repeated lot sales and by later house sales on the same property, random folds by property, and the fast property model with and without the house sales on lot-sale properties. Two fast property fits (about 15 minutes each) and about 160 lot-model fits. | `output/paper2/saved_files_v2/overlap_*.csv` |
| `paper2-further` | Runs `paper2-land/further_checks.R`, the checks that Paper II reports in a sentence or in its appendix: accuracy weighted to the distances of the housing stock, interpolated lot-model residuals, a pooled model of houses and lots, sampling error in the standard-house price (two fast property fits on half of the sales, 6 GB each) and lot prices modelled with random forests and boosted trees. Run it after `paper2-matched`. `PAPER2_FURTHER_PARTS` selects parts, for example `stock,kriged`. About 1.5 hours with four workers; everything is cached. | `output/paper2/saved_files_v2/further_*.csv` |
| `paper2-comparison` | Runs `paper2-land/model_comparison.R`: the residual method (an assumed building value and an additive model of house sales), hybrid and vacant-lot models on the same held-out lots; the implied building values of the housing stock; and the stability of the land values when other sales are used or the models are recalibrated. Run it after `paper2-matched`. `PAPER2_COMPARISON_PARTS` selects parts, for example `builder,models`. About half an hour with four workers. | `output/paper2/saved_files_v2/comparison_*.csv` |
| `paper2-extended` | Runs `paper2-land/land_model_extended.R`: an extended land model (surrounding housing, local residuals of the property model, kriging of lot-model residuals in space and time) sales of houses that were later replaced, and prediction intervals calibrated by municipality type. Not part of Paper II and changes none of its files. Fits its own fast property model (about 15 minutes, 6 GB) and about 100 lot models; everything is cached. | `output/paper2/extended/` |

Environment variables:

- `AVM_WORKERS` (default 4): folds fitted in parallel.
- `AVM_FORMAT`: `html` (default) or `pdf`, which needs LaTeX.
- `PAPER2_RUN_MODELS=TRUE`: also fits the exploratory Paper II land models (Sections 5–10b), which no number in the paper comes from.
- `PAPER2_LEARNING_ALL=TRUE`: includes A4, A5 and A6 in the learning curve (adds weeks: A4 alone takes about 40 hours per scheme).
- `PAPER2_CV_WORKERS=4`: fits the folds of the lot-only models in parallel. Each worker can come to need as much memory as the main R process (data plus the four property models), so use it only with that much memory free.
- `PAPER2_TEMPORAL_ALL=TRUE`: includes A4, A5 and A6 in temporal validation (also very slow).
- `PAPER2_RUN_BUILDER_LOG=TRUE`: also fits the builder's models with a positive (log) land price. On the real data they do not converge, so they are off by default.
- `PAPER2_RUN_TEMPORAL=TRUE`: adds temporal validation, which refits Paper I's GAM at each cut-off and is slow.
- `PAPER2_RUN_BUFFER=TRUE`: adds buffer validation (test lots with no training lot sales within 1, 2 or 5 km), which is slow.
- `Rscript run.R paper2-all` sets `PAPER2_RUN_MODELS`, `PAPER2_RUN_TEMPORAL` and `PAPER2_RUN_BUFFER` to `TRUE` and knits the notebook (`PAPER2_RUN_BUILDER_LOG` stays off).
- Before a rerun that may change results, freeze the current ones with `Rscript paper2-land/freeze_run.R <label>`. It copies the tables and figures in `output/paper2/saved_files_v2/` to `output/paper2/frozen/<date>_<commit>_<label>/`, adds hard links to the cache files (no extra disk space) and writes `manifest.json` with the git commit, the SHA-256 of the data file and the property models, the package versions and a checksum of every table. The frozen files are made read-only, and `Rscript paper2-land/freeze_run.R --verify <frozen folder>` checks that none has changed since.
- `PAPER2_OUTPUT=saved_files_v3` writes a run to `output/paper2/saved_files_v3/` (with its own empty cache) instead of `saved_files_v2/`, and `Rscript paper2-land/compare_runs.R <old folder> <new folder>` compares the tables of two runs cell by cell.
- Every cached result of Sections 11 to 13 and the cached standardized values are stored under a fingerprint of their inputs (the data rows and columns used, the standard house, the arguments and the code of the fitting functions), so a change to any of them is recomputed rather than read from an old file. Cached predictions also carry a transaction key (kind of sale, property id and sale date) that is checked against the data.
- `Rscript run.R paper2-matched` sets `PAPER2_RUN_MATCHED` to `TRUE` and runs the chunks without knitting. `PAPER2_MATCHED_WORKERS` (default 4) is the
  number of parallel lot-model fits, and `PAPER2_MATCHED_PROPERTY_WORKERS` (default 2) the number of parallel refits of the property model in the forward
  test, which need about 6 GB of memory each. The target reads the standardized values cached by the Paper II notebook and the table `check_rescaling_by_house.csv` from Section 3.3, and needs Paper I's fitted models only if they are missing.
  To start from scratch, delete `output/paper2/saved_files_v2/cache/matched_*.rds`.

### Tests

`Rscript tests/test_paper2.R` checks Paper II's functions on simulated data in
about ten seconds: that no held-out lot, development or municipality is used for
its own valuation, that two models are always compared on the same lots, and that
land values from a curve with regional levels do not depend on the standard
house. Run it after any change to `R/`.

**Requirements**

- **Locale:** R must run in a UTF-8 locale (the data contain "Køge"). `C.UTF-8` exists on almost every Linux system; `locale -a | grep -i utf` lists the alternatives.
- **Pandoc:** `rmarkdown` needs pandoc. If `Rscript` can't find it outside RStudio, set `RSTUDIO_PANDOC` to RStudio Server's pandoc folder (for example `/usr/lib/rstudio-server/bin/quarto/bin/tools`).
- **Memory:** each fold of the Paper I GAM uses `k = 1500` and is fitted in one chunk (`chunk.size = n`), and a single fold needs more than 16 GB of RAM. With `AVM_WORKERS=4`, plan for roughly 64–100 GB. With less memory, use `AVM_WORKERS=1` or `2`. Each fold can take several hours on one core.

### Notebooks

Paths use `here::here()`, so the notebooks also knit interactively from RStudio:

1. **Data.** `data/model_dataset.rds` is included. It can be rebuilt by knitting
   `data-raw/02_build_dataset.Rmd`, which downloads the three intermediate
   extracts from Zenodo into `data/`. `data-raw/01_extract.R` needs internal
   Vurderingsstyrelsen data and packages and is kept as documentation.
2. **Paper I.** Knit `paper1-gam/analysis.Rmd`. Outputs go to
   `output/paper1/`. `paper1-gam/make_figures.R` then builds the paper figures
   into `output/paper1/Paper_figures/` (it still loads the internal `plotDK`
   package).
3. **Paper II.** Knit `paper2-land/analysis.Rmd`. It reads Paper I's fitted
   models from `output/paper1/saved_files/models_gam2.rds`, so step 2 (or
   `Rscript run.R paper1-models`) must have run. Outputs go to `output/paper2/`.
4. **Paper III.** `Rscript paper3-accuracy/predictions.R` fits Paper I's GAM on
   its four folds (about 20 minutes and 3 GB per fold). Run
   `python paper3-accuracy/learning_curve.py` (optional, about 8 minutes). Then knit
   `paper3-accuracy/noise.Rmd`, which takes about three hours with the default of 200
   bootstrap draws and needs about 12 GB. `PAPER3_BOOTSTRAP` sets the number of
   draws; with 4 it takes about 20 minutes. Outputs
   go to `output/paper3/`. `paper3-accuracy/analysis.Rmd` is the original sketch;
   its analysis chunks are `eval=FALSE`, and `noise.Rmd` replaces its Section 3.2.

Packages are not pinned yet (no `renv.lock`); `install_packages.R` installs
current CRAN versions.

## Data

Paper I-III use the original `model_dataset.rds`. The `_ny` variant built by
`data-raw/experimental/` is experimental and not used by the papers.

Paper IV (apartments and summer houses, plan and first tests) is in
`paper4-property-types/`. It uses the unfiltered files in the same Zenodo record,
and [its README](paper4-property-types/README.md) lists the scripts and how to run them.
