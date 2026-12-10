# vurdst-avm-extension-AI

AI-assisted working copy of
[skat/vurdst-avm-extension](https://github.com/skat/vurdst-avm-extension), a
simplified and extended version of the Danish Public Valuation Agency's
(Vurderingsstyrelsen) property and land valuation models.

- **Source:** copied from `skat/vurdst-avm-extension` `main` at commit
  [`7882c29`](https://github.com/skat/vurdst-avm-extension/commit/7882c297a714a048bd4422aca688534a95fd3168)
  (10 December 2026), with a fresh history. The original repository is
  maintained by hand and is not changed from here.
- **No data in git.** Sale-level datasets are downloaded from Zenodo or
  obtained locally into `data/` (see [data/README.md](data/README.md)).

## Layout

```
R/                       shared code, sourced by the notebooks
  paths.R                  here()-based paths, Zenodo download, data loaders
  preprocess.R             transformation, imputation, sample split
  cv.R                     cross-validation folds
  fit.R                    fit_fold(), fit_ensemble()
data-raw/                dataset construction (scripts only)
  01_extract.R             internal extraction (= load_data.R)
  02_build_dataset.Rmd     builds data/model_dataset.rds (= Datasets.Rmd)
  experimental/            v2 extraction and build (writes *_ny.rds)
data/                    local data, gitignored except README and lookups
paper1-gam/              Paper I: GAMs for mass appraisal
  analysis.Rmd             Sections 1-3 of the original Analysis.Rmd
  make_figures.R           paper figures (= prepare_figures.R)
paper2-land/             Paper II: land mass appraisal
  analysis.Rmd             = Analysis_v2.Rmd
paper3-accuracy/         Paper III: accuracy of hedonic models (work in progress)
  analysis.Rmd             setup/data + Section 5 of the original Analysis.Rmd
output/                  gitignored; one folder per paper (saved_files, checkpoints, cache, figures)
```

The old Paper II section (Section 4 of `Analysis.Rmd`) is not carried over. It
is still in the initial commit of this repository and in the original repo.

## How to reproduce

Open `vurdst-avm-extension.Rproj` (or run from anywhere inside the repo; paths
use `here::here()`).

1. **Data.** Put `model_dataset.rds` in `data/`, or build it by knitting
   `data-raw/02_build_dataset.Rmd`, which downloads the three intermediate
   extracts from Zenodo into `data/`. `data-raw/01_extract.R` needs internal
   Vurderingsstyrelsen data and packages and is kept as documentation.
2. **Paper I.** Knit `paper1-gam/analysis.Rmd`. Outputs go to
   `output/paper1/`. `paper1-gam/make_figures.R` then builds the paper figures
   into `output/paper1/Paper_figures/` (it still loads the internal `plotDK`
   package).
3. **Paper II.** Knit `paper2-land/analysis.Rmd`. It reads Paper I's fitted
   models from `output/paper1/saved_files/models_gam2.rds`, so step 2 must
   have run. Outputs go to `output/paper2/`.
4. **Paper III.** `paper3-accuracy/analysis.Rmd` is work in progress; its
   analysis chunks are `eval=FALSE`.

Packages are not pinned yet (no `renv.lock`).

## Data

Paper I-III use the original `model_dataset.rds`. The `_ny` variant built by
`data-raw/experimental/` is experimental and not used by the papers.
