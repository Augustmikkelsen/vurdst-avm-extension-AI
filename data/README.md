# data/

The published analysis dataset `model_dataset.rds` and the two lookup tables
are tracked. Everything else in this folder is gitignored.

| File | Tracked | Where it comes from |
|---|---|---|
| `geographical_subdivisions.csv` | yes | Public classification of Danish municipalities (region, landsdel, municipality group). Used by `data-raw/01_extract.R`. |
| `coordinates_ocean_land.csv` | yes | Coordinate grid of Denmark with a land/ocean flag. Used for spatial plots. |
| `vurderingsejendomme.rds`, `ejendomssalg.rds`, `grundsalg.rds` | no | Intermediate extracts. Downloaded from Zenodo record [21359555](https://zenodo.org/records/21359555) by `data-raw/02_build_dataset.Rmd` (or produced internally by `data-raw/01_extract.R`). |
| `model_dataset.rds` | yes | Final analysis dataset used by all papers (the original version, as in skat/vurdst-avm-extension). Can be rebuilt with `data-raw/02_build_dataset.Rmd`. Loaded with `load_model_dataset()` from `R/paths.R`. |
| `*_ny.rds`, `model_dataset_ny.rds` | no | Experimental rebuild from `data-raw/experimental/`. Not used by the papers. Loaded with `load_model_dataset("ny")`. |
| `lot_sales_prefilter.rds`, `construction_cost.rds` | no | Optional inputs for Paper 2. Used only if present. |
| `standard_house_on_lots.csv.gz` | no | Optional input for `Rscript run.R paper2-further`: log prices of the standard house at every lot sale from other house price models, one column per model. Used only if present. |

`model_dataset.rds` is published with permission. Do not commit the other
extracts or any internal Vurderingsstyrelsen material.
