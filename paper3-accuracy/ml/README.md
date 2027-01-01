# Boosted trees and a delta model against the GAM

These scripts test how much accuracy is left beyond Paper 1's municipality-type
GAM, and where it comes from: a more flexible model, more information, or both.
Everything is compared on Paper 1's sample, folds and measures.

This is research code. The models here are our own and are not used by any
authority. Results are not kept in the repository.

## The models

- **Boosted trees** (LightGBM, robust loss) on four growing sets of variables:
  the GAM's own, all register variables, the surrounding housing stock, and open
  data.
- **Best model from scratch.** Boosted trees, then a second step that also sees
  the first step's errors on nearby sales and on other sales of the same house.
- **Delta model.** Boosted trees that start from the GAM's prediction and learn
  only what it misses. The correction can be capped, for example at 10%.
- **Explainable model.** Trees with at most two variables each, chosen by hand.
  Every value splits exactly into curves and two-way tables. `choose_terms.py`
  lets the terms be chosen automatically instead, from the training folds alone.
- **Extended GAM.** Paper 1's GAM with curves for the surrounding housing stock and
  open data, and effects that differ between municipalities
  (`gam_folds.R <scheme> <fold> 1 extended`).
- **Vacant lots.** Boosted trees with and without a price signal from house sales.

Two rules keep the comparison honest. The delta model is trained on GAM
predictions from fits that did not see the sale. The inner folds of the
two-step models keep all sales of a house together, because errors on nearby
sales would otherwise carry the price that is to be predicted.

## How to run

From the repository root, with the R packages of `install_packages.R` and
Python 3.11 or later:

```bash
pip install -r paper3-accuracy/ml/requirements.txt
export LC_ALL=C.UTF-8

Rscript paper3-accuracy/ml/export_data.R            # data and folds
python paper3-accuracy/ml/download_open_data.py     # open data
python paper3-accuracy/ml/features.py               # variables for house sales
python paper3-accuracy/ml/features.py --lots        # variables for vacant lots

# GAMs: 4 outer fits and 6 that leave out two folds
for f in 1 2 3 4 12 13 14 23 24 34; do
  Rscript paper3-accuracy/ml/gam_folds.R paper1 $f
done

python paper3-accuracy/ml/run_experiments.py information
python paper3-accuracy/ml/run_experiments.py scratch
python paper3-accuracy/ml/run_experiments.py delta
python paper3-accuracy/ml/explainable.py paper1
python paper3-accuracy/ml/lots.py
```

The harder tests need their own GAM fits:

```bash
for f in 1 2 3 4 12 13 14 23 24 34; do    # whole 5 km squares held out
  Rscript paper3-accuracy/ml/gam_folds.R block5km $f
done
python paper3-accuracy/ml/run_experiments.py hard block5km

for f in 0 1 2; do                        # 2023 from earlier sales only
  Rscript paper3-accuracy/ml/gam_folds.R fwd2023 $f
done
python paper3-accuracy/ml/run_experiments.py hard fwd2023
```

To correct the extended GAM instead of Paper 1's GAM, make the same fits with
`extended` and add the word to the experiment:

```bash
for f in 0 1 2; do
  Rscript paper3-accuracy/ml/gam_folds.R fwd2023 $f 1 extended
done
python paper3-accuracy/ml/run_experiments.py hard fwd2023 extended
```

`explainable.py block5km` and `explainable.py fwd2023` run the same tests. They need
no GAM fits.

Three further calculations stand alone:

```bash
python paper3-accuracy/ml/choose_terms.py paper1  # automatic choice of terms, also block5km and fwd2023
python paper3-accuracy/ml/learning_curve.py       # accuracy by number of sales
for f in 23 13; do                                # values from two halves of the houses
  Rscript paper3-accuracy/ml/gam_folds.R stability $f
  Rscript paper3-accuracy/ml/gam_folds.R stability $f 1 extended
done
python paper3-accuracy/ml/stability.py
```

On four cores the first takes about ten minutes and the second about an hour. Run one job at a time, since
the boosted trees become very slow when they have to share the cores.

A GAM fit takes 10 to 20 minutes and up to 3 GB on one core. A boosted model
takes a few minutes on four cores. Output goes to `output/paper3/ml/`, which is
not tracked. `AVM_ML_DIR` moves it and `AVM_ML_THREADS` sets the number of cores.

## Open data

The download is whole tiles or a box around Denmark. No property data is sent
anywhere.

| Source | Used for | Licence and attribution |
|---|---|---|
| [Overture Maps](https://docs.overturemaps.org/attribution/) | buildings, roads, services, water, land use | ODbL for the OpenStreetMap-based themes, see the link for the others. "© OpenStreetMap contributors, Overture Maps Foundation" |
| [Copernicus DEM GLO-30](https://registry.opendata.aws/copernicus-dem/) | height and terrain | Free with attribution, see the link for the wording |

The map data describe today, not the day of each sale, so a road or a shop that
came later is seen by the model as if it had been there all along.
