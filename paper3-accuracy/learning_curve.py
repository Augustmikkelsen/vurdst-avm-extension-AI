"""Learning curve of boosted trees on the variables of Paper I's GAM.

    pip install lightgbm pandas scipy
    python paper3-accuracy/learning_curve.py [squares]

A second estimate of the limit given the registers: the held-out error is measured
on growing samples and extrapolated to unlimited data with error(n) = a + b * n^-c.
Unlike the neighbour estimate in noise.Rmd, it is the limit for this kind of model.

Reads output/paper3/saved_files/property_sales.csv (written by predictions.R) and
writes learning_curve.csv, learning_curve_limit.csv and, in model_predictions/,
the out-of-fold predictions of the model trained on all other folds.
With `squares`, whole 5 x 5 km squares are held out, only the full sample is used,
and the only output is squares_boosted.csv.
"""
import sys
from pathlib import Path

import lightgbm as lgb
import numpy as np
import pandas as pd
from scipy.optimize import curve_fit

OUT = Path(__file__).resolve().parents[1] / "output" / "paper3"
NUMERIC = ["coordinate_east", "coordinate_north", "sales_date_numeric", "year_built", "year_rebuilt",
           "living_space", "lot_size", "number_of_bathrooms", "coast_distance", "lake_distance",
           "stream_distance", "road_distance", "highway_distance", "train_station_distance",
           "railway_distance", "windturbine_distance", "ocean_view", "lake_view", "forest_size"]
FACTORS = ["municipality_type", "house_type", "roof_type", "wall_type", "heating_type"]
# Training size and number of trees; None is the whole training set
SIZES = [(5000, 700), (11000, 900), (22000, 1200), (43000, 1600), (87000, 2200), (None, 3000)]

sales = pd.read_csv(OUT / "saved_files" / "property_sales.csv")
SQUARES = "squares" in sys.argv[1:]
if SQUARES:
    SIZES = SIZES[-1:]
    sales["validation_set"] = pd.read_csv(OUT / "saved_files" / "square_folds.csv")["fold"]
y = np.log(sales["sales_price"].to_numpy())
x = sales[NUMERIC].copy()
# Rotated coordinates let the trees split along diagonals
x["north_east"] = x["coordinate_east"] + x["coordinate_north"]
x["south_east"] = x["coordinate_east"] - x["coordinate_north"]
for v in FACTORS:
    x[v] = sales[v].astype("category").cat.codes

rng = np.random.default_rng(1)
rows, out_of_fold = [], np.full(len(sales), np.nan)
for fold in range(1, 5):
    held_out = np.flatnonzero(sales["validation_set"] == fold)
    training = rng.permutation(np.flatnonzero(sales["validation_set"] != fold))
    for size, trees in SIZES:
        i = training[:size]
        model = lgb.train(
            dict(objective="l2", learning_rate=0.05, num_leaves=31 if len(i) < 20000 else 63, min_data_in_leaf=20,
                 feature_fraction=0.6, bagging_fraction=0.8, bagging_freq=1, lambda_l2=5, max_bin=1023,
                 seed=fold, verbose=-1),
            lgb.Dataset(x.iloc[i], y[i]), trees)
        prediction = model.predict(x.iloc[held_out])
        e = y[held_out] - prediction
        rows.append(dict(fold=fold, n=len(i), MSE=np.mean(e**2), LMAPE=np.mean(np.abs(e)),
                         PM20=np.mean(np.abs(np.exp(-e) - 1) <= 0.2)))
        print(rows[-1], flush=True)
    out_of_fold[held_out] = prediction

if SQUARES:
    pd.DataFrame(dict(row=np.arange(1, len(sales) + 1), boosted=out_of_fold)).to_csv(
        OUT / "saved_files" / "squares_boosted.csv", index=False)
    sys.exit()

curve = pd.DataFrame(rows)
curve.to_csv(OUT / "saved_files" / "learning_curve.csv", index=False)

limits = []
for fold in [*range(1, 5), "all"]:
    c = curve if fold == "all" else curve[curve["fold"] == fold]
    for measure in ["MSE", "LMAPE", "PM20"]:
        # PM20 is fitted as the share outside 20%, so that all measures fall with n
        value = 1 - c[measure] if measure == "PM20" else c[measure]
        last, first = value.min(), value.max()
        (a, b, k), _ = curve_fit(lambda n, a, b, k: a + b * (n / 1e4) ** -k, c["n"], value,
                                 p0=[0.7 * last, 0.4 * first, 0.3], maxfev=20000)
        limits.append(dict(fold=fold, measure=measure, limit=1 - a if measure == "PM20" else a, scale=b, rate=k))
pd.DataFrame(limits).to_csv(OUT / "saved_files" / "learning_curve_limit.csv", index=False)

(OUT / "model_predictions").mkdir(exist_ok=True)
pd.DataFrame(dict(row=np.arange(1, len(sales) + 1), boosted_gam_variables=out_of_fold)).to_csv(
    OUT / "model_predictions" / "boosted_gam_variables.csv", index=False)
