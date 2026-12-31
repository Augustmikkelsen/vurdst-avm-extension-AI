"""How far could more sales take boosted trees, with little and with much information?

    python learning_curve.py [variable set ...]        default: gam_variables open_data

Trains on growing random parts of the training folds and extrapolates the error to
unlimited sales with error(n) = a + b * n^-c. The number of trees is chosen anew at
each size on a seventh of the houses, because a small sample needs fewer. The loss is
squared error, so that the limit can be compared with the split of the GAM's error in
noise.Rmd. Writes learning_curve_sets.csv and learning_curve_sets_limit.csv.
"""
import sys

import lightgbm as lgb
import numpy as np
import pandas as pd
from scipy.optimize import curve_fit

from run_experiments import FOLDS, INFORMATION, load
from settings import DIR, THREADS

SIZES = [5500, 11000, 22000, 43500, 87000, None]     # None is all training sales
SQUARED = dict(objective="l2", learning_rate=0.05, min_data_in_leaf=20, bagging_fraction=0.8, bagging_freq=1,
               lambda_l2=5, cat_smooth=20, max_bin=255, verbose=-1, num_threads=THREADS)


def leaves(n):
    return 31 if n < 20000 else 63 if n < 100000 else 127


def fit(x, y, houses, params):
    held = pd.util.hash_array(houses.astype("int64")) % 7 == 0
    part = lgb.Dataset(x[~held], y[~held])
    chosen = lgb.train(params, part, 5000, valid_sets=[lgb.Dataset(x[held], y[held], reference=part)],
                       callbacks=[lgb.early_stopping(100, verbose=False)]).best_iteration
    return lgb.train(params, lgb.Dataset(x, y), int(1.1 * chosen))


def curve(n, a, b, c):
    return a + b * (n / 1e4) ** -c


def main(names):
    data, y, sets = load()
    fold, houses, rows = data["fold"].to_numpy(), data["id"].to_numpy(), []
    for name in names:
        x = data[sets[name]]
        for i in FOLDS:
            test = np.flatnonzero(fold == i)
            train = np.random.default_rng(i).permutation(np.flatnonzero(fold != i))
            for size in SIZES:
                part = train[:size]
                params = SQUARED | dict(seed=i, num_leaves=leaves(len(part)), feature_fraction=INFORMATION[name][0])
                error = fit(x.iloc[part], y[part], houses[part], params).predict(x.iloc[test]) - y[test]
                rows.append(dict(set=name, fold=i, n=len(part), MSE=np.mean(error ** 2), LMAPE=np.mean(np.abs(error)),
                                 PM20=np.mean(np.abs(np.exp(error) - 1) <= 0.2)))
                print(rows[-1], flush=True)
                pd.DataFrame(rows).to_csv(DIR / "learning_curve_sets.csv", index=False)
    limits = []
    for name, table in pd.DataFrame(rows).groupby("set"):
        for measure in ("MSE", "LMAPE", "PM20"):
            value = 1 - table[measure] if measure == "PM20" else table[measure]
            (a, b, c), _ = curve_fit(curve, table["n"], value, p0=[0.7 * value.min(), 0.4 * value.max(), 0.3],
                                     maxfev=20000)
            limits.append(dict(set=name, measure=measure, limit=1 - a if measure == "PM20" else a, scale=b, rate=c))
    pd.DataFrame(limits).to_csv(DIR / "learning_curve_sets_limit.csv", index=False)


if __name__ == "__main__":
    main(sys.argv[1:] or ["gam_variables", "open_data"])
