"""Boosted trees, comparable-sale steps and measures shared by the experiments."""
import lightgbm as lgb
import numpy as np
import pandas as pd

from comparables import comparable_features
from settings import THREADS

ERROR_LIMIT = 0.6     # errors of single sales are cut here before they are averaged

# The Huber loss keeps sales far from the market price from steering the fit.
BOOST = dict(objective="huber", alpha=0.12, learning_rate=0.08, num_leaves=127, min_data_in_leaf=30,
             feature_fraction=0.2, bagging_fraction=0.8, bagging_freq=1, lambda_l2=5, cat_smooth=20,
             max_bin=127, verbose=-1, num_threads=THREADS)
SMALL = BOOST | dict(num_leaves=31, learning_rate=0.04, min_data_in_leaf=100)


def measures(error):
    """Accuracy of log(prediction) - log(price)."""
    error = np.asarray(error)
    ratio = np.exp(error)
    return {"n": len(error), "LMAPE": np.abs(error).mean(), "MdALE": np.median(np.abs(error)),
            "PM10": (np.abs(ratio - 1) <= 0.10).mean(), "PM20": (np.abs(ratio - 1) <= 0.20).mean(),
            "median_ratio": np.median(ratio)}


def boost(x, y, rounds, params=BOOST, start=None, seed=0):
    return lgb.train(params | dict(seed=seed), lgb.Dataset(x, y, init_score=start), rounds)


def house_folds(houses, k=5, seed=7):
    """One of k folds for each house."""
    unique = np.unique(houses)
    return pd.Series(np.random.default_rng(seed).integers(0, k, len(unique)), unique)


def out_of_fold(data, columns, y, train, test, k=5, rounds=2600, params=BOOST):
    """Out-of-fold predictions for the training rows, and matching ones for the test rows.

    A test house that also has a sale in the training data is predicted by the one model
    that has not seen that sale, because that is how every training row is predicted.
    Also returns the plain average of the k models for the test rows.
    """
    houses, x = data["id"].to_numpy(), data[columns]
    fold_of = house_folds(houses[train], k)
    fold, test_fold = fold_of.loc[houses[train]].to_numpy(), fold_of.reindex(houses[test]).to_numpy()
    prediction, on_test = np.full(len(data), np.nan), []
    for i in range(k):
        rest, held = train[fold != i], train[fold == i]
        model = boost(x.iloc[rest], y[rest], rounds, params)
        prediction[held] = model.predict(x.iloc[held])
        on_test.append(model.predict(x.iloc[test]))
    on_test = np.array(on_test)
    average = on_test.mean(0)
    own = on_test[np.nan_to_num(test_fold).astype(int), np.arange(len(test))]
    prediction[test] = np.where(np.isnan(test_fold), average, own)
    return prediction, average


def comparables(data, base, y, train, test, earlier_only=False):
    """Comparable-sale variables for training and test rows, from training sales only."""
    error = np.clip(y - base, -ERROR_LIMIT, ERROR_LIMIT)
    error[test] = np.nan
    parts = [comparable_features(data, train, rows, error, earlier_only) for rows in (train, test)]
    out = pd.concat(parts)
    out["base"] = base[out.index]
    return out


def corrected(data, columns, extra, base, y, train, test, rounds, params=BOOST, seeds=1):
    """Boosting that starts from `base` and learns what is left. `extra` is indexed by row."""
    x = pd.concat([data[columns], extra.reindex(data.index)], axis=1)
    steps = [boost(x.iloc[train], y[train], rounds, params, start=base[train], seed=s).predict(x.iloc[test])
             for s in range(seeds)]
    return base[test] + np.mean(steps, 0)


def limited(base, prediction, limit):
    """The prediction, moved at most `limit` (0.1 = 10%) away from `base`."""
    bound = np.log1p(limit)
    return base + np.clip(prediction - base, -bound, bound)
