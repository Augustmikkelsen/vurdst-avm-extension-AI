"""Variables built from the errors of an earlier model on nearby sales.

The errors passed in must be out of fold, and the folds behind them must keep all
sales of a house together. Otherwise the error of a neighbouring sale has already
been influenced by the price that is to be predicted.
"""
import warnings

import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

from settings import THREADS

NEIGHBOURS = 86


def _weighted(name, weight, error, out):
    total = weight.sum(1)
    with np.errstate(all="ignore"):
        mean = np.nansum(weight * error, 1) / total
        out[name] = mean
        out[name + "_sd"] = np.sqrt(np.nansum(weight * (error - mean[:, None]) ** 2, 1) / total)
        out[name + "_ne"] = total ** 2 / (weight ** 2).sum(1)


def comparable_features(sales, source, target, error, earlier_only=False):
    """Weighted errors of nearby sales, and of other sales of the same house.

    source, target: row numbers. A sale is never its own comparable, and the house's
    own other sales enter only through the `own_*` columns. With `earlier_only`, only
    sales before the target's date are used.
    """
    source, target = np.asarray(source), np.asarray(target)
    xy = sales[["coordinate_east", "coordinate_north"]].to_numpy()
    time, house = sales["t"].to_numpy(), sales["id"].to_numpy()
    log_space, log_lot = np.log(sales["living_space"].to_numpy()), np.log(sales["lot_size"].to_numpy())
    built, kind = sales["year_built"].to_numpy(), sales["house_type"].cat.codes.to_numpy()

    distance, index = cKDTree(xy[source]).query(xy[target], k=NEIGHBOURS, workers=THREADS)
    s, q = source[index], target[:, None]
    excluded = house[s] == house[q]
    if earlier_only:
        excluded |= time[s] >= time[q]
    years = np.abs(time[s] - time[q])
    unlike = (np.abs(log_space[s] - log_space[q]) / 0.25 + np.abs(built[s] - built[q]) / 25
              + np.abs(log_lot[s] - log_lot[q]) / 0.6 + (kind[s] != kind[q]))
    e = error[s]

    def weight(scale, memory, penalty=0.0):
        return np.where(excluded, 0.0, np.exp(-distance / scale - years / memory - penalty))

    out = {}
    for scale in (150, 600, 2500):
        _weighted(f"near_{scale}", weight(scale, 3), e, out)
    for scale in (300, 1500):
        _weighted(f"similar_{scale}", weight(scale, 3, unlike), e, out)
    _weighted("recent", weight(1500, 0.5), e, out)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        for k in (5, 15, 40):
            out[f"median_{k}"] = np.nanmedian(np.where(excluded, np.nan, e)[:, : k + 2], 1)
    for k in (1, 5, 20):
        out[f"distance_{k}"] = distance[:, k]

    out.update(_own_sales(house, time, log_space, source, target, error, earlier_only))
    return pd.DataFrame(out, index=target).astype("float32")


def _own_sales(house, time, log_space, source, target, error, earlier_only):
    pairs = pd.DataFrame({"house": house[target], "q": target, "position": np.arange(len(target))}).merge(
        pd.DataFrame({"house": house[source], "s": source}), on="house")
    pairs = pairs[pairs.q != pairs.s]
    if earlier_only:
        pairs = pairs[time[pairs.s] < time[pairs.q]]
    pairs["gap"] = time[pairs.s] - time[pairs.q]
    pairs["error"] = error[pairs.s]
    pairs["space_change"] = log_space[pairs.s] - log_space[pairs.q]
    pairs = pairs.iloc[np.argsort(np.abs(pairs["gap"].to_numpy()), kind="stable")]
    groups = pairs.groupby("position")
    closest, position = groups.first(), np.arange(len(target))
    out = {f"own_{c}": closest[c].reindex(position).to_numpy() for c in ("gap", "error", "space_change")}
    out["own_mean_error"] = groups["error"].mean().reindex(position).to_numpy()
    out["own_n"] = groups.size().reindex(position, fill_value=0).to_numpy()
    return out
