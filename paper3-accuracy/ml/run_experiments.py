"""Accuracy of boosted trees and of the delta model against Paper 1's GAM.

    python run_experiments.py information          same learner, more information
    python run_experiments.py scratch              best model without the GAM
    python run_experiments.py delta                boosting on out-of-fold GAM errors
    python run_experiments.py hard block5km        5 km squares held out
    python run_experiments.py hard fwd2023         next year's sales, earlier sales only

Add "extended" to the last three to correct the extended GAM instead of Paper 1's
GAM. Its fits come from `gam_folds.R <scheme> <left out> <threads> extended`.

Predictions go to output/paper3/ml/predictions/, one column of log prices per model.
All settings were chosen on part of the training folds of fold 1.
"""
import sys

import numpy as np
import pandas as pd

from features import GAM_VARIABLES, feature_sets
from models import BOOST, SMALL, boost, comparables, corrected, limited, measures, out_of_fold
from settings import DIR

FOLDS = (1, 2, 3, 4)
INFORMATION = {"gam_variables": (0.5, 4000), "registers": (0.4, 3200), "stock": (0.3, 3300), "open_data": (0.2, 2700)}
NEARBY = ["near_150", "near_600", "near_2500", "similar_300", "similar_1500", "recent", "median_15",
          "near_150_ne", "near_600_ne"]


def load():
    data = pd.read_parquet(DIR / "features.parquet")
    return data, data["log_price"].to_numpy(), feature_sets(data)


def gam(scheme, left_out):
    return pd.read_csv(DIR / "gam" / f"{scheme}_{left_out}.csv")["gam"].to_numpy()


def save(name, table):
    folder = DIR / "predictions"
    folder.mkdir(exist_ok=True)
    table.insert(0, "row", table.index + 1)
    table.to_csv(folder / f"{name}.csv.gz", index=False)


def report(label, error, own=None):
    parts = [("all", error)]
    if own is not None:
        parts += [("house sold again", error[own]), ("house sold once", error[~own])]
    for part, e in parts:
        m = measures(e)
        print(f"{label:28s}{part:18s}n={m['n']:7d} LMAPE={m['LMAPE']:.4f} PM20={100 * m['PM20']:.2f}", flush=True)


def information(data, y, sets):
    fold, out = data["fold"].to_numpy(), {}
    for name, (share, rounds) in INFORMATION.items():
        prediction = np.full(len(data), np.nan)
        for i in FOLDS:
            train, test = np.flatnonzero(fold != i), np.flatnonzero(fold == i)
            x = data[sets[name]]
            model = boost(x.iloc[train], y[train], rounds, BOOST | dict(feature_fraction=share))
            prediction[test] = model.predict(x.iloc[test])
        out[name] = prediction
        report(name, prediction - y)
    save("information", pd.DataFrame(out))


def scratch(data, y, sets):
    fold, prediction, own = data["fold"].to_numpy(), np.full(len(data), np.nan), np.zeros(len(data), bool)
    for i in FOLDS:
        train, test = np.flatnonzero(fold != i), np.flatnonzero(fold == i)
        base, _ = out_of_fold(data, sets["open_data"], y, train, test)
        extra = comparables(data, base, y, train, test)
        prediction[test] = corrected(data, sets["open_data"], extra, base, y, train, test, 900, SMALL, seeds=3)
        own[test] = extra.loc[test, "own_n"].to_numpy() > 0
    report("scratch", prediction - y, own)
    save("scratch", pd.DataFrame({"scratch": prediction}))


def splits(scheme, data, prefix=""):
    """(train, test, out-of-fold GAM prediction) for each part of a scheme."""
    files = prefix + scheme
    if scheme.startswith("fwd"):
        cutoff, half = int(scheme[3:]), (data["id"].to_numpy(dtype="int64") * 7919) % 2 + 1
        year = data["t"].to_numpy() // 1
        base = np.where(half == 1, gam(files, 1), gam(files, 2))
        test = np.flatnonzero(year == cutoff)
        base[test] = gam(files, 0)[test]
        yield np.flatnonzero(year < cutoff), test, base
        return
    fold = data["fold"] if scheme == "paper1" else pd.read_csv(DIR / "folds.csv")[f"fold_{scheme}"]
    fold = fold.to_numpy()
    for i in FOLDS:
        base = np.full(len(data), np.nan)
        base[fold == i] = gam(files, i)[fold == i]
        for j in FOLDS:
            if j != i:  # the GAM that saw neither fold i nor fold j
                base[fold == j] = gam(files, "".join(map(str, sorted((i, j)))))[fold == j]
        yield np.flatnonzero(fold != i), np.flatnonzero(fold == i), base


def delta(data, y, sets, scheme="paper1", prefix=""):
    forward = scheme.startswith("fwd")
    parts = []
    for train, test, base in splits(scheme, data, prefix):
        base = base + np.median((y - base)[train])   # the GAM predicts means, the loss is about medians
        extra = comparables(data, base, y, train, test, earlier_only=forward)
        own = extra.columns[extra.columns.str.startswith("own_")]
        near = extra.columns.difference(own).difference(["base"])
        models = {
            "delta_nearby": ([], extra[NEARBY], 750, SMALL),
            "delta_gam_variables": (GAM_VARIABLES, extra[["base"]], 2600, BOOST),
            "delta_open_data": (sets["open_data"], extra[["base"]], 2300, BOOST),
            "delta_everything": (sets["open_data"], extra[[*near, *own, "base"]], 1300, BOOST)}
        out = pd.DataFrame({"gam": base[test]}, index=test)
        for name, (columns, e, rounds, params) in models.items():
            out[name] = corrected(data, columns, e, base, y, train, test, rounds, params)
        if scheme != "paper1":
            stock = set(sets["stock"]) - set(sets["registers"])
            columns = sets | dict(open_data_without_stock=[c for c in sets["open_data"] if c not in stock])
            for name, (share, rounds) in (INFORMATION | dict(open_data_without_stock=(0.25, 2700))).items():
                x = data[columns[name]]
                model = boost(x.iloc[train], y[train], rounds, BOOST | dict(feature_fraction=share))
                out[f"boosted_{name}"] = model.predict(x.iloc[test])
        out["own"] = extra.loc[test, "own_n"] > 0
        parts.append(out)
    out = pd.concat(parts).sort_index()
    own, out = out.pop("own").to_numpy(), out
    truth = y[out.index]
    for name in out:
        report(name, out[name].to_numpy() - truth, own if own.any() else None)
    for name in ("open_data", "everything"):         # open_data uses no other sale
        for limit in (0.05, 0.10, 0.15, 0.20):
            report(f"{name}, at most {limit:.0%}", limited(out["gam"], out[f"delta_{name}"], limit) - truth)
    save(f"delta_{prefix}{scheme}", out)


if __name__ == "__main__":
    task = sys.argv[1]
    inputs = load()
    base_gam = "extended_" if sys.argv[-1] == "extended" else ""
    if task == "hard":
        delta(*inputs, scheme=sys.argv[2], prefix=base_gam)
    elif task == "delta":
        delta(*inputs, prefix=base_gam)
    else:
        {"information": information, "scratch": scratch}[task](*inputs)
