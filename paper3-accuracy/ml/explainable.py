"""A model that can be explained exactly: every term has one variable or a pair.

    python explainable.py paper1            Paper 1's folds
    python explainable.py block5km          5 km squares held out
    python explainable.py fwd2023           next year's sales, earlier sales only

Trees with two levels of splits use at most two variables each, so the sum of the
trees splits exactly into curves and two-way tables. The variables and pairs are
chosen by hand, so that each term has a plain meaning. `contributions()` gives the
terms for single houses.
"""
import sys

import numpy as np
import pandas as pd

from models import BOOST, boost, measures
from settings import DIR

HOUSE = ["living_space", "lot_size", "number_of_rooms", "number_of_bathrooms", "number_of_floors", "year_built",
         "year_rebuilt", "house_type", "roof_type", "wall_type", "heating_type"]
SURROUNDINGS = ["stock_living_space_100", "stock_number_of_bathrooms_100", "stock_year_built_100", "stock_n_1000m",
                "relative_living_space", "relative_lot_size", "relative_year_built"]
PLACE = ["coast_distance", "lake_distance", "ocean_view", "lake_view", "forest_size", "train_station_distance",
         "highway_distance", "railway_distance", "road_distance", "windturbine_distance", "n_place_2000",
         "n_place_5000", "d_metro", "d_primary_road"]
COORDINATES = ["coordinate_east", "coordinate_north", "northeast", "southeast"]
VARIABLES = [*HOUSE, *SURROUNDINGS, *PLACE, *COORDINATES, "municipality", "t"]
PAIRS = {frozenset(p) for p in [
    *((v, w) for v in [*HOUSE, *SURROUNDINGS, *PLACE, "t"] for w in ("municipality", "n_place_5000")),
    *((v, "t") for v in ("living_space", "year_built", "lot_size", "number_of_bathrooms", "coast_distance",
                         "stock_living_space_100", "coordinate_east", "coordinate_north")),
    *((v, w) for v in COORDINATES for w in [*COORDINATES, "municipality"]),
    *((v, "living_space") for v in [*HOUSE, *SURROUNDINGS]),
    *((v, "year_built") for v in ("year_rebuilt", "roof_type", "wall_type", "heating_type", "house_type")),
    *((v, "coast_distance") for v in ("ocean_view", "living_space", "coordinate_east", "coordinate_north")),
] if p[0] != p[1]}
TWO_LEVELS = BOOST | dict(
    max_depth=2, num_leaves=4, learning_rate=0.3, feature_fraction=0.6,
    interaction_constraints=[[VARIABLES.index(v) for v in sorted(p)] for p in sorted(PAIRS, key=sorted)]
    + [[i] for i in range(len(VARIABLES))])
START, ROUNDS = 200, 12000


def fit(x, y, start=START, rounds=ROUNDS):
    """A short fit with squared loss for a good start, then the robust loss."""
    first = boost(x[VARIABLES], y, start, TWO_LEVELS | dict(objective="regression"))
    return [first, boost(x[VARIABLES], y, rounds, TWO_LEVELS, start=first.predict(x[VARIABLES]))]


def predict(models, x):
    return sum(m.predict(x[VARIABLES]) for m in models)


def predict_smooth(models, x, steps=(-8, -5, -2.5, 0, 2.5, 5, 8)):
    """The mean value over nearby living spaces (m2). It removes the jumps in that curve and still splits exactly."""
    values = [predict(models, x.assign(living_space=x["living_space"] + s,
                                       relative_living_space=x["relative_living_space"] + s)) for s in steps]
    return np.mean(values, 0)


def _leaves(node, used=()):
    if "split_index" not in node:
        yield node.get("leaf_index", 0), node["leaf_value"], node.get("leaf_count", 1), used
        return
    for side in ("left_child", "right_child"):
        yield from _leaves(node[side], (*used, (VARIABLES[node["split_feature"]], side)))


def contributions(models, x):
    """One column per term, plus `average`. The columns add up to predict().

    Within each tree, the mean is moved to `average` and the mean on each side of the first
    split to that split's variable. Only what is left belongs to the pair.
    """
    terms = {"average": np.zeros(len(x))}
    for model in models:
        leaves = model.predict(x[VARIABLES], pred_leaf=True).reshape(len(x), -1)
        for k, tree in enumerate(model.dump_model()["tree_info"]):
            table = pd.DataFrame(list(_leaves(tree["tree_structure"])), columns=["leaf", "value", "n", "used"])
            total = np.average(table["value"], weights=table["n"])
            terms["average"] += total
            for _, part in table.groupby(table["used"].map(lambda u: u[:1])):
                side = np.average(part["value"], weights=part["n"])
                for leaf, value, used in zip(part["leaf"], part["value"], part["used"]):
                    here = leaves[:, k] == leaf
                    if not used:
                        continue
                    first, pair = used[0][0], " x ".join(sorted({v for v, _ in used}))
                    for name, amount in ((first, side - total), (pair, value - side)):
                        terms.setdefault(name, np.zeros(len(x)))
                        terms[name] += amount * here
    return pd.DataFrame(terms, index=x.index)


def splits(scheme, data):
    if scheme.startswith("fwd"):
        year = data["t"].to_numpy() // 1
        yield np.flatnonzero(year < int(scheme[3:])), np.flatnonzero(year == int(scheme[3:]))
        return
    fold = data["fold"] if scheme == "paper1" else pd.read_csv(DIR / "folds.csv")[f"fold_{scheme}"]
    for i in np.unique(fold):
        yield np.flatnonzero(fold != i), np.flatnonzero(fold == i)


def main(scheme):
    data = pd.read_parquet(DIR / "features.parquet")
    y, parts = data["log_price"].to_numpy(), []
    for train, test in splits(scheme, data):
        parts.append(pd.Series(predict(fit(data.iloc[train], y[train]), data.iloc[test]), index=test))
    out = pd.concat(parts).sort_index()
    m = measures(out - y[out.index])
    print(f"{scheme}: n={m['n']} LMAPE={m['LMAPE']:.4f} PM20={100 * m['PM20']:.2f}")
    (DIR / "predictions").mkdir(exist_ok=True)
    pd.DataFrame({"row": out.index + 1, "explainable": out.to_numpy()}).to_csv(
        DIR / "predictions" / f"explainable_{scheme}.csv.gz", index=False)


if __name__ == "__main__":
    main(sys.argv[1])
