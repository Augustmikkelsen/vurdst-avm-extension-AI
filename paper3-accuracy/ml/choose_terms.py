"""The explainable model with its variables and pairs chosen automatically.

    python choose_terms.py [scheme] [rounds]        default: paper1 12000

The schemes are those of explainable.py: paper1, block5km or fwdYYYY.

The terms of explainable.py were chosen by hand after looking at results for the first
fold. Here they are chosen again for every test fold from its training folds alone, so
the accuracy is not helped by the choice. The size is the same: 38 variables, 109 pairs.

1. Trees with at most two variables see all open data. Variables are ranked by the gain
   of their splits. One that is nearly the same as a better one (rank correlation of
   0.9 or more) is skipped, except the municipality.
2. Trees on the chosen variables alone rank the pairs.
3. The model is fitted with these pairs, like explainable.py.

Writes chosen_terms_<scheme>.json and predictions/chosen_terms_<scheme>.csv.gz.
"""
import json
import sys

import numpy as np
import pandas as pd

from explainable import TWO_LEVELS, splits
from models import BOOST, boost, measures
from run_experiments import load
from settings import DIR

N_VARIABLES, N_PAIRS, CANDIDATES = 38, 109, 120
RANKING = BOOST | dict(objective="regression", max_depth=2, num_leaves=4, learning_rate=0.1)


def gains(model):
    """Total gain of each variable, and of each pair in the second level of splits."""
    trees = model.trees_to_dataframe()
    trees = trees[trees["split_feature"].notna()]
    variables = trees.groupby("split_feature")["split_gain"].sum().sort_values(ascending=False)
    first = trees[trees["node_depth"] == 1].set_index("tree_index")["split_feature"]
    second = trees[trees["node_depth"] == 2]
    pairs = pd.Series(second["split_gain"].to_numpy(),
                      index=[tuple(sorted(p)) for p in zip(first.reindex(second["tree_index"]), second["split_feature"])])
    pairs = pairs[[a != b for a, b in pairs.index]]
    return variables, pairs.groupby(level=list(range(pairs.index.nlevels))).sum().sort_values(ascending=False)


def choose(data, columns, y, train):
    x = data.iloc[train][columns]
    ranked = gains(boost(x, y[train], 1500, RANKING | dict(feature_fraction=0.3)))[0].index[:CANDIDATES]
    codes = x[ranked].head(40000).apply(lambda v: v.cat.codes if isinstance(v.dtype, pd.CategoricalDtype) else v)
    alike = codes.astype(float).corr("spearman").abs()
    chosen = []
    for v in ranked:
        if len(chosen) == N_VARIABLES:
            break
        if v == "municipality" or all(alike.loc[v, w] < 0.9 or w == "municipality" for w in chosen):
            chosen.append(v)
    if "t" not in chosen:
        chosen[-1] = "t"
    pairs = gains(boost(x[chosen], y[train], 3000, RANKING | dict(feature_fraction=0.6)))[1].index[:N_PAIRS]
    return chosen, [list(p) for p in pairs]


def main(scheme, rounds):
    data, y, sets = load()
    prediction, terms = np.full(len(data), np.nan), {}
    for i, (train, test) in enumerate(splits(scheme, data), 1):
        train = np.random.default_rng(i).permutation(train)
        variables, pairs = choose(data, sets["open_data"], y, train)
        params = TWO_LEVELS | dict(interaction_constraints=[[variables.index(v) for v in p] for p in pairs]
                                   + [[k] for k in range(len(variables))])
        x = data.iloc[train][variables]
        start = boost(x, y[train], 200, params | dict(objective="regression"))
        model = boost(x, y[train], rounds, params, start=start.predict(x))
        held = data.iloc[test][variables]
        prediction[test] = start.predict(held) + model.predict(held)
        terms[i] = dict(variables=variables, pairs=pairs)
        print(i, measures(prediction[test] - y[test]), flush=True)
    (DIR / f"chosen_terms_{scheme}.json").write_text(json.dumps(terms, indent=1))
    (DIR / "predictions").mkdir(exist_ok=True)
    out = pd.DataFrame({"row": np.arange(1, len(data) + 1), "chosen_terms": prediction}).dropna()
    out.to_csv(DIR / "predictions" / f"chosen_terms_{scheme}.csv.gz", index=False)


if __name__ == "__main__":
    main(sys.argv[1] if len(sys.argv) > 1 else "paper1", int(sys.argv[2]) if len(sys.argv) > 2 else 12000)
