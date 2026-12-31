"""How much do the values change when a model is estimated on other sales?

    python stability.py

Each model is trained twice, on two halves of the houses with no house in common, and
values the same third group of sales (fold_stability = 3). The GAMs must be fitted first:

    for f in 23 13; do
      Rscript gam_folds.R stability $f 1; Rscript gam_folds.R stability $f 1 extended
    done

Leaving out 23 trains on half 1, and leaving out 13 on half 2. Writes stability.csv.
"""
import numpy as np
import pandas as pd

import explainable
from models import BOOST, boost
from run_experiments import INFORMATION, load
from settings import DIR

HALF = {1: "23", 2: "13"}


def gam(name, half):
    return pd.read_csv(DIR / "gam" / f"{name}_{HALF[half]}.csv").sort_values("row").iloc[:, -1].to_numpy()


def main():
    data, y, sets = load()
    fold = pd.read_csv(DIR / "folds.csv")["fold_stability"].to_numpy()
    values = {}
    for half in HALF:
        train = np.flatnonzero(fold == half)
        values["GAM", half] = gam("stability", half)
        values["Extended GAM", half] = gam("extended_stability", half)
        # fewer trees than in explainable.py, since there are fewer sales
        values["Pairs model", half] = explainable.predict(
            explainable.fit(data.iloc[train], y[train], rounds=7000), data)
        values["Transparent average", half] = (values["Extended GAM", half] + values["Pairs model", half]) / 2
        for name in ("gam_variables", "open_data"):
            share, rounds = INFORMATION[name]
            x = data[sets[name]]
            values[f"Boosted, {name}", half] = boost(x.iloc[train], y[train], int(0.6 * rounds),
                                                     BOOST | dict(feature_fraction=share)).predict(x)
    test, rows = fold == 3, []
    for name in dict.fromkeys(name for name, _ in values):
        a, b, price = values[name, 1][test], values[name, 2][test], y[test]
        change = np.exp(np.abs(a - b)) - 1
        hit = [np.mean(np.abs(np.exp(v - price) - 1) <= 0.2) for v in (a, b, (a + b) / 2)]
        rows.append(dict(model=name, median_change=np.median(change), over_10=np.mean(change > 0.1),
                         over_20=np.mean(change > 0.2), variance=np.mean((a - b) ** 2) / 2,
                         MSE=np.mean((a - price) ** 2 + (b - price) ** 2) / 2,
                         PM20=(hit[0] + hit[1]) / 2, PM20_mean_of_two=hit[2]))
    table = pd.DataFrame(rows)
    table.to_csv(DIR / "stability.csv", index=False)
    print(table.round(3).to_string(index=False))


if __name__ == "__main__":
    main()
