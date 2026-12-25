"""Vacant lots: how far boosted trees get with and without house prices.

    python lots.py

Needs lot_features.parquet (features.py --lots) and lot_folds.csv, which holds the
folds of Paper 2 (group_folds() in R/matched_experiment.R with five folds and seed
2026) in the columns random, development and municipality.
"""
import numpy as np
import pandas as pd
from scipy.spatial import cKDTree

from features import feature_sets
from models import BOOST, boost, measures
from settings import DIR

LOT_BOOST = BOOST | dict(alpha=0.25, learning_rate=0.05, num_leaves=15, min_data_in_leaf=20, feature_fraction=0.3)
ROUNDS, SEEDS = 1500, 3
LOT_VARIABLES = [
    "coordinate_east", "coordinate_north", "t", "lot_size", "maximum_coverage_percentage", "subdivision_size",
    "municipality_type", "zone", "coast_distance", "lake_distance", "ocean_view", "lake_view", "forest_size",
    "train_station_distance", "highway_distance", "road_distance", "railway_distance", "windturbine_distance",
    "stream_distance"]
# describe a building, so they are unknown for a vacant lot
BUILDING = ["house_type", "living_space", "number_of_rooms", "number_of_floors", "number_of_bathrooms",
            "year_built", "year_rebuilt", "roof_type", "heating_type", "wall_type", "age", "floor_area_ratio",
            "space_per_room", "relative_living_space", "relative_year_built", "footprint", "footprint_distance",
            "footprint_height", "footprint_ratio", "lot_buildings", "lot_built_area", "lot_coverage",
            "lot_small_buildings", "built_area_100"]
# Paper 1's reference property
STANDARD_HOUSE = dict(living_space=140, number_of_rooms=5, number_of_floors=1, number_of_bathrooms=1,
                      year_built=1970, year_rebuilt=1970, house_type="Detached", roof_type="Fiber cement",
                      wall_type="Brick", heating_type="District heating", lot_size=800)


def house_prices(houses, lots, columns):
    """Price of a standard house on each lot, and house prices per m2 around it."""
    derived = {"age", "floor_area_ratio", "space_per_room", "relative_living_space", "relative_year_built"}
    on_site = set(BUILDING) - set(STANDARD_HOUSE) - derived
    used = [c for c in columns if c not in derived | on_site]
    model = boost(houses[used], houses["log_price"], ROUNDS, BOOST | dict(feature_fraction=0.3))
    standard = lots.copy()
    for name, value in STANDARD_HOUSE.items():
        if isinstance(value, str):
            standard[name] = pd.Categorical([value] * len(lots), categories=houses[name].cat.categories)
        else:
            standard[name] = float(value)
    at_sale = model.predict(standard[used])
    standard["t"] = 2023.9
    today = model.predict(standard[used])

    xy = ["coordinate_east", "coordinate_north"]
    distance, index = cKDTree(houses[xy].to_numpy()).query(lots[xy].to_numpy(), k=40)
    per_m2 = (houses["log_price"] - np.log(houses["living_space"])).to_numpy()[index]
    years = np.abs(houses["t"].to_numpy()[index] - lots["t"].to_numpy()[:, None])
    weight = np.exp(-distance / 800 - years / 2) + 1e-9
    return pd.DataFrame({"standard_house": at_sale, "standard_house_today": today,
                         "price_per_m2": (weight * per_m2).sum(1) / weight.sum(1),
                         "house_distance": distance[:, 10]}, index=lots.index)


def main():
    houses = pd.read_parquet(DIR / "features.parquet")
    lots = pd.read_parquet(DIR / "lot_features.parquet")
    folds = pd.read_csv(DIR / "lot_folds.csv")
    for c in lots.select_dtypes("category"):
        lots[c] = lots[c].astype(houses[c].dtype)
    everything = feature_sets(houses)["open_data"]
    site = [c for c in everything if c not in BUILDING]
    y, signal = lots["log_price"].to_numpy(), house_prices(houses, lots, everything)
    inputs = {"lot_variables": lots[LOT_VARIABLES],
              "with_house_prices": pd.concat([lots[LOT_VARIABLES], signal], axis=1),
              "with_open_data": pd.concat([lots[site], signal], axis=1),
              "open_data_no_house_prices": lots[site]}
    out = pd.DataFrame(index=lots.index)
    for design in ("random", "development", "municipality"):
        fold = folds[design].to_numpy()
        for name, x in inputs.items():
            prediction = np.zeros(len(lots))
            for i in np.unique(fold):
                train, test = np.flatnonzero(fold != i), np.flatnonzero(fold == i)
                prediction[test] = np.mean([
                    boost(x.iloc[train], y[train], ROUNDS, LOT_BOOST, seed=s).predict(x.iloc[test])
                    for s in range(SEEDS)], 0)
            out[f"{design}_{name}"] = prediction
            m = measures(prediction - y)
            print(f"{design:14s}{name:28s}LMAPE={m['LMAPE']:.4f} PM20={100 * m['PM20']:.1f}", flush=True)
    out.insert(0, "row", out.index + 1)
    out.to_csv(DIR / "predictions" / "lots.csv.gz", index=False)


if __name__ == "__main__":
    main()
