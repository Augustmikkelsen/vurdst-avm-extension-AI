"""Variables for the house models: registers, surrounding housing stock and open map data.

    python features.py          property sales, features.parquet
    python features.py --lots   vacant lots, lot_features.parquet

One row per sale, in the order of property_sales.csv or lot_sales.csv. Missing distances are kept as missing, since boosted trees can
use the fact that something is far away.
"""
import sys

import numpy as np
import pandas as pd
import pyarrow.parquet as pq
import rasterio
import shapely
from pyproj import Transformer
from scipy.ndimage import uniform_filter
from scipy.spatial import cKDTree

from settings import DIR, THREADS

TO_UTM = Transformer.from_crs("EPSG:4326", "EPSG:25832", always_xy=True)
MARGIN = 20000        # metres of map data kept around the sales
MAX_DISTANCE = 50000
CATEGORIES = ["house_type", "roof_type", "heating_type", "wall_type", "municipality", "province",
              "region", "municipality_type", "zone", "zoning_use_category"]
ZONING = ["1100", "1110", "1120", "1130", "1160", "2120", "3100", "3110", "4130", "4135",
          "5115", "7100", "7131", "7133"]
GAM_VARIABLES = [
    "municipality_type", "house_type", "living_space", "number_of_bathrooms", "lot_size", "year_built",
    "year_rebuilt", "roof_type", "heating_type", "wall_type", "coordinate_east", "coordinate_north",
    "coast_distance", "lake_distance", "stream_distance", "road_distance", "highway_distance",
    "train_station_distance", "railway_distance", "windturbine_distance", "ocean_view", "lake_view",
    "forest_size", "t"]


# ------------------------------------------------------------------------------
# Registers
# ------------------------------------------------------------------------------

def register_features(sales):
    out = sales.copy()
    date = pd.to_datetime(out["sales_date"])
    days = np.where(date.dt.is_leap_year, 366, 365)
    out["t"] = date.dt.year + (date.dt.dayofyear - 1) / days
    out["month"] = date.dt.month
    out["age"] = out["t"] - out["year_built"]
    out["floor_area_ratio"] = out["living_space"] / out["lot_size"]
    out["space_per_room"] = out["living_space"] / out["number_of_rooms"]
    # rotated axes let trees cut diagonally across the map
    out["northeast"] = (out["coordinate_east"] + out["coordinate_north"]) / np.sqrt(2)
    out["southeast"] = (out["coordinate_east"] - out["coordinate_north"]) / np.sqrt(2)
    codes = out["zoning_use_categories"].fillna("").str.split("|")
    for code in ZONING:
        out[f"zoning_{code}"] = codes.apply(lambda c: code in c).astype("int8")
    out["zoning_n"] = codes.apply(len)
    for c in CATEGORIES:
        out[c] = out[c].astype("category")
    return out.drop(columns=["type", "zoning_use_categories"])


# ------------------------------------------------------------------------------
# Housing stock around the house, leaving the house itself out
# ------------------------------------------------------------------------------

def stock_features(sales, stock):
    xy = sales[["coordinate_east", "coordinate_north"]].to_numpy()
    tree = cKDTree(stock[["coordinate_east", "coordinate_north"]].to_numpy())
    values = stock[["living_space", "lot_size", "year_built", "number_of_bathrooms",
                    "number_of_rooms", "number_of_floors"]].astype(float)
    values["semi"] = (stock["house_type"] != "Detached").astype(float)
    values["brick"] = (stock["wall_type"] == "Brick").astype(float)
    values["district_heating"] = (stock["heating_type"] == "District heating").astype(float)
    values["thatch"] = stock["roof_type"].str.contains("hatch", na=False).astype(float)

    distance, index = tree.query(xy, k=101, workers=THREADS)
    other = stock["id"].to_numpy()[index] != sales["id"].to_numpy()[:, None]
    out = {}
    for k in (15, 100):
        weight = other[:, : k + 1].astype(float)
        total = weight.sum(1)
        for name in values:
            v = values[name].to_numpy()[index[:, : k + 1]]
            mean = (v * weight).sum(1) / total
            out[f"stock_{name}_{k}"] = mean
            if name in ("living_space", "lot_size", "year_built"):
                variance = (v ** 2 * weight).sum(1) / total - mean ** 2
                out[f"stock_{name}_sd{k}"] = np.sqrt(np.maximum(variance, 0))
        out[f"stock_distance_{k}"] = distance[:, k]
    for radius in (200, 500, 1000, 3000):
        out[f"stock_n_{radius}m"] = tree.query_ball_point(xy, radius, return_length=True, workers=THREADS)
    for name in ("living_space", "lot_size", "year_built"):
        out[f"relative_{name}"] = sales[name].to_numpy() - out[f"stock_{name}_15"]
    return pd.DataFrame(out, index=sales.index).astype("float32")


# ------------------------------------------------------------------------------
# Open map data
# ------------------------------------------------------------------------------

class MapFeatures:
    """Distances to, and counts of, map objects around the sales."""

    def __init__(self, sales):
        self.sales = sales
        self.xy = sales[["coordinate_east", "coordinate_north"]].to_numpy(dtype=float)
        self.low, self.high = self.xy.min(0) - MARGIN, self.xy.max(0) + MARGIN
        self.out = {}

    def distance(self, name, points, k=1):
        d, _ = cKDTree(points).query(self.xy, k=k, workers=THREADS)
        self.out[f"d_{name}"] = np.minimum(d if k == 1 else d[:, -1], MAX_DISTANCE)

    def count(self, name, points, radii):
        tree = cKDTree(points)
        for r in radii:
            self.out[f"n_{name}_{r}"] = tree.query_ball_point(self.xy, r, return_length=True, workers=THREADS)

    def inside(self, points):
        return ((points > self.low) & (points < self.high)).all(1)

    @staticmethod
    def read(layer, columns):
        table = pq.read_table(DIR / "open_data" / f"{layer}.parquet", columns=columns + ["bbox"]).flatten()
        data = table.to_pandas()
        x, y = TO_UTM.transform(((data["bbox.xmin"] + data["bbox.xmax"]) / 2).to_numpy(),
                                ((data["bbox.ymin"] + data["bbox.ymax"]) / 2).to_numpy())
        return data, np.c_[x, y]

    def outline(self, geometry, chosen, step=40):
        """Points along the chosen lines and polygon outlines, at most `step` metres apart."""
        parts, rows = [], np.flatnonzero(chosen)
        for start in range(0, len(rows), 200000):
            shapes = shapely.from_wkb(np.array(geometry.take(rows[start:start + 200000]).to_pylist(), dtype=object))
            lonlat, shape_id = shapely.get_coordinates(shapes, return_index=True)
            x, y = (np.asarray(c) for c in TO_UTM.transform(lonlat[:, 0], lonlat[:, 1]))
            parts.append(np.c_[x, y])
            dx, dy = np.diff(x), np.diff(y)
            length = np.hypot(dx, dy)
            joined = (shape_id[1:] == shape_id[:-1]) & (length < 20000)
            extra = np.where(joined, (length // step).astype(int), 0)
            long = np.flatnonzero(extra)
            if len(long):
                segment = np.repeat(long, extra[long])
                share = np.concatenate([np.arange(1, n + 1) / (n + 1) for n in extra[long]])
                parts.append(np.c_[x[segment] + share * dx[segment], y[segment] + share * dy[segment]])
        points = np.concatenate(parts)
        return points[self.inside(points)]

    def places(self):
        data, xy = self.read("place", ["confidence", "basic_category"])
        good = (data["confidence"] > 0.5).to_numpy()
        category, xy = data["basic_category"].fillna("")[good], xy[good]
        groups = {
            "food": category.isin(["food_and_beverage_store", "grocery_store", "supermarket"]),
            "restaurant": category.isin(["restaurant", "casual_eatery", "cafe", "bar"]),
            "school": category.str.contains("school"),
            "health": category.str.contains("clinic|doctor|hospital"),
            "fashion": category.eq("fashion_and_apparel_store"),
            "gym": category.str.contains("gym|fitness"),
            "cafe": category.eq("cafe"),
            "office": category.isin(["corporate_or_business_office", "professional_service",
                                     "design_service", "financial_service"]),
            "petrol": category.eq("gas_station"),
            "farm": category.eq("farm"),
            "manufacturer": category.isin(["manufacturer", "b2b_service"])}
        for name, chosen in groups.items():
            self.distance(name, xy[chosen.to_numpy()])
            self.count(name, xy[chosen.to_numpy()], (1000,))
        self.distance("food_5th", xy[groups["food"].to_numpy()], k=5)
        self.distance("restaurant_20th", xy[groups["restaurant"].to_numpy()], k=20)
        self.count("place", xy, (500, 2000, 5000))

    def infrastructure(self):
        data, xy = self.read("infrastructure", ["class"])
        kind = data["class"]
        for name, classes in {"bus_stop": ["bus_stop"], "power_line": ["power_tower", "power_line"],
                              "traffic_signal": ["traffic_signals"], "pier": ["pier"],
                              "substation": ["substation"]}.items():
            self.distance(name, xy[kind.isin(classes).to_numpy()])
        for name, radius in (("bus_stop", 500), ("street_lamp", 200), ("hedge", 100), ("parking", 300)):
            self.count(name, xy[kind.eq(name).to_numpy()], (radius,))

    def buildings(self):
        data, xy = self.read("building", ["class", "subtype", "height"])
        geometry = pq.read_table(DIR / "open_data" / "building.parquet", columns=["geometry"])["geometry"]
        degrees = np.concatenate([
            shapely.area(shapely.from_wkb(np.array(geometry.slice(s, 400000).to_pylist(), dtype=object)))
            for s in range(0, len(geometry), 400000)])
        area = degrees * 111320 * 110574 * np.cos(np.radians(data["bbox.ymin"].to_numpy()))
        keep = self.inside(xy)
        data, xy, area = data[keep], xy[keep], area[keep]
        out, space = self.out, self.sales["living_space"].to_numpy()
        lot = self.sales["lot_size"].to_numpy()

        tree = cKDTree(xy)
        distance, index = tree.query(self.xy, k=40, workers=THREADS)
        near = area[index]
        # the house is taken to be the nearest building of more than 50 m2
        house = np.where(near > 50, distance, np.inf).argmin(1)
        rows = np.arange(len(self.xy))
        out["footprint"], out["footprint_distance"] = near[rows, house], distance[rows, house]
        out["footprint_height"] = data["height"].to_numpy()[index[rows, house]]
        out["footprint_ratio"] = near[rows, house] / space
        on_lot = distance <= np.sqrt(lot / np.pi)[:, None]
        out["lot_buildings"], out["lot_built_area"] = on_lot.sum(1), (near * on_lot).sum(1)
        out["lot_coverage"] = out["lot_built_area"] / lot
        out["lot_small_buildings"] = ((near <= 50) * near * on_lot).sum(1)
        out["built_area_100"] = (near * (distance < 100)).sum(1)
        self.count("building", xy, (100, 300, 1000))
        for size in (250, 1000):
            cell = np.floor((xy - self.low) / size).astype(int)
            grid = np.zeros(cell.max(0) + 3)
            np.add.at(grid, (cell[:, 0], cell[:, 1]), area)
            at = np.floor((self.xy - self.low) / size).astype(int)
            out[f"built_density_{size}"] = sum(
                grid[at[:, 0] + i, at[:, 1] + j] for i in (-1, 0, 1) for j in (-1, 0, 1)) / (9 * size ** 2)
        kind, use = data["class"].fillna(""), data["subtype"].fillna("")
        groups = {"apartments": kind.eq("apartments"), "industry": use.eq("industrial"),
                  "slurry_tank": kind.eq("slurry_tank"), "allotment_house": kind.eq("allotment_house"),
                  "church": kind.eq("church"), "terrace": kind.eq("terrace"),
                  "school_building": kind.eq("school"), "large_building": pd.Series(area > 2000)}
        for name, chosen in groups.items():
            self.distance(name, xy[chosen.to_numpy()])
            self.count(name, xy[chosen.to_numpy()], (500,))

    def lines_and_areas(self):
        layers = {
            "segment": {
                "motorway": ("class", ["motorway", "trunk"]), "primary_road": ("class", ["primary"]),
                "secondary_road": ("class", ["secondary"]), "tertiary_road": ("class", ["tertiary"]),
                "residential_road": ("class", ["residential", "living_street", "unclassified"]),
                "rail": ("class", ["standard_gauge", "narrow_gauge", "light_rail"]),
                "metro": ("class", ["subway", "light_rail", "tram"]),
                "path": ("class", ["path", "track", "bridleway"])},
            "water": {
                "sea": ("class", ["ocean", "sea"]), "lake": ("class", ["lake", "lagoon"]),
                "pond": ("class", ["pond", "water"]), "river": ("class", ["river"]),
                "stream": ("class", ["stream"]), "swimming_pool": ("class", ["swimming_pool"])},
            "land_use": {
                "park": ("subtype", ["park"]), "golf": ("subtype", ["golf"]),
                "industrial_area": ("class", ["industrial", "works"]),
                "farmland": ("class", ["farmland", "meadow"]), "farmyard": ("class", ["farmyard"]),
                "retail_area": ("class", ["retail", "commercial"]), "cemetery": ("subtype", ["cemetery"]),
                "marina": ("class", ["marina"]), "school_ground": ("subtype", ["education"]),
                "pitch": ("class", ["pitch"]), "protected_area": ("subtype", ["protected"]),
                "playground": ("class", ["playground"]), "allotments": ("class", ["allotments"])}}
        counted = {"residential_road": 300, "path": 300, "primary_road": 300,
                   "park": 500, "farmland": 500, "industrial_area": 500}
        for layer, groups in layers.items():
            table = pq.read_table(DIR / "open_data" / f"{layer}.parquet", columns=["class", "subtype", "geometry"])
            for name, (column, values) in groups.items():
                chosen = table[column].to_pandas().isin(values).to_numpy()
                points = self.outline(table["geometry"], chosen)
                self.distance(name, points)
                if name in counted:
                    self.count(f"{name}_points", points, (counted[name],))

    def elevation(self):
        lon, lat = (np.asarray(c) for c in TO_UTM.transform(self.xy[:, 0], self.xy[:, 1], direction="INVERSE"))
        names = ("elevation", "above_150m", "above_500m", "roughness", "slope", "south_slope")
        out = {n: np.full(len(lon), np.nan) for n in names}
        for file in sorted((DIR / "open_data" / "elevation").glob("*.tif")):
            with rasterio.open(file) as source:
                column, row = (np.floor(v).astype(int) for v in ~source.transform * (lon, lat))
                here = (column >= 0) & (column < source.width) & (row >= 0) & (row < source.height)
                if not here.any():
                    continue
                height = source.read(1).astype("float32")
            dy, dx = 30.9, 111320 * np.cos(np.radians(lat[here].mean())) / height.shape[1]

            def mean(values, radius):
                return uniform_filter(values, (2 * int(radius / dy) + 1, 2 * int(radius / dx) + 1))

            smooth, m150, m500 = mean(height, 45), mean(height, 150), mean(height, 500)
            spread = np.sqrt(np.maximum(mean(height * height, 150) - m150 ** 2, 0))
            gradient_y, gradient_x = np.gradient(smooth, dy, dx)
            grids = (smooth, smooth - m150, smooth - m500, spread, np.hypot(gradient_x, gradient_y), -gradient_y)
            for name, grid in zip(names, grids):
                out[name][here] = grid[row[here], column[here]]
        self.out.update(out)

    def all(self):
        self.places()
        self.infrastructure()
        self.buildings()
        self.lines_and_areas()
        self.elevation()
        return pd.DataFrame(self.out, index=self.sales.index).astype("float32")


def feature_sets(data):
    """Column names by source of information, each set containing the one before."""
    skip = {"id", "sales_date", "sales_price", "log_price", "fold"}
    columns = [c for c in data if c not in skip]
    stock = [c for c in columns if c.startswith(("stock_", "relative_"))]
    first_map = columns.index("d_food")
    maps = columns[first_map:]
    registers = [c for c in columns[:first_map] if c not in stock]
    return {"gam_variables": GAM_VARIABLES, "registers": registers, "stock": registers + stock,
            "open_data": registers + stock + maps}


def extended_gam_variables(data):
    """Extra variables of the extended GAM, transformed and cut at the 0.1% tails so that they suit smooths."""
    out = data[["stock_living_space_15", "stock_living_space_100", "stock_living_space_sd100",
                "stock_number_of_bathrooms_100", "stock_year_built_15", "stock_semi_100", "stock_brick_100",
                "number_of_rooms", "above_500m"]].copy()
    for c in ["stock_lot_size_15", "stock_lot_size_100", "stock_n_1000m", "stock_n_3000m", "n_place_5000",
              "d_restaurant_20th", "footprint", "lot_built_area", "d_sea", "d_primary_road", "d_large_building",
              "d_farmland"]:
        out[c] = np.log1p(data[c])
    for c in ["built_density_1000", "slope"]:
        out[c] = np.log(data[c] + 0.001)
    return out.clip(out.quantile(0.001), out.quantile(0.999), axis=1).round(6)


def build(kind, folds_file):
    raw = pd.read_csv(DIR / "raw.csv", low_memory=False)
    sales = raw[raw["type"] == kind].reset_index(drop=True)
    stock = raw[raw["type"] == "Property"].reset_index(drop=True)
    folds = pd.read_csv(DIR / folds_file, usecols=["id", "validation_set"])
    if not (folds["id"].to_numpy() == sales["id"].to_numpy()).all():
        raise ValueError(f"{folds_file} and raw.csv are not in the same order")
    data = register_features(sales)
    data["log_price"] = np.log(data["sales_price"])
    data["fold"] = folds["validation_set"].to_numpy()
    return pd.concat([data, stock_features(sales, stock), MapFeatures(sales).all()], axis=1)


def main():
    if "--lots" in sys.argv:
        build("Lot sale", "lot_sales.csv").to_parquet(DIR / "lot_features.parquet")
        return
    data = build("Property sale", "property_sales.csv")
    data.to_parquet(DIR / "features.parquet")
    extended_gam_variables(data).to_csv(DIR / "gam_variables.csv", index=False)
    print(data.shape, {k: len(v) for k, v in feature_sets(data).items()})


if __name__ == "__main__":
    main()
