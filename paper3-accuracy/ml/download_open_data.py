"""Download open map data for Denmark (Overture Maps, Copernicus elevation).

    python download_open_data.py

Only whole tiles and a bounding box around Denmark are requested, so no
information about individual properties leaves the machine.
"""
import os
import urllib.request

import pyarrow.compute as pc
import pyarrow.dataset as ds
import pyarrow.fs as fs
import pyarrow.parquet as pq

from settings import DIR

RELEASE = "2026-12-16.0"
WEST, EAST, SOUTH, NORTH = 8.0, 15.3, 54.5, 57.85
LAYERS = {
    "building": ("buildings", ["class", "subtype", "height", "bbox", "geometry"]),
    "place": ("places", ["confidence", "basic_category", "bbox"]),
    "infrastructure": ("base", ["class", "subtype", "bbox"]),
    "segment": ("transportation", ["class", "subtype", "bbox", "geometry"]),
    "land_use": ("base", ["class", "subtype", "bbox", "geometry"]),
    "water": ("base", ["class", "subtype", "bbox", "geometry"]),
}
ELEVATION_URL = "https://copernicus-dem-30m.s3.amazonaws.com/{0}/{0}.tif"


def download_overture(layer, theme, columns, target):
    s3 = fs.S3FileSystem(
        anonymous=True, region="us-west-2",
        proxy_options=os.environ.get("HTTPS_PROXY"),
        tls_ca_file_path=os.environ.get("SSL_CERT_FILE"))
    data = ds.dataset(f"overturemaps-us-west-2/release/{RELEASE}/theme={theme}/type={layer}/",
                      filesystem=s3, format="parquet")
    inside = ((pc.field("bbox", "xmin") > WEST) & (pc.field("bbox", "xmax") < EAST)
              & (pc.field("bbox", "ymin") > SOUTH) & (pc.field("bbox", "ymax") < NORTH))
    table = data.to_table(columns=columns, filter=inside)
    pq.write_table(table, target)
    print(layer, table.num_rows)


def download_elevation(folder):
    folder.mkdir(exist_ok=True)
    for lat in range(54, 58):
        for lon in (8, 9, 10, 11, 12, 14, 15):
            name = f"Copernicus_DSM_COG_10_N{lat}_00_E{lon:03d}_00_DEM"
            target = folder / f"{name}.tif"
            if target.exists():
                continue
            try:
                urllib.request.urlretrieve(ELEVATION_URL.format(name), target)
            except urllib.error.HTTPError as error:
                if error.code not in (403, 404):  # tiles that are all sea do not exist
                    raise


if __name__ == "__main__":
    folder = DIR / "open_data"
    folder.mkdir(parents=True, exist_ok=True)
    for layer, (theme, columns) in LAYERS.items():
        target = folder / f"{layer}.parquet"
        if not target.exists():
            download_overture(layer, theme, columns, target)
    download_elevation(folder / "elevation")
