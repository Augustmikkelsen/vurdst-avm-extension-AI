"""Paths and shared settings."""
import os
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DIR = Path(os.environ.get("AVM_ML_DIR", ROOT / "output" / "paper3" / "ml"))
THREADS = int(os.environ.get("AVM_ML_THREADS", "4"))
