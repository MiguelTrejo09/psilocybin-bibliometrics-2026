#!/usr/bin/env python3
"""Tri-database deduplication pipeline (WoS > Scopus > PubMed).

Run this script first, before 03_integrate_references_bibtex.py and
02_bibliometrix_replication.R.

Inputs (raw exports, not redistributed for licensing reasons) are read by
default from ./raw/bibliom/:
  savedrecs (1), savedrecs (2) text.txt   WoS RIS export (combined)
  scopus.csv                              Scopus CSV full export
  pubmed.csv                              PubMed CSV summary export
Output: data/corpus_unique_tridatabase.csv (consumed by
02_bibliometrix_replication.R as the already-deduplicated corpus).
Retracted articles are excluded and must be listed in RETRACTED.
"""
import argparse
import re
import unicodedata
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
RAW_DIR = ROOT / "raw" / "bibliom"
DATA_DIR = ROOT / "data"

DEFAULT_WOS = [RAW_DIR / "savedrecs (1), savedrecs (2) text.txt"]
DEFAULT_SCOPUS = RAW_DIR / "scopus.csv"
DEFAULT_PUBMED = RAW_DIR / "pubmed.csv"
DEFAULT_OUT = DATA_DIR / "corpus_unique_tridatabase.csv"

RETRACTED = {"10.1177/02698811241234247", "10.3389/fnins.2023.1168911"}


def norm_doi(d):
    if pd.isna(d) or not str(d).strip():
        return None
    return re.sub(r"^https?://(dx\.)?doi\.org/", "", str(d).strip().lower()) or None


def norm_title(t):
    if pd.isna(t):
        return None
    t = unicodedata.normalize("NFKD", str(t)).encode("ascii", "ignore").decode()
    return re.sub(r"[^a-z0-9]", "", t.lower()) or None


def parse_wos_ris(path):
    """Parse a Web of Science export in RIS tag format (TY ... ER).

    WoS "Export to RefWorks/RIS" produces two-letter tags such as TY, TI, AU,
    T2 (source), PY, DO (DOI), M3 (document type) and AN (WoS accession
    number, used here as a fallback unique identifier). Continuation lines
    without a tag are appended to the abstract of the current record.
    """
    records = []
    current = {}
    current_tag = ""
    with open(path, encoding="utf-8-sig") as handle:
        for raw_line in handle:
            line = raw_line.rstrip("\r\n")
            tag = line[:2]
            value = line[6:].strip() if len(line) >= 6 else ""
            if tag == "TY":
                current = {"AU": []}
                current_tag = tag
            elif tag == "ER":
                if current:
                    records.append(current)
                current = {}
                current_tag = ""
            elif tag.strip():
                current_tag = tag
                if tag == "AU":
                    current.setdefault("AU", []).append(value)
                else:
                    current[tag] = value
            elif current and current_tag == "AB":
                current["AB"] = f"{current.get('AB', '')} {line.strip()}".strip()
    df = pd.DataFrame(records)
    for column in ("TI", "PY", "DO", "M3", "AN", "UT"):
        if column not in df.columns:
            df[column] = None
    df["TI"] = df["TI"].fillna("")
    df["DI"] = df["DO"]
    df["DT"] = df["M3"]
    df["UT"] = df["UT"].where(df["UT"].notna() & (df["UT"] != ""), df["AN"])
    return df


def build_arg_parser():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--wos",
        nargs="+",
        default=[str(p) for p in DEFAULT_WOS],
        help="One or more WoS RIS export paths (parsed and concatenated).",
    )
    parser.add_argument("--scopus", default=str(DEFAULT_SCOPUS), help="Scopus CSV export path.")
    parser.add_argument("--pubmed", default=str(DEFAULT_PUBMED), help="PubMed CSV export path.")
    parser.add_argument(
        "--out",
        default=str(DEFAULT_OUT),
        help="Output path for the deduplicated corpus CSV (default: data/corpus_unique_tridatabase.csv).",
    )
    return parser


def main(argv=None):
    args = build_arg_parser().parse_args(argv)

    wos = pd.concat([parse_wos_ris(path) for path in args.wos], ignore_index=True)
    wos["d"] = wos["DI"].apply(norm_doi)
    wos["t"] = wos["TI"].apply(norm_title)
    wos = wos[~wos["d"].isin(RETRACTED)]
    wos = wos[~(wos["d"].duplicated() & wos["d"].notna())]
    wos = wos[~wos["t"].duplicated()].copy()

    sc = pd.read_csv(args.scopus, dtype=str)
    sc["d"] = sc["DOI"].apply(norm_doi)
    sc["t"] = sc["Title"].apply(norm_title)
    sc_u = sc[~(sc["d"].isin(set(wos["d"].dropna())) | sc["t"].isin(set(wos["t"].dropna())))].copy()

    seen_d = set(wos["d"].dropna()) | set(sc_u["d"].dropna())
    seen_t = set(wos["t"].dropna()) | set(sc_u["t"].dropna())
    pm = pd.read_csv(args.pubmed, dtype=str)
    pm["d"] = pm["DOI"].apply(norm_doi)
    pm["t"] = pm["Title"].apply(norm_title)
    pm_u = pm[~(pm["d"].isin(seen_d) | pm["t"].isin(seen_t))].copy()

    corpus = pd.concat(
        [
            pd.DataFrame(
                {
                    "source": "WOS",
                    "title": wos["TI"],
                    "year": wos["PY"],
                    "doi": wos["d"],
                    "document_type": wos["DT"],
                }
            ),
            pd.DataFrame(
                {
                    "source": "SCOPUS",
                    "title": sc_u["Title"],
                    "year": sc_u["Year"],
                    "doi": sc_u["d"],
                    "document_type": sc_u["Document Type"],
                }
            ),
            pd.DataFrame(
                {
                    "source": "PUBMED",
                    "title": pm_u["Title"],
                    "year": pm_u["Publication Year"],
                    "doi": pm_u["d"],
                    "document_type": None,
                }
            ),
        ],
        ignore_index=True,
    )
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    corpus.to_csv(out_path, index=False)
    print(
        f"WoS {len(wos)} | Scopus unique {len(sc_u)} | PubMed unique {len(pm_u)} | "
        f"Total {len(corpus)} | Output {out_path}"
    )


if __name__ == "__main__":
    main()
