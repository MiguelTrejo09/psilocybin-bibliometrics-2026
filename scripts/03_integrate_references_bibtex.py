#!/usr/bin/env python3
"""Integrate RIS and CSV exports into one deduplicated BibTeX file.

Run this script second, after 01_deduplication_pipeline.py and before
02_bibliometrix_replication.R.

Besides normalized BibTeX fields, only the requested standardized tags are
retained. All standardized tag names are written in lowercase (see
STANDARD_TAGS) so that 02_bibliometrix_replication.R can match them
case-insensitively regardless of the casing used in the raw exports.
"""

import argparse
import csv
import hashlib
import re
import sys
import unicodedata
from collections import OrderedDict
from pathlib import Path


ROOT = Path(__file__).resolve().parents[1]
RAW = ROOT / "raw"
RAW_DIR = RAW / "bibliom"
DATA_DIR = ROOT / "data"
DEFAULT_WOS = [RAW_DIR / "savedrecs (1), savedrecs (2) text.txt"]
DEFAULT_SCOPUS = RAW_DIR / "scopus.csv"
DEFAULT_PUBMED = RAW_DIR / "pubmed.csv"
OUTPUT = DATA_DIR / "references_integrated.bib"
csv.field_size_limit(sys.maxsize)


def clean(value):
    if value is None:
        return ""
    return str(value).replace("\x00", "").strip()


def norm_doi(value):
    value = clean(value).lower()
    value = re.sub(r"^https?://(dx\.)?doi\.org/", "", value)
    value = re.sub(r"^doi:\s*", "", value)
    return value.rstrip(" .;,")


def norm_title(value):
    value = unicodedata.normalize("NFKD", clean(value))
    value = value.encode("ascii", "ignore").decode().lower()
    return re.sub(r"[^a-z0-9]", "", value)


def extra_name(source, name):
    """Return a stable BibTeX field name for an original source field."""
    normalized = unicodedata.normalize("NFKD", clean(name))
    normalized = normalized.encode("ascii", "ignore").decode().lower()
    normalized = re.sub(r"[^a-z0-9]+", "_", normalized).strip("_")
    return f"{source.lower()}_{normalized or 'field'}"


def source_fields(source, fields):
    """Keep every non-empty value from the original export."""
    output = OrderedDict()
    for name, values in fields.items():
        if not isinstance(values, (list, tuple)):
            values = [values]
        cleaned = [clean(value) for value in values if clean(value)]
        if cleaned:
            field_name = extra_name(source, name)
            value = "; ".join(dict.fromkeys(cleaned))
            if field_name in output:
                value = "; ".join(dict.fromkeys((output[field_name], value)))
            output[field_name] = value
    return output


STANDARD_TAGS = (
    "authors",
    "title",
    "abstract",
    "publication_year",
    "source",
    "document_type",
    "author_keywords",
    "keywords_plus",
    "author_affiliations",
    "corresponding_author",
    "cited_references",
    "times_cited",
    "doi",
    "unique_identifier",
)
STANDARD_TAG_INPUTS = dict(
    zip(
        STANDARD_TAGS,
        (
            "AU",
            "TI",
            "AB",
            "PY",
            "SO",
            "DT",
            "DE",
            "ID",
            "C1",
            "RP",
            "CR",
            "TC",
            "DI",
            "UT",
        ),
    )
)
TAG_ALIASES = {
    **dict(zip(STANDARD_TAG_INPUTS.values(), STANDARD_TAGS)),
    **{name: name for name in STANDARD_TAGS},
}
LIST_TAGS = {
    "author_keywords",
    "keywords_plus",
    "author_affiliations",
    "cited_references",
}


def normalize_tag_value(name, value):
    value = clean(value)
    if name not in LIST_TAGS:
        return value
    unique = OrderedDict()
    for item in value.split(";"):
        item = clean(item)
        if item:
            unique.setdefault(item.casefold(), item)
    return "; ".join(unique.values())


def normalize_tags(tags):
    """Normalize tag names and keep only the first value for each tag."""
    normalized = OrderedDict()
    for name, value in tags.items():
        name = TAG_ALIASES.get(clean(name).lower(), clean(name).lower())
        value = normalize_tag_value(name, value)
        if name and (name not in normalized or not normalized[name]) and value:
            normalized[name] = value
    return normalized


def standard_tags(**values):
    """Build the requested source-independent fields, including empty ones."""
    return normalize_tags(
        {
            name: values.get(input_name, values.get(name, ""))
            for name, input_name in STANDARD_TAG_INPUTS.items()
        }
    )


def ris_records(path):
    records = []
    current = {}
    current_tag = ""
    with path.open(encoding="utf-8-sig") as handle:
        for raw_line in handle:
            line = raw_line.rstrip("\r\n")
            tag = line[:2]
            value = line[6:].strip() if len(line) >= 6 else ""
            if tag == "TY":
                current = {"type": value, "_raw": {"TY": [value]}}
                current_tag = tag
            elif tag == "ER":
                if current:
                    records.append(current)
                current = {}
                current_tag = ""
            elif tag.strip():
                current_tag = tag
                current.setdefault(tag, []).append(value)
                current.setdefault("_raw", {}).setdefault(tag, []).append(value)
            elif current and current_tag:
                current.setdefault(current_tag, []).append(line.strip())
                current.setdefault("_raw", {}).setdefault(current_tag, []).append(line.strip())
    return records


def first(record, *names):
    for name in names:
        values = record.get(name, [])
        if values:
            return clean(values[0])
    return ""


def join_values(record, *names, separator=", "):
    values = []
    for name in names:
        values.extend(clean(value) for value in record.get(name, []) if clean(value))
    return separator.join(dict.fromkeys(values))


def parse_ris(path, source):
    output = []
    for record in ris_records(path):
        authors = record.get("AU", [])
        tags = standard_tags(
            AU=", ".join(clean(value) for value in authors if clean(value)),
            TI=first(record, "TI", "T1"),
            AB=first(record, "AB"),
            PY=first(record, "PY"),
            SO=first(record, "T2", "JO", "J2"),
            DT=first(record, "M3", "TY"),
            DE=join_values(record, "DE"),
            ID=join_values(record, "ID"),
            C1=join_values(record, "C1"),
            RP=join_values(record, "RP"),
            CR=join_values(record, "CR"),
            TC=first(record, "TC"),
            DI=norm_doi(first(record, "DO", "DI")),
            UT=first(record, "UT", "AN"),
        )
        output.append(
            {
                "source": source,
                "title": first(record, "TI", "T1"),
                "authors": authors,
                "journal": first(record, "T2", "JO", "J2"),
                "year": first(record, "PY"),
                "volume": first(record, "VL"),
                "number": first(record, "IS"),
                "pages": "–".join(
                    value
                    for value in (first(record, "SP"), first(record, "EP"))
                    if value
                ),
                "doi": norm_doi(first(record, "DO", "DI")),
                "abstract": first(record, "AB"),
                "keywords": join_values(record, "KW", "DE", "ID"),
                "url": first(record, "UR"),
                "issn": join_values(record, "SN", separator=", "),
                "pmid": first(record, "PMID"),
                "document_type": first(record, "M3", "TY"),
                "tags": tags,
                "extra": source_fields("wos", record.get("_raw", {})),
            }
        )
    return output


def split_scopus_authors(value):
    return [part.strip() for part in clean(value).split(";") if part.strip()]


def split_pubmed_authors(value):
    return [part.strip() for part in clean(value).split(",") if part.strip()]


def parse_scopus(path):
    output = []
    with path.open(encoding="utf-8-sig", newline="") as handle:
        reader = csv.DictReader(handle)
        for row in reader:
            fields = {name: value for name, value in row.items() if name}
            tags = standard_tags(
                AU=", ".join(split_scopus_authors(row.get("Authors"))),
                TI=row.get("Title"),
                AB=row.get("Abstract"),
                PY=row.get("Year"),
                SO=row.get("Source title"),
                DT=row.get("Document Type"),
                DE=row.get("Author Keywords"),
                ID=row.get("Index Keywords"),
                C1=row.get("Affiliations"),
                RP=row.get("Correspondence Address"),
                CR=row.get("References"),
                TC=row.get("Cited by"),
                DI=norm_doi(row.get("DOI")),
                UT=row.get("EID"),
            )
            output.append(
                {
                    "source": "Scopus",
                    "title": clean(row.get("Title")),
                    "authors": split_scopus_authors(row.get("Authors")),
                    "journal": clean(row.get("Source title")),
                    "year": clean(row.get("Year")),
                    "volume": clean(row.get("Volume")),
                    "number": clean(row.get("Issue")),
                    "pages": "–".join(
                        value
                        for value in (
                            clean(row.get("Page start")),
                            clean(row.get("Page end")),
                        )
                        if value
                    ),
                    "doi": norm_doi(row.get("DOI")),
                    "abstract": clean(row.get("Abstract")),
                    "keywords": "; ".join(
                        value
                        for value in (
                            clean(row.get("Author Keywords")),
                            clean(row.get("Index Keywords")),
                        )
                        if value
                    ),
                    "url": clean(row.get("Link")),
                    "issn": clean(row.get("ISSN")),
                    "pmid": clean(row.get("PubMed ID")),
                    "document_type": clean(row.get("Document Type")),
                    "tags": tags,
                    "extra": source_fields("scopus", fields),
                }
            )
    return output


def pubmed_author(value):
    value = clean(value)
    if not value:
        return ""
    parts = value.rsplit(" ", 1)
    return f"{parts[0]}, {parts[1]}" if len(parts) == 2 else value


def parse_pubmed(path):
    output = []
    with path.open(encoding="utf-8-sig", newline="") as handle:
        for row in csv.DictReader(handle):
            fields = {name: value for name, value in row.items() if name}
            tags = standard_tags(
                AU=row.get("Authors"),
                TI=row.get("Title"),
                PY=row.get("Publication Year"),
                SO=row.get("Journal/Book"),
                DT="Journal Article",
                DI=norm_doi(row.get("DOI")),
                UT=row.get("PMID"),
            )
            citation = clean(row.get("Citation"))
            pages = ""
            match = re.search(r";\d+(?:\(\d+\))?:(\d+(?:-\d+)?|[A-Za-z0-9-]+)", citation)
            if match:
                pages = match.group(1)
            output.append(
                {
                    "source": "PubMed",
                    "title": clean(row.get("Title")),
                    "authors": [
                        pubmed_author(author)
                        for author in clean(row.get("Authors")).split(",")
                        if clean(author)
                    ],
                    "journal": clean(row.get("Journal/Book")),
                    "year": clean(row.get("Publication Year")),
                    "volume": "",
                    "number": "",
                    "pages": pages,
                    "doi": norm_doi(row.get("DOI")),
                    "abstract": "",
                    "keywords": "",
                    "url": "",
                    "issn": "",
                    "pmid": clean(row.get("PMID")),
                    "document_type": "Journal Article",
                    "tags": tags,
                    "extra": source_fields("pubmed", fields),
                }
            )
    return output


def merge_records(records):
    merged = {}
    order = []
    for record in records:
        key = ("doi", record["doi"]) if record["doi"] else ("title", norm_title(record["title"]))
        if not key[1]:
            key = ("record", len(order))
        if key not in merged:
            merged[key] = record
            order.append(key)
            continue
        target = merged[key]
        for field in (
            "title",
            "journal",
            "year",
            "volume",
            "number",
            "pages",
            "doi",
            "abstract",
            "keywords",
            "url",
            "issn",
            "pmid",
            "document_type",
        ):
            if not target[field] and record[field]:
                target[field] = record[field]
        if len(record["authors"]) > len(target["authors"]):
            target["authors"] = record["authors"]
        target["tags"] = normalize_tags(target.get("tags", {}))
        for name, value in normalize_tags(record.get("tags", {})).items():
            if not target.setdefault("tags", {}).get(name) and value:
                target["tags"][name] = value
        for name, value in record.get("extra", {}).items():
            if not value:
                continue
            existing = target.setdefault("extra", {}).get(name, "")
            values = [item for item in (existing, value) if item]
            target["extra"][name] = "; ".join(dict.fromkeys(values))
        target["source"] = "; ".join(
            dict.fromkeys(target["source"].split("; ") + record["source"].split("; "))
        )
    return [merged[key] for key in order]


def bib_escape(value):
    value = clean(value)
    value = value.replace("\\", r"\textbackslash{}")
    for char in ("&", "%", "#", "_"):
        value = value.replace(char, "\\" + char)
    return value.replace("{", r"\{").replace("}", r"\}")


def key_for(record, used):
    author = record["authors"][0] if record["authors"] else "reference"
    surname = re.sub(r"[^A-Za-z0-9]", "", author.split(",")[0]).lower() or "reference"
    year = re.sub(r"[^0-9]", "", record["year"])[:4] or "nd"
    digest = hashlib.sha1(
        (record["doi"] or record["title"]).encode("utf-8")
    ).hexdigest()[:6]
    base = f"{surname}{year}{digest}"
    key = base
    index = 2
    while key in used:
        key = f"{base}{index}"
        index += 1
    used.add(key)
    return key


def to_bibtex(record, used):
    entry_type = (
        "inproceedings"
        if "conference" in record["document_type"].lower()
        or "meeting abstract" in record["document_type"].lower()
        else "article"
    )
    fields = [
        *record.get("tags", standard_tags()).items(),
        ("volume", record["volume"]),
        ("number", record["number"]),
        ("pages", record["pages"]),
        ("issn", record["issn"]),
        ("url", record["url"]),
        ("pmid", record["pmid"]),
        ("note", f"Source: {record['source']}"),
    ]
    unique_fields = []
    seen_names = set()
    for name, value in fields:
        normalized_name = name.lower()
        if normalized_name not in seen_names:
            seen_names.add(normalized_name)
            unique_fields.append((normalized_name, value))

    lines = [
        f"@{entry_type}{{{key_for(record, used)},"
    ]
    for name, value in unique_fields:
        if value:
            lines.append(f"  {name} = {{{bib_escape(value)}}},")
    lines[-1] = lines[-1].rstrip(",")
    lines.append("}")
    return "\n".join(lines)


def build_arg_parser():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--wos",
        nargs="+",
        default=[str(p) for p in DEFAULT_WOS],
        help="One or more WoS RIS export paths (parsed and merged).",
    )
    parser.add_argument("--scopus", default=str(DEFAULT_SCOPUS), help="Scopus CSV export path.")
    parser.add_argument("--pubmed", default=str(DEFAULT_PUBMED), help="PubMed CSV export path.")
    parser.add_argument(
        "--out",
        default=str(OUTPUT),
        help="Output path for the integrated .bib file (default: data/references_integrated.bib).",
    )
    return parser


def main(argv=None):
    args = build_arg_parser().parse_args(argv)

    records = []
    for wos_path in args.wos:
        records.extend(parse_ris(Path(wos_path), "Web of Science"))
    records.extend(parse_scopus(Path(args.scopus)))
    records.extend(parse_pubmed(Path(args.pubmed)))
    integrated = merge_records(records)
    used = set()
    out_path = Path(args.out)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(
        "% Generated from the raw exports by scripts/03_integrate_references_bibtex.py\n"
        + "\n\n".join(to_bibtex(record, used) for record in integrated)
        + "\n",
        encoding="utf-8",
    )
    print(
        f"Input records: {len(records)} | Unique references: {len(integrated)} | "
        f"Output: {out_path}"
    )


if __name__ == "__main__":
    main()
