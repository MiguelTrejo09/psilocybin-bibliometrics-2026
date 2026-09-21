# Psilocybin for Depressive and Anxiety Disorders (2022-2026): Bibliometric Arm

Hybrid bibliometric analysis and systematic review with meta-analysis of randomized controlled trials. This repository contains the complete bibliometric arm: search documentation, deduplication pipeline, derived corpus, tables and figures.

**Companion protocol:** `docs/Protocol_Psilocybin_Depression_Anxiety_v1.0.docx` (PRISMA-P structure, PRISMA-S search documentation). The meta-analytic arm is registered in PROSPERO (registration number to be inserted upon confirmation).

## Search summary (all searches run 11 August 2026)

| Database | Records | Unique contribution |
|---|---|---|
| Web of Science Core Collection | 1,433 | 1,431 (2 retracted articles excluded) |
| Scopus | 1,163 | 361 |
| PubMed | 918 | 129 |
| **Unique tri-database corpus** | **3,514 raw** | **1,921** |

Deduplication priority: WoS > Scopus > PubMed, matched first by normalized DOI and then by normalized title. Two retracted articles (DOI 10.1177/02698811241234247 and 10.3389/fnins.2023.1168911) were excluded from the analytical corpus and are declared in Methods.

Full search strategies for every database are in `docs/search_strategies.md` and in the protocol.

## Repository structure

```
data/       corpus_unique_tridatabase.csv  (derived, deduplicated corpus: source, title, year, DOI, document type)
scripts/    01_deduplication_pipeline.py   (executable pipeline; accepts WoS RIS,
                                             Scopus CSV and PubMed CSV paths)
            03_integrate_references_bibtex.py (integrates all four raw exports into
                                                data/references_integrated.bib)
            02_bibliometrix_replication.R  (replication in R/bibliometrix from WoS RIS)
results/    tables/  T0-T8 (PRISMA-S flow, annual production, sources, authors, countries, keywords, most cited, document types)
            figures/ F1-F4 (600 dpi TIFF for submission + PNG previews)
docs/       Protocol v1.0 (docx), search_strategies.md
```

## Raw database exports

Raw exports from Web of Science, Scopus and PubMed are not redistributed in this repository because their licenses do not permit public redistribution of full records. They are fully regenerable with the documented strategies and dates, and are available from the corresponding author for verification purposes.

To run the pipeline with exports stored outside the repository:

```text
python scripts\01_deduplication_pipeline.py --wos "path\savedrecs (1).ris" "path\savedrecs (2).ris" --scopus path\scopus.csv --pubmed path\pubmed.csv
```

WoS RIS files are processed first, followed by Scopus and PubMed. Duplicate
records are matched by normalized DOI and then normalized title; the first
database in that order is retained.

### Integrated bibliography

The four raw exports can be integrated into one deduplicated BibTeX file:

```text
python scripts\03_integrate_references_bibtex.py
```

The command writes `data/references_integrated.bib`, deduplicating first by
normalized DOI and then by normalized title while retaining available metadata
from Web of Science, Scopus, and PubMed. In addition to normalized BibTeX
fields, every non-empty field from each original export is retained with a
source prefix (for example `wos_ut`, `scopus_cited_by`, or `pubmed_pmid`).
When duplicate records are merged, source-specific fields from all matching
records are preserved. The current export contains 2,130 unique references
from 3,838 input records.

Each BibTeX entry also contains the following standardized fields in the
requested order: `AU`, `TI`, `AB`, `PY`, `SO`, `DT`, `DE`, `ID`, `C1`, `RP`,
`CR`, `TC`, `DI`, and `UT`. Fields unavailable in all matching exports are
written as empty fields (`{}`), rather than being omitted.

### Running on Windows without changing the PowerShell execution policy

`scripts/run_deduplication.bat` and `scripts/run_replication.bat` invoke the
project's `.venv\Scripts\python.exe` (or `Rscript`) directly through `cmd.exe`.
They do not activate the virtual environment with `Activate.ps1`, so PowerShell
never blocks the script and `Set-ExecutionPolicy -Scope Process` is not needed:

```text
scripts\run_deduplication.bat --scopus raw\scopus.csv --pubmed raw\pubmed.csv
scripts\run_replication.bat
```

Both accept the same arguments as the underlying Python/R scripts (or none, to
use the defaults in `raw/`).

## Key descriptive results

Annual production grew at a compound rate of 27.3 percent (2022 to 2025); 2026 is partial at the search date. Leading countries: USA, United Kingdom, Canada, Australia, Switzerland. The most frequent non-generic author keywords (lsd, ketamine, mdma, psychedelic-assisted therapy, psychotherapy) locate the corpus within the comparative psychedelic therapeutics literature.

## Reproducibility

Python 3.12 with pandas and matplotlib for the executed pipeline; R (>= 4.3) with bibliometrix for replication and network analyses. See scripts for details.

## License and citation

Code under MIT license; documents and derived data under CC-BY 4.0. Cite using `CITATION.cff` or the Zenodo DOI of this deposit.
