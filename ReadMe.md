# Organizational Analytics Individual Project: NHL Line Coordination & Roster Valuation

**Course:** Organizational Analytics: Data, Models, and People (MAAI 2028, Term 1)  
**Institution:** ESMT Berlin  
**Author:** Martin Loke  
**Tools:** R / RStudio (`fastRhockey`, `tidyverse`, `igraph`, `R Markdown`)

---

## 1. Project Overview

This repository contains the data ingestion, cleaning, analytical scripts, and reporting deliverables for my Individual Project (worth 45% of the final course grade).

The project examines professional NHL franchises as high-stakes organizations operating under a strict salary cap, exploring how on-ice player collaboration networks relate to individual valuation, roster utilization, and organizational outcomes.

### Alignment with Course Frameworks
* **Structuring (Networks & Collaboration):** Modeling on-ice shift co-occurrence and play-by-play interaction networks across teammates to quantify structural roles and network centrality.
* **Sorting (Selection, Evaluation & Compensation):** Modeling player compensation (cap hit), ice-time allocation, or roster retention relative to individual performance and network position.
* **Sensemaking (Optional / Contextual):** Incorporating organizational context around roster construction, role specialization, and team performance regimes.

---

## 2. Deliverables & Deadlines

| Deliverable | Weight | Due Date | Format & Key Requirements |
| :--- | :--- | :--- | :--- |
| **1. Project Proposal** | 5% | **Fri, Dec 11, 23:59** | Max **400 words**, strictly **3 paragraphs**:<br>1. *Context:* The organizational problem.<br>2. *Questions:* Substantive question + testable analytics question.<br>3. *Data Plan:* Sources, key variables, accessibility, and appropriateness. |
| **2. Conference Poster** | 10% | **Sun, Dec 13, 23:59** *(PDF)*<br>**Mon, Dec 14** *(In-person)* | Single PDF (large print or assembled A4/A3 sheets) + **~3-minute live pitch**.<br>Sections: *Introduction, Methods, Preliminary Results (visuals), Next Steps*. |
| **3. Final Report** | 30% | **Sat, Dec 19, 23:59** | **Word document** (max **1,800 words** excluding appendices) + **self-contained HTML report** + source `.qmd` / `.Rmd` file + reproducible data access.<br>Sections: *Executive Summary (1 page), Introduction, Methods, Results, Discussion, Recommendations, Conclusion*. |

---

## 3. Repository Structure

```text
nhl-org-analytics/
├── README.md                     # Project overview, timeline, and reproducibility guide
├── data/
│   ├── raw/                      # Cached downloads: fastRhockey .rds + nhl-contracts CSVs
│   └── processed/                # Cleaned, joined player-season and network edge-list tables
├── scripts/
│   ├── 01_data_ingestion.R       # Pulls fastRhockey + nhl-contracts data, builds cap-hit table, audits joins
│   ├── 02_network_metrics.R      # Builds shift/line graphs and computes node centrality
│   └── 03_models_and_plots.R     # Runs regressions and exports player-, team-, and position-level visuals
├── deliverables/
│   ├── 01_proposal.docx          # 400-word, 3-paragraph project proposal
│   ├── 02_poster.pdf             # Conference poster PDF (single large sheet)
│   ├── 02_poster_A4.pdf          # A4 edition: four sheets to assemble into a poster
│   ├── 02_poster_A4.html         # Self-contained HTML source of the A4 edition
│   ├── 03_final_report.docx      # 1,800-word final Word report
│   ├── 03_final_report.Rmd       # Reproducible R Markdown source file
│   └── 03_final_report.html      # Self-contained rendered HTML report
└── nhl-org-analytics.Rproj       # RStudio project file
```

The analysis script exports named examples of the six highest-betweenness players in each position group and a descriptive comparison of all teams. Team averages use skaters with at least 20 games who played for one team; cap hit is reported as the mean player cap hit, not team payroll. Traded players are excluded from that team comparison so their full-season cap hit is not attributed to multiple clubs.

Render the final report's Word and self-contained HTML versions from the same source:

```r
rmarkdown::render("deliverables/03_final_report.Rmd", output_format = "word_document")
rmarkdown::render("deliverables/03_final_report.Rmd", output_format = "html_document")
```

Rendering requires the listed R packages and a Pandoc installation (included with many RStudio installations). The report uses the saved analysis sample and outputs; reproducing that sample from raw data requires the cached files described above.

---

## 4. Data Sources & Setup

### Primary Data (`fastRhockey`)
* **Source:** [`fastRhockey`](https://cran.r-project.org/package=fastRhockey) CRAN package (SportsDataverse).
* **Tables Used:**
  * `load_nhl_shifts()` — Shift-level player start/end times for building line/co-ice networks.
  * `load_nhl_pbp()` — Play-by-play events, expected goals (`xG`), and on-ice player IDs.
  * `load_nhl_rosters()` — Player metadata, positions, teams, and identifiers.

### Secondary Data (Contracts & Cap Hits)
* **Source:** [`nhl-contracts`](https://github.com/ehlersio/nhl-contracts) open dataset (data licence CC0 1.0), downloaded from its rolling `contracts` GitHub release and cached in `data/raw/` as `nhlcontracts_*.csv`.
* **Tables Used:**
  * `contract_seasons.csv` — one row per contract and season: cap hit, AAV, salary structure, clause.
  * `contracts.csv` — one row per contract: NHL player ID, name, signing date, contract type, term, expiry status, source confidence tier.
  * `timestamp.json` — release date, cited in the report for reproducibility.
  * `player_seasons.jsonl` (repo `data/raw/`) — NHL stats API player list with birth dates, used for the age control (fastRhockey has none).
* **Join:** NHL player ID where the dataset carries it; otherwise a normalized name, only when the name is unique among the season's NHL players.
* **Coverage note:** 2024-25 cap hits come mostly from archived CapFriendly pages (contracts active in July 2024). Later signings appear only when a public source described them; the release's `gaps.csv` lists known gaps. Fields that sources disagree on are left blank and named in `conflicts`.
* **Output:** `data/processed/cap_hits_2025.csv` (one row per matched player, with age) and `cap_unmatched_skaters.csv`, plus `audit_summary.csv`.

### Reproducing the R Environment
Run the following in RStudio to install required dependencies:

```r
required_pkgs <- c(
  "fastRhockey", "tidyverse", "igraph", "tidygraph",
  "ggraph", "broom", "janitor", "here", "jsonlite",
  "sandwich", "rmarkdown", "knitr"
)

new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs)
```

---

## 5. Academic Integrity & AI Policy Compliance

In accordance with ESMT Berlin course guidelines for *Organizational Analytics*:
* **Permitted Use:** AI tools are used strictly to assist with writing, debugging, and understanding R code and package syntax.
* **Independent Work:** All problem framing, analytical strategy design, model selection, variable definitions, and interpretation of empirical results are entirely my own independent work and written in my own words.