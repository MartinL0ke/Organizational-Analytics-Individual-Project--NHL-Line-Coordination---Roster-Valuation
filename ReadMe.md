# Organizational Analytics Individual Project: NHL Line Coordination & Roster Valuation

**Course:** Organizational Analytics: Data, Models, and People (MAAI 2028, Term 1)  
**Institution:** ESMT Berlin  
**Author:** Martin Loke  
**Tools:** R / RStudio (`fastRhockey`, `tidyverse`, `igraph`, `Quarto` / `R Markdown`)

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
│   ├── raw/                      # Unmodified external files (e.g., NHL salary/cap-hit CSV)
│   └── processed/                # Cleaned, joined player-season and network edge-list tables
├── scripts/
│   ├── 01_data_ingestion.R       # Pulls fastRhockey data & verifies salary CSV join keys
│   ├── 02_network_metrics.R      # Builds shift/line graphs and computes node centrality
│   └── 03_models_and_plots.R     # Runs sorting regressions and exports poster/report visuals
├── deliverables/
│   ├── 01_proposal.docx          # 400-word, 3-paragraph project proposal
│   ├── 02_poster.pdf             # Conference poster PDF
│   ├── 03_final_report.docx      # 1,800-word final Word report
│   ├── 03_final_report.qmd       # Reproducible Quarto source file
│   └── 03_final_report.html      # Self-contained rendered HTML report
└── nhl-org-analytics.Rproj       # RStudio project file
```

---

## 4. Data Sources & Setup

### Primary Data (`fastRhockey`)
* **Source:** [`fastRhockey`](https://cran.r-project.org/package=fastRhockey) CRAN package (SportsDataverse).
* **Tables Used:**
  * `load_nhl_shifts()` — Shift-level player start/end times for building line/co-ice networks.
  * `load_nhl_pbp()` — Play-by-play events, expected goals (`xG`), and on-ice player IDs.
  * `load_nhl_rosters()` — Player metadata, positions, teams, and identifiers.

### Secondary Data (Salary & Contract Data)
* **Source:** Public NHL cap-hit / contract dataset saved in `data/raw/` (e.g., `nhl_salaries_2024.csv`).
* **Key Fields:** Player name/ID, team abbreviation, season cap hit, contract term/status.

### Reproducing the R Environment
Run the following in RStudio to install required dependencies:

```r
required_pkgs <- c(
  "fastRhockey", "tidyverse", "igraph", "tidygraph", 
  "ggraph", "broom", "janitor", "quarto"
)

new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[, "Package"])]
if (length(new_pkgs)) install.packages(new_pkgs)
```

---

## 5. Academic Integrity & AI Policy Compliance

In accordance with ESMT Berlin course guidelines for *Organizational Analytics*:
* **Permitted Use:** AI tools are used strictly to assist with writing, debugging, and understanding R code and package syntax.
* **Independent Work:** All problem framing, analytical strategy design, model selection, variable definitions, and interpretation of empirical results are entirely my own independent work and written in my own words.