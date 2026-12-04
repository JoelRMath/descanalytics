# Applied Descriptive Analytics in Property Management: A Proof of Concept

## Overview
This repository presents a proof-of-concept analytical framework demonstrating how Operations Research (OR) and Descriptive Analytics (Data Science) extract operational intelligence from service request databases for large-scale property management.

Using the 2024 Boston 311 dataset (**242,033 closed** and **40,802 open** requests) as a public proxy for decentralized resident work orders, the project moves beyond summary averages to diagnose backlog waves, workforce velocity, queue stability, localized geographic friction, and unstructured technician notes.

## Deliverables
- **Full Technical Report (`/report/`):** A reproducible Quarto HTML report featuring an executive summary, complete methodological walkthrough, interactive tables, and a code-folded R/Python appendix.
- **Executive Presentation (`/slides/`):** A 16-slide Quarto Reveal.js deck translating the statistical findings into practical property management applications, complete with interactive hover tooltips and searchable vocabulary tables.

## Key Methodologies

### 1. Backlog Forensics & Distributional SLA Drivers
- **Open-Backlog Wave Detection (Hartigan's Dip Test):** Applies multi-resolution binning and non-parametric unimodality testing to year-end open ticket ages, confirming structural backlog surges tied to major 2024 transit disruptions.
- **Non-Parametric Variance Ranking (Volume-Weighted Kolmogorov–Smirnov Distance):** Addresses heavily right-skewed completion timelines by comparing empirical cumulative distribution functions (ECDFs) of SLA deltas across every tracked attribute—demonstrating that functional routing (`queue`, `type`, `department`) drives far more variance than broad administrative map labels.

### 2. Workforce Velocity & Queueing Stability
- **Survival Analysis (Kaplan–Meier & Cox Proportional-Hazards):** Incorporates year-end open requests as right-censored observations to eliminate survivorship bias, isolating departmental resolution velocity and intake-channel friction (`City Worker App` vs. `Citizens Connect App` vs. `Constituent Call`) while surfacing unclosed cross-departmental referral gaps.
- **Queueing Dynamics (Log-Scaled Weekly Clearance Ratio):** Evaluates weekly service rate ($\mu_w$) against total arrival rate ($\lambda_w$) via $\log_2(\mu_w / \lambda_w) = -\log_2(\rho_w)$ on a shared scale across all 51 complete weeks of 2024, distinguishing stable high-throughput triage (`PWDx`), fiscal-year seasonal resets (`PARK`), disruption troughs (`BTDT`), and persistent unclosed backlogs (`INFO`).

### 3. Spatial Autocorrelation & Logistical Friction
- **Global Moran's I:** Tests census-tract SLA breach rates for spatial autocorrelation ($I = 0.25$, $p = 1.37 \times 10^{-9}$), confirming statistically significant geographic clustering beyond flat ZIP/ward averages.
- **LISA (Local Indicators of Spatial Association):** Filters out routine tract-level variation ($p < 0.05$) to pinpoint statistically confirmed higher-delay clusters (Jamaica Plain–Roslindale, Charlestown, and the Downtown–South Boston waterfront) versus faster-service clusters (South End, Back Bay, and adjacent Roxbury).

### 4. Unstructured Text Analytics & Local AI Reliability
- **Unsupervised Topic Baseline (BERTopic + HDBSCAN):** Clusters technician `closure_reason` notes using local sentence-transformer embeddings and translates c-TF-IDF topic strings via an on-device LLM, validated against departments via Chi-Square standardized residuals.
- **Deterministic Signal Extraction (EMI / NPMI):** Filters administrative boilerplate using Expected Mutual Information and ranks category- and season-specific technical vocabulary via Normalized Pointwise Mutual Information—providing standalone, 100% deterministic coverage.
- **Multimodality & Generative Stability Guardrails:** Pairs Hartigan's Dip Test on seasonal NPMI distributions with repeated local LLM summarization runs, demonstrating that on-device AI produces stable profiles only when anchored by concrete, high-signal operational terms.

## Tech Stack
- **R:** `tidyverse`, `lubridate`, `survival`, `broom`, `spdep`, `sf`, `tigris`, `tidytext`, `diptest`, `DT`, `knitr`, `kableExtra`, `httr`, `here`
- **Python:** `bertopic`, `sentence-transformers`, `hdbscan` (offline topic clustering)
- **Publishing:** Quarto (HTML report with folded code appendix + Reveal.js presentation slides)
- **Local AI:** Offline Llama 3 inference via [Ollama](https://ollama.com/) (`http://localhost:11434`), keeping all operational text on-device

## Repository Structure
- `/data/` — Local data directory (excluded from version control via `.gitignore` due to file size limits; populated locally from the Analyze Boston 311 portal and pipeline scripts).
- `/R/` — Standalone R scripts for package setup (`requirements.R`), EMI filtering, departmental and seasonal PMI extraction, and local Ollama profile generation.
- `/bertopic_env/` — Python script (`run_ai_clustering.py`) for offline sentence-transformer embedding and BERTopic clustering (virtual environment files excluded via `.gitignore`).
- `/report/` — Quarto technical report (`boston_311_2024.qmd`), bibliography (`references.bib`), and rendered HTML output.
- `/slides/` — Quarto Reveal.js presentation (`boston_311_slides.qmd`), custom theme styling (`custom.scss`), and self-contained HTML deck.

## Getting Started

### Prerequisites
1. Install [R](https://cran.r-project.org/) and run `source("R/requirements.R")` to install all required CRAN packages.
2. Install [Quarto](https://quarto.org/) to render the technical report and Reveal.js slide deck.
3. Install [Ollama](https://ollama.com/) and pull Llama 3 (`ollama pull llama3`) for local, on-device LLM summarization.
4. Set up a Python environment with `bertopic` and `sentence-transformers` to run the offline topic clustering script.

### Data Source
Raw 2024 service request records are publicly available from the City of Boston's [Analyze Boston 311 Portal](https://data.boston.gov/dataset/311-service-requests):
1. Create a local `data/` directory at the repository root.
2. Download the **2024 311 Service Requests** CSV file and save it as `data/tmpm461rr5o.csv` (the portal assigns a generated filename on export; rename it if yours differs).

### Execution
Because `/data/` is excluded from Git, a full rebuild from a fresh clone follows this order:

1. **Create cleaned cohorts:** Run the data-cleaning chunks in Sections 2.1–2.2 of `report/boston_311_2024.qmd` (or export `data/boston_clean.csv` and `data/boston_open.csv` from `data/tmpm461rr5o.csv`).
2. **Run the offline text & LLM pipelines:**
   - Execute `python bertopic_env/run_ai_clustering.py` to generate `data/boston_bertopic_results.csv`.
   - Start your local Ollama server (`http://localhost:11434`) and run the scripts in `/R/`:
     - `R/expected_mutual_information.R`
     - `R/pointwise_mutual_information.R`
     - `R/ollama_department_profile.R`
     - `R/extract_seasonal_pmi.R`
     - `R/generalized_seasonal_pipeline.R`
3. **Render the technical report:**
   ```bash
   quarto render report/boston_311_2024.qmd
   ```
4. **Render the presentation deck:**
   ```bash
   quarto render slides/boston_311_slides.qmd
   ```
   
## License
[MIT License](LICENSE)