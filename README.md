# Parliamentary Debate and Job Market Signaling in Westminster Systems

Replication materials for [*Parliamentary Debate and Job Market Signaling in Westminster Systems*](https://doi.org/10.1111/lsq.70063), published in *Legislative Studies Quarterly*.

This paper examines parliamentary speech as a job-market signal in Westminster systems, where ministers are selected from the legislature under conditions of informational asymmetry. Using data from Australia, Canada, Ireland, and the UK, it finds that a one standard deviation increase in first-term speech rate is associated with a 27% increase in the risk of ministerial promotion.

---

## Replication

### 1. Clone the repository

```bash
git clone https://github.com/palesl/ambit_signals.git
cd ambit_signals
```

### 2. Analysis data

Pre-processed analysis data are provided in `data/working/` as `.rds` files:

| File | Country |
|------|---------|
| `data/working/aus_analysis_data.rds` | Australia |
| `data/working/can_analysis_data.rds` | Canada |
| `data/working/ire_analysis_data.rds` | Ireland |
| `data/working/gbr_analysis_data.rds` | United Kingdom |

### 3. Run the analysis scripts

Run the following R scripts **in order**:

```r
source("R/04_summary_stats.R")
source("R/05_analysis.R")
source("R/06_SI.R")
```

### 4. Build the tables and figures, and appendix

Once the scripts have run, render the Quarto documents to reproduce the paper's tables and figures and the supplementary information:

```bash
quarto render drafts/tables and figures.qmd
quarto render drafts/Appendix.qmd
```

---

## Data sources

Scripts `R/00_helpers.R`, `R/01_career_data.R`, `R/001_preprocessing_fuzzy_matches.R`, `R/02_speech_data.R`, and `R/03_preparl.R` produce the analysis data from raw inputs. These raw inputs are not hosted in this repository due to file size constraints, but are drawn entirely from publicly available sources:

- **AusPH** — An R package for Australian political data: [github.com/palesl/ausPH](https://github.com/palesl/ausPH)
- **Wikidata** — [wikidata.org](https://www.wikidata.org/)
- **Australian Parliamentary Debates** (digitisation) — [doi.org/10.1038/s41597-023-02464-w](https://doi.org/10.1038/s41597-023-02464-w)
- **Canadian Parliamentary Debates** (digitisation) — [doi.org/10.1017/S0008423916001165](https://doi.org/10.1017/S0008423916001165)
- **Database of Parliamentary Speeches in Ireland, 1919–2013** — [doi.org/10.1109/FADS.2017.8253189](https://doi.org/10.1109/FADS.2017.8253189)
- **Ideology, Grandstanding, and Strategic Party Disloyalty** — [doi.org/10.1017/S0003055417000375](https://doi.org/10.1017/S0003055417000375)
- **Free Votes in the House of Commons, 1979–1997** — [doi.org/10.5255/UKDA-SN-4056-1](http://doi.org/10.5255/UKDA-SN-4056-1)
- **parlparse** — [parser.theyworkforyou.com](https://parser.theyworkforyou.com)

Researchers wishing to replicate the data production stage are welcome to request the raw data files by [contacting me](https://patleslie.net).
