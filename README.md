# Replication Materials: STM Topic Modeling Analysis

This repository contains the trained model objects and R scripts used in the study.

## Repository Structure

```
├── data/
│   └── README.md                       # Data access instructions
├── models/
│   ├── stm_patent_k8.rds              # Patent STM model (K=8)
│   ├── stm_news_k10.rds               # News STM model (K=10, sensitivity)
│   ├── stm_news_k11.rds               # News STM model (K=11, main)
│   └── stm_news_k12.rds               # News STM model (K=12, sensitivity)
├── scripts/
│   ├── 01_patent_stm_analysis.R        # Patent topic modeling & visualization
│   ├── 02_news_stm_analysis.R          # News topic modeling & visualization
│   └── 03_news_sensitivity_k10_k12.R   # Sensitivity analysis (K=10, 11, 12)
├── output/                             # Generated tables and figures
└── README.md
```

## Data Availability

The raw data used in this study cannot be redistributed due to licensing restrictions:

- **News corpus** (`news_data.xlsx`): Sourced from LexisNexis Academic. Access requires an institutional subscription to [LexisNexis](https://www.lexisnexis.com/).
- **Patent corpus** (`patent_after_2010.xlsx`, `combined_vadjadv_cleaned.xlsx`): Compiled from public patent databases. Due to the preprocessing steps and file size, the processed data files are not included in this repository.

To replicate the analysis, place the data files in the `data/` directory following the format described in `data/README.md`.

## Requirements

The following R packages are required:

```r
install.packages(c(
  "readxl", "writexl", "dplyr", "tidyr", "tidyverse", "tidytext",
  "stringr", "lubridate", "scales",
  "stm", "tm", "quanteda",
  "igraph", "ggraph"
))
```

## Reproducibility

1. Clone this repository.
2. Place the required data files in `data/` (see Data Availability above).
3. Open R and set the working directory to the repository root.
4. Run scripts in order (`01_` → `02_` → `03_`).
5. Pre-trained STM model objects are provided in `models/`. To skip model training, each script includes a line to load the saved `.rds` file directly.
6. Output files (CSV, XLSX, figures) are saved to `output/`.

## Notes

- All file paths in the scripts are **relative** to the repository root directory.
- The sensitivity analysis script (`03_`) requires `news_data.xlsx` and the K=11 model from `models/`.
- Random seed is set to `1234` for K=10 and K=12 model training to ensure reproducibility.
