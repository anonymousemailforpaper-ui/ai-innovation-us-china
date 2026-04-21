# Data Files

The raw data files are **not included** in this repository due to licensing restrictions.

To replicate the analysis, obtain the following files and place them in this directory:

| File | Description | How to Obtain | Used by |
|------|-------------|---------------|---------|
| `news_data.xlsx` | News corpus (preprocessed) | LexisNexis Academic (institutional subscription required) | `02_`, `03_` |
| `combined_vadjadv_cleaned.xlsx` | Full patent data (preprocessed) | Compiled from public patent databases (contact authors) | `01_` |
| `patent_after_2010.xlsx` | Patent corpus filtered to post-2010 | Generated from `combined_vadjadv_cleaned.xlsx` by `01_` script | `01_` (optional) |

## Required Columns

### news_data.xlsx
- `Headline`: Article headline
- `Preprocessed_Article`: Preprocessed article text
- `Date`: Publication date
- `country`: Source country code (e.g., "us", "cn")

### combined_vadjadv_cleaned.xlsx / patent_after_2010.xlsx
- `Title`: Patent title
- `Preprocessed_Abstract`: Preprocessed patent abstract
- `Publication Number`: Patent publication number (country code prefix, e.g., "US...", "CN...")
- `Publication Date`: Patent publication date

## Data Access

For news data, an institutional subscription to LexisNexis is required. For patent data or further inquiries, please contact the corresponding author.