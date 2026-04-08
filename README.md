# Tech Employment Analysis (2000-2025)

This project analyzes long-term hiring and layoff patterns across major U.S. tech companies, and relates those patterns to major economic disruptions (Dot-Com bust, 2008 crisis, COVID-19, and Tech Winter).

The core analysis script is written in R and focuses on workforce change trends, crisis-period contractions, and recovery-period hiring behavior.

## Project Structure

```text
tech-employment-analysis/
|-- Data/
|   `-- tech_employment_2000_2025.csv
|-- Visualizations/
|   |-- crisis_cuts_recovery_hires_company_level.png
|   |-- tech_hiring_layoffs_align_econ_crises.png
|   `-- workforce_heatmap_company_wise.png
|-- main.R
`-- README.md
```

## Data

- **Source**: Tech Industry Employment dataset from Kaggle (as referenced in this project).
- **Current file**: `Data/tech_employment_2000_2025.csv`
- **Coverage**: 25 companies, yearly records from 2001 to 2025 (`532` rows of data + header).
- **Example fields**:
  - `company`, `year`
  - `employees_start`, `employees_end`, `new_hires`, `layoffs`, `net_change`
  - `hiring_rate_pct`, `attrition_rate_pct`
  - `gdp_growth_us_pct`, `unemployment_rate_us_pct`

## Analysis and Visual Outputs

The main script builds multiple visual analyses, including:

- Tech hiring vs layoffs over time with crisis overlays.
- Company-level workforce expansion/contraction heatmap.
- Crisis-period layoffs vs recovery-period hiring comparisons.
- Macro trend comparison (tech hiring rate vs unemployment and GDP growth).

Current exported visual files in `Visualizations/` include:

- `tech_hiring_layoffs_align_econ_crises.png`
- `workforce_heatmap_company_wise.png`
- `crisis_cuts_recovery_hires_company_level.png`

## Tech Stack

- **Language**: R
- **Libraries used in `main.R`**:
  - `tidyverse`
  - `patchwork`
  - `ggtext`
  - `scales`
  - `viridis`
  - `RColorBrewer`

## Running the Project

1. Open the project in RStudio (or run with `Rscript`).
2. Install required packages if needed:

```r
install.packages(c("tidyverse", "patchwork", "ggtext", "scales", "viridis", "RColorBrewer"))
```

3. Run `main.R`.

Notes:

- `main.R` currently reads `tech_employment_2000_2025.csv` from the working directory.
- If your working directory is the project root, either:
  - update the script path to `Data/tech_employment_2000_2025.csv`, or
  - set your working directory so the CSV is directly accessible.

## Project Goal

Provide clear, presentation-ready visual evidence of how tech employment cycles respond to macroeconomic shocks and recovery periods over the last 25 years.
