# Quiet until it isn't? AI job insecurity attention and its connectedness with labor demand

This repository contains the R code and attention indices used in the paper. The main analysis uses weekly US data from 4 December 2022 to 5 December 2026. The cross-country analysis uses monthly data for the United States, the United Kingdom, Canada, and Australia.

## Contents

| File | Description |
|---|---|
| `Scripts/Job_postings.R` | Downloads the Indeed job postings indices from FRED |
| `Scripts/Main_analysis.R` | Produces all main results |
| `Scripts/Word_ready.R` | Formats the tables, figures, and appendices in Word, and adds the AI awareness columns of Table 3 |
| `Scripts/Google_Trends_indices.R` | Builds the Google Trends indices |
| `Scripts/Wikipedia_indices.R` | Builds the Wikipedia indices |
| `Google_trends/Google_Index_Main.csv` | Weekly attention indices |
| `Google_trends/Google_Index_Monthly.csv` | Monthly attention indices by country |
| `Google_trends/Google_Raw_All_Repeats.csv` | Google Trends values from all repeated downloads |
| `Wikipedia/Wikipedia_Index_Main.csv` | Weekly Wikipedia indices |

## How to replicate the results

1. Download the repository and keep the folder structure.
2. Set `base_dir` near the top of each script to the location of the folder on your computer.
3. Install the R packages listed at the top of each script.
4. Request a free API key from FRED and save it in your `.Renviron` file as `FRED_API_KEY=your_key`. Restart R.
5. Run `Job_postings.R`, then `Main_analysis.R`.
6. Run `Word_ready.R` to create the Word files (optional).

The Google Trends and Wikipedia scripts do not need to be run, because the indices are provided. Running them again replaces the index files. Google Trends values are based on samples of searches, so new downloads will not match the original values exactly.

## Where to find the results

`Main_analysis.R` saves its results in the `Main_analysis` folder. File numbers differ from the numbers used in the paper.

| Paper | File |
|---|---|
| Table 1 | `Table01_Descriptive_Statistics`, `Table03_Stationarity_Tests` |
| Table 2 | `Table02_Correlations_Attention_Measures` |
| Table 3 | `Table04a_Validation_Correlations`, `Table04b_Validation_Regression` |
| Table 4 | `Table05_Connectedness_By_Attention_Measure` |
| Table 5 | `Table07_Quantile_Connectedness` |
| Table 6 | `Table11_Connectedness_And_Moderators` |
| Table 7 | `TableA06_Local_Projections_With_Controls` |
| Table 8 | `Table13_Country_Specific_Results` |
| Figures 1 to 4 | `Figure01` to `Figure04` |
| Figure 5 | `Figure07_Estimates_And_Chance` |
| Figure 6 | `Figure08_Quantile_TCI` |
| Figure 7 | `Figure09_Local_Projections` |
| Figure 8 | `Figure10_Robustness_Net_Connectedness` |

## Data sources

- **Job postings:** Indeed Hiring Lab, obtained from Federal Reserve Economic Data (FRED). These data are not included because of the provider's terms. The provider may revise them, so later downloads may give slightly different results.
- **Search data:** Google Trends.
- **Page views:** Wikimedia pageviews API.
- **AI-attributed job cuts:** monthly reports of Challenger, Gray & Christmas. The figures are included in `Main_analysis.R`.
