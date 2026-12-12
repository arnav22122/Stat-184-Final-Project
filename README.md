# Ames Home Finder (STAT 184 Final Project)

An R application that cleans the Ames Housing data, analyzes what drives
home prices, fits a regression model, and recommends homes to customers
through a Shiny app.

## Data

`ames.csv`: 2,930 home sales in Ames, Iowa, 2006 to 2010 (82 columns).

Source: De Cock, D. (2011). Ames, Iowa: Alternative to the Boston Housing
Data as an End of Semester Regression Project. *Journal of Statistics
Education*, 19(3).

## Requirements

- R 4.5 or later and RStudio
- Packages: `ggplot2`, `shiny` (installs `bslib`, used for the app theme), `rmarkdown` (for the report)

Install them once in the RStudio console:

```r
install.packages(c("ggplot2", "shiny", "rmarkdown"))
```

## How to run

1. Put every file in one folder (keep `ames.csv` there).
2. In RStudio, set that folder as the working directory:
   **Session > Set Working Directory > To Source File Location** (with any
   of the scripts open).
3. Open each script and click **Source**, in this order. Each one reads the
   output of the one before it.

| Order | File | What it does | Creates |
|---|---|---|---|
| 1 | `01_clean.R` | Cleans the data, handles NAs, adds columns | `ames_clean.csv` |
| 2 | `02_explore.R` | Answers four analysis questions with charts | `plots/` |
| 3 | `03_regression.R` | Fits the model, value gap, red flags, labels | `ames_scored.csv`, `model_results.rds`, `plots/05_residuals.png` |
| 4 | `03b_lot_area_check.R` | Tests lot size in the model on 50 splits | `lot_check.rds` |
| 5 | `04_tests.R` | Tests `recommend()` (loads `04_recommend.R`) | console output |
| 6 | `05_app_tests.R` | Tests the app's server code with typed inputs | console output |

4. Open `app.R` and click **Run App** to use the recommender.
5. To build the report, open `report.Rmd` and click **Knit**. It needs
   steps 1 to 4 to have run first.

`04_recommend.R` only defines `recommend()` and the input checks. You do
not need to run it on its own: `04_tests.R`, `app.R` and `report.Rmd` all
load it with `source("04_recommend.R")`, so the tested code is the code the
app uses.

## Using the app

- **Budget:** numbers only, in dollars (for example `200000`).
- **Minimum bedrooms and bathrooms**, and **neighborhoods** (leave empty
  for all).
- **Hide homes with red flags:** removes homes with known problems such as
  no central air, damage, or being next to a railroad.
- **How much do you care about...:** 0 to 5 for size, quality, newer home,
  and price below similar homes.
- The table shows the top 10 homes with a short note. Tick **Show red-flag
  reasons** to see the full reasons for flagged homes.

Notes in the table:

| Note | Meaning |
|---|---|
| Below similar homes | Sold 10 to 25% below what the model predicts, with no red flags |
| Low price: N red flags | Sold low, but has problems that may explain it |
| Check listing | Sold 25% or more below prediction, too large a gap to trust |

## Expected results (to check a run)

- `01_clean.R`: "Rows after cleaning: 2654"
- `03_regression.R`: adjusted R-squared about 0.9312
- `04_tests.R`: every test prints "pass" or a matching value
- `05_app_tests.R`: "18 passed, 0 failed"

## Other files

- `report.Rmd` / `report.html`: project report
- `evidence/`: screenshots from testing the app by hand
- AI interaction portfolio: separate document
