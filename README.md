# Who Will Default Next Month?

This repository contains the complete reproducible analysis for Blog Post 10. It compares a constant-rate benchmark, LASSO logistic regression, and a tuned probability random forest on the UCI Default of Credit Card Clients dataset.

## Reproduce in RStudio

1. Open `index.qmd` or `analysis.R` in RStudio.
2. Install the required packages:

```r
install.packages(c(
  "tidyverse", "readxl", "patchwork", "scales",
  "glmnet", "ranger", "jsonlite"
))
```

3. Run `source("analysis.R")` from the repository root.
4. Render the article with `quarto render index.qmd`.

The program downloads the CC BY 4.0 UCI archive when it is absent, uses a fixed stratified train/validation/test split, tunes without touching the test outcomes, and exports all analysis-ready data, predictions, performance measures, interpretability results, and figures.

The analysis is educational. It is not a deployable credit-decision system and must not be used to make autonomous lending decisions.

