---
output: pdf_document
fontsize: 12pt
---

\thispagestyle{empty}
\today

The Editor
The R Journal
\bigskip

Dear Editor,
\bigskip

Please consider the article *Predictset: Conformal Prediction and Uncertainty Quantification in R* for publication in the R Journal.

The predictset package puts conformal prediction intervals and sets around any model in R. It covers ten methods for regression, classification, and sequential prediction: split conformal, CV+, Jackknife+, conformalized quantile regression, adaptive and regularised prediction sets, least ambiguous classifiers, Mondrian calibration for coverage within groups, weighted conformal for covariate shift, and adaptive conformal inference. CRAN has packages for parts of this, such as probably for regression within tidymodels and conformalForecast for multistep forecasts. We found none that covers regression, classification, and coverage within groups together (December 2026). The package is pure R, imports cli and rlang beyond base R, works with base model classes, ranger, xgboost, and user-defined models, and has functions to check coverage overall, by group, and by size of prediction.

The expected audience is applied statisticians, machine-learning practitioners, and researchers in forecasting, risk modelling, medical prediction, and algorithmic fairness who need intervals that hold in finite samples around models they already use. The article compares methods by averages over 200 simulated data sets, and the script that produces every number in it is in the package repository.

The manuscript has not been published in a peer-reviewed journal, is not currently under review elsewhere, and all rights to submit rest with the sole author.

\bigskip
\bigskip

Regards,
\bigskip
\bigskip

Charles Coverdale
London, United Kingdom
charles.f.coverdale@gmail.com
