# MetaJam 1.0.0

- **New Analyses:** Added Meta-Analysis of Single Incidence Rates, Meta-Analysis of Correlations, and Forest Plot Builder.
- Added the Catheter-Related Bloodstream Infections, Health and Well-Being, Subgroup Analysis, and Logistic Regression sample datasets to jamovi's Data Library.
- Upgraded the underlying meta package to version 9.1, bringing updated defaults, cleaner plots, and numerous fixes.
- Updated the default forest plot theme to the new meta version 9 style, and added the meta 8 theme to restore the previous style.
- Improved automatic spacing in forest plots to prevent overlapping text.
- In Meta-Analysis of Binary Outcomes, Mantel-Haenszel pooling no longer applies a continuity correction by default, with a new option to enable it when needed.
- Added an option to display both Classic and Hartung-Knapp random-effects confidence intervals together across all meta-analyses.
- Rebuilt meta-regression bubble plots with cleaner styling and confidence intervals shown by default, adding support for multiple continuous predictors, polynomial curves, prediction intervals, reference lines, grid lines, and legends.
- Improved warnings and messages so they appear directly above the relevant results.
- Rows with all required inputs missing are now automatically skipped with a message (making it easier to analyze multiple outcomes from the same dataset), and subgroup analyses now skip studies with missing subgroup values.
- Reorganized the MetaJam menu, refined analysis titles and forest plot spacing controls, and added suggested values to common text inputs.
- Fixed an issue where ordinal variables in meta-regression were not treated as regular categorical predictors.
- General bug fixes and improvements.

# MetaJam 0.6.0

- **New Analysis:** Added Single Proportions Meta-Analysis.
- Added the Prescription Opioid Misuse sample dataset to jamovi's Data Library.
- In jamovi 28.3 and later, all plots throughout MetaJam are now rendered as SVG instead of PNG, providing sharper, higher-quality graphics.
- Fixed an issue on Linux that caused forest plots to appear cropped.
- General bug fixes and improvements.

# MetaJam 0.5.0

- **New Analyses:** Added Single Means Meta-Analysis and Risk of Bias Plots.
- Added the Depression Severity, RoB 2, RoB 2 (cluster), ROBINS-I, ROBINS-E, QUADAS-2, and QUIPS sample datasets to jamovi's Data Library.
- Added separate left and right spacing controls for forest plots.
- Added options to choose the models used to identify missing studies and pool results in trim-and-fill analysis.
- Improved the appearance and readability of contour-enhanced funnel plots.
- Fixed an issue where forest plots briefly changed size when updating analysis options.
- General bug fixes and improvements.

# MetaJam 0.4.0

- **New Analyses:** Added Precomputed Effect Sizes Meta-Analysis and Incidence Rate Outcomes Meta-Analysis.
- Added the Environmental Tobacco Smoke, Purine Analogues, and Adjusted-Dose Warfarin sample datasets to jamovi's Data Library.
- General bug fixes and improvements.

# MetaJam 0.3.0

- Added Cumulative Meta-Analysis.
- Added the Nedocromil Sodium and BCG Vaccine sample datasets to jamovi's Data Library.
- Added citation information for MetaJam, including its Zenodo DOI.
- Fixed an issue where the first moderator added to a meta-regression was not automatically added to the model.
- Improved analysis labels and prediction interval controls.
- General bug fixes and improvements.

# MetaJam 0.2.0

- Initial release of the MetaJam module for jamovi.
- **New Analyses:** Added Continuous Outcomes Meta-Analysis and Binary Outcomes Meta-Analysis.
