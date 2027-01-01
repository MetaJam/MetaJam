<div align="center">

<img src="jamovi/icons/metajam.svg" alt="MetaJam" width="296" height="176">

# MetaJam

<!-- badges: start -->

[![DOI](https://img.shields.io/badge/DOI-10.5281%2Fzenodo.21226177-blue.svg)](https://doi.org/10.5281/zenodo.21226177)
[![License: GPL ≥ 2](https://img.shields.io/badge/License-GPL%20%E2%89%A5%202-blue.svg)](https://www.gnu.org/licenses/old-licenses/gpl-2.0.en.html)
[![R-CMD-check](https://github.com/MetaJam/MetaJam/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/MetaJam/MetaJam/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/MetaJam/MetaJam/graph/badge.svg)](https://app.codecov.io/gh/MetaJam/MetaJam)

<!-- badges: end -->

**MetaJam** is a **meta**-analysis module for **jam**ovi, powered by
the R package [meta](https://cran.r-project.org/package=meta).

**[🌐 Visit the Website](https://metajam.pages.dev)**

</div>

## Available Analyses

### Meta-Analysis

- **Two-Group:**
  - **Continuous Outcomes:** Analyze continuous outcome data using
    means, standard deviations, and sample sizes for the experimental and
    control groups.
  - **Binary Outcomes:** Analyze binary outcome data using
    event counts and sample sizes for the experimental and control groups.
  - **Incidence Rate Outcomes:** Analyze incidence rate outcome data using
    event counts and person-time for the experimental and control groups.
- **Single-Group:**
  - **Single Means:** Analyze single-group data using means, standard deviations,
    and sample sizes.
  - **Single Proportions:** Analyze single-group data using event counts and
    sample sizes.
  - **Single Incidence Rates:** Analyze single-group data using event counts and
    person-time.
- **Correlations:** Analyze correlation coefficients with sample sizes.
- **Precomputed Effect Sizes:** Analyze precomputed effect sizes with standard
  errors or confidence intervals.

### Supporting Tools

- **Forest Plot Builder:** Create customizable forest plots from effect sizes
  and confidence intervals.
- **Risk of Bias Plots:** Create summary and traffic light plots from
  risk-of-bias assessments using RoB 2, RoB 2 (cluster), ROBINS-I, ROBINS-E,
  QUADAS-2, and QUIPS.

## Meta-Analysis Features

- **Model Settings:** Fit common-effect and random-effects models with
  various effect measures and heterogeneity estimators.
- **Subgroup Analysis:** Compare effects and test for differences across
  subgroups.
- **Meta-Regression:** Fit meta-regression models to explore the effect of
  continuous and categorical predictors.
- **Leave-One-Out Analysis:** Evaluate the influence of individual studies by
  omitting them one at a time.
- **Cumulative Meta-Analysis:** Examine how the pooled effect changes as studies
  are added sequentially in a selected order.
- **Publication Bias:** Assess publication bias using funnel plots,
  trim-and-fill analysis, and the Doi plot / LFK index.

## Help & Support

Need help with MetaJam, found a bug, or have an idea to share? We'd love to hear from you:

- 💬 Join our [Telegram group](https://t.me/MetaJamGroup) to ask questions, discuss usage, and get updates
- 🐛 Open a [GitHub issue](https://github.com/MetaJam/MetaJam/issues) to report bugs or request new features
- ✉️ Email us at [metajamteam@gmail.com](mailto:metajamteam@gmail.com) if you prefer to reach us directly

## Citation & Star

If you find this module helpful for your research or work, please don't forget to **cite us** and drop a star ⭐️ on our [GitHub repository](https://github.com/MetaJam/MetaJam)! It helps a lot and motivates further development.
