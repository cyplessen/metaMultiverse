# metaMultiverse <img src="man/figures/logo.svg" align="right" height="139" alt="" />

<!-- badges: start -->
![Version](https://img.shields.io/badge/version-0.4.1-blue.svg)
[![R-CMD-check](https://github.com/cyplessen/metaMultiverse/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/cyplessen/metaMultiverse/actions/workflows/R-CMD-check.yaml)
![R](https://img.shields.io/badge/R-%E2%89%A54.1-blue)
![License](https://img.shields.io/badge/license-MIT-green.svg)
![Tests](https://img.shields.io/badge/tests-1227%20passing-brightgreen)
<!-- badges: end -->

> **Principled Multiverse Meta-Analysis in R**

`metaMultiverse` is a comprehensive toolkit for conducting multiverse meta-analyses. Rather than making arbitrary choices about analytical decisions, systematically explore how different reasonable choices affect your conclusions.

---

## ✨ Features

- 🔬 **15+ Meta-Analytic Methods**: Fixed-effects, REML, Paule-Mandel, DerSimonian-Laird, Hartung-Knapp-Sidik-Jonkman, PET-PEESE, p-uniform*, UWLS, WAAP, Three-level, RVE, and more
- 📐 **Pre/Post Designs**: Turn arm-level pre/post means and SDs into effect sizes under several metrics (post-test SMD, change-score SMD, standardized mean change, adjusted differences) and vary the metric as a "how" factor
- 🌳 **E/U/N Decision Framework**: Classify analytical decisions as Equivalent, Uncertain, or Non-equivalent
- 📊 **Beautiful Visualizations**: Specification curves and Vibration of Effects (VoE) plots
- 🔄 **Flexible Pipeline**: Clean, pipeable workflow using `%>%` or `|>`
- 📖 **Comprehensive Documentation**: Two detailed vignettes with fully executable examples
- ✅ **Well-Tested**: 1227 passing expectations in 196 tests with full integration coverage

---

## 📦 Installation

```r
# Install from GitHub
# install.packages("devtools")
devtools::install_github("cyplessen/metaMultiverse")
```

### 🎨 Interactive Shiny App

The package includes a beautiful web-based interface for point-and-click multiverse analysis:

```r
# Run the Shiny app locally
shiny::runApp(system.file("shiny", package = "metaMultiverse"))
```

**Features:**
- 🎯 Drag-and-drop data upload
- 🎨 Cosmic minimalism design
- 📊 Interactive specification curves and VoE plots
- ✨ Custom factor groupings with checkbox interface
- 📈 Real-time results table and warnings

---

## 🚀 Quick Start

```r
library(metaMultiverse)
library(dplyr)

# Load example data
data("data_digDep")

# Run a complete multiverse analysis
results <- data_digDep %>%
  check_data_multiverse() %>%                    # 1. Validate data
  define_factors(                                 # 2. Define analytical choices
    Population = "wf_3|E",                        #    E = Equivalent options
    Guidance = "wf_2|U"                           #    U = Uncertain which is best
  ) %>%
  create_multiverse_specifications(               # 3. Generate all combinations
    ma_methods = c("fe", "reml", "pm"),
    dependencies = c("aggregate", "select_max")
  ) %>%
  run_multiverse_analysis()                       # 4. Run all analyses

# Visualize results
plot_spec_curve(results)
plot_voe(results)
```

The run prints the factor setup and the size of the grid (180 specifications
for this example). Of these, 108 are unique meta-analyses with at least five
studies; the others are skipped, and each skipped or failed specification is
listed with its reason in `results$multiverse_warnings`.

---

## 🎯 The E/U/N Framework

Classify your analytical decisions to create **principled multiverses**:

| Type | Description | Example | Multiverse Impact |
|------|-------------|---------|-------------------|
| **E** (Equivalent) | Options are theoretically interchangeable | Population subgroups | Creates variations **within** multiverse |
| **U** (Uncertain) | Unclear which option is best | Outlier handling methods | Creates variations **within** multiverse |
| **N** (Non-equivalent) | Different research questions | Post-treatment vs. follow-up | Creates **separate** multiverses |

**Why this matters:** Type N factors create separate analyses rather than combining apples and oranges.

---

## 📊 Available Methods

### Standard Meta-Analysis
- `fe` - Fixed-effects
- `reml` - Restricted Maximum Likelihood with the Knapp-Hartung interval (never narrower than the normal-theory interval)
- `pm` - Paule-Mandel
- `hk-sj` - Hartung-Knapp interval with Sidik-Jonkman heterogeneity

### Publication Bias Correction
- `pet-peese` - PET-PEESE
- `pet-peese-corrected` - Corrected PET-PEESE (no negative estimates)
- `p-uniform` - p-uniform*
- `uwls` - Unrestricted Weighted Least Squares
- `waap` - Weighted Average of Adequately Powered studies

### Dependency Modeling
- `three-level` - Three-level meta-analysis
- `rve` - Robust Variance Estimation

### Bayesian
- `bayesmeta` - Bayesian meta-analysis (slow, optional)

### Registered on demand
Call `register_metafor_estimators()` once per session to add:

- `dl` - DerSimonian-Laird
- `dl_hk`, `reml_hk`, `pm_hk` - DerSimonian-Laird, REML and Paule-Mandel with the Knapp-Hartung interval (`metafor::rma(method = ..., test = "knha")`)
- `reml_z` - REML with the normal-theory (z) interval, which is what `reml` computed up to version 0.4.1

They are not registered at load so that the default method set (all registered methods) does not fill up with near-identical estimators.

**How the Knapp-Hartung (HK) interval works.** The pooled estimate stays the same; only its standard error, interval and p-value change. The variance of the pooled estimate is rescaled by how much the studies actually scatter around it, and the interval uses a t-distribution with k - 1 degrees of freedom instead of the normal distribution. This gives honest intervals when there are few studies. When the studies agree very closely the HK interval can become narrower than the standard one; the built-in `reml` uses metafor's `test = "adhoc"`, which rules that out by never letting the adjustment shrink the standard error, so its interval is never narrower than that of `reml_z`. The method is also known as HKSJ because Sidik and Jonkman described the same interval; this does not involve the Sidik-Jonkman heterogeneity estimator, which only `hk-sj` uses. The former keys `dl_hksj`, `reml_hksj` and `pm_hksj` still work with a warning. See `?register_metafor_estimators`.

---

## 📚 Documentation

### Vignettes

Get started with our comprehensive guides:

```r
# Quick introduction (recommended for beginners)
vignette("getting-started", package = "metaMultiverse")

# In-depth guide with theory and practice
vignette("multiverse-theory-practice-IMPROVED", package = "metaMultiverse")

# Decisions as justified forks, estimand cells, attrition ledger
vignette("eunx-workflow", package = "metaMultiverse")
```

### Key Topics Covered

- ✅ Complete pipeline walkthrough
- ✅ E/U/N decision type framework
- ✅ Custom factor groupings
- ✅ Multiple meta-analytic methods
- ✅ Dependency handling strategies
- ✅ Result interpretation and reporting
- ✅ Pre/post (change-score) data with the effect-size metric as a factor
- ✅ Visualization examples (static + interactive)
- ✅ Troubleshooting common issues

---

## 🎨 Visualizations

### Specification Curve

Shows all effect sizes sorted by magnitude with specification details:

```r
plot_spec_curve(results, interactive = FALSE)
```

### Vibration of Effects (VoE)

Explores the relationship between effect size and p-value:

```r
plot_voe(results, interactive = FALSE)
```

---

## 💡 Example: Custom Groupings

Sometimes you want to test specific groupings rather than all individual levels:

```r
results <- data_digDep %>%
  check_data_multiverse() %>%
  define_factors(
    Population = "wf_3|E",

    # Custom groupings using list syntax
    Guidance = list(
      column = "wf_2",
      decision = "U",
      groups = list(
        guided = "guided",
        minimal = c("minimal to no support", "automated encouragement"),
        human_support = "human encouragement"
      )
    )
  ) %>%
  create_multiverse_specifications(
    ma_methods = c("fe", "reml"),
    dependencies = "aggregate"
  ) %>%
  run_multiverse_analysis()
```

---

## 📐 Example: Pre/Post (Change-Score) Data

When trials report arm-level pre/post means and SDs rather than a finished effect size, the effect-size metric is itself an analytical decision. `run_pre_post_multiverse()` runs the standard pipeline once per metric and stacks the results:

```r
d <- data.frame(
  study = paste("Study", 1:8),
  n_1 = c(30, 40, 25, 50, 20, 35, 45, 28), n_2 = c(32, 38, 27, 48, 22, 33, 44, 30),
  pre_1_m = c(24, 22, 25, 23, 26, 21, 24, 22), pre_1_sd = 6,
  pre_2_m = c(23, 23, 24, 23, 25, 22, 24, 23), pre_2_sd = 6,
  post_1_m = c(14, 12, 15, 13, 16, 11, 14, 12), post_1_sd = 8,
  post_2_m = c(13, 12, 12, 13, 14, 12, 13, 11), post_2_sd = 8,
  rater = rep(c("clinician", "self"), 4)
)

register_metafor_estimators()   # adds dl, dl_hk, reml_hk, pm_hk, reml_z

mv <- run_pre_post_multiverse(
  d,
  which_factors = list(rater = "rater|E"),
  es_grid = data.frame(
    es_metric = c("post_smd", "change_smd_r0.5", "smc_r0.5"),
    imputed_post_sd = "borrow"
  ),
  ma_methods = c("reml", "dl_hk"),
  dependencies = "aggregate",
  k_smallest_ma = 3
)

head(mv$results[, c("es_metric", "rater", "ma_method", "b", "ci.lb", "ci.ub", "k_studies")])

# The metric and imputed-post-SD rule are drawn as how factors
plot_spec_curve(mv, interactive = FALSE)
plot_voe(mv, cutoff = 3, factors = mv$factors)
```

Metrics: `post_smd` (post-test SMD), `change_smd_r<r>` (SMD of change scores, change SD imputed under pre-post correlation `r` unless reported), `smc_r<r>` (standardized mean change, Becker 1988) and `adjusted_post_smd` (reported adjusted difference where available). `imputed_post_sd` (`borrow`, `exclude`, `change_smd`) controls how studies without a reported post SD enter the post-test metrics. `compute_pre_post_es()` gives the per-study `yi`/`vi` for a single metric.

---

## 📖 Citation

If you use `metaMultiverse` in your research, please cite:

```bibtex
@phdthesis{plessen2024multiverse,
  title={Exploring Robustness in Meta-Analytic Research: A Multiverse Approach},
  author={Plessen, Constantin Yves},
  year={2024},
  school={Vrije Universiteit Amsterdam}
}
```

**Related Publication:**
> Plessen, C. Y., Panagiotopoulou, O. M., Tong, L., Ciharova, M., & Cuijpers, P. (2024).
> Digital mental health interventions for the treatment of depression: A multiverse meta-analysis.
> *Journal of Affective Disorders, 369*, 1031-1044.
> [doi:10.1016/j.jad.2024.10.018](https://doi.org/10.1016/j.jad.2024.10.018)

---

## 🎓 Learn More

### Key References

**Multiverse Analysis:**
- Del Giudice, M., & Gangestad, S. W. (2021). A traveler's guide to the multiverse. *Advances in Methods and Practices in Psychological Science, 4*(1), 1-15.
- Steegen, S., et al. (2016). Increasing transparency through a multiverse analysis. *Perspectives on Psychological Science, 11*(5), 702-712.

**Specification Curve Analysis:**
- Simonsohn, U., Simmons, J. P., & Nelson, L. D. (2020). Specification curve analysis. *Nature Human Behaviour, 4*(11), 1208-1214.

**Multiverse Meta-Analysis:**
- Voracek, M., Kossmeier, M., & Tran, U. S. (2019). Which data to meta-analyze, and how? *Zeitschrift für Psychologie, 227*(1), 64-82.

---

## 🤝 Contributing

Contributions are welcome. See the [contributing guide](.github/CONTRIBUTING.md) for how to report problems,
set up a development environment and propose changes, and the [code of conduct](.github/CODE_OF_CONDUCT.md).

### Support and maintenance

The package is maintained by Constantin Yves Plessen (University of Graz). Questions, bug reports and
feature requests go to the [issue tracker](https://github.com/cyplessen/metaMultiverse/issues). Open issues
are reviewed at least once per quarter; bug reports are handled sooner where possible. Design decisions are made by the maintainer and discussed in the open
in issues and pull requests. Releases follow semantic versioning and are listed in the
[changelog](NEWS.md).

### Development

```r
# Clone the repository
git clone https://github.com/cyplessen/metaMultiverse.git

# Install development dependencies
devtools::install_dev_deps()

# Run tests
devtools::test()

# Build documentation
devtools::document()

# Check package
devtools::check()
```

---

## 📝 License

MIT License - see [LICENSE](LICENSE) file for details.

---

## 🙏 Acknowledgments

- Built with ❤️ by [Constantin Yves Plessen](https://constantinyvesplessen.com)
- Developed as part of PhD research at Vrije Universiteit Amsterdam
- Thanks to all contributors and users providing feedback

---

## 📬 Contact

- **Author:** Constantin Yves Plessen
- **Website:** [constantinyvesplessen.com](https://constantinyvesplessen.com)
- **GitHub:** [@cyplessen](https://github.com/cyplessen)

---

<div align="center">

**[Documentation](https://github.com/cyplessen/metaMultiverse)** •
**[Issues](https://github.com/cyplessen/metaMultiverse/issues)** •
**[Changelog](NEWS.md)**

Made with 🔬 for transparent meta-analysis

</div>
