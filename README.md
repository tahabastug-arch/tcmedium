# tcmedium

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24797821.svg)](https://doi.org/10.5281/zenodo.24797821)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](https://www.r-project.org/Licenses/GPL-3)

**Ion-Space Formulation, Inverse LP Optimization, and Stock Planning for Plant Tissue Culture Media**

`tcmedium` is an open-source R package (GNU GPL >= 3) designed for plant tissue culture, biotechnology, and mineral nutrition researchers who formulate, compare, and prepare *in vitro* basal media reproducibly in ion space.

## Key Capabilities

- **Verified Offline Chemical Database (`R/sysdata.rda`):** Embeds PubChem- and Crossref-verified tables covering **30 inorganic salts/hydrates** (IUPAC-checked molecular weights, CAS checksums, and 20 C aqueous solubilities), **23 PGRs, vitamins, and organics** (explicitly separating free acid/base and K/Na salt forms), and **5 classical basal media** (`MS`, `B5`, `N6`, `WPM`, and `DKW`) with zero runtime network dependencies.
- **Molar-Invariant Recipe Builder (`medium_recipe()`):** Constructs reproducible `tc_recipe` objects from standard basal media or custom salt vectors, handling hydrate substitutions (`MnSO4_4H2O -> MnSO4_H2O`, `CaCl2_2H2O -> CaCl2_anhydrous`), strength scaling, PGR supplements, and sucrose without ion drift.
- **Dual-Layer Ion-Space Conversion (`salt_to_ions()`):** Converts salt recipes into transparent ion profiles (`macro_only_mM`, `micro_iron_delta_mM`, `total_mM`) and closed salt-dissociation solution metrics (electroneutrality, ionic strength, and ideal osmolarity).
- **Inverse Linear-Programming Formulation (`solve_ion_recipe()`):** Solves target ion vectors back into bench salt recipes via `'lpSolve'` in `"exact"` mode or two-stage lexicographic weighted-L1 `"closest"` mode, with optional `Na`/`Cl` charge balancing and custom salt-pool constraints.
- **Salt-Form-Aware PGR Conversion (`pgr_convert()`):** Converts between `mg/L`, `uM`, and `mM` using exact molecular weights for free vs K/Na salt forms (`IBA_free` vs `IBA_K`, `NAA_free` vs `NAA_K`, `IAA_free` vs `IAA_K`, `24D_free` vs `24D_Na`), reporting stock pipetting volumes, solvents, and sterilization guidance.
- **Precipitation- and Solubility-Safe Stock Planning (`stock_plan()`):** Isolates incompatible `Ca2+` and `SO4^2-`/`H2PO4-` macro stocks, flags Fe:EDTA molar ratios and amber light protection, enforces a 70% 20 C aqueous solubility limit with automatic safe-factor recommendations, and separates heat-labile/filter-sterilized additives (`filter_0.22um`, `partial_loss`) for post-autoclave addition.
- **Media Comparison & Bench Sheet Export (`compare_media()`, `export_bench_sheet()`):** Compares recipes in ion space (differences and fold changes) or salt space (automatic hydrate-family mismatch flags), and exports validated stock plans to `"markdown"`, `"csv"`, or `"text"` without leaving temporary files.
- **Publication-Ready S3 `plot()` Methods:** Visualizes `tc_ion_profile`, `tc_lp_solution`, and `tc_comparison` objects using `ggplot2` when installed, with an automatic base `graphics` fallback (`engine = c("auto", "ggplot2", "base")`).
- **Bilingual Materials & Methods Generator (`generate_methods_text()`):** Produces copy-ready English (`"en"`) and Turkish (`"tr"`) methods paragraphs directly from `tc_recipe`, `tc_ion_profile`, `tc_lp_solution`, and `tc_stock_plan` objects.
- **Optional Interactive Shiny Interface (`run_app()`):** Provides a lightweight bilingual (EN/TR) 4-tab `shiny` UI for basal media and hydrate swaps, inverse LP solving, PGR/stock planning with bench-sheet downloads, and methods text generation.

## Installation

Install the released version from CRAN (once available):

```r
install.packages("tcmedium")
```

Or install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("tahabastug-arch/tcmedium", build_vignettes = TRUE)
```

## Quick Start

```r
library(tcmedium)

# 1. Build a basal recipe with molar-invariant hydrate substitution and inspect ion space
ms <- medium_recipe(
  "MS",
  hydrates = c(MnSO4_4H2O = "MnSO4_H2O", CaCl2_2H2O = "CaCl2_anhydrous"),
  sucrose_g_l = 30
)
profile <- salt_to_ions(ms)
profile

# 2. Solve an inverse ion-space target (60 mM total N at a 2:1 NO3:NH4 ratio)
target <- c(
  NO3 = 40, NH4 = 20, K = 20, Ca = 3,
  Mg = 1.5, SO4 = 1.5, H2PO4 = 1.25, Cl = 4.75
)
sol <- solve_ion_recipe(target, mode = "exact")
sol$salts

# 3. Generate a precipitation-safe, solubility-checked stock plan
plan <- stock_plan(ms, stock_factors = c(macro = 10, iron = 100, micro = 100, vitamin = 100))
plan

# 4. Convert a PGR salt form with stock pipetting volume and export a Markdown bench sheet
pgr_convert("IBA", 1, from = "mg/L", to = "uM", salt_form = "K",
            stock_conc = 1, stock_unit = "mg/mL", target_volume_ml = 1000)
bench_md <- export_bench_sheet(plan, format = "markdown", include_notes = TRUE)
cat(bench_md, "\n")

# 5. Plot ion profiles / LP fits, generate EN/TR methods text, or launch the Shiny app
plot(profile)
cat(generate_methods_text(ms, lang = "en"), "\n")
cat(generate_methods_text(ms, lang = "tr"), "\n")
if (interactive()) run_app()
```

For worked laboratory scenarios covering media comparisons, constrained LP formulation, PGR salt-form conversion, and bench sheet export, see `vignette("tcmedium-workflow", package = "tcmedium")`.

## Built-in Basal Media Reference

Full ion profiles (`include_micro_counterions = TRUE`, closed salt-dissociation speciation):

| Medium | Primary Reference | NO3- (mM) | NH4+ (mM) | Total N (mM) | NO3:NH4 | K+ (mM) | Ca2+ (mM) | Mg2+ (mM) | SO4^2- (mM) | H2PO4- (mM) | Ionic Strength (mM) | Osmolarity (mOsm/L) |
| :--- | :--- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **MS** | Murashige & Skoog (1962) | 39.41 | 20.61 | 60.02 | 1.91 | 20.05 | 2.99 | 1.50 | 1.73 | 1.25 | 56.9 | 94.2 |
| **B5** | Gamborg et al. (1968) | 24.73 | 2.03 | 26.76 | 12.19 | 24.73 | 1.02 | 1.01 | 2.19 | 1.09 | 36.9 | 60.5 |
| **N6** | Chu et al. (1975) | 27.99 | 7.01 | 35.00 | 3.99 | 30.94 | 1.13 | 0.75 | 4.38 | 2.94 | 48.6 | 77.8 |
| **WPM** | Lloyd & McCown (1980) | 9.71 | 5.00 | 14.70 | 1.94 | 12.61 | 3.01 | 1.50 | 7.45 | 1.25 | 39.7 | 42.5 |
| **DKW** | Driver & Kuniyuki (1984) | 34.47 | 17.69 | 52.16 | 1.95 | 19.84 | 9.35 | 3.00 | 12.27 | 1.95 | 88.4 | 101.4 |

## Citation

If you use `tcmedium` in published research, please cite:

> Bastug, T. (2026). *tcmedium: Ion-Space Formulation and Stock Planning for Plant Tissue Culture Media* (Version 0.1.0). Zenodo. https://doi.org/10.5281/zenodo.24797821

To cite all versions (resolving always to the latest release), use the concept DOI: https://doi.org/10.5281/zenodo.24797820. You can also retrieve the BibTeX entry directly in R via `citation("tcmedium")`.

## Validation & License

`tcmedium` v0.1.0 passes `R CMD check --as-cran` with **0 errors and 0 warnings** across **671 automated unit tests**, verifying inverse LP round-trip accuracy (`<= 7.11e-15 mM`) across all five standard basal media (`MS`, `B5`, `N6`, `WPM`, and `DKW`), molar-invariant hydrate conversions, solubility-guarded stock planning, S3 plotting, bilingual EN/TR methods text generation, and the optional Shiny app. Released under the **GNU General Public License v3.0 (GPL >= 3)**.
