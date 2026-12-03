# tcmedium

`tcmedium` provides reproducible ion-space formulation, salt-hydrate
conversion, linear-programming inverse salt optimization (`lpSolve`), plant
growth regulator (PGR) molar-mass conversion, and precipitation-safe stock
solution planning for plant tissue culture media. All chemical tables are
embedded offline in `R/sysdata.rda`.

## Installation

Install the released version from CRAN (once available):

```r
install.packages("tcmedium")
```

Or install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("tahabastug-arch/tcmedium")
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
```

For worked laboratory scenarios covering media comparisons, constrained LP
formulation, PGR salt-form conversion, and bench sheet export, see
`vignette("tcmedium-workflow", package = "tcmedium")`.

## Built-in Basal Media Reference

Full ion profiles (`include_micro_counterions = TRUE`, closed salt-dissociation
speciation):

| Medium | Primary Reference | NO3- (mM) | NH4+ (mM) | Total N (mM) | NO3:NH4 | K+ (mM) | Ca2+ (mM) | Mg2+ (mM) | SO4^2- (mM) | H2PO4- (mM) | Ionic Strength (mM) | Osmolarity (mOsm/L) |
| :--- | :--- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| **MS** | Murashige & Skoog (1962) | 39.41 | 20.61 | 60.02 | 1.91 | 20.05 | 2.99 | 1.50 | 1.73 | 1.25 | 56.9 | 94.2 |
| **B5** | Gamborg et al. (1968) | 24.73 | 2.03 | 26.76 | 12.19 | 24.73 | 1.02 | 1.01 | 2.19 | 1.09 | 36.9 | 60.5 |
| **N6** | Chu et al. (1975) | 27.99 | 7.01 | 35.00 | 3.99 | 30.94 | 1.13 | 0.75 | 4.38 | 2.94 | 48.6 | 77.8 |
| **WPM** | Lloyd & McCown (1980) | 9.71 | 5.00 | 14.70 | 1.94 | 12.61 | 3.01 | 1.50 | 7.45 | 1.25 | 39.7 | 42.5 |
| **DKW** | Driver & Kuniyuki (1984) | 34.47 | 17.69 | 52.16 | 1.95 | 19.84 | 9.35 | 3.00 | 12.27 | 1.95 | 88.4 | 101.4 |

## Citation

To cite `tcmedium` in publications, run:

```r
citation("tcmedium")
```

## License

GNU General Public License v3.0 or later (`GPL (>= 3)`), Copyright (c) 2026 Taha Baştuğ.
