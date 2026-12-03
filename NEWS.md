# tcmedium 0.1.0

Initial CRAN release of `tcmedium` for offline ion-space formulation and stock
solution planning in plant tissue culture.

## Key Features

- **Verified Offline Chemical Database (`R/sysdata.rda`):** Embedded reference
  tables for 30 inorganic salts (with hydrate families, IUPAC-verified
  molecular weights, CAS checksums, and 20 C aqueous solubilities), 23 PGRs,
  vitamins, and organics (distinguishing free acid/base vs K/Na salt forms),
  and five classical basal media (`MS`, `B5`, `N6`, `WPM`, and `DKW`).
- **Core Formulation, Visualization, Reporting, and App Functions:**
  - `medium_recipe()`: Constructs reproducible `tc_recipe` objects with
    molar-invariant hydrate substitution, strength scaling, custom salt
    overrides, PGR additions, and sucrose.
  - `salt_to_ions()`: Converts recipes or raw salt vectors into dual-layer
    ion profiles (`macro_only_mM`, `micro_iron_delta_mM`, `total_mM`) and
    solution metrics (charge balance, ionic strength, ideal osmolarity).
  - `solve_ion_recipe()`: Solves inverse ion-to-salt formulation via linear
    programming (`lpSolve`) in `"exact"` or two-stage lexicographic weighted-L1
    `"closest"` mode, with optional `Na`/`Cl` charge balancing.
  - `pgr_convert()`: Converts between `mg/L`, `uM`, and `mM` with explicit
    free-acid vs K/Na salt-form molecular weights and stock pipetting volumes.
  - `stock_plan()`: Plans precipitation-safe stock bottles (`Ca2+` separated
    from `SO4^2-`/`H2PO4-`, light-protected `Fe-EDTA`), enforces 70% aqueous
    solubility limits at 20 C with safe-factor recommendations, and separates
    heat-labile/filter-sterilized additives for post-autoclave addition.
  - `export_bench_sheet()`: Exports stock plans cleanly to `"markdown"`,
    `"csv"`, or `"text"` without temporary files.
  - `compare_media()`: Compares two recipes in ion space (differences and fold
    changes) or salt space (with automatic hydrate-family mismatch flags).
  - `plot()`: S3 plotting methods for `tc_ion_profile`, `tc_lp_solution`, and
    `tc_comparison` with automatic `ggplot2` graphics and a zero-dependency
    base `graphics` fallback (`engine = c("auto", "ggplot2", "base")`).
  - `generate_methods_text()`: Generates publication-ready English (`"en"`)
    and Turkish (`"tr"`) Materials and Methods prose directly from
    `tc_recipe`, `tc_ion_profile`, `tc_lp_solution`, and `tc_stock_plan`
    objects.
  - `run_app()`: Launches an optional lightweight bilingual (EN/TR) `shiny`
    application covering basal media and hydrates, inverse LP solving, PGR and
    stock planning with bench-sheet export, and methods text generation.
- **Documentation & Vignette:** Full `roxygen2` reference pages with S3
  `print()`, `summary()`, and `as.data.frame()` methods, plus an end-to-end
  workflow vignette (`vignette("tcmedium-workflow")`).
