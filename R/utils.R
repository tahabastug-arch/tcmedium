# Internal helpers for tcmedium
# All functions in this file are internal (not exported).

# Canonical ion order used throughout the package.
.tc_ion_names <- function() {
  c(
    "NO3", "NH4", "K", "Ca", "Mg", "SO4", "H2PO4", "Cl", "Na",
    "Fe", "EDTA", "B", "Mn", "Zn", "Cu", "Mo", "Co", "I"
  )
}

# Macro ions used by the macro-only ion profile.
.tc_macro_ions <- function() {
  c("NO3", "NH4", "K", "Ca", "Mg", "SO4", "H2PO4", "Cl", "Na")
}

# Default macro-only salt pool for solve_ion_recipe().
# Exactly 14 deduplicated role == "macro" salts.
.tc_default_macro_lp_salts <- function() {
  ids <- c(
    "KNO3", "NH4NO3", "CaCl2_2H2O", "MgSO4_7H2O", "KH2PO4",
    "CaNO3_2_4H2O", "NH4_2_SO4", "K2SO4", "KCl",
    "NaH2PO4_H2O", "NH4H2PO4", "NaNO3", "NaCl", "Na2SO4"
  )
  idx <- match(ids, .tc_salts$salt_id)
  if (anyNA(idx)) {
    missing_ids <- ids[is.na(idx)]
    cli::cli_abort(c(
      "Internal salt table is incomplete.",
      "x" = "Missing salt_id(s): {.val {missing_ids}}."
    ))
  }
  roles <- .tc_salts$role[idx]
  if (any(roles != "macro")) {
    bad_ids <- ids[roles != "macro"]
    cli::cli_abort(c(
      "Internal macro salt pool contains non-macro salts.",
      "x" = "Unexpected role for: {.val {bad_ids}}."
    ))
  }
  ids
}

# Standard aqueous charges at pH 5.7-5.8.
# Fe and EDTA are deliberately NA because their charge depends on the
# closed salt-dissociation speciation handled by .tc_dissociation_metrics().
.tc_ion_charges <- function() {
  c(
    NO3 = -1, NH4 = 1, K = 1, Ca = 2, Mg = 2, SO4 = -2,
    H2PO4 = -1, Cl = -1, Na = 1, Fe = NA_real_, EDTA = NA_real_,
    B = 0, Mn = 2, Zn = 2, Cu = 2, Mo = -2, Co = 2, I = -1
  )
}

# IUPAC elemental atomic weights used for the elemental mg/L report.
# EDTA is an organic ligand, not a chemical element.
.tc_element_aw <- function() {
  c(
    NO3 = 14.007, NH4 = 14.007, K = 39.0983, Ca = 40.078,
    Mg = 24.305, SO4 = 32.06, H2PO4 = 30.973762, Cl = 35.45,
    Na = 22.989769, Fe = 55.845, EDTA = NA_real_, B = 10.81,
    Mn = 54.938044, Zn = 65.38, Cu = 63.546, Mo = 95.95,
    Co = 58.933194, I = 126.90447
  )
}

# Ion category lookup following the architecture specification.
.tc_ion_categories <- function() {
  out <- c(
    NO3 = "macro_anion", NH4 = "macro_cation", K = "macro_cation",
    Ca = "macro_cation", Mg = "macro_cation", SO4 = "macro_anion",
    H2PO4 = "macro_anion", Cl = "macro_anion", Na = "macro_cation",
    Fe = "micro_or_chelate", EDTA = "micro_or_chelate",
    B = "micro_or_chelate", Mn = "micro_or_chelate",
    Zn = "micro_or_chelate", Cu = "micro_or_chelate",
    Mo = "micro_or_chelate", Co = "micro_or_chelate",
    I = "micro_or_chelate"
  )
  out[.tc_ion_names()]
}

# Validate a single positive finite numeric scalar.
check_positive_scalar <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x <= 0) {
    cli::cli_abort(
      "{.arg {arg}} must be a single positive finite number."
    )
  }
  invisible(x)
}

# Validate a single non-negative finite numeric scalar.
check_nonneg_scalar <- function(x, arg) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) ||
      !is.finite(x) || x < 0) {
    cli::cli_abort(
      "{.arg {arg}} must be a single non-negative finite number."
    )
  }
  invisible(x)
}

# Validate a single non-missing logical flag.
check_flag <- function(x, arg) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    cli::cli_abort("{.arg {arg}} must be TRUE or FALSE.")
  }
  invisible(x)
}

# Validate a named numeric vector.
check_named_numeric <- function(x, arg, allow_zero = TRUE,
                                allow_empty = FALSE) {
  if (!is.numeric(x)) {
    cli::cli_abort("{.arg {arg}} must be a numeric vector.")
  }
  if (length(x) == 0L) {
    if (!allow_empty) {
      cli::cli_abort("{.arg {arg}} must not be empty.")
    }
    return(invisible(x))
  }
  nm <- names(x)
  if (is.null(nm) || anyNA(nm) || any(!nzchar(nm))) {
    cli::cli_abort("{.arg {arg}} must be a named numeric vector.")
  }
  if (anyDuplicated(nm)) {
    cli::cli_abort("{.arg {arg}} must not contain duplicate names.")
  }
  if (anyNA(x) || any(!is.finite(x))) {
    cli::cli_abort("{.arg {arg}} must contain only finite values.")
  }
  if (allow_zero) {
    if (any(x < 0)) {
      cli::cli_abort("{.arg {arg}} must contain only non-negative values.")
    }
  } else if (any(x <= 0)) {
    cli::cli_abort("{.arg {arg}} must contain only positive values.")
  }
  invisible(x)
}

# Resolve an argument that uses the match.arg() convention while always
# failing through cli::cli_abort().
.tc_choice <- function(x, choices, arg) {
  if (length(x) == length(choices) && identical(x, choices)) {
    return(choices[[1L]])
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) ||
      !x %in% choices) {
    cli::cli_abort(c(
      "Invalid value for {.arg {arg}}.",
      "i" = "Allowed values are: {.val {choices}}."
    ))
  }
  x
}

# Closed salt-dissociation solution metrics.
#
# Macro and micro salts contribute their tabulated ion stoichiometry.
# Boric acid is neutral H3BO3 at pH 5.7-5.8 (z = 0) but is counted as one
# osmotic species. Iron-chelate salts use the closed speciation:
#   FeSO4_7H2O       -> Fe2+ (z = +2) + SO4^2- (z = -2), 2 species
#   Na2EDTA_2H2O     -> 2 Na+ + H2EDTA^2-, 3 species
#   FeNaEDTA_*       -> Na+ + [Fe(EDTA)]-, 2 species
.tc_dissociation_metrics <- function(salt_ids, mmol_per_l) {
  if (!is.character(salt_ids) || !is.numeric(mmol_per_l) ||
      length(salt_ids) != length(mmol_per_l)) {
    cli::cli_abort("Salt IDs and mmol/L values must have equal lengths.")
  }
  if (anyNA(mmol_per_l) || any(!is.finite(mmol_per_l)) ||
      any(mmol_per_l < 0)) {
    cli::cli_abort("mmol/L values must be finite and non-negative.")
  }

  z <- .tc_ion_charges()
  z[is.na(z)] <- 0
  ion_names <- .tc_ion_names()

  cation_meq <- 0
  anion_meq <- 0
  ionic_strength <- 0
  osmotic <- 0

  for (k in seq_along(salt_ids)) {
    sid <- salt_ids[[k]]
    conc <- mmol_per_l[[k]]
    if (conc == 0) {
      next
    }
    idx <- match(sid, .tc_salts$salt_id)
    if (is.na(idx)) {
      cli::cli_abort("Unknown salt_id {.val {sid}}.")
    }
    role <- .tc_salts$role[[idx]]

    if (role %in% c("macro", "micro")) {
      for (ion in ion_names) {
        n <- .tc_salts[[paste0("n_", ion)]][[idx]]
        if (is.na(n) || n <= 0) {
          next
        }
        amount <- conc * n
        zi <- z[[ion]]
        osmotic <- osmotic + amount
        ionic_strength <- ionic_strength + 0.5 * amount * zi^2
        if (zi > 0) {
          cation_meq <- cation_meq + amount * zi
        } else if (zi < 0) {
          anion_meq <- anion_meq + amount * abs(zi)
        }
      }
    } else if (role == "iron_chelate") {
      if (sid == "FeSO4_7H2O") {
        osmotic <- osmotic + 2 * conc
        ionic_strength <- ionic_strength + 4 * conc
        cation_meq <- cation_meq + 2 * conc
        anion_meq <- anion_meq + 2 * conc
      } else if (sid == "Na2EDTA_2H2O") {
        osmotic <- osmotic + 3 * conc
        ionic_strength <- ionic_strength + 3 * conc
        cation_meq <- cation_meq + 2 * conc
        anion_meq <- anion_meq + 2 * conc
      } else if (startsWith(sid, "FeNaEDTA_")) {
        osmotic <- osmotic + 2 * conc
        ionic_strength <- ionic_strength + conc
        cation_meq <- cation_meq + conc
        anion_meq <- anion_meq + conc
      } else {
        cli::cli_abort("Unsupported iron-chelate salt {.val {sid}}.")
      }
    } else {
      cli::cli_abort("Unsupported salt role {.val {role}} for {.val {sid}}.")
    }
  }

  list(
    cation_mEq_l = cation_meq,
    anion_mEq_l = anion_meq,
    charge_balance_mEq_l = cation_meq - anion_meq,
    ionic_strength_mM = ionic_strength,
    ionic_strength_M = ionic_strength / 1000,
    ionic_osmolarity_mOsm_l = osmotic
  )
}
