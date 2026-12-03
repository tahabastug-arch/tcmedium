#' Convert a medium recipe or salt vector to an ion profile
#'
#' @description
#' Converts salt masses into a transparent ion-space profile. Macro ions and
#' micro/iron counter-ions are reported separately through \code{macro_only_mM},
#' \code{micro_iron_delta_mM}, and \code{total_mM}. Solution metrics use the
#' closed salt-dissociation model documented in the package architecture.
#'
#' @param recipe Either a \code{tc_recipe} object or a named non-negative
#'   numeric vector of salt masses in mg/L. Names must be valid salt_id values.
#' @param include_micro_counterions Logical. If \code{TRUE} (default), the
#'   active profile includes macro, iron-chelate, and micro salt contributions.
#'   If \code{FALSE}, only macro salts are active.
#'
#' @return A list of class \code{tc_ion_profile} with elements \code{source},
#'   \code{include_micro_counterions}, \code{ions}, and
#'   \code{summary_metrics}.
#'
#' @examples
#' profile <- salt_to_ions(medium_recipe("MS"))
#' profile
#' profile$summary_metrics$ionic_strength_mM
#' head(as.data.frame(profile))
#'
#' custom <- c(KNO3 = 101.103 * 10, KH2PO4 = 136.086)
#' salt_to_ions(custom, include_micro_counterions = FALSE)
#'
#' @export
salt_to_ions <- function(recipe, include_micro_counterions = TRUE) {
  check_flag(include_micro_counterions, "include_micro_counterions")

  is_recipe <- inherits(recipe, "tc_recipe")
  if (is_recipe) {
    comps <- recipe$components
    keep <- comps$component_group %in% c("macro", "iron_chelate", "micro")
    salt_ids <- comps$component_id[keep]
    mg_per_l <- comps$mg_per_l[keep]
    source <- if (identical(recipe$base, "custom")) {
      "custom_salts"
    } else {
      recipe$base
    }
    sucrose_g_l <- recipe$sucrose_g_l
    if (is.null(sucrose_g_l)) {
      sucrose_g_l <- NA_real_
    }
  } else {
    check_named_numeric(
      recipe, "recipe", allow_zero = TRUE, allow_empty = FALSE
    )
    if (!all(names(recipe) %in% .tc_salts$salt_id)) {
      bad <- setdiff(names(recipe), .tc_salts$salt_id)
      cli::cli_abort(c(
        "Unknown salt_id value(s) in {.arg recipe}.",
        "x" = "Not valid: {.val {bad}}."
      ))
    }
    salt_ids <- names(recipe)
    mg_per_l <- as.numeric(recipe)
    source <- "custom_salts"
    sucrose_g_l <- NA_real_
  }

  idx <- match(salt_ids, .tc_salts$salt_id)
  if (anyNA(idx)) {
    cli::cli_abort("A recipe salt is missing from the internal salt table.")
  }

  ion_names <- .tc_ion_names()
  A <- matrix(
    0,
    nrow = length(ion_names),
    ncol = length(salt_ids),
    dimnames = list(ion_names, salt_ids)
  )
  for (ion in ion_names) {
    A[ion, ] <- .tc_salts[[paste0("n_", ion)]][idx]
  }
  mmol <- mg_per_l / .tc_salts$mw_g_mol[idx]

  total_mM <- as.numeric(A %*% mmol)
  is_macro <- .tc_salts$role[idx] == "macro"
  if (any(is_macro)) {
    macro_only_mM <- as.numeric(
      A[, is_macro, drop = FALSE] %*% mmol[is_macro]
    )
  } else {
    macro_only_mM <- rep(0, length(ion_names))
  }
  micro_iron_delta_mM <- total_mM - macro_only_mM
  concentration_mM <- if (include_micro_counterions) {
    total_mM
  } else {
    macro_only_mM
  }

  element_aw <- .tc_element_aw()[ion_names]
  mg_per_l_element <- as.numeric(concentration_mM * element_aw)

  ions <- data.frame(
    ion = ion_names,
    charge = unname(.tc_ion_charges()[ion_names]),
    concentration_mM = concentration_mM,
    macro_only_mM = macro_only_mM,
    micro_iron_delta_mM = micro_iron_delta_mM,
    total_mM = total_mM,
    mg_per_l_element = mg_per_l_element,
    category = unname(.tc_ion_categories()[ion_names]),
    stringsAsFactors = FALSE
  )

  active <- if (include_micro_counterions) rep(TRUE, length(salt_ids)) else is_macro
  diss <- .tc_dissociation_metrics(salt_ids[active], mmol[active])

  no3 <- concentration_mM[match("NO3", ion_names)]
  nh4 <- concentration_mM[match("NH4", ion_names)]
  total_n <- no3 + nh4
  no3_nh4_ratio <- if (nh4 > 0) {
    no3 / nh4
  } else if (no3 > 0) {
    Inf
  } else {
    NA_real_
  }

  sucrose_osm <- if (!is.na(sucrose_g_l)) {
    (sucrose_g_l / 342.30) * 1000
  } else {
    NA_real_
  }
  total_osm <- if (!is.na(sucrose_osm)) {
    diss$ionic_osmolarity_mOsm_l + sucrose_osm
  } else {
    NA_real_
  }

  summary_metrics <- list(
    total_N_mM = total_n,
    no3_nh4_ratio = no3_nh4_ratio,
    cation_mEq_l = diss$cation_mEq_l,
    anion_mEq_l = diss$anion_mEq_l,
    charge_balance_mEq_l = diss$charge_balance_mEq_l,
    ionic_strength_mM = diss$ionic_strength_mM,
    ionic_strength_M = diss$ionic_strength_M,
    ionic_osmolarity_mOsm_l = diss$ionic_osmolarity_mOsm_l,
    sucrose_osmolarity_mOsm_l = sucrose_osm,
    total_ideal_osmolarity_mOsm_l = total_osm
  )

  structure(
    list(
      source = source,
      include_micro_counterions = include_micro_counterions,
      ions = ions,
      summary_metrics = summary_metrics
    ),
    class = "tc_ion_profile"
  )
}

#' @rdname salt_to_ions
#' @param x A \code{tc_ion_profile} object.
#' @param ... Additional arguments (currently unused).
#' @return \code{print()} returns \code{x} invisibly.
#' @export
print.tc_ion_profile <- function(x, ...) {
  cat("<tc_ion_profile>\n")
  cat("  Source:", x$source, "\n")
  cat("  Include micro counter-ions:",
      if (x$include_micro_counterions) "TRUE" else "FALSE", "\n")
  show <- x$ions[, c("ion", "concentration_mM", "total_mM", "category"),
                 drop = FALSE]
  print(show, row.names = FALSE, digits = 4)
  invisible(x)
}

#' @rdname salt_to_ions
#' @param object A \code{tc_ion_profile} object.
#' @return \code{summary()} returns \code{object} invisibly after printing the
#'   solution metrics and model assumptions.
#' @export
summary.tc_ion_profile <- function(object, ...) {
  cat("<tc_ion_profile summary>\n")
  cat("  Source:", object$source, "\n")
  cat("  Include micro counter-ions:",
      if (object$include_micro_counterions) "TRUE" else "FALSE", "\n")
  m <- object$summary_metrics
  cat("  Total N (mM):", format(m$total_N_mM, trim = TRUE, digits = 6), "\n")
  cat("  NO3/NH4 ratio:", format(m$no3_nh4_ratio, trim = TRUE, digits = 6), "\n")
  cat("  Cation charge (mEq/L):", format(m$cation_mEq_l, trim = TRUE, digits = 6), "\n")
  cat("  Anion charge (mEq/L):", format(m$anion_mEq_l, trim = TRUE, digits = 6), "\n")
  cat("  Charge balance (mEq/L):", format(m$charge_balance_mEq_l, trim = TRUE, digits = 6), "\n")
  cat("  Ionic strength (mM):", format(m$ionic_strength_mM, trim = TRUE, digits = 6), "\n")
  cat("  Ionic strength (M):", format(m$ionic_strength_M, trim = TRUE, digits = 6), "\n")
  cat("  Ionic osmolarity (mOsm/L):",
      format(m$ionic_osmolarity_mOsm_l, trim = TRUE, digits = 6), "\n")
  cat("  Sucrose osmolarity (mOsm/L):",
      format(m$sucrose_osmolarity_mOsm_l, trim = TRUE, digits = 6), "\n")
  cat("  Total ideal osmolarity (mOsm/L):",
      format(m$total_ideal_osmolarity_mOsm_l, trim = TRUE, digits = 6), "\n")
  cat("  Model: closed salt-dissociation speciation at pH 5.7-5.8.\n")
  cat("         FeSO4.7H2O -> Fe2+ + SO4^2-; Na2EDTA.2H2O -> 2 Na+ + H2EDTA^2-;\n")
  cat("         FeNaEDTA -> Na+ + [Fe(EDTA)]-; H3BO3 is neutral.\n")
  cat("         Osmolarity uses the ideal van't Hoff approximation.\n")
  cat("         No activity coefficients or pH-complexation solver are applied.\n")
  invisible(object)
}

#' @rdname salt_to_ions
#' @param row.names Optional row names for the returned data frame.
#' @param optional Unused; included for compatibility with
#'   \code{as.data.frame()}.
#' @return \code{as.data.frame()} returns the \code{ions} table.
#' @export
as.data.frame.tc_ion_profile <- function(x, row.names = NULL,
                                         optional = FALSE, ...) {
  out <- x$ions
  if (!is.null(row.names)) {
    rownames(out) <- row.names
  }
  out
}
