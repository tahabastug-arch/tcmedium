#' Build a plant tissue culture medium recipe
#'
#' @description
#' Creates a reproducible \code{tc_recipe} from one of the five standard basal
#' media (MS, B5, N6, WPM, DKW) or from user-supplied custom salts. The
#' function compounds hydrate conversions, plant growth regulator (PGR)
#' additions, and sucrose into one ion-ready recipe object.
#'
#' @param base A single basal medium name: \code{"MS"}, \code{"B5"},
#'   \code{"N6"}, \code{"WPM"}, or \code{"DKW"}. Use \code{NULL} only when
#'   \code{custom_salts} is supplied.
#' @param volume_l Target medium volume in litres. Must be positive.
#' @param strength Positive strength multiplier applied only to the base
#'   medium components (\code{macro}, \code{iron_chelate}, \code{micro},
#'   \code{vitamin}, and \code{organic}). User PGRs, sucrose, and custom salts
#'   are not scaled.
#' @param hydrates Optional named character vector of hydrate swaps in the
#'   form \code{c(old_salt_id = "new_salt_id")}. Both salts must share the
#'   same \code{anhydrous_id} and identical ion stoichiometry.
#' @param pgrs Optional named positive numeric vector in mg/L, or a data frame
#'   with columns \code{compound_id}, \code{value}, and \code{unit}
#'   (\code{"mg/L"}, \code{"uM"}, or \code{"mM"}).
#' @param sucrose_g_l Optional non-negative sucrose concentration in g/L.
#' @param custom_salts Optional named non-negative numeric vector in mg/L.
#'   Names must be valid \code{salt_id} values. A value of zero removes an
#'   existing salt, a positive value overrides it, and an absent salt is
#'   appended.
#'
#' @return A list of class \code{tc_recipe} with elements \code{base},
#'   \code{volume_l}, \code{strength}, \code{sucrose_g_l}, \code{components},
#'   \code{hydrate_swaps}, and \code{metadata}.
#'
#' @examples
#' ms <- medium_recipe("MS", volume_l = 1, sucrose_g_l = 30)
#' ms
#' head(as.data.frame(ms))
#'
#' custom <- medium_recipe(
#'   base = NULL,
#'   custom_salts = c(KNO3 = 1000, KH2PO4 = 100),
#'   volume_l = 0.5
#' )
#' custom
#'
#' @export
medium_recipe <- function(base = c("MS", "B5", "N6", "WPM", "DKW"),
                          volume_l = 1,
                          strength = 1,
                          hydrates = NULL,
                          pgrs = NULL,
                          sucrose_g_l = NULL,
                          custom_salts = NULL) {
  base_choices <- c("MS", "B5", "N6", "WPM", "DKW")

  if (is.null(base)) {
    if (is.null(custom_salts) || length(custom_salts) == 0L) {
      cli::cli_abort(c(
        "{.arg base} may be NULL only when {.arg custom_salts} is supplied.",
        "i" = "Provide a basal medium name or at least one custom salt."
      ))
    }
    base <- "custom"
  } else {
    if (identical(base, base_choices)) {
      base <- base_choices[[1L]]
    }
    if (!is.character(base) || length(base) != 1L || is.na(base) ||
        !base %in% base_choices) {
      cli::cli_abort(c(
        "Invalid {.arg base}.",
        "i" = "Allowed values are: {.val {base_choices}} or NULL with custom salts."
      ))
    }
  }

  check_positive_scalar(volume_l, "volume_l")
  check_positive_scalar(strength, "strength")

  if (!is.null(custom_salts)) {
    check_named_numeric(
      custom_salts, "custom_salts",
      allow_zero = TRUE, allow_empty = TRUE
    )
    if (length(custom_salts) > 0L &&
        !all(names(custom_salts) %in% .tc_salts$salt_id)) {
      bad <- setdiff(names(custom_salts), .tc_salts$salt_id)
      cli::cli_abort(c(
        "Unknown {.arg custom_salts} name(s).",
        "x" = "Not valid salt_id values: {.val {bad}}."
      ))
    }
  }

  if (!is.null(sucrose_g_l)) {
    check_nonneg_scalar(sucrose_g_l, "sucrose_g_l")
  }

  components <- .tc_empty_components()

  if (!identical(base, "custom")) {
    sub <- .tc_media[.tc_media$medium_id == base, , drop = FALSE]
    if (nrow(sub) == 0L) {
      cli::cli_abort("No rows found in the internal medium table for {.val {base}}.")
    }
    is_salt <- sub$component_group %in% c("macro", "iron_chelate", "micro")
    sidx <- match(sub$component_id, .tc_salts$salt_id)
    pidx <- match(sub$component_id, .tc_pgrs$compound_id)
    mw <- rep(NA_real_, nrow(sub))
    role_cat <- rep(NA_character_, nrow(sub))
    steril <- rep(NA_character_, nrow(sub))

    if (any(is_salt)) {
      if (anyNA(sidx[is_salt])) {
        cli::cli_abort("A base salt is missing from the internal salt table.")
      }
      mw[is_salt] <- .tc_salts$mw_g_mol[sidx[is_salt]]
      role_cat[is_salt] <- .tc_salts$role[sidx[is_salt]]
      steril[is_salt] <- "autoclavable"
    }
    if (any(!is_salt)) {
      if (anyNA(pidx[!is_salt])) {
        cli::cli_abort("A base organic/vitamin is missing from the internal PGR table.")
      }
      mw[!is_salt] <- .tc_pgrs$mw_g_mol[pidx[!is_salt]]
      role_cat[!is_salt] <- .tc_pgrs$category[pidx[!is_salt]]
      steril[!is_salt] <- .tc_pgrs$sterilization[pidx[!is_salt]]
    }

    mg <- sub$mg_per_l * strength
    components <- data.frame(
      component_id = sub$component_id,
      component_group = sub$component_group,
      mg_per_l = mg,
      mg_for_volume = mg * volume_l,
      mw_g_mol = mw,
      mmol_per_l = mg / mw,
      role_or_category = role_cat,
      sterilization = steril,
      notes = sub$notes,
      ref_id = sub$ref_id,
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(custom_salts) && length(custom_salts) > 0L) {
    for (nm in names(custom_salts)) {
      val <- as.numeric(custom_salts[[nm]])
      pos <- match(nm, components$component_id)
      sidx <- match(nm, .tc_salts$salt_id)
      if (!is.na(pos)) {
        if (val == 0) {
          components <- components[-pos, , drop = FALSE]
        } else {
          components$mg_per_l[[pos]] <- val
          components$mg_for_volume[[pos]] <- val * volume_l
          components$mmol_per_l[[pos]] <- val / components$mw_g_mol[[pos]]
        }
      } else if (val > 0) {
        components <- rbind(
          components,
          .tc_recipe_row(
            id = nm,
            group = .tc_salts$role[[sidx]],
            mg = val,
            volume_l = volume_l,
            mw = .tc_salts$mw_g_mol[[sidx]],
            role_cat = .tc_salts$role[[sidx]],
            sterilization = "autoclavable",
            notes = "User custom salt",
            ref_id = .tc_salts$ref_id[[sidx]]
          )
        )
      }
    }
  }

  swap_list <- list()
  if (!is.null(hydrates)) {
    if (!is.character(hydrates) || is.null(names(hydrates)) ||
        anyNA(names(hydrates)) || any(!nzchar(names(hydrates))) ||
        anyNA(hydrates) || any(!nzchar(hydrates))) {
      cli::cli_abort(
        "{.arg hydrates} must be a named character vector of salt_id pairs."
      )
    }
    if (anyDuplicated(names(hydrates))) {
      cli::cli_abort("{.arg hydrates} must not contain duplicate old salt names.")
    }
    ion_cols <- paste0("n_", .tc_ion_names())
    stoich_row <- function(i) {
      as.numeric(unlist(.tc_salts[i, ion_cols, drop = FALSE],
                        use.names = FALSE))
    }
    for (old_id in names(hydrates)) {
      new_id <- hydrates[[old_id]]
      if (!old_id %in% .tc_salts$salt_id) {
        cli::cli_abort("Unknown hydrate source salt_id {.val {old_id}}.")
      }
      if (!new_id %in% .tc_salts$salt_id) {
        cli::cli_abort("Unknown hydrate target salt_id {.val {new_id}}.")
      }
      oi <- match(old_id, .tc_salts$salt_id)
      ni <- match(new_id, .tc_salts$salt_id)
      if (.tc_salts$anhydrous_id[[oi]] != .tc_salts$anhydrous_id[[ni]]) {
        old_an <- .tc_salts$anhydrous_id[[oi]]
        new_an <- .tc_salts$anhydrous_id[[ni]]
        cli::cli_abort(c(
          "Hydrate conversion must stay within one anhydrous family.",
          "x" = "{.val {old_id}} has anhydrous_id {.val {old_an}} but {.val {new_id}} has {.val {new_an}}."
        ))
      }
      if (!identical(stoich_row(oi), stoich_row(ni))) {
        cli::cli_abort(
          "Hydrate salts {.val {old_id}} and {.val {new_id}} have different ion stoichiometry."
        )
      }
      pos <- match(old_id, components$component_id)
      if (is.na(pos)) {
        cli::cli_warn(
          "Hydrate source salt {.val {old_id}} is not present in the recipe; no swap applied."
        )
        next
      }
      other <- match(new_id, components$component_id)
      if (!is.na(other) && other != pos) {
        cli::cli_abort(
          "Hydrate target salt {.val {new_id}} is already present in the recipe."
        )
      }
      mw_old <- .tc_salts$mw_g_mol[[oi]]
      mw_new <- .tc_salts$mw_g_mol[[ni]]
      old_mg <- components$mg_per_l[[pos]]
      new_mg <- old_mg * (mw_new / mw_old)
      components$component_id[[pos]] <- new_id
      components$mg_per_l[[pos]] <- new_mg
      components$mg_for_volume[[pos]] <- new_mg * volume_l
      components$mw_g_mol[[pos]] <- mw_new
      components$mmol_per_l[[pos]] <- new_mg / mw_new
      components$role_or_category[[pos]] <- .tc_salts$role[[ni]]
      swap_list[[length(swap_list) + 1L]] <- data.frame(
        from_salt = old_id,
        to_salt = new_id,
        old_mg_per_l = old_mg,
        new_mg_per_l = new_mg,
        mw_ratio = mw_new / mw_old,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(swap_list) > 0L) {
    hydrate_swaps <- do.call(rbind, swap_list)
    rownames(hydrate_swaps) <- NULL
    cli::cli_inform(
      "Applied {length(swap_list)} hydrate conversion(s) with molar invariance."
    )
  } else {
    hydrate_swaps <- data.frame(
      from_salt = character(),
      to_salt = character(),
      old_mg_per_l = numeric(),
      new_mg_per_l = numeric(),
      mw_ratio = numeric(),
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(pgrs)) {
    if (is.data.frame(pgrs)) {
      required <- c("compound_id", "value", "unit")
      if (!all(required %in% names(pgrs))) {
        cli::cli_abort(
          "A PGR data frame must contain columns {.val {required}}."
        )
      }
      if (nrow(pgrs) > 0L) {
        ids <- as.character(pgrs$compound_id)
        vals <- pgrs$value
        units <- as.character(pgrs$unit)
        if (anyNA(ids) || any(!nzchar(ids))) {
          cli::cli_abort("PGR {.field compound_id} values must be non-empty.")
        }
        if (!is.numeric(vals) || anyNA(vals) ||
            any(!is.finite(vals)) || any(vals <= 0)) {
          cli::cli_abort("PGR {.field value} must be positive and finite.")
        }
        if (!all(units %in% c("mg/L", "uM", "mM"))) {
          cli::cli_abort("PGR {.field unit} must be {.val mg/L}, {.val uM}, or {.val mM}.")
        }
        mg_vals <- numeric(length(ids))
        for (i in seq_along(ids)) {
          if (!ids[[i]] %in% .tc_pgrs$compound_id) {
            cli::cli_abort("Unknown PGR compound_id {.val {ids[[i]]}}.")
          }
          if (units[[i]] == "mg/L") {
            mg_vals[[i]] <- vals[[i]]
          } else {
            conv <- pgr_convert(
              ids[[i]], vals[[i]],
              from = units[[i]], to = "mg/L"
            )
            mg_vals[[i]] <- conv$table$mg_per_l[[1L]]
          }
        }
      } else {
        ids <- character()
        mg_vals <- numeric()
      }
    } else {
      check_named_numeric(
        pgrs, "pgrs", allow_zero = FALSE, allow_empty = TRUE
      )
      ids <- names(pgrs)
      mg_vals <- as.numeric(pgrs)
    }

    if (length(ids) > 0L && !all(ids %in% .tc_pgrs$compound_id)) {
      bad <- setdiff(ids, .tc_pgrs$compound_id)
      cli::cli_abort(c(
        "Unknown PGR {.field compound_id} value(s).",
        "x" = "Not valid: {.val {bad}}."
      ))
    }

    for (i in seq_along(ids)) {
      id <- ids[[i]]
      if (id %in% components$component_id) {
        cli::cli_abort("PGR {.val {id}} is already present in the recipe.")
      }
      pidx <- match(id, .tc_pgrs$compound_id)
      components <- rbind(
        components,
        .tc_recipe_row(
          id = id,
          group = "pgr",
          mg = mg_vals[[i]],
          volume_l = volume_l,
          mw = .tc_pgrs$mw_g_mol[[pidx]],
          role_cat = .tc_pgrs$category[[pidx]],
          sterilization = .tc_pgrs$sterilization[[pidx]],
          notes = "User-supplied PGR",
          ref_id = .tc_pgrs$ref_id[[pidx]]
        )
      )
    }
  }

  rownames(components) <- NULL

  b5_note <- if (identical(base, "B5")) {
    "B5 uses a modern Fe-EDTA equivalent (FeSO4.7H2O + Na2EDTA.2H2O) replacing the Gamborg (1968) Sequestrene 330 Fe source."
  } else {
    NA_character_
  }

  structure(
    list(
      base = base,
      volume_l = volume_l,
      strength = strength,
      sucrose_g_l = sucrose_g_l,
      components = components,
      hydrate_swaps = hydrate_swaps,
      metadata = list(
        created_with = "tcmedium",
        b5_iron_note = b5_note
      )
    ),
    class = "tc_recipe"
  )
}

# Empty component table with the canonical tc_recipe column order.
.tc_empty_components <- function() {
  data.frame(
    component_id = character(),
    component_group = character(),
    mg_per_l = numeric(),
    mg_for_volume = numeric(),
    mw_g_mol = numeric(),
    mmol_per_l = numeric(),
    role_or_category = character(),
    sterilization = character(),
    notes = character(),
    ref_id = character(),
    stringsAsFactors = FALSE
  )
}

# Construct one component row.
.tc_recipe_row <- function(id, group, mg, volume_l, mw, role_cat,
                           sterilization, notes, ref_id) {
  data.frame(
    component_id = id,
    component_group = group,
    mg_per_l = mg,
    mg_for_volume = mg * volume_l,
    mw_g_mol = mw,
    mmol_per_l = mg / mw,
    role_or_category = role_cat,
    sterilization = sterilization,
    notes = notes,
    ref_id = ref_id,
    stringsAsFactors = FALSE
  )
}

#' @rdname medium_recipe
#' @param x A \code{tc_recipe} object.
#' @param ... Additional arguments (currently unused).
#' @return \code{print()} returns \code{x} invisibly.
#' @export
print.tc_recipe <- function(x, ...) {
  cat("<tc_recipe>\n")
  cat("  Base:", x$base, "\n")
  cat("  Volume (L):", format(x$volume_l, trim = TRUE), "\n")
  cat("  Strength:", format(x$strength, trim = TRUE), "\n")
  if (is.null(x$sucrose_g_l)) {
    cat("  Sucrose (g/L): not specified\n")
  } else {
    cat("  Sucrose (g/L):", format(x$sucrose_g_l, trim = TRUE), "\n")
  }
  cat("  Components:", nrow(x$components), "\n")
  if (nrow(x$components) > 0L) {
    show_cols <- c("component_id", "component_group", "mg_per_l")
    print(x$components[, show_cols, drop = FALSE], row.names = FALSE)
  }
  if (nrow(x$hydrate_swaps) > 0L) {
    cat("  Hydrate swaps:", nrow(x$hydrate_swaps), "\n")
  }
  invisible(x)
}

#' @rdname medium_recipe
#' @param object A \code{tc_recipe} object.
#' @return \code{summary()} returns \code{object} invisibly after printing a
#'   recipe overview.
#' @export
summary.tc_recipe <- function(object, ...) {
  cat("<tc_recipe summary>\n")
  cat("  Base:", object$base, "\n")
  cat("  Volume (L):", format(object$volume_l, trim = TRUE), "\n")
  cat("  Strength:", format(object$strength, trim = TRUE), "\n")
  if (is.null(object$sucrose_g_l)) {
    cat("  Sucrose (g/L): not specified\n")
  } else {
    cat("  Sucrose (g/L):", format(object$sucrose_g_l, trim = TRUE), "\n")
  }
  if (nrow(object$components) > 0L) {
    groups <- table(object$components$component_group)
    cat("  Component groups:\n")
    for (nm in names(groups)) {
      cat("    ", nm, ": ", as.integer(groups[[nm]]), "\n", sep = "")
    }
    total_mg <- sum(object$components$mg_for_volume)
    cat("  Total component mass for recipe (mg):",
        format(total_mg, trim = TRUE), "\n")
  }
  cat("  Note: strength scales base macro, iron, micro, vitamin, and organic\n")
  cat("        components only. User PGRs, sucrose, and custom salts are not scaled.\n")
  if (nrow(object$hydrate_swaps) > 0L) {
    cat("  Hydrate swaps:\n")
    print(object$hydrate_swaps, row.names = FALSE)
  }
  invisible(object)
}

#' @rdname medium_recipe
#' @param row.names Optional row names for the returned data frame.
#' @param optional Unused; included for compatibility with
#'   \code{as.data.frame()}.
#' @return \code{as.data.frame()} returns the \code{components} table.
#' @export
as.data.frame.tc_recipe <- function(x, row.names = NULL,
                                    optional = FALSE, ...) {
  out <- x$components
  if (!is.null(row.names)) {
    rownames(out) <- row.names
  }
  out
}
