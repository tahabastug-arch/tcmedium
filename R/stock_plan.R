#' Plan precipitation-safe stock solutions for a medium recipe
#'
#' @description
#' Converts a \code{tc_recipe} into a bench-ready stock plan. Macro salts are
#' split into Ca, SO4/PO4, and neutral-N bottles by default. Iron chelate,
#' micro, autoclaved vitamin/organic, and autoclaved PGR bottles are planned
#' separately, while filter-sterilized and heat-sensitive components are moved
#' to a post-autoclave addition table. A 70 percent solubility safety check is
#' applied to every salt with tabulated 20 C solubility.
#'
#' @param recipe A \code{tc_recipe} object.
#' @param stock_factors Named positive numeric vector with keys \code{macro},
#'   \code{iron}, \code{micro}, and \code{vitamin}. Missing keys are filled
#'   from the defaults.
#' @param stock_volume_ml Volume of each stock bottle in mL.
#' @param split_incompatible Logical. If \code{TRUE} (default), Ca and
#'   SO4/PO4 macro salts are placed in separate bottles.
#' @param solubility_safety Safety fraction of the 20 C solubility, in
#'   \code{(0, 1]}.
#'
#' @return A list of class \code{tc_stock_plan} with elements
#'   \code{recipe_base}, \code{target_medium_volume_l}, \code{stock_volume_ml},
#'   \code{stock_factors}, \code{split_incompatible},
#'   \code{solubility_safety}, \code{bottles}, \code{weighing_table},
#'   \code{post_autoclave}, \code{iron_check}, and \code{warnings}.
#'
#' @examples
#' plan <- stock_plan(medium_recipe("MS"))
#' plan
#' head(as.data.frame(plan))
#'
#' @export
stock_plan <- function(recipe,
                       stock_factors = c(
                         macro = 10, iron = 100,
                         micro = 100, vitamin = 100
                       ),
                       stock_volume_ml = 1000,
                       split_incompatible = TRUE,
                       solubility_safety = 0.70) {
  if (!inherits(recipe, "tc_recipe")) {
    cli::cli_abort("{.arg recipe} must be a tc_recipe object.")
  }
  check_positive_scalar(stock_volume_ml, "stock_volume_ml")
  check_flag(split_incompatible, "split_incompatible")
  if (!is.numeric(solubility_safety) || length(solubility_safety) != 1L ||
      is.na(solubility_safety) || !is.finite(solubility_safety) ||
      solubility_safety <= 0 || solubility_safety > 1) {
    cli::cli_abort(
      "{.arg solubility_safety} must be a single number in (0, 1]."
    )
  }

  defaults <- c(macro = 10, iron = 100, micro = 100, vitamin = 100)
  if (!is.numeric(stock_factors) || is.null(names(stock_factors)) ||
      anyNA(names(stock_factors)) || any(!nzchar(names(stock_factors)))) {
    cli::cli_abort(
      "{.arg stock_factors} must be a named numeric vector."
    )
  }
  if (anyDuplicated(names(stock_factors))) {
    cli::cli_abort("{.arg stock_factors} must not contain duplicate names.")
  }
  if (anyNA(stock_factors) || any(!is.finite(stock_factors)) ||
      any(stock_factors <= 0)) {
    cli::cli_abort(
      "{.arg stock_factors} must contain only positive finite values."
    )
  }
  unknown <- setdiff(names(stock_factors), names(defaults))
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "Unknown {.arg stock_factors} name(s).",
      "x" = "Not valid: {.val {unknown}}.",
      "i" = "Allowed keys: {.val {names(defaults)}}."
    ))
  }
  filled_factors <- defaults
  filled_factors[names(stock_factors)] <- stock_factors

  comp <- recipe$components
  n_comp <- nrow(comp)
  warnings <- character()

  comp$formula_or_name <- comp$component_id
  sidx <- match(comp$component_id, .tc_salts$salt_id)
  pidx <- match(comp$component_id, .tc_pgrs$compound_id)
  if (any(!is.na(pidx))) {
    comp$formula_or_name[!is.na(pidx)] <-
      .tc_pgrs$common_name[pidx[!is.na(pidx)]]
  }
  if (any(!is.na(sidx))) {
    comp$formula_or_name[!is.na(sidx)] <-
      .tc_salts$formula[sidx[!is.na(sidx)]]
  }

  post_flag <- comp$sterilization %in% c("filter_0.22um", "partial_loss")
  pre <- !post_flag

  comp$bottle_id <- NA_character_
  comp$factor_x <- NA_real_
  comp$timing <- ifelse(post_flag, "post_autoclave", "pre_autoclave")

  compat <- rep(NA_character_, n_comp)
  if (any(!is.na(sidx))) {
    compat[!is.na(sidx)] <-
      .tc_salts$stock_compat_group[sidx[!is.na(sidx)]]
  }

  macro <- comp$component_group == "macro"
  if (split_incompatible) {
    comp$bottle_id[macro & compat == "macro_Ca"] <- "Macro_A_Ca"
    comp$bottle_id[macro & compat == "macro_SO4_PO4"] <-
      "Macro_B_SO4_PO4"
    comp$bottle_id[macro & compat == "macro_N_neutral"] <-
      "Macro_C_N_neutral"
  } else {
    comp$bottle_id[macro] <- "Macro_Combined"
  }
  comp$bottle_id[comp$component_group == "iron_chelate"] <- "Iron_Chelate"
  comp$bottle_id[comp$component_group == "micro"] <- "Micro"
  comp$bottle_id[
    pre & comp$component_group %in% c("vitamin", "organic")
  ] <- "Vitamins_Autoclavable"
  comp$bottle_id[pre & comp$component_group == "pgr"] <-
    "PGR_Autoclavable"

  if (any(pre & is.na(comp$bottle_id))) {
    bad <- unique(comp$component_id[pre & is.na(comp$bottle_id)])
    cli::cli_abort(c(
      "Some components could not be assigned to a stock bottle.",
      "x" = "Unassigned: {.val {bad}}."
    ))
  }

  precip_risk <- FALSE
  if (!split_incompatible) {
    has_ca <- any(macro & compat == "macro_Ca", na.rm = TRUE)
    has_po4 <- any(macro & compat == "macro_SO4_PO4", na.rm = TRUE)
    if (has_ca && has_po4) {
      precip_risk <- TRUE
      msg <- paste0(
        "split_incompatible = FALSE places Ca and SO4/PO4 salts in one ",
        "bottle; CaSO4 and Ca3(PO4)2 precipitation risk is high."
      )
      cli::cli_warn(msg)
      warnings <- c(warnings, msg)
    }
  }

  pgr_factor <- filled_factors[["vitamin"]]
  pgr_pre <- pre & comp$component_group == "pgr"
  if (any(pgr_pre)) {
    pp_idx <- match(comp$component_id[pgr_pre], .tc_pgrs$compound_id)
    conc <- .tc_pgrs$typical_stock_conc[pp_idx]
    unit <- .tc_pgrs$stock_unit[pp_idx]
    mw <- .tc_pgrs$mw_g_mol[pp_idx]
    stock_mg_l <- rep(NA_real_, length(conc))
    stock_mg_l[unit == "mg/mL"] <- conc[unit == "mg/mL"] * 1000
    stock_mg_l[unit == "mg/L"] <- conc[unit == "mg/L"]
    stock_mg_l[unit == "mM"] <- conc[unit == "mM"] * mw[unit == "mM"]
    stock_mg_l[unit == "uM"] <- conc[unit == "uM"] * mw[unit == "uM"] / 1000
    ratios <- stock_mg_l / comp$mg_per_l[pgr_pre]
    ratios <- ratios[is.finite(ratios) & ratios > 0]
    if (length(ratios) > 0L) {
      pgr_factor <- max(1, min(ratios))
    }
  }

  for (i in which(pre)) {
    if (comp$component_group[[i]] == "pgr") {
      comp$factor_x[[i]] <- pgr_factor
    } else if (comp$component_group[[i]] == "macro") {
      comp$factor_x[[i]] <- filled_factors[["macro"]]
    } else if (comp$component_group[[i]] == "iron_chelate") {
      comp$factor_x[[i]] <- filled_factors[["iron"]]
    } else if (comp$component_group[[i]] == "micro") {
      comp$factor_x[[i]] <- filled_factors[["micro"]]
    } else {
      comp$factor_x[[i]] <- filled_factors[["vitamin"]]
    }
  }

  # Fe:EDTA molar balance across all recipe salts.
  has_salt <- !is.na(sidx)
  fe_mmol <- sum(comp$mmol_per_l[has_salt] * .tc_salts$n_Fe[sidx[has_salt]])
  edta_mmol <- sum(
    comp$mmol_per_l[has_salt] * .tc_salts$n_EDTA[sidx[has_salt]]
  )
  fe_edta_ratio <- if (edta_mmol > 0) {
    fe_mmol / edta_mmol
  } else if (fe_mmol > 0) {
    Inf
  } else {
    NA_real_
  }
  balanced <- (fe_mmol <= 1e-12 && edta_mmol <= 1e-12) ||
    (fe_mmol > 1e-12 && edta_mmol > 1e-12 &&
       abs(fe_mmol / edta_mmol - 1) <= 0.05)

  if (all(c("FeSO4_7H2O", "Na2EDTA_2H2O") %in% comp$component_id)) {
    iron_note <- paste0(
      "Dissolve FeSO4.7H2O and Na2EDTA.2H2O together in warm water ",
      "(60-70 C) to form the Fe-EDTA chelate before combining."
    )
  } else if (any(startsWith(comp$component_id, "FeNaEDTA_"))) {
    iron_note <- paste0(
      "Dissolve pre-chelated FeNaEDTA directly in water; no separate ",
      "chelation step is required."
    )
  } else {
    iron_note <- "No iron-chelate salt is present."
  }

  if (!balanced) {
    msg <- paste0(
      "Fe:EDTA molar ratio is ", format(fe_edta_ratio, digits = 6),
      " (Fe = ", format(fe_mmol, digits = 6), " mM, EDTA = ",
      format(edta_mmol, digits = 6),
      " mM); target is 1.0 +/- 0.05."
    )
    cli::cli_warn(msg)
    warnings <- c(warnings, msg)
  }

  wp <- comp[pre, , drop = FALSE]
  w_sidx <- match(wp$component_id, .tc_salts$salt_id)
  sol <- .tc_salts$solubility_g_l_20c[w_sidx]
  stock_conc_g_l <- wp$factor_x * (wp$mg_per_l / 1000)
  weigh_g <- stock_conc_g_l * (stock_volume_ml / 1000)
  weigh_mg <- weigh_g * 1000

  n_wp <- nrow(wp)
  safe_limit <- rep(NA_real_, n_wp)
  pct_sol <- rep(NA_real_, n_wp)
  max_factor <- rep(NA_real_, n_wp)
  sol_status <- rep("UNKNOWN", n_wp)
  valid <- !is.na(sol) & wp$mg_per_l > 0
  if (any(valid)) {
    safe_limit[valid] <- solubility_safety * sol[valid]
    pct_sol[valid] <- 100 * stock_conc_g_l[valid] / sol[valid]
    max_factor[valid] <- safe_limit[valid] /
      (wp$mg_per_l[valid] / 1000)
    sol_status[valid] <- ifelse(
      stock_conc_g_l[valid] > safe_limit[valid],
      "EXCEEDS_SAFE_LIMIT", "OK"
    )
  }

  weighing_table <- data.frame(
    bottle_id = wp$bottle_id,
    component_id = wp$component_id,
    formula_or_name = wp$formula_or_name,
    mg_per_l_1x = wp$mg_per_l,
    stock_conc_g_l = stock_conc_g_l,
    weigh_g_for_stock = weigh_g,
    weigh_mg_for_stock = weigh_mg,
    solubility_g_l_20c = sol,
    safe_limit_g_l = safe_limit,
    pct_of_solubility = pct_sol,
    max_safe_factor_x = max_factor,
    solubility_status = sol_status,
    sterilization = wp$sterilization,
    stringsAsFactors = FALSE
  )

  exceed_rows <- which(weighing_table$solubility_status ==
                         "EXCEEDS_SAFE_LIMIT")
  for (r in exceed_rows) {
    req_factor <- weighing_table$stock_conc_g_l[[r]] /
      (weighing_table$mg_per_l_1x[[r]] / 1000)
    msg <- paste0(
      "Solubility safety exceeded for ",
      weighing_table$component_id[[r]], ": requested ",
      format(req_factor, digits = 4), "x gives ",
      format(weighing_table$stock_conc_g_l[[r]], digits = 4),
      " g/L, above the safe limit of ",
      format(weighing_table$safe_limit_g_l[[r]], digits = 4),
      " g/L. Recommended maximum factor: ",
      floor(weighing_table$max_safe_factor_x[[r]]), "x."
    )
    cli::cli_warn(msg)
    warnings <- c(warnings, msg)
  }

  bottle_order <- c(
    "Macro_A_Ca", "Macro_B_SO4_PO4", "Macro_C_N_neutral",
    "Macro_Combined", "Iron_Chelate", "Micro",
    "Vitamins_Autoclavable", "PGR_Autoclavable"
  )
  present <- bottle_order[bottle_order %in% unique(weighing_table$bottle_id)]

  bottle_labels <- c(
    "Macro_A_Ca" = "Macro A (Ca)",
    "Macro_B_SO4_PO4" = "Macro B (SO4/PO4)",
    "Macro_C_N_neutral" = "Macro C (N neutral)",
    "Macro_Combined" = "Macro combined",
    "Iron_Chelate" = "Iron chelate",
    "Micro" = "Micro",
    "Vitamins_Autoclavable" = "Vitamins (autoclavable)",
    "PGR_Autoclavable" = "PGR (autoclavable)"
  )
  bottle_storage <- c(
    "Macro_A_Ca" = "4 C",
    "Macro_B_SO4_PO4" = "4 C",
    "Macro_C_N_neutral" = "4 C",
    "Macro_Combined" = "4 C",
    "Iron_Chelate" = "4 C, amber bottle (light-protected)",
    "Micro" = "4 C",
    "Vitamins_Autoclavable" = "4 C",
    "PGR_Autoclavable" = "-20 C or 4 C"
  )

  bottles_list <- vector("list", length(present))
  for (k in seq_along(present)) {
    bid <- present[[k]]
    rows <- weighing_table$bottle_id == bid
    fac <- weighing_table$stock_conc_g_l[rows] /
      (weighing_table$mg_per_l_1x[rows] / 1000)
    fac <- fac[is.finite(fac) & fac > 0]
    factor_x <- if (length(fac) > 0L) fac[[1L]] else NA_real_

    row_max <- weighing_table$max_safe_factor_x[rows]
    row_max <- row_max[is.finite(row_max)]
    max_safe <- if (length(row_max) > 0L) min(row_max) else NA_real_
    sol_ok <- !any(weighing_table$solubility_status[rows] ==
                     "EXCEEDS_SAFE_LIMIT")

    note <- switch(
      bid,
      "Macro_A_Ca" = "Keep separate from SO4/PO4 stock to avoid CaSO4 precipitation.",
      "Macro_B_SO4_PO4" = "Keep separate from Ca stock to avoid CaSO4 and Ca3(PO4)2 precipitation.",
      "Macro_C_N_neutral" = "Neutral nitrate/chloride macro salt stock.",
      "Macro_Combined" = "Combined macro stock; monitor for precipitation.",
      "Iron_Chelate" = iron_note,
      "Micro" = "Store at 4 C; inspect for precipitate before use.",
      "Vitamins_Autoclavable" = "Autoclavable vitamin/organic stock; store at 4 C.",
      "PGR_Autoclavable" = "Autoclavable PGR stock; verify heat stability.",
      "Stock bottle."
    )
    if (bid == "Macro_Combined" && precip_risk) {
      note <- paste0(
        note,
        " CaSO4/Ca3(PO4)2 precipitation risk is elevated."
      )
    }

    bottles_list[[k]] <- data.frame(
      bottle_id = bid,
      label = unname(bottle_labels[[bid]]),
      stock_factor_x = factor_x,
      stock_volume_ml = stock_volume_ml,
      aliquot_ml_per_l_medium = 1000 / factor_x,
      aliquot_ml_for_recipe = (1000 / factor_x) * recipe$volume_l,
      timing = "pre_autoclave",
      storage = unname(bottle_storage[[bid]]),
      light_protected = identical(bid, "Iron_Chelate"),
      max_safe_factor_x = max_safe,
      solubility_ok = sol_ok,
      notes = note,
      stringsAsFactors = FALSE
    )
  }

  if (length(bottles_list) > 0L) {
    bottles <- do.call(rbind, bottles_list)
    rownames(bottles) <- NULL
  } else {
    bottles <- data.frame(
      bottle_id = character(),
      label = character(),
      stock_factor_x = numeric(),
      stock_volume_ml = numeric(),
      aliquot_ml_per_l_medium = numeric(),
      aliquot_ml_for_recipe = numeric(),
      timing = character(),
      storage = character(),
      light_protected = logical(),
      max_safe_factor_x = numeric(),
      solubility_ok = logical(),
      notes = character(),
      stringsAsFactors = FALSE
    )
  }

  pp <- comp[post_flag, , drop = FALSE]
  n_post <- nrow(pp)
  if (n_post > 0L) {
    pp_idx <- match(pp$component_id, .tc_pgrs$compound_id)
    conc <- .tc_pgrs$typical_stock_conc[pp_idx]
    unit <- .tc_pgrs$stock_unit[pp_idx]
    mw <- .tc_pgrs$mw_g_mol[pp_idx]
    solvent <- .tc_pgrs$default_solvent[pp_idx]

    stock_mg_l <- rep(NA_real_, n_post)
    sel <- !is.na(unit) & unit == "mg/mL"
    stock_mg_l[sel] <- conc[sel] * 1000
    sel <- !is.na(unit) & unit == "mg/L"
    stock_mg_l[sel] <- conc[sel]
    sel <- !is.na(unit) & unit == "mM"
    stock_mg_l[sel] <- conc[sel] * mw[sel]
    sel <- !is.na(unit) & unit == "uM"
    stock_mg_l[sel] <- conc[sel] * mw[sel] / 1000

    mg_for_recipe <- pp$mg_per_l * recipe$volume_l
    aliquot_ml <- ifelse(
      !is.na(stock_mg_l) & stock_mg_l > 0,
      (mg_for_recipe / stock_mg_l) * 1000,
      NA_real_
    )
    aliquot_ul <- aliquot_ml * 1000

    note <- vapply(seq_len(n_post), function(i) {
      base_note <- if (pp$sterilization[[i]] == "partial_loss") {
        paste0(
          "Add after autoclaving through a 0.22 um filter into cooled ",
          "(~50-55 C) medium; partial thermal degradation may occur, ",
          "so minimize heat exposure."
        )
      } else {
        paste0(
          "Filter-sterilize through a 0.22 um syringe filter into cooled ",
          "(~50-55 C) autoclaved medium."
        )
      }
      if (!is.na(solvent[[i]])) {
        paste0(base_note, " Default solvent: ", solvent[[i]], ".")
      } else {
        base_note
      }
    }, character(1))

    post_autoclave <- data.frame(
      component_id = pp$component_id,
      common_name = pp$formula_or_name,
      component_group = pp$component_group,
      sterilization = pp$sterilization,
      mg_per_l_1x = pp$mg_per_l,
      mg_for_recipe = mg_for_recipe,
      typical_stock_conc = conc,
      stock_unit = unit,
      default_solvent = solvent,
      aliquot_ul_for_recipe = aliquot_ul,
      note = note,
      timing = rep("post_autoclave", n_post),
      stringsAsFactors = FALSE
    )
  } else {
    post_autoclave <- data.frame(
      component_id = character(),
      common_name = character(),
      component_group = character(),
      sterilization = character(),
      mg_per_l_1x = numeric(),
      mg_for_recipe = numeric(),
      typical_stock_conc = numeric(),
      stock_unit = character(),
      default_solvent = character(),
      aliquot_ul_for_recipe = numeric(),
      note = character(),
      timing = character(),
      stringsAsFactors = FALSE
    )
  }

  heat_ids <- comp$component_id[
    post_flag & comp$sterilization == "partial_loss"
  ]
  if (length(heat_ids) > 0L) {
    warnings <- c(
      warnings,
      paste0(
        "Heat-sensitive components with partial loss risk: ",
        paste(heat_ids, collapse = ", "),
        ". Add post-autoclave and minimize heat exposure."
      )
    )
  }

  iron_check <- list(
    fe_mmol_l = fe_mmol,
    edta_mmol_l = edta_mmol,
    fe_edta_ratio = fe_edta_ratio,
    balanced = balanced,
    note = iron_note
  )

  structure(
    list(
      recipe_base = recipe$base,
      target_medium_volume_l = recipe$volume_l,
      stock_volume_ml = stock_volume_ml,
      stock_factors = filled_factors,
      split_incompatible = split_incompatible,
      solubility_safety = solubility_safety,
      bottles = bottles,
      weighing_table = weighing_table,
      post_autoclave = post_autoclave,
      iron_check = iron_check,
      warnings = warnings
    ),
    class = "tc_stock_plan"
  )
}

# Minimal markdown table renderer used by export_bench_sheet().
.tc_md_table <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return("_No rows._")
  }
  cols <- names(df)
  header <- paste0("| ", paste(cols, collapse = " | "), " |")
  sep <- paste0("| ", paste(rep("---", length(cols)), collapse = " | "), " |")
  rows <- vapply(seq_len(nrow(df)), function(i) {
    vals <- vapply(df, function(col) as.character(col[[i]]), character(1))
    paste0("| ", paste(vals, collapse = " | "), " |")
  }, character(1))
  paste(c(header, sep, rows), collapse = "\n")
}

#' Export a bench sheet for a stock plan
#'
#' @description
#' Renders a \code{tc_stock_plan} as a single character string in markdown,
#' CSV, or plain text format. The CSV format is written through an in-memory
#' text connection, so no temporary files are left behind.
#'
#' @param plan A \code{tc_stock_plan} object.
#' @param format Output format: \code{"markdown"}, \code{"csv"}, or
#'   \code{"text"}.
#' @param include_notes Logical. If \code{TRUE}, storage, iron-chelation,
#'   solubility, and post-autoclave notes are appended (for \code{"markdown"}
#'   and \code{"text"}) or serialized as a \code{bottle_notes} column (for
#'   \code{"csv"}).
#'
#' @return A single character string.
#'
#' @examples
#' plan <- stock_plan(medium_recipe("MS"))
#' cat(export_bench_sheet(plan, format = "text"), "\n")
#'
#' @export
export_bench_sheet <- function(plan,
                               format = c("markdown", "csv", "text"),
                               include_notes = TRUE) {
  if (!inherits(plan, "tc_stock_plan")) {
    cli::cli_abort("{.arg plan} must be a tc_stock_plan object.")
  }
  format <- .tc_choice(format, c("markdown", "csv", "text"), "format")
  check_flag(include_notes, "include_notes")

  if (format == "csv") {
    csv_df <- plan$weighing_table
    if (include_notes) {
      b_idx <- match(csv_df$bottle_id, plan$bottles$bottle_id)
      b_notes <- ifelse(is.na(b_idx), "", plan$bottles$notes[b_idx])
      b_storage <- ifelse(is.na(b_idx), "", plan$bottles$storage[b_idx])
      csv_df$bottle_notes <- paste0(
        "Storage: ", b_storage, "; ", b_notes
      )
    }
    csv_out <- character()
    con <- textConnection("csv_out", "w", local = TRUE)
    utils::write.csv(csv_df, file = con, row.names = FALSE)
    close(con)
    return(paste(csv_out, collapse = "\n"))
  }

  notes <- c(
    "- Store macro, micro, and vitamin stocks at 4 C.",
    "- Store the iron-chelate stock at 4 C in an amber, light-protected bottle.",
    paste0("- Iron chelation: ", plan$iron_check$note),
    paste0(
      "- Solubility safety margin (", round(100 * plan$solubility_safety),
      "% of 20 C single-salt solubility) accounts for multi-salt common-ion ",
      "effects and 4 C refrigerator storage."
    ),
    paste0(
      "- Post-autoclave additions: filter-sterilize through 0.22 um into ",
      "cooled (~50-55 C) medium; minimize heat exposure for partial-loss ",
      "compounds."
    )
  )
  if (length(plan$warnings) > 0L) {
    notes <- c(notes, paste0("- Warning: ", plan$warnings))
  }

  if (format == "markdown") {
    bottle_cols <- c(
      "bottle_id", "stock_factor_x", "aliquot_ml_per_l_medium",
      "aliquot_ml_for_recipe", "timing", "storage"
    )
    lines <- c(
      "# tcmedium bench sheet",
      "",
      paste0("- Recipe base: ", plan$recipe_base),
      paste0("- Target medium volume (L): ", plan$target_medium_volume_l),
      paste0("- Stock bottle volume (mL): ", plan$stock_volume_ml),
      paste0("- Solubility safety fraction: ", plan$solubility_safety),
      "",
      "## Stock bottles",
      "",
      .tc_md_table(plan$bottles[, bottle_cols, drop = FALSE]),
      "",
      "## Weighing table",
      "",
      .tc_md_table(plan$weighing_table)
    )
    if (nrow(plan$post_autoclave) > 0L) {
      lines <- c(
        lines,
        "",
        "## Post-autoclave additions",
        "",
        .tc_md_table(plan$post_autoclave)
      )
    }
    if (include_notes) {
      lines <- c(lines, "", "## Notes", "", notes)
    }
    return(paste(lines, collapse = "\n"))
  }

  lines <- c(
    "tcmedium bench sheet",
    paste0("Recipe base: ", plan$recipe_base),
    paste0("Target medium volume (L): ", plan$target_medium_volume_l),
    paste0("Stock bottle volume (mL): ", plan$stock_volume_ml),
    "",
    "Stock bottles:",
    utils::capture.output(print(plan$bottles, row.names = FALSE)),
    "",
    "Weighing table:",
    utils::capture.output(print(plan$weighing_table, row.names = FALSE))
  )
  if (nrow(plan$post_autoclave) > 0L) {
    lines <- c(
      lines,
      "",
      "Post-autoclave additions:",
      utils::capture.output(print(plan$post_autoclave, row.names = FALSE))
    )
  }
  if (include_notes) {
    lines <- c(lines, "", "Notes:", notes)
  }
  paste(lines, collapse = "\n")
}

#' @rdname stock_plan
#' @param x A \code{tc_stock_plan} object.
#' @param ... Additional arguments (currently unused).
#' @return \code{print()} returns \code{x} invisibly.
#' @export
print.tc_stock_plan <- function(x, ...) {
  cat("<tc_stock_plan>\n")
  cat("  Recipe base:", x$recipe_base, "\n")
  cat("  Target volume (L):", format(x$target_medium_volume_l, trim = TRUE), "\n")
  cat("  Stock bottles:", nrow(x$bottles), "\n")
  if (nrow(x$bottles) > 0L) {
    print(x$bottles[, c("bottle_id", "stock_factor_x", "storage"),
                    drop = FALSE], row.names = FALSE)
  }
  cat("  Post-autoclave additions:", nrow(x$post_autoclave), "\n")
  cat("  Fe:EDTA balanced:", if (x$iron_check$balanced) "TRUE" else "FALSE", "\n")
  if (length(x$warnings) > 0L) {
    cat("  Warnings:", length(x$warnings), "\n")
  }
  invisible(x)
}

#' @rdname stock_plan
#' @param object A \code{tc_stock_plan} object.
#' @return \code{summary()} returns \code{object} invisibly after printing
#'   bottle, weighing, iron, and warning details.
#' @export
summary.tc_stock_plan <- function(object, ...) {
  cat("<tc_stock_plan summary>\n")
  cat("  Recipe base:", object$recipe_base, "\n")
  cat("  Target medium volume (L):",
      format(object$target_medium_volume_l, trim = TRUE), "\n")
  cat("  Stock bottle volume (mL):",
      format(object$stock_volume_ml, trim = TRUE), "\n")
  cat("  Solubility safety fraction:",
      format(object$solubility_safety, trim = TRUE), "\n")
  cat("  Bottles:\n")
  print(object$bottles, row.names = FALSE, digits = 5)
  cat("  Weighing table:\n")
  print(object$weighing_table, row.names = FALSE, digits = 5)
  if (nrow(object$post_autoclave) > 0L) {
    cat("  Post-autoclave additions:\n")
    print(object$post_autoclave, row.names = FALSE, digits = 5)
  }
  cat("  Iron check: Fe =",
      format(object$iron_check$fe_mmol_l, trim = TRUE, digits = 6),
      "mM; EDTA =",
      format(object$iron_check$edta_mmol_l, trim = TRUE, digits = 6),
      "mM; ratio =",
      format(object$iron_check$fe_edta_ratio, trim = TRUE, digits = 6),
      "\n")
  cat("  Iron note:", object$iron_check$note, "\n")
  if (length(object$warnings) > 0L) {
    cat("  Warnings:\n")
    for (w in object$warnings) {
      cat("    -", w, "\n")
    }
  }
  invisible(object)
}

#' @rdname stock_plan
#' @param row.names Optional row names for the returned data frame.
#' @param optional Unused; included for compatibility with
#'   \code{as.data.frame()}.
#' @return \code{as.data.frame()} returns the \code{weighing_table}.
#' @export
as.data.frame.tc_stock_plan <- function(x, row.names = NULL,
                                        optional = FALSE, ...) {
  out <- x$weighing_table
  if (!is.null(row.names)) {
    rownames(out) <- row.names
  }
  out
}
