#' Solve an inverse ion recipe by linear programming
#'
#' @description
#' Finds salt masses that reproduce a target ion profile. In \code{"exact"}
#' mode the solver requires every target ion to be met within \code{tol}. In
#' \code{"closest"} mode it minimizes a weighted L1 ion deviation and then
#' returns either an exact or approximate fit. The default allowed salt pool
#' contains only the 14 deduplicated macro salts.
#'
#' @param target_ions Named non-negative numeric vector of target ion
#'   concentrations in mM. Names must be valid ion names, and at least one
#'   value must be strictly positive.
#' @param allowed_salts Optional character vector of allowed salt_id values.
#'   \code{NULL} uses the 14-salt macro-only default pool.
#' @param mode Either \code{"exact"} or \code{"closest"}.
#' @param balance_charge Either \code{"none"} or \code{"Na_Cl"}. The latter
#'   corrects a target charge imbalance by adjusting Na or Cl.
#' @param objective Either \code{"min_mass"} (minimize total salt mass) or
#'   \code{"min_moles"} (minimize total salt moles).
#' @param ion_weights Optional named positive numeric vector of L1 weights for
#'   \code{mode = "closest"}. Names must be a subset of \code{names(target_ions)};
#'   any omitted active ions default to weight \code{1.0}.
#' @param reg_lambda Non-negative tie-breaking switch/coefficient for
#'   \code{mode = "closest"}. Weighted L1 deviation is minimized first in a
#'   two-stage lexicographic optimization; when \code{reg_lambda > 0}, a second
#'   LP minimizes the secondary salt \code{objective} at the fixed optimal L1
#'   value so \code{reg_lambda} can never degrade ion fit optimality.
#' @param tol Positive ion-matching tolerance in mM.
#'
#' @return A list of class \code{tc_lp_solution} with elements \code{status},
#'   \code{mode}, \code{balance_charge}, \code{objective}, \code{tol},
#'   \code{salts}, \code{ion_fit}, and \code{diagnostics}.
#'
#' @examples
#' target <- c(
#'   NO3 = 15, NH4 = 5, K = 11, Ca = 2, Mg = 1,
#'   SO4 = 1, H2PO4 = 1, Cl = 4
#' )
#' sol <- solve_ion_recipe(target)
#' sol$status
#' sol$salts
#'
#' @export
solve_ion_recipe <- function(target_ions,
                             allowed_salts = NULL,
                             mode = c("exact", "closest"),
                             balance_charge = c("none", "Na_Cl"),
                             objective = c("min_mass", "min_moles"),
                             ion_weights = NULL,
                             reg_lambda = 1e-5,
                             tol = 1e-6) {
  ion_names <- .tc_ion_names()

  if (!is.numeric(target_ions) || length(target_ions) == 0L ||
      is.null(names(target_ions))) {
    cli::cli_abort(
      "{.arg target_ions} must be a non-empty named numeric vector."
    )
  }
  if (anyNA(names(target_ions)) || any(!nzchar(names(target_ions)))) {
    cli::cli_abort("{.arg target_ions} names must be non-empty.")
  }
  if (anyDuplicated(names(target_ions))) {
    cli::cli_abort("{.arg target_ions} must not contain duplicate ion names.")
  }
  if (!all(names(target_ions) %in% ion_names)) {
    bad <- setdiff(names(target_ions), ion_names)
    cli::cli_abort(c(
      "Unknown ion name(s) in {.arg target_ions}.",
      "x" = "Not valid: {.val {bad}}.",
      "i" = "Valid ions: {.val {ion_names}}."
    ))
  }
  if (anyNA(target_ions) || any(!is.finite(target_ions))) {
    cli::cli_abort("{.arg target_ions} must contain only finite values.")
  }
  if (any(target_ions < 0)) {
    cli::cli_abort("{.arg target_ions} must contain only non-negative values.")
  }
  if (!any(target_ions > 0)) {
    cli::cli_abort(
      "{.arg target_ions} must contain at least one strictly positive value."
    )
  }

  if (is.null(allowed_salts)) {
    allowed_salts <- .tc_default_macro_lp_salts()
  } else {
    if (!is.character(allowed_salts) || length(allowed_salts) == 0L ||
        anyNA(allowed_salts) || any(!nzchar(allowed_salts))) {
      cli::cli_abort(
        "{.arg allowed_salts} must be a non-empty character vector."
      )
    }
    if (!all(allowed_salts %in% .tc_salts$salt_id)) {
      bad <- setdiff(allowed_salts, .tc_salts$salt_id)
      cli::cli_abort(c(
        "Unknown salt_id value(s) in {.arg allowed_salts}.",
        "x" = "Not valid: {.val {bad}}."
      ))
    }
    allowed_salts <- unique(allowed_salts)
  }

  mode <- .tc_choice(mode, c("exact", "closest"), "mode")
  balance_charge <- .tc_choice(
    balance_charge, c("none", "Na_Cl"), "balance_charge"
  )
  objective <- .tc_choice(
    objective, c("min_mass", "min_moles"), "objective"
  )

  if (!is.numeric(reg_lambda) || length(reg_lambda) != 1L ||
      is.na(reg_lambda) || !is.finite(reg_lambda) || reg_lambda < 0) {
    cli::cli_abort(
      "{.arg reg_lambda} must be a single non-negative finite number."
    )
  }
  check_positive_scalar(tol, "tol")

  if (!is.null(ion_weights)) {
    check_named_numeric(
      ion_weights, "ion_weights",
      allow_zero = FALSE, allow_empty = FALSE
    )
    if (!all(names(ion_weights) %in% names(target_ions))) {
      bad <- setdiff(names(ion_weights), names(target_ions))
      cli::cli_abort(c(
        "{.arg ion_weights} names must match {.arg target_ions}.",
        "x" = "Unknown weight name(s): {.val {bad}}."
      ))
    }
  }

  salt_idx <- match(allowed_salts, .tc_salts$salt_id)
  A_all <- matrix(
    0,
    nrow = length(ion_names),
    ncol = length(allowed_salts),
    dimnames = list(ion_names, allowed_salts)
  )
  for (ion in ion_names) {
    A_all[ion, ] <- .tc_salts[[paste0("n_", ion)]][salt_idx]
  }

  covered <- ion_names[rowSums(A_all > 0) > 0]
  ion_space <- ion_names[
    ion_names %in% unique(c(covered, names(target_ions)))
  ]
  A <- A_all[ion_space, , drop = FALSE]
  b_in <- stats::setNames(rep(0, length(ion_space)), ion_space)
  b_in[names(target_ions)] <- as.numeric(target_ions)

  has_fe_edta_target <- any(
    b_in[intersect(c("Fe", "EDTA"), names(b_in))] > tol
  )
  z <- .tc_ion_charges()
  if (has_fe_edta_target) {
    # Fe and EDTA aqueous charges depend on salt speciation (Fe2+ vs [Fe(EDTA)]-
    # vs H2EDTA^2-). Every salt in .tc_salts is species-electroneutral, so LP
    # feasibility against A enforces closed speciation neutrality directly.
    dq <- NA_real_
    if (balance_charge == "Na_Cl") {
      cli::cli_abort(c(
        "{.code balance_charge = \"Na_Cl\"} is unsupported when {.val Fe} or {.val EDTA} targets are positive.",
        "i" = "Fe/EDTA charge depends on chelate salt form (FeSO4/Na2EDTA vs FeNaEDTA).",
        "i" = "Use {.code balance_charge = \"none\"} with explicit iron-chelate salts."
      ))
    }
  } else {
    z[is.na(z)] <- 0
    dq <- sum(z[ion_space] * b_in)
  }

  b_bal <- b_in
  charge_adjustment_ion <- NA_character_
  charge_adjustment_mM <- 0
  uncovered <- character()

  add_ion_to_space <- function(ion, A, b_in_cur, b_bal_cur) {
    if (ion %in% rownames(A)) {
      return(list(A = A, b_in = b_in_cur, b_bal = b_bal_cur))
    }
    new_space <- .tc_ion_names()[
      .tc_ion_names() %in% c(rownames(A), ion)
    ]
    new_A <- A_all[new_space, , drop = FALSE]
    new_b_in <- stats::setNames(rep(0, length(new_space)), new_space)
    new_b_in[names(b_in_cur)] <- b_in_cur
    new_b_bal <- stats::setNames(rep(0, length(new_space)), new_space)
    new_b_bal[names(b_bal_cur)] <- b_bal_cur
    list(A = new_A, b_in = new_b_in, b_bal = new_b_bal)
  }

  build_result <- function(status, x = NULL, message = "",
                           lp_status = NA_integer_) {
    ions_now <- rownames(A)
    if (is.null(x)) {
      x_used <- rep(0, ncol(A))
      achieved <- rep(NA_real_, length(ions_now))
    } else {
      x_used <- as.numeric(x)
      achieved <- as.numeric(A %*% x_used)
    }
    keep <- which(x_used > tol / 10)
    if (length(keep) > 0L) {
      salts <- data.frame(
        salt_id = allowed_salts[keep],
        formula = .tc_salts$formula[salt_idx[keep]],
        mmol_per_l = x_used[keep],
        mg_per_l = x_used[keep] * .tc_salts$mw_g_mol[salt_idx[keep]],
        mw_g_mol = .tc_salts$mw_g_mol[salt_idx[keep]],
        stringsAsFactors = FALSE
      )
      rownames(salts) <- NULL
    } else {
      salts <- data.frame(
        salt_id = character(),
        formula = character(),
        mmol_per_l = numeric(),
        mg_per_l = numeric(),
        mw_g_mol = numeric(),
        stringsAsFactors = FALSE
      )
    }

    residual <- achieved - b_bal
    abs_res <- abs(residual)
    rel <- rep(NA_real_, length(abs_res))
    pos <- b_bal > 0
    if (any(pos)) {
      rel[pos] <- 100 * abs_res[pos] / b_bal[pos]
    }
    zero <- b_bal <= 0 & !is.na(abs_res)
    if (any(zero)) {
      rel[zero] <- ifelse(abs_res[zero] <= tol, 0, Inf)
    }

    if (all(is.na(abs_res))) {
      max_abs <- NA_real_
      l1_res <- NA_real_
    } else {
      max_abs <- max(abs_res, na.rm = TRUE)
      l1_res <- sum(abs_res, na.rm = TRUE)
    }

    rank_A <- qr(A)$rank
    n_salts <- ncol(A)
    underdetermined <- n_salts > rank_A
    degeneracy_note <- if (underdetermined) {
      paste0(
        "Underdetermined system: ", n_salts, " allowed salts vs matrix rank ",
        rank_A, ". The reported solution is one canonical LP vertex selected ",
        "by the '", objective, "' objective; alternative salt combinations ",
        "may reproduce the same ion profile."
      )
    } else {
      "Full column rank: the salt combination is unique for the active ion space."
    }

    ion_fit <- data.frame(
      ion = ions_now,
      target_input_mM = as.numeric(b_in),
      target_balanced_mM = as.numeric(b_bal),
      achieved_mM = achieved,
      residual_mM = residual,
      abs_residual_mM = abs_res,
      rel_error_pct = rel,
      stringsAsFactors = FALSE
    )

    diagnostics <- list(
      input_charge_imbalance_mEq_l = dq,
      charge_adjustment_ion = charge_adjustment_ion,
      charge_adjustment_mM = charge_adjustment_mM,
      uncovered_ions = uncovered,
      max_abs_residual_mM = max_abs,
      l1_residual_mM = l1_res,
      total_salt_mg_l = sum(salts$mg_per_l),
      total_salt_mmol_l = sum(salts$mmol_per_l),
      matrix_rank = rank_A,
      n_allowed_salts = n_salts,
      is_underdetermined = underdetermined,
      degeneracy_note = degeneracy_note,
      lp_status_code = lp_status,
      message = message
    )

    structure(
      list(
        status = status,
        mode = mode,
        balance_charge = balance_charge,
        objective = objective,
        tol = tol,
        salts = salts,
        ion_fit = ion_fit,
        diagnostics = diagnostics
      ),
      class = "tc_lp_solution"
    )
  }

  if (!is.na(dq) && balance_charge == "Na_Cl") {
    if (abs(dq) > tol) {
      if (dq > tol) {
        tmp <- add_ion_to_space("Cl", A, b_in, b_bal)
        A <- tmp$A
        b_in <- tmp$b_in
        b_bal <- tmp$b_bal
        b_bal[["Cl"]] <- b_bal[["Cl"]] + dq
        charge_adjustment_ion <- "Cl"
        charge_adjustment_mM <- dq
        cli::cli_warn(
          "Target ions have a net cation excess of {round(dq, 6)} mEq/L; added {round(dq, 6)} mM Cl- to balance charge."
        )
      } else {
        tmp <- add_ion_to_space("Na", A, b_in, b_bal)
        A <- tmp$A
        b_in <- tmp$b_in
        b_bal <- tmp$b_bal
        b_bal[["Na"]] <- b_bal[["Na"]] + abs(dq)
        charge_adjustment_ion <- "Na"
        charge_adjustment_mM <- abs(dq)
        cli::cli_warn(
          "Target ions have a net anion excess of {round(abs(dq), 6)} mEq/L; added {round(abs(dq), 6)} mM Na+ to balance charge."
        )
      }
    }
  } else if (!is.na(dq) && abs(dq) > tol) {
    msg <- paste0(
      "Target ions have a net charge imbalance of ",
      format(dq, digits = 8), " mEq/L."
    )
    if (mode == "exact") {
      return(build_result("infeasible", message = msg))
    }
    cli::cli_warn(
      "{msg} Proceeding with weighted L1 deviation minimization."
    )
  }

  uncovered <- rownames(A)[b_bal > tol & apply(A, 1L, max) == 0]

  if (mode == "exact" && length(uncovered) > 0L) {
    msg <- paste0(
      "Target ion(s) cannot be supplied by the allowed salts: ",
      paste(uncovered, collapse = ", "), "."
    )
    return(build_result("infeasible", message = msg))
  }
  if (mode == "closest" && length(uncovered) > 0L) {
    cli::cli_warn(
      "Target ion(s) are not covered by the allowed salts: {.val {uncovered}}. Their full deviation will be reported."
    )
  }

  n <- ncol(A)
  m <- nrow(A)
  tol_check <- tol * (1 + 1e-6) + 1e-12
  c_vec <- if (objective == "min_mass") {
    .tc_salts$mw_g_mol[salt_idx]
  } else {
    rep(1, n)
  }

  clean_solution_x <- function(x_raw) {
    x_keep <- x_raw
    x_keep[x_keep <= tol / 10] <- 0
    max_res <- max(abs(as.numeric(A %*% x_keep) - b_bal))
    if (max_res > tol_check) {
      x_small <- x_raw
      x_small[x_small <= tol / 100] <- 0
      if (max(abs(as.numeric(A %*% x_small) - b_bal)) <= tol_check) {
        x_keep <- x_small
      } else {
        x_keep <- x_raw
      }
    }
    x_keep
  }

  if (mode == "exact") {
    # Stage 1: attempt exact equality first to avoid boundary bias at b - tol
    lp_eq <- lpSolve::lp(
      direction = "min",
      objective.in = as.numeric(c_vec),
      const.mat = A,
      const.dir = rep("==", m),
      const.rhs = as.numeric(b_bal)
    )
    if (lp_eq$status == 0L) {
      x_eq <- clean_solution_x(lp_eq$solution)
      if (max(abs(as.numeric(A %*% x_eq) - b_bal)) <= tol_check) {
        return(build_result(
          "exact",
          x = x_eq,
          message = "Exact ion match achieved within tolerance.",
          lp_status = lp_eq$status
        ))
      }
    }

    # Stage 2: fall back to two-sided tolerance band for rounded user targets
    tol_band <- tol * (1 - 1e-3)
    low_rows <- which(b_bal - tol_band > 0)
    con <- A
    dir <- rep("<=", m)
    rhs <- as.numeric(b_bal + tol_band)
    if (length(low_rows) > 0L) {
      con <- rbind(A, A[low_rows, , drop = FALSE])
      dir <- c(dir, rep(">=", length(low_rows)))
      rhs <- c(rhs, as.numeric((b_bal - tol_band)[low_rows]))
    }

    lp_res <- lpSolve::lp(
      direction = "min",
      objective.in = as.numeric(c_vec),
      const.mat = con,
      const.dir = dir,
      const.rhs = rhs
    )

    if (lp_res$status != 0L) {
      msg <- paste0(
        "lpSolve returned status code ", lp_res$status,
        "; the exact ion target is infeasible."
      )
      return(build_result(
        "infeasible", message = msg, lp_status = lp_res$status
      ))
    }

    x_keep <- clean_solution_x(lp_res$solution)
    achieved <- as.numeric(A %*% x_keep)
    max_res <- max(abs(achieved - b_bal))

    if (max_res <= tol_check) {
      return(build_result(
        "exact",
        x = x_keep,
        message = "Exact ion match achieved within tolerance.",
        lp_status = lp_res$status
      ))
    }

    msg <- paste0(
      "LP residual ", format(max_res, digits = 8),
      " mM exceeds tol = ", format(tol, digits = 8), " mM."
    )
    return(build_result(
      "infeasible", message = msg, lp_status = lp_res$status
    ))
  }

  w_vec <- stats::setNames(rep(1, m), rownames(A))
  if (!is.null(ion_weights)) {
    for (nm in names(ion_weights)) {
      if (nm %in% names(w_vec)) {
        w_vec[[nm]] <- ion_weights[[nm]]
      }
    }
  }
  # Two-stage lexicographic L1 optimization:
  # Stage 1 strictly minimizes weighted L1 deviation so reg_lambda can never
  # degrade ion fit optimality.
  con <- cbind(A, -diag(m), diag(m))
  obj_stage1 <- c(rep(0, n), w_vec, w_vec)

  lp_res <- lpSolve::lp(
    direction = "min",
    objective.in = as.numeric(obj_stage1),
    const.mat = con,
    const.dir = rep("==", m),
    const.rhs = as.numeric(b_bal)
  )

  if (lp_res$status != 0L) {
    msg <- paste0(
      "lpSolve returned status code ", lp_res$status,
      "; the L1 deviation problem is infeasible."
    )
    return(build_result(
      "infeasible", message = msg, lp_status = lp_res$status
    ))
  }

  x_best <- lp_res$solution[seq_len(n)]
  l1_opt <- sum(w_vec * abs(as.numeric(A %*% x_best) - b_bal))

  # Stage 2: when reg_lambda > 0, break ties among L1-optimal solutions by
  # minimizing the scaled salt objective at fixed optimal weighted L1.
  if (reg_lambda > 0) {
    c_tilde <- c_vec / max(c_vec)
    l1_tol <- max(1e-9, 1e-9 * l1_opt)
    con_s2 <- rbind(con, c(rep(0, n), w_vec, w_vec))
    dir_s2 <- c(rep("==", m), "<=")
    rhs_s2 <- c(as.numeric(b_bal), l1_opt + l1_tol)
    obj_s2 <- c(c_tilde, rep(0, 2L * m))

    lp_s2 <- lpSolve::lp(
      direction = "min",
      objective.in = as.numeric(obj_s2),
      const.mat = con_s2,
      const.dir = dir_s2,
      const.rhs = rhs_s2
    )
    if (lp_s2$status == 0L) {
      x_cand <- lp_s2$solution[seq_len(n)]
      l1_cand <- sum(w_vec * abs(as.numeric(A %*% x_cand) - b_bal))
      if (l1_cand <= l1_opt + max(1e-7, 1e-6 * l1_opt)) {
        x_best <- x_cand
      }
    }
  }

  x <- clean_solution_x(x_best)
  achieved <- as.numeric(A %*% x)
  max_res <- max(abs(achieved - b_bal))
  status <- if (max_res <= tol_check) "exact" else "approximate"
  message <- if (status == "exact") {
    "Weighted L1 fit matched all ions within tolerance."
  } else {
    "Weighted L1 deviation minimized; some ions remain outside tolerance."
  }

  build_result(
    status, x = x, message = message, lp_status = lp_res$status
  )
}

#' @rdname solve_ion_recipe
#' @param x A \code{tc_lp_solution} object.
#' @param ... Additional arguments (currently unused).
#' @return \code{print()} returns \code{x} invisibly.
#' @export
print.tc_lp_solution <- function(x, ...) {
  cat("<tc_lp_solution>\n")
  cat("  Status:", x$status, "| Mode:", x$mode, "| Objective:", x$objective, "\n")
  cat("  Charge balance:", x$balance_charge, "\n")
  if (nrow(x$salts) > 0L) {
    print(x$salts, row.names = FALSE, digits = 4)
  } else {
    cat("  No salt combination returned.\n")
  }
  cat("  Max |residual| (mM):",
      format(x$diagnostics$max_abs_residual_mM, trim = TRUE, digits = 6),
      "\n")
  if (nzchar(x$diagnostics$message)) {
    cat("  Message:", x$diagnostics$message, "\n")
  }
  invisible(x)
}

#' @rdname solve_ion_recipe
#' @param object A \code{tc_lp_solution} object.
#' @return \code{summary()} returns \code{object} invisibly after printing the
#'   salt solution, ion fit, and LP diagnostics.
#' @export
summary.tc_lp_solution <- function(object, ...) {
  cat("<tc_lp_solution summary>\n")
  cat("  Status:", object$status, "\n")
  cat("  Mode:", object$mode, "| Objective:", object$objective, "\n")
  cat("  Charge balance:", object$balance_charge, "\n")
  cat("  Tolerance (mM):", format(object$tol, trim = TRUE, digits = 8), "\n")
  cat("  Allowed salts:", object$diagnostics$n_allowed_salts,
      "| Matrix rank:", object$diagnostics$matrix_rank, "\n")
  cat("  Underdetermined:", if (object$diagnostics$is_underdetermined) "TRUE" else "FALSE", "\n")
  if (nrow(object$salts) > 0L) {
    cat("  Salt solution:\n")
    print(object$salts, row.names = FALSE, digits = 5)
  } else {
    cat("  Salt solution: none\n")
  }
  cat("  Ion fit:\n")
  print(object$ion_fit, row.names = FALSE, digits = 5)
  cat("  Max |residual| (mM):",
      format(object$diagnostics$max_abs_residual_mM, trim = TRUE, digits = 6),
      "\n")
  cat("  L1 residual (mM):",
      format(object$diagnostics$l1_residual_mM, trim = TRUE, digits = 6),
      "\n")
  cat("  Total salt mass (mg/L):",
      format(object$diagnostics$total_salt_mg_l, trim = TRUE, digits = 6),
      "\n")
  cat("  Input charge imbalance (mEq/L):",
      format(object$diagnostics$input_charge_imbalance_mEq_l, trim = TRUE, digits = 6),
      "\n")
  if (!is.na(object$diagnostics$charge_adjustment_ion)) {
    cat("  Charge adjustment:", object$diagnostics$charge_adjustment_ion,
        format(object$diagnostics$charge_adjustment_mM, trim = TRUE, digits = 6),
        "mM\n")
  }
  if (length(object$diagnostics$uncovered_ions) > 0L) {
    cat("  Uncovered ions:",
        paste(object$diagnostics$uncovered_ions, collapse = ", "), "\n")
  }
  cat("  Degeneracy:", object$diagnostics$degeneracy_note, "\n")
  if (nzchar(object$diagnostics$message)) {
    cat("  Message:", object$diagnostics$message, "\n")
  }
  invisible(object)
}

#' @rdname solve_ion_recipe
#' @param row.names Optional row names for the returned data frame.
#' @param optional Unused; included for compatibility with
#'   \code{as.data.frame()}.
#' @return \code{as.data.frame()} returns the \code{salts} table.
#' @export
as.data.frame.tc_lp_solution <- function(x, row.names = NULL,
                                         optional = FALSE, ...) {
  out <- x$salts
  if (!is.null(row.names)) {
    rownames(out) <- row.names
  }
  out
}
