test_that("LP round-trip invariant holds across all 5 standard media within 1e-5 mM", {
  salts_tbl <- tcmedium:::.tc_salts
  for (med in c("MS", "B5", "N6", "WPM", "DKW")) {
    prof <- salt_to_ions(medium_recipe(med), include_micro_counterions = FALSE)
    macro_rows <- prof$ions[prof$ions$category %in% c("macro_cation", "macro_anion"), ]
    target <- stats::setNames(macro_rows$concentration_mM, macro_rows$ion)

    sol_mass <- solve_ion_recipe(target, mode = "exact", objective = "min_mass")
    expect_s3_class(sol_mass, "tc_lp_solution")
    expect_equal(sol_mass$status, "exact")
    expect_lt(sol_mass$diagnostics$max_abs_residual_mM, 1e-5)
    expect_equal(sol_mass$diagnostics$n_allowed_salts, 14L)
    expect_true(sol_mass$diagnostics$is_underdetermined)
    expect_lte(sol_mass$diagnostics$matrix_rank, 8L)

    # Confirm default LP pool never emits micro or iron_chelate salts
    roles <- salts_tbl$role[match(sol_mass$salts$salt_id, salts_tbl$salt_id)]
    expect_true(all(roles == "macro"))

    # Read back ion profile from returned salt masses
    salt_vec <- stats::setNames(sol_mass$salts$mg_per_l, sol_mass$salts$salt_id)
    back <- salt_to_ions(salt_vec, include_micro_counterions = FALSE)
    back_vals <- stats::setNames(back$ions$concentration_mM, back$ions$ion)
    for (ion in names(target)) {
      expect_equal(unname(back_vals[[ion]]), unname(target[[ion]]), tolerance = 1e-5)
    }

    sol_moles <- solve_ion_recipe(target, mode = "exact", objective = "min_moles")
    expect_equal(sol_moles$status, "exact")
    expect_lt(sol_moles$diagnostics$max_abs_residual_mM, 1e-5)
    expect_lte(
      sol_moles$diagnostics$total_salt_mmol_l,
      sol_mass$diagnostics$total_salt_mmol_l + 1e-6
    )
  }
})

test_that("charge imbalance is rejected under none and balanced under Na_Cl", {
  cation_excess <- c(K = 20, NO3 = 10)
  sol_none <- solve_ion_recipe(cation_excess, mode = "exact", balance_charge = "none")
  expect_equal(sol_none$status, "infeasible")
  expect_equal(sol_none$diagnostics$input_charge_imbalance_mEq_l, 10, tolerance = 1e-12)
  expect_equal(nrow(sol_none$salts), 0L)

  expect_warning(
    sol_cl <- solve_ion_recipe(cation_excess, mode = "exact", balance_charge = "Na_Cl"),
    "Cl-"
  )
  expect_equal(sol_cl$status, "exact")
  expect_equal(sol_cl$diagnostics$charge_adjustment_ion, "Cl")
  expect_equal(sol_cl$diagnostics$charge_adjustment_mM, 10, tolerance = 1e-12)
  expect_lt(sol_cl$diagnostics$max_abs_residual_mM, 1e-5)

  anion_excess <- c(K = 10, NO3 = 20)
  expect_warning(
    sol_na <- solve_ion_recipe(anion_excess, mode = "exact", balance_charge = "Na_Cl"),
    "Na\\+"
  )
  expect_equal(sol_na$status, "exact")
  expect_equal(sol_na$diagnostics$charge_adjustment_ion, "Na")
  expect_equal(sol_na$diagnostics$charge_adjustment_mM, 10, tolerance = 1e-12)

  # Ensure b_in and b_bal expand synchronously when Na/Cl is outside allowed_salts
  expect_warning(
    expect_warning(
      sol_narrow <- solve_ion_recipe(
        c(K = 20, NO3 = 10),
        allowed_salts = c("KNO3", "KH2PO4"),
        mode = "closest",
        balance_charge = "Na_Cl"
      ),
      "Cl-"
    ),
    "not covered"
  )
  expect_equal(sol_narrow$status, "approximate")
  expect_true("Cl" %in% sol_narrow$ion_fit$ion)
  expect_equal(
    sol_narrow$ion_fit$target_input_mM[sol_narrow$ion_fit$ion == "Cl"],
    0
  )
  expect_equal(
    sol_narrow$ion_fit$target_balanced_mM[sol_narrow$ion_fit$ion == "Cl"],
    10
  )
})

test_that("uncovered ions trigger infeasible in exact mode and approximate in closest mode", {
  target <- c(K = 10, NO3 = 10, Ca = 2, Cl = 4)
  sol_exact <- solve_ion_recipe(
    target,
    allowed_salts = c("KNO3", "KCl"),
    mode = "exact"
  )
  expect_equal(sol_exact$status, "infeasible")
  expect_true("Ca" %in% sol_exact$diagnostics$uncovered_ions)

  expect_warning(
    sol_close <- solve_ion_recipe(
      target,
      allowed_salts = c("KNO3", "KCl"),
      mode = "closest"
    ),
    "not covered"
  )
  expect_equal(sol_close$status, "approximate")
  expect_true("Ca" %in% sol_close$diagnostics$uncovered_ions)
  ca_row <- sol_close$ion_fit[sol_close$ion_fit$ion == "Ca", ]
  expect_equal(ca_row$achieved_mM, 0, tolerance = 1e-12)
  expect_equal(ca_row$abs_residual_mM, 2, tolerance = 1e-12)
})

test_that("weighted L1 closest mode respects ion_weights and invalid inputs abort", {
  unbal <- c(K = 10, NO3 = 15)
  expect_warning(
    sol_w_no3 <- solve_ion_recipe(
      unbal,
      allowed_salts = c("KNO3"),
      mode = "closest",
      balance_charge = "none",
      ion_weights = c(NO3 = 100, K = 1)
    )
  )
  expect_warning(
    sol_w_k <- solve_ion_recipe(
      unbal,
      allowed_salts = c("KNO3"),
      mode = "closest",
      balance_charge = "none",
      ion_weights = c(NO3 = 1, K = 100)
    )
  )
  no3_err_1 <- sol_w_no3$ion_fit$abs_residual_mM[sol_w_no3$ion_fit$ion == "NO3"]
  k_err_2 <- sol_w_k$ion_fit$abs_residual_mM[sol_w_k$ion_fit$ion == "K"]
  expect_lt(no3_err_1, 1e-6)
  expect_lt(k_err_2, 1e-6)

  expect_error(solve_ion_recipe(c(K = 0, NO3 = 0)))
  expect_error(solve_ion_recipe(c(K = -1, NO3 = 1)))
  expect_error(solve_ion_recipe(c(UnknownIon = 5)))
  expect_error(solve_ion_recipe(c(K = 10, NO3 = 10), reg_lambda = -0.1))
  expect_error(solve_ion_recipe(c(K = 10, NO3 = 10), tol = 0))
  expect_error(solve_ion_recipe(c(K = 10, NO3 = 10), allowed_salts = "FAKE"))

  sol_ok <- solve_ion_recipe(c(K = 10, NO3 = 10))
  capture.output(expect_invisible(p <- print(sol_ok)))
  expect_identical(p, sol_ok)
  capture.output(expect_invisible(s <- summary(sol_ok)))
  expect_identical(s, sol_ok)
  expect_s3_class(as.data.frame(sol_ok), "data.frame")
})

test_that("explicit iron-chelate salts solve accurately in exact mode (M-01)", {
  # FeSO4.7H2O: 0.1 mM Fe + 0.1 mM SO4
  s_fe <- solve_ion_recipe(
    c(Fe = 0.1, SO4 = 0.1),
    allowed_salts = "FeSO4_7H2O",
    mode = "exact"
  )
  expect_equal(s_fe$status, "exact")
  expect_equal(s_fe$salts$salt_id, "FeSO4_7H2O")
  expect_equal(s_fe$salts$mmol_per_l, 0.1, tolerance = 1e-8)
  expect_true(is.na(s_fe$diagnostics$input_charge_imbalance_mEq_l))

  # Na2EDTA.2H2O: 0.2 mM Na + 0.1 mM EDTA
  s_edta <- solve_ion_recipe(
    c(Na = 0.2, EDTA = 0.1),
    allowed_salts = "Na2EDTA_2H2O",
    mode = "exact"
  )
  expect_equal(s_edta$status, "exact")
  expect_equal(s_edta$salts$mmol_per_l, 0.1, tolerance = 1e-8)

  # FeNaEDTA anhydrous vs trihydrate (min_mass prefers anhydrous)
  s_fena <- solve_ion_recipe(
    c(Fe = 0.1, EDTA = 0.1, Na = 0.1),
    allowed_salts = c("FeNaEDTA_anhydrous", "FeNaEDTA_3H2O"),
    mode = "exact",
    objective = "min_mass"
  )
  expect_equal(s_fena$status, "exact")
  expect_equal(s_fena$salts$salt_id, "FeNaEDTA_anhydrous")
  expect_equal(s_fena$salts$mmol_per_l, 0.1, tolerance = 1e-8)

  s_fena3 <- solve_ion_recipe(
    c(Fe = 0.1, EDTA = 0.1, Na = 0.1),
    allowed_salts = "FeNaEDTA_3H2O",
    mode = "exact"
  )
  expect_equal(s_fena3$status, "exact")
  expect_equal(s_fena3$salts$salt_id, "FeNaEDTA_3H2O")
  expect_equal(s_fena3$salts$mmol_per_l, 0.1, tolerance = 1e-8)

  # Unbalanced Fe + SO4 with only FeSO4_7H2O is genuinely infeasible
  s_bad <- solve_ion_recipe(
    c(Fe = 0.1, SO4 = 0.5),
    allowed_salts = "FeSO4_7H2O",
    mode = "exact"
  )
  expect_equal(s_bad$status, "infeasible")

  # balance_charge = "Na_Cl" aborts cleanly for positive Fe/EDTA targets
  expect_error(
    solve_ion_recipe(
      c(Fe = 0.1, SO4 = 0.1),
      allowed_salts = "FeSO4_7H2O",
      balance_charge = "Na_Cl"
    ),
    "unsupported"
  )
})

test_that("lexicographic closest mode never degrades L1 fit even for huge reg_lambda (M-02)", {
  # Exact feasible target must stay exact even when reg_lambda = 1e10
  sol_huge <- solve_ion_recipe(
    c(K = 10, NO3 = 10),
    mode = "closest",
    reg_lambda = 1e10
  )
  expect_equal(sol_huge$status, "exact")
  expect_lt(sol_huge$diagnostics$max_abs_residual_mM, 1e-6)
  expect_equal(sol_huge$salts$salt_id, "KNO3")
  expect_equal(sol_huge$salts$mmol_per_l, 10, tolerance = 1e-6)

  # Equal-L1 tie-breaking picks minimum mass (10 mM KNO3) even at reg_lambda = 1e10
  expect_warning(
    sol_tie <- solve_ion_recipe(
      c(K = 10, NO3 = 15),
      allowed_salts = "KNO3",
      mode = "closest",
      balance_charge = "none",
      reg_lambda = 1e10
    )
  )
  expect_equal(sol_tie$diagnostics$l1_residual_mM, 5, tolerance = 1e-6)
  expect_equal(sol_tie$salts$mmol_per_l, 10, tolerance = 1e-6)

  # Partial ion_weights subset defaults omitted ions to 1.0 (m-01)
  expect_warning(
    sol_part <- solve_ion_recipe(
      c(K = 10, NO3 = 15),
      allowed_salts = "KNO3",
      mode = "closest",
      balance_charge = "none",
      ion_weights = c(NO3 = 50)
    )
  )
  expect_equal(sol_part$salts$mmol_per_l, 15, tolerance = 1e-6)
})
