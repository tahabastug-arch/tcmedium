test_that("pgr_convert distinguishes free acid and K/Na salt molecular weights", {
  naa_free <- pgr_convert("NAA_free", 1, from = "mg/L", to = "uM")
  naa_k <- suppressMessages(
    pgr_convert("NAA", 1, from = "mg/L", to = "uM", salt_form = "K")
  )
  expect_s3_class(naa_free, "tc_pgr_conversion")
  expect_equal(naa_free$compound_id, "NAA_free")
  expect_equal(naa_k$compound_id, "NAA_K")
  expect_equal(naa_free$table$uM, 1000 / 186.21, tolerance = 1e-6)
  expect_equal(naa_k$table$uM, 1000 / 224.30, tolerance = 1e-6)
  expect_gt(naa_free$table$uM, naa_k$table$uM)

  iba_free <- pgr_convert("IBA_free", 1, from = "mg/L", to = "uM")
  iba_k <- suppressMessages(
    pgr_convert("IBA", 1, from = "mg/L", to = "uM", salt_form = "K")
  )
  expect_equal(iba_free$table$uM, 1000 / 203.24, tolerance = 1e-6)
  expect_equal(iba_k$table$uM, 1000 / 241.33, tolerance = 1e-6)

  # Round-trip mg/L -> uM -> mM -> mg/L
  c1 <- pgr_convert("IBA_K", 2.5, from = "mg/L", to = "uM")
  c2 <- pgr_convert("IBA_K", c1$table$output_value, from = "uM", to = "mM")
  c3 <- pgr_convert("IBA_K", c2$table$output_value, from = "mM", to = "mg/L")
  expect_equal(c3$table$output_value, 2.5, tolerance = 1e-10)

  # Numeric-leading compound IDs
  d_na <- suppressMessages(
    pgr_convert("24D", 1, from = "mg/L", to = "uM", salt_form = "Na")
  )
  expect_equal(d_na$compound_id, "24D_Na")
  expect_equal(d_na$mw_g_mol, 243.02, tolerance = 1e-6)
  ip <- pgr_convert("2iP_free", 1, from = "mg/L", to = "uM")
  expect_equal(ip$compound_id, "2iP_free")
})

test_that("pgr_convert computes vectorized stock pipetting volumes and metadata", {
  conv <- pgr_convert(
    "BAP_free",
    c(0.5, 1, 2),
    from = "mg/L",
    to = "uM",
    stock_conc = 1,
    stock_unit = "mg/mL",
    target_volume_ml = 500
  )
  expect_equal(conv$table$pipet_ml, c(0.25, 0.5, 1.0), tolerance = 1e-10)
  expect_equal(conv$table$pipet_ul, c(250, 500, 1000), tolerance = 1e-10)
  expect_equal(conv$sterilization, "autoclavable")

  # Molar stock pipetting: 10 uM from 10 mM stock into 1000 mL = 1 mL = 1000 uL
  conv_m <- pgr_convert(
    "GA3_free",
    10,
    from = "uM",
    to = "mg/L",
    stock_conc = 10,
    stock_unit = "mM",
    target_volume_ml = 1000
  )
  expect_equal(conv_m$table$pipet_ml, 1.0, tolerance = 1e-10)
  expect_equal(conv_m$table$pipet_ul, 1000, tolerance = 1e-10)
  expect_equal(conv_m$sterilization, "filter_0.22um")
})

test_that("pgr_convert S3 methods and input validation behave properly", {
  conv <- pgr_convert("BAP_free", 1)
  capture.output(expect_invisible(p <- print(conv)))
  expect_identical(p, conv)
  df <- as.data.frame(conv)
  expect_s3_class(df, "data.frame")
  expect_equal(nrow(df), 1L)

  expect_error(pgr_convert("IBA_free", 1, salt_form = "K"))
  expect_error(pgr_convert("UNKNOWN_PGR", 1))
  expect_error(pgr_convert("BAP_free", -1))
  expect_error(pgr_convert("BAP_free", 1, stock_conc = 1))
  expect_error(pgr_convert("BAP_free", 1, stock_unit = "mg/mL"))
  expect_error(pgr_convert("BAP_free", 1, from = "g/L"))
})
