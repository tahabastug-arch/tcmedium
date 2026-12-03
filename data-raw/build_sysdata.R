#!/usr/bin/env Rscript
# Build and validate R/sysdata.rda from inst/extdata/*.csv for tcmedium
# Run from package root: Rscript data-raw/build_sysdata.R

set.seed(1L)

# Locate package root cleanly
if (!file.exists("DESCRIPTION") || !dir.exists("inst/extdata")) {
  stop("Run this script from the tcmedium package root directory.", call. = FALSE)
}

read_ext <- function(fname) {
  path <- file.path("inst", "extdata", fname)
  if (!file.exists(path)) {
    stop(sprintf("Missing required extdata file: %s", path), call. = FALSE)
  }
  utils::read.csv(
    path,
    stringsAsFactors = FALSE,
    na.strings = c("NA", ""),
    check.names = FALSE
  )
}

salts <- read_ext("salts.csv")
pgrs  <- read_ext("pgrs_vitamins.csv")
media <- read_ext("media_recipes.csv")
refs  <- read_ext("references.csv")

cat("=== tcmedium build_sysdata.R ===\n")
cat(sprintf(
  "Loaded: salts=%d, pgrs_vitamins=%d, media_recipes=%d, references=%d\n",
  nrow(salts), nrow(pgrs), nrow(media), nrow(refs)
))

# ---------------------------------------------------------------------------
# Check 1: Foreign keys, unique IDs, ^[A-Za-z0-9_]+$ regex, CAS checksum
# ---------------------------------------------------------------------------
id_re <- "^[A-Za-z0-9_]+$"
cas_re <- "^[0-9]{2,7}-[0-9]{2}-[0-9]$"

check_id_col <- function(vals, label) {
  if (any(is.na(vals)) || any(!nzchar(vals))) {
    stop(sprintf("[Check 1 FAIL] NA or empty ID in %s", label), call. = FALSE)
  }
  if (anyDuplicated(vals)) {
    dups <- unique(vals[duplicated(vals)])
    stop(sprintf("[Check 1 FAIL] Duplicate IDs in %s: %s", label, paste(dups, collapse = ", ")), call. = FALSE)
  }
  bad <- vals[!grepl(id_re, vals)]
  if (length(bad) > 0L) {
    stop(sprintf("[Check 1 FAIL] Invalid ID format in %s: %s", label, paste(bad, collapse = ", ")), call. = FALSE)
  }
}

check_cas_col <- function(vals, ids, label) {
  if (any(is.na(vals))) {
    bad_ids <- ids[is.na(vals)]
    stop(sprintf("[Check 1 FAIL] Missing CAS in %s: %s", label, paste(bad_ids, collapse = ", ")), call. = FALSE)
  }
  for (i in seq_along(vals)) {
    cas <- vals[i]
    if (!grepl(cas_re, cas)) {
      stop(sprintf("[Check 1 FAIL] Malformed CAS '%s' for %s (%s)", cas, ids[i], label), call. = FALSE)
    }
    digits <- as.integer(strsplit(gsub("-", "", cas), "", fixed = TRUE)[[1L]])
    n <- length(digits)
    check_digit <- digits[n]
    weights <- rev(seq_len(n - 1L))
    calc <- sum(digits[seq_len(n - 1L)] * weights) %% 10L
    if (calc != check_digit) {
      stop(sprintf("[Check 1 FAIL] Invalid CAS checksum '%s' for %s (%s)", cas, ids[i], label), call. = FALSE)
    }
  }
}

check_id_col(salts$salt_id, "salts$salt_id")
check_id_col(pgrs$compound_id, "pgrs$compound_id")
check_id_col(refs$ref_id, "refs$ref_id")

# Check anhydrous_id format and stoichiometric consistency within hydrate families
if (any(is.na(salts$anhydrous_id)) || any(!grepl(id_re, salts$anhydrous_id))) {
  stop("[Check 1 FAIL] Invalid salts$anhydrous_id values.", call. = FALSE)
}

# Zero ID overlap between salts and pgrs_vitamins
overlap_ids <- intersect(salts$salt_id, pgrs$compound_id)
if (length(overlap_ids) > 0L) {
  stop(sprintf("[Check 1 FAIL] ID overlap between salts and pgrs_vitamins: %s", paste(overlap_ids, collapse = ", ")), call. = FALSE)
}

# Foreign keys -> references.csv
for (pair in list(
  list(salts$ref_id, "salts$ref_id"),
  list(pgrs$ref_id, "pgrs$ref_id"),
  list(media$ref_id, "media$ref_id")
)) {
  missing_refs <- setdiff(unique(pair[[1L]]), refs$ref_id)
  if (length(missing_refs) > 0L) {
    stop(sprintf("[Check 1 FAIL] Unknown ref_id in %s: %s", pair[[2L]], paste(missing_refs, collapse = ", ")), call. = FALSE)
  }
}

# Foreign keys -> media_recipes.csv$component_id
salt_groups <- c("macro", "iron_chelate", "micro")
org_groups  <- c("vitamin", "organic", "pgr")
valid_groups <- c(salt_groups, org_groups)
if (!all(media$component_group %in% valid_groups)) {
  stop("[Check 1 FAIL] Invalid component_group in media_recipes.csv", call. = FALSE)
}
salt_rows <- media[media$component_group %in% salt_groups, , drop = FALSE]
org_rows  <- media[media$component_group %in% org_groups, , drop = FALSE]
miss_salts <- setdiff(unique(salt_rows$component_id), salts$salt_id)
miss_orgs  <- setdiff(unique(org_rows$component_id), pgrs$compound_id)
if (length(miss_salts) > 0L) {
  stop(sprintf("[Check 1 FAIL] Unknown salt component_id in media_recipes.csv: %s", paste(miss_salts, collapse = ", ")), call. = FALSE)
}
if (length(miss_orgs) > 0L) {
  stop(sprintf("[Check 1 FAIL] Unknown organic/vitamin component_id in media_recipes.csv: %s", paste(miss_orgs, collapse = ", ")), call. = FALSE)
}

# Check categorical enums
valid_roles <- c("macro", "iron_chelate", "micro")
valid_compat <- c("macro_Ca", "macro_SO4_PO4", "macro_N_neutral", "iron_chelate", "micro")
valid_steril <- c("autoclavable", "partial_loss", "filter_0.22um")
valid_prov <- c("doi_verified", "print_primary", "database_verified")

if (!all(salts$role %in% valid_roles)) stop("[Check 1 FAIL] Invalid salts$role", call. = FALSE)
if (!all(salts$stock_compat_group %in% valid_compat)) stop("[Check 1 FAIL] Invalid salts$stock_compat_group", call. = FALSE)
if (!all(pgrs$sterilization %in% valid_steril)) stop("[Check 1 FAIL] Invalid pgrs$sterilization", call. = FALSE)
if (!all(refs$provenance_type %in% valid_prov)) stop("[Check 1 FAIL] Invalid refs$provenance_type", call. = FALSE)

# Check provenance vs DOI consistency
bad_doi_ver <- refs$ref_id[refs$provenance_type == "doi_verified" & is.na(refs$doi)]
bad_print   <- refs$ref_id[refs$provenance_type == "print_primary" & !is.na(refs$doi)]
if (length(bad_doi_ver) > 0L) {
  stop(sprintf("[Check 1 FAIL] doi_verified missing DOI: %s", paste(bad_doi_ver, collapse = ", ")), call. = FALSE)
}
if (length(bad_print) > 0L) {
  stop(sprintf("[Check 1 FAIL] print_primary must have doi = NA: %s", paste(bad_print, collapse = ", ")), call. = FALSE)
}

# CAS checksum & uniqueness within table (distinct hydrate/salt forms must have distinct CAS)
check_cas_col(salts$cas, salts$salt_id, "salts")
check_cas_col(pgrs$cas, pgrs$compound_id, "pgrs_vitamins")
if (anyDuplicated(salts$cas)) {
  stop(sprintf("[Check 1 FAIL] Duplicate CAS in salts.csv: %s", paste(unique(salts$cas[duplicated(salts$cas)]), collapse = ", ")), call. = FALSE)
}
if (anyDuplicated(pgrs$cas)) {
  stop(sprintf("[Check 1 FAIL] Duplicate CAS in pgrs_vitamins.csv: %s", paste(unique(pgrs$cas[duplicated(pgrs$cas)]), collapse = ", ")), call. = FALSE)
}

# Check hydrate family stoichiometry consistency
ion_cols <- c(
  "n_NO3", "n_NH4", "n_K", "n_Ca", "n_Mg", "n_SO4", "n_H2PO4",
  "n_Cl", "n_Na", "n_Fe", "n_EDTA", "n_B", "n_Mn", "n_Zn",
  "n_Cu", "n_Mo", "n_Co", "n_I"
)
if (!all(ion_cols %in% names(salts))) {
  stop("[Check 1 FAIL] Missing required ion columns in salts.csv", call. = FALSE)
}
for (fam in unique(salts$anhydrous_id)) {
  sub <- salts[salts$anhydrous_id == fam, ion_cols, drop = FALSE]
  if (nrow(sub) > 1L) {
    for (r in 2:nrow(sub)) {
      if (!all(as.numeric(sub[1L, ]) == as.numeric(sub[r, ]))) {
        stop(sprintf("[Check 1 FAIL] Hydrate family '%s' has mismatched ion stoichiometry.", fam), call. = FALSE)
      }
    }
  }
}

cat("[Check 1 PASS] Foreign keys, unique regex IDs, provenance, and CAS checksums verified.\n")

# ---------------------------------------------------------------------------
# Check 2: Embedded IUPAC atomic weights -> theoretical MW from salts$formula
# ---------------------------------------------------------------------------
iupac_aw <- c(
  H  = 1.008,
  B  = 10.81,
  C  = 12.011,
  N  = 14.007,
  O  = 15.999,
  Na = 22.989769,
  Mg = 24.305,
  P  = 30.973762,
  S  = 32.06,
  Cl = 35.45,
  K  = 39.0983,
  Ca = 40.078,
  Mn = 54.938044,
  Fe = 55.845,
  Co = 58.933194,
  Cu = 63.546,
  Zn = 65.38,
  Mo = 95.95,
  I  = 126.90447
)

parse_single_unit <- function(expr) {
  # Tokenize into (, ), Element, Integer
  chars <- strsplit(expr, "", fixed = TRUE)[[1L]]
  n <- length(chars)
  pos <- 1L

  parse_group <- function() {
    counts <- list()
    while (pos <= n) {
      ch <- chars[pos]
      if (ch == ")") {
        pos <<- pos + 1L
        break
      } else if (ch == "(") {
        pos <<- pos + 1L
        sub_counts <- parse_group()
        mult <- read_num()
        for (el in names(sub_counts)) {
          counts[[el]] <- (counts[[el]] %||% 0) + sub_counts[[el]] * mult
        }
      } else if (grepl("[A-Z]", ch)) {
        el <- ch
        pos <<- pos + 1L
        while (pos <= n && grepl("[a-z]", chars[pos])) {
          el <- paste0(el, chars[pos])
          pos <<- pos + 1L
        }
        mult <- read_num()
        counts[[el]] <- (counts[[el]] %||% 0) + mult
      } else {
        stop(sprintf("Unexpected character '%s' in formula '%s'", ch, expr), call. = FALSE)
      }
    }
    counts
  }

  read_num <- function() {
    start <- pos
    while (pos <= n && grepl("[0-9]", chars[pos])) {
      pos <<- pos + 1L
    }
    if (pos == start) return(1)
    as.numeric(paste(chars[start:(pos - 1L)], collapse = ""))
  }

  parse_group()
}

`%||%` <- function(a, b) if (is.null(a)) b else a

calc_formula_mw <- function(formula_str) {
  # Split on dot or middle-dot for hydrates
  parts <- strsplit(gsub("\u00b7", ".", formula_str, fixed = TRUE), ".", fixed = TRUE)[[1L]]
  total <- list()
  for (pt in parts) {
    pt <- trimws(pt)
    m <- regexpr("^[0-9]+", pt)
    if (m > 0L) {
      len <- attr(m, "match.length")
      lead_mult <- as.numeric(substr(pt, 1L, len))
      body <- substr(pt, len + 1L, nchar(pt))
    } else {
      lead_mult <- 1
      body <- pt
    }
    sub <- parse_single_unit(body)
    for (el in names(sub)) {
      total[[el]] <- (total[[el]] %||% 0) + sub[[el]] * lead_mult
    }
  }
  mw <- 0
  for (el in names(total)) {
    if (!el %in% names(iupac_aw)) {
      stop(sprintf("Element '%s' not in IUPAC table (formula: %s)", el, formula_str), call. = FALSE)
    }
    mw <- mw + total[[el]] * iupac_aw[[el]]
  }
  mw
}

mw_calc <- vapply(salts$formula, calc_formula_mw, numeric(1L))
mw_diff <- abs(salts$mw_g_mol - mw_calc)
bad_mw <- which(mw_diff > 0.05)
if (length(bad_mw) > 0L) {
  msg <- paste(
    sprintf("%s (%s): table=%.4f calc=%.4f diff=%.4f",
            salts$salt_id[bad_mw], salts$formula[bad_mw],
            salts$mw_g_mol[bad_mw], mw_calc[bad_mw], mw_diff[bad_mw]),
    collapse = "\n  "
  )
  stop(sprintf("[Check 2 FAIL] IUPAC MW tolerance (> 0.05 g/mol) exceeded:\n  %s", msg), call. = FALSE)
}
cat(sprintf("[Check 2 PASS] IUPAC formula MW verified for all %d salts (max |diff| = %.4f g/mol <= 0.05).\n",
            nrow(salts), max(mw_diff)))

# ---------------------------------------------------------------------------
# Check 3: Species-aware electroneutrality check
# ---------------------------------------------------------------------------
z_std <- c(
  n_NO3   = -1,
  n_NH4   =  1,
  n_K     =  1,
  n_Ca    =  2,
  n_Mg    =  2,
  n_SO4   = -2,
  n_H2PO4 = -1,
  n_Cl    = -1,
  n_Na    =  1,
  n_Fe    =  0,
  n_EDTA  =  0,
  n_B     =  0,  # neutral boric acid H3BO3 at pH 5.7-5.8
  n_Mn    =  2,
  n_Zn    =  2,
  n_Cu    =  2,
  n_Mo    = -2,  # MoO4^2-
  n_Co    =  2,
  n_I     = -1
)

for (i in seq_len(nrow(salts))) {
  sid  <- salts$salt_id[i]
  role <- salts$role[i]
  vec  <- as.numeric(salts[i, ion_cols])
  names(vec) <- ion_cols

  if (role %in% c("macro", "micro")) {
    q <- sum(vec * z_std[ion_cols])
    if (abs(q) >= 1e-9) {
      stop(sprintf("[Check 3 FAIL] Electroneutrality violation for %s (%s): net charge = %.6f", sid, role, q), call. = FALSE)
    }
  } else if (role == "iron_chelate") {
    if (sid == "FeSO4_7H2O") {
      z_fe <- z_std
      z_fe["n_Fe"] <- 2
      q <- sum(vec * z_fe[ion_cols])
    } else if (sid == "Na2EDTA_2H2O") {
      z_edta <- z_std
      z_edta["n_EDTA"] <- -2 # H2EDTA^2-
      q <- sum(vec * z_edta[ion_cols])
    } else if (grepl("^FeNaEDTA_", sid)) {
      z_fena <- z_std
      z_fena["n_Fe"] <- 3
      z_fena["n_EDTA"] <- -4 # EDTA^4-
      q <- sum(vec * z_fena[ion_cols])
    } else {
      stop(sprintf("[Check 3 FAIL] Unhandled iron_chelate species: %s", sid), call. = FALSE)
    }
    if (abs(q) >= 1e-9) {
      stop(sprintf("[Check 3 FAIL] Iron-chelate electroneutrality violation for %s: net charge = %.6f", sid, q), call. = FALSE)
    }
  }
}
cat("[Check 3 PASS] Species-aware electroneutrality verified for all macro, micro, and iron_chelate salts.\n")

# Check 3b: Solution-level electroneutrality across all 5 standard media under closed salt-dissociation speciation
salt_net_charge <- vapply(seq_len(nrow(salts)), function(i) {
  sid  <- salts$salt_id[i]
  role <- salts$role[i]
  vec  <- as.numeric(salts[i, ion_cols])
  names(vec) <- ion_cols
  if (role %in% c("macro", "micro")) {
    sum(vec * z_std[ion_cols])
  } else if (sid == "FeSO4_7H2O") {
    z_fe <- z_std; z_fe["n_Fe"] <- 2; sum(vec * z_fe[ion_cols])
  } else if (sid == "Na2EDTA_2H2O") {
    z_ed <- z_std; z_ed["n_EDTA"] <- -2; sum(vec * z_ed[ion_cols])
  } else {
    # FeNaEDTA_*: Na+ (+1) + [Fe(EDTA)]- (-1) -> equivalent to Fe(+3) + Na(+1) + EDTA(-4)
    z_fn <- z_std; z_fn["n_Fe"] <- 3; z_fn["n_EDTA"] <- -4; sum(vec * z_fn[ion_cols])
  }
}, numeric(1L))
names(salt_net_charge) <- salts$salt_id

for (mid in c("MS", "B5", "N6", "WPM", "DKW")) {
  sub <- media[media$medium_id == mid & media$component_group %in% salt_groups, , drop = FALSE]
  idx <- match(sub$component_id, salts$salt_id)
  mmol_l <- sub$mg_per_l / salts$mw_g_mol[idx]
  q_sol <- sum(mmol_l * salt_net_charge[sub$component_id])
  if (abs(q_sol) >= 1e-12) {
    stop(sprintf("[Check 3b FAIL] Solution charge balance violation for %s: %.12f mEq/L", mid, q_sol), call. = FALSE)
  }
}
cat("[Check 3b PASS] Closed salt-dissociation solution electroneutrality (< 1e-12 mEq/L) verified for all 5 media.\n")

# ---------------------------------------------------------------------------
# Check 4: MS (1962) dual-mode reference cross-check (tol = 0.05 mM)
# ---------------------------------------------------------------------------
compute_medium_ions <- function(medium_id, include_micro_counterions = TRUE) {
  sub <- media[media$medium_id == medium_id & media$component_group %in% salt_groups, , drop = FALSE]
  idx <- match(sub$component_id, salts$salt_id)
  s_sub <- salts[idx, , drop = FALSE]
  if (!include_micro_counterions) {
    keep <- s_sub$role == "macro"
    sub <- sub[keep, , drop = FALSE]
    s_sub <- s_sub[keep, , drop = FALSE]
  }
  mmol_l <- sub$mg_per_l / s_sub$mw_g_mol # mg/L divided by g/mol = mmol/L = mM
  A <- as.matrix(s_sub[, ion_cols, drop = FALSE])
  ions <- colSums(A * mmol_l)
  names(ions) <- sub("^n_", "", names(ions))
  ions
}

ms_macro <- compute_medium_ions("MS", include_micro_counterions = FALSE)
ms_full  <- compute_medium_ions("MS", include_micro_counterions = TRUE)

ref_macro <- c(NO3 = 39.41, NH4 = 20.61, K = 20.04, Ca = 2.99, Mg = 1.50, H2PO4 = 1.25, SO4 = 1.50, Cl = 5.99)
ref_full  <- c(SO4 = 1.73, K = 20.05, Na = 0.20)

tol <- 0.05
for (nm in names(ref_macro)) {
  diff_v <- abs(ms_macro[[nm]] - ref_macro[[nm]])
  if (diff_v > tol) {
    stop(sprintf("[Check 4 FAIL] MS macro-only %s = %.4f mM vs ref %.2f mM (|diff|=%.4f > %.2f)",
                 nm, ms_macro[[nm]], ref_macro[[nm]], diff_v, tol), call. = FALSE)
  }
}
for (nm in names(ref_full)) {
  diff_v <- abs(ms_full[[nm]] - ref_full[[nm]])
  if (diff_v > tol) {
    stop(sprintf("[Check 4 FAIL] MS full-mode %s = %.4f mM vs ref %.2f mM (|diff|=%.4f > %.2f)",
                 nm, ms_full[[nm]], ref_full[[nm]], diff_v, tol), call. = FALSE)
  }
}
cat("[Check 4 PASS] MS (1962) dual-mode ion cross-check passed (all ions within 0.05 mM).\n")

# ---------------------------------------------------------------------------
# Check 5: Print 5-medium summary table (full mode, include_micro_counterions=TRUE)
# ---------------------------------------------------------------------------
cat("\n=== Check 5: 5 Standard Media Macro-Ion Summary (mM, full mode) ===\n")
media_ids <- c("MS", "B5", "N6", "WPM", "DKW")
summary_rows <- lapply(media_ids, function(mid) {
  v <- compute_medium_ions(mid, include_micro_counterions = TRUE)
  total_n <- v[["NO3"]] + v[["NH4"]]
  ratio <- if (v[["NH4"]] > 0) v[["NO3"]] / v[["NH4"]] else Inf
  data.frame(
    medium = mid,
    NO3 = round(v[["NO3"]], 2),
    NH4 = round(v[["NH4"]], 2),
    Total_N = round(total_n, 2),
    NO3_NH4 = round(ratio, 2),
    K = round(v[["K"]], 2),
    Ca = round(v[["Ca"]], 2),
    Mg = round(v[["Mg"]], 2),
    H2PO4 = round(v[["H2PO4"]], 2),
    SO4 = round(v[["SO4"]], 2),
    Cl = round(v[["Cl"]], 2),
    Na = round(v[["Na"]], 2),
    stringsAsFactors = FALSE
  )
})
summary_df <- do.call(rbind, summary_rows)
print(summary_df, row.names = FALSE)
cat("[Check 5 PASS] 5-medium summary table generated.\n")

# ---------------------------------------------------------------------------
# Check 6: Save internal datasets to R/sysdata.rda
# ---------------------------------------------------------------------------
.tc_salts <- salts
.tc_pgrs  <- pgrs
.tc_media <- media
.tc_refs  <- refs

if (!dir.exists("R")) dir.create("R", recursive = TRUE)
save(
  .tc_salts, .tc_pgrs, .tc_media, .tc_refs,
  file = file.path("R", "sysdata.rda"),
  compress = "xz",
  version = 3L
)
fsize <- file.info(file.path("R", "sysdata.rda"))$size
cat(sprintf("\n[Check 6 PASS] Saved R/sysdata.rda (%d bytes, xz, version 3).\n", fsize))
cat("=== ALL 6/6 CHECKS PASSED ===\n")
