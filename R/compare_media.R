#' Compare two media recipes in ion space or salt space
#'
#' @description
#' Compares two \code{tc_recipe} objects, or two standard basal medium names.
#' In \code{by = "ions"} mode the comparison uses the full ion profile with
#' micro and iron counter-ions. In \code{by = "salts"} mode components are
#' outer-joined by \code{component_id} and hydrate differences within the same
#' \code{anhydrous_id} family are flagged.
#'
#' @param recipe_a A \code{tc_recipe} object or a basal medium name
#'   (\code{"MS"}, \code{"B5"}, \code{"N6"}, \code{"WPM"}, or \code{"DKW"}).
#' @param recipe_b A second \code{tc_recipe} object or basal medium name.
#' @param by Either \code{"ions"} or \code{"salts"}.
#'
#' @return A list of class \code{tc_comparison} with elements \code{label_a},
#'   \code{label_b}, \code{by}, \code{table}, and \code{metrics}.
#'
#' @examples
#' comparison <- compare_media("MS", "B5")
#' comparison
#' comparison$table
#'
#' compare_media(medium_recipe("MS"), medium_recipe("WPM"), by = "salts")
#'
#' @export
compare_media <- function(recipe_a, recipe_b,
                          by = c("ions", "salts")) {
  ra <- .tc_compare_recipe(recipe_a, "recipe_a")
  rb <- .tc_compare_recipe(recipe_b, "recipe_b")
  by <- .tc_choice(by, c("ions", "salts"), "by")
  label_a <- .tc_compare_label(ra, recipe_a)
  label_b <- .tc_compare_label(rb, recipe_b)

  if (by == "ions") {
    pa <- salt_to_ions(ra, include_micro_counterions = TRUE)
    pb <- salt_to_ions(rb, include_micro_counterions = TRUE)
    ia <- pa$ions
    ib <- pb$ions
    b_mM <- ib$concentration_mM[match(ia$ion, ib$ion)]
    a_mM <- ia$concentration_mM
    fold <- ifelse(
      a_mM == 0 & b_mM == 0, 1,
      ifelse(a_mM == 0 & b_mM > 0, Inf, b_mM / a_mM)
    )
    table <- data.frame(
      ion = ia$ion,
      category = ia$category,
      a_mM = a_mM,
      b_mM = b_mM,
      diff_b_minus_a_mM = b_mM - a_mM,
      fold_change_b_over_a = fold,
      stringsAsFactors = FALSE
    )

    ma <- pa$summary_metrics
    mb <- pb$summary_metrics
    metric_names <- names(ma)
    a_vals <- vapply(
      metric_names, function(nm) as.numeric(ma[[nm]]), numeric(1)
    )
    b_vals <- vapply(
      metric_names, function(nm) as.numeric(mb[[nm]]), numeric(1)
    )
    metrics <- data.frame(
      metric = metric_names,
      a = a_vals,
      b = b_vals,
      diff_b_minus_a = b_vals - a_vals,
      stringsAsFactors = FALSE
    )
  } else {
    ca <- ra$components
    cb <- rb$components
    ids <- unique(c(ca$component_id, cb$component_id))

    get_col <- function(df, id, col) {
      pos <- match(id, df$component_id)
      out <- rep(0, length(id))
      hit <- !is.na(pos)
      out[hit] <- df[[col]][pos[hit]]
      out
    }

    a_mg <- get_col(ca, ids, "mg_per_l")
    b_mg <- get_col(cb, ids, "mg_per_l")
    a_mmol <- get_col(ca, ids, "mmol_per_l")
    b_mmol <- get_col(cb, ids, "mmol_per_l")

    pos_a <- match(ids, ca$component_id)
    pos_b <- match(ids, cb$component_id)
    group <- rep(NA_character_, length(ids))
    hit_a <- !is.na(pos_a)
    group[hit_a] <- ca$component_group[pos_a[hit_a]]
    hit_b <- is.na(group) & !is.na(pos_b)
    group[hit_b] <- cb$component_group[pos_b[hit_b]]

    a_salts <- ca$component_id[ca$component_id %in% .tc_salts$salt_id]
    b_salts <- cb$component_id[cb$component_id %in% .tc_salts$salt_id]
    anhyd_of <- function(s) {
      idx <- match(s, .tc_salts$salt_id)
      out <- .tc_salts$anhydrous_id[idx]
      out[is.na(idx)] <- NA_character_
      out
    }
    a_an <- anhyd_of(a_salts)
    b_an <- anhyd_of(b_salts)
    hydrate_note <- rep("", length(ids))

    for (i in seq_along(ids)) {
      id <- ids[[i]]
      if (!id %in% .tc_salts$salt_id) {
        next
      }
      if (id %in% a_salts) {
        fam <- a_an[match(id, a_salts)]
        others <- setdiff(b_salts, id)
        same <- others[b_an[match(others, b_salts)] == fam]
        same <- same[!is.na(same)]
        if (length(same) > 0L) {
          hydrate_note[[i]] <- paste0(
            "Recipe A uses ", id, "; recipe B uses ", same[[1L]],
            " (same anhydrous_id ", fam, ")."
          )
        }
      } else if (id %in% b_salts) {
        fam <- b_an[match(id, b_salts)]
        others <- setdiff(a_salts, id)
        same <- others[a_an[match(others, a_salts)] == fam]
        same <- same[!is.na(same)]
        if (length(same) > 0L) {
          hydrate_note[[i]] <- paste0(
            "Recipe B uses ", id, "; recipe A uses ", same[[1L]],
            " (same anhydrous_id ", fam, ")."
          )
        }
      }
    }

    table <- data.frame(
      component_id = ids,
      component_group = group,
      a_mg_l = a_mg,
      b_mg_l = b_mg,
      diff_b_minus_a_mg_l = b_mg - a_mg,
      a_mmol_l = a_mmol,
      b_mmol_l = b_mmol,
      hydrate_note = hydrate_note,
      stringsAsFactors = FALSE
    )

    salt_groups <- c("macro", "iron_chelate", "micro")
    a_salt_mg <- sum(ca$mg_per_l[ca$component_group %in% salt_groups])
    b_salt_mg <- sum(cb$mg_per_l[cb$component_group %in% salt_groups])
    a_salt_mmol <- sum(
      ca$mmol_per_l[ca$component_group %in% salt_groups]
    )
    b_salt_mmol <- sum(
      cb$mmol_per_l[cb$component_group %in% salt_groups]
    )
    metrics <- data.frame(
      metric = c("total_salt_mg_l", "total_salt_mmol_l"),
      a = c(a_salt_mg, a_salt_mmol),
      b = c(b_salt_mg, b_salt_mmol),
      diff_b_minus_a = c(
        b_salt_mg - a_salt_mg,
        b_salt_mmol - a_salt_mmol
      ),
      stringsAsFactors = FALSE
    )
  }

  structure(
    list(
      label_a = label_a,
      label_b = label_b,
      by = by,
      table = table,
      metrics = metrics
    ),
    class = "tc_comparison"
  )
}

# Resolve a tc_recipe or a standard basal medium name.
.tc_compare_recipe <- function(x, arg) {
  if (inherits(x, "tc_recipe")) {
    return(x)
  }
  if (is.character(x) && length(x) == 1L && !is.na(x)) {
    if (!x %in% c("MS", "B5", "N6", "WPM", "DKW")) {
      cli::cli_abort(c(
        "Invalid basal medium name in {.arg {arg}}.",
        "i" = "Allowed names: MS, B5, N6, WPM, DKW."
      ))
    }
    return(medium_recipe(base = x))
  }
  cli::cli_abort(
    "{.arg {arg}} must be a tc_recipe object or a basal medium name."
  )
}

# Comparison label for the returned object.
.tc_compare_label <- function(recipe, original) {
  if (is.character(original) && length(original) == 1L && !is.na(original)) {
    return(original)
  }
  if (identical(recipe$base, "custom")) "custom" else recipe$base
}

#' @rdname compare_media
#' @param x A \code{tc_comparison} object.
#' @param ... Additional arguments (currently unused).
#' @return \code{print()} returns \code{x} invisibly.
#' @export
print.tc_comparison <- function(x, ...) {
  cat("<tc_comparison>\n")
  cat("  A:", x$label_a, "| B:", x$label_b, "| by:", x$by, "\n")
  if (nrow(x$table) > 0L) {
    print(utils::head(x$table, 20L), row.names = FALSE, digits = 5)
  } else {
    cat("  No comparison rows.\n")
  }
  invisible(x)
}

#' @rdname compare_media
#' @param object A \code{tc_comparison} object.
#' @return \code{summary()} returns \code{object} invisibly after printing the
#'   comparison metrics and table summary.
#' @export
summary.tc_comparison <- function(object, ...) {
  cat("<tc_comparison summary>\n")
  cat("  A:", object$label_a, "| B:", object$label_b, "\n")
  cat("  Comparison mode:", object$by, "\n")
  cat("  Rows:", nrow(object$table), "\n")
  cat("  Metrics:\n")
  print(object$metrics, row.names = FALSE, digits = 6)
  if (object$by == "salts" && "hydrate_note" %in% names(object$table)) {
    n_hyd <- sum(nzchar(object$table$hydrate_note))
    cat("  Hydrate differences flagged:", n_hyd, "\n")
  }
  invisible(object)
}

#' @rdname compare_media
#' @param row.names Optional row names for the returned data frame.
#' @param optional Unused; included for compatibility with
#'   \code{as.data.frame()}.
#' @return \code{as.data.frame()} returns the \code{table} data frame.
#' @export
as.data.frame.tc_comparison <- function(x, row.names = NULL,
                                        optional = FALSE, ...) {
  out <- x$table
  if (!is.null(row.names)) {
    rownames(out) <- row.names
  }
  out
}
