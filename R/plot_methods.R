# Suppress R CMD check notes for ggplot2 NSE column bindings.
utils::globalVariables(c(
  "ion_label", "concentration_mM", "group_label",
  "series_label", "value_mM",
  "item_label", "diff_val", "direction_label", "value_plot"
))

# Resolve plotting engine safely for CRAN and --no-suggested environments.
.tc_resolve_plot_engine <- function(engine) {
  engine <- .tc_choice(engine, c("auto", "ggplot2", "base"), "engine")
  if (engine == "auto") {
    if (requireNamespace("ggplot2", quietly = TRUE)) {
      return("ggplot2")
    }
    return("base")
  }
  if (engine == "ggplot2" && !requireNamespace("ggplot2", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg ggplot2} is required when {.code engine = \"ggplot2\"}.",
      "i" = "Install it with {.code install.packages(\"ggplot2\")} or use {.code engine = \"base\"}."
    ))
  }
  engine
}

# Format NO3-/NH4+ ratio safely without leaking Inf or NaN.
.tc_format_n_ratio_short <- function(no3, nh4, digits = 2L) {
  fmt <- paste0("%.", digits, "f")
  if (is.finite(nh4) && nh4 > 0 && is.finite(no3) && no3 > 0) {
    paste0("NO3-/NH4+ = ", sprintf(fmt, no3 / nh4))
  } else if (is.finite(no3) && no3 > 0 && (!is.finite(nh4) || nh4 <= 0)) {
    "NO3- only (NH4+ = 0)"
  } else if (is.finite(nh4) && nh4 > 0 && (!is.finite(no3) || no3 <= 0)) {
    "NH4+ only (NO3- = 0)"
  } else {
    "N-free"
  }
}

# Human-readable ion group labels for plot legends.
.tc_ion_group_label <- function(category) {
  map <- c(
    macro_cation = "Macro cation",
    macro_anion = "Macro anion",
    micro_or_chelate = "Micro / chelate"
  )
  out <- unname(map[category])
  out[is.na(out)] <- "Other"
  out
}

#' Plot tcmedium ion profiles, LP solutions, and media comparisons
#'
#' @description
#' S3 \code{plot()} methods for \code{tc_ion_profile}, \code{tc_lp_solution},
#' and \code{tc_comparison} objects. When \code{engine = "auto"} (default),
#' publication-ready \pkg{ggplot2} graphics are returned if \pkg{ggplot2} is
#' installed; otherwise, a base \pkg{graphics} horizontal barplot fallback is
#' drawn so plotting works even in minimal \code{--no-suggested} environments.
#'
#' @param x An object of class \code{tc_ion_profile}, \code{tc_lp_solution},
#'   or \code{tc_comparison}.
#' @param include Character string specifying which ions (or components in
#'   salt-space comparisons) to display: \code{"macro"} (default) or
#'   \code{"all"}.
#' @param type For \code{plot.tc_comparison()}, either \code{"diff"} (default,
#'   diverging bar chart of \code{B - A}) or \code{"side_by_side"} (grouped bar
#'   chart of \code{A} vs \code{B}).
#' @param engine Plotting backend: \code{"auto"} (default), \code{"ggplot2"},
#'   or \code{"base"}.
#' @param ... Additional arguments passed to the underlying base plotting call
#'   when \code{engine = "base"} (currently unused for \code{"ggplot2"}).
#'
#' @return A \code{ggplot} object when the \code{"ggplot2"} engine is used, or
#'   \code{x} invisibly after drawing on the active graphics device when the
#'   \code{"base"} engine is used.
#'
#' @examples
#' prof <- salt_to_ions(medium_recipe("MS"))
#' plot(prof, engine = "base")
#'
#' target <- c(
#'   NO3 = 40, NH4 = 20, K = 20, Ca = 3,
#'   Mg = 1.5, SO4 = 1.5, H2PO4 = 1.25, Cl = 4.75
#' )
#' sol <- solve_ion_recipe(target, mode = "exact")
#' plot(sol, engine = "base")
#'
#' cmp <- compare_media("MS", "B5", by = "ions")
#' plot(cmp, type = "diff", engine = "base")
#'
#' @name plot.tcmedium
#' @importFrom graphics plot
NULL

#' @rdname plot.tcmedium
#' @export
plot.tc_ion_profile <- function(x,
                                include = c("macro", "all"),
                                engine = c("auto", "ggplot2", "base"),
                                ...) {
  if (!inherits(x, "tc_ion_profile")) {
    cli::cli_abort("{.arg x} must be a tc_ion_profile object.")
  }
  include <- .tc_choice(include, c("macro", "all"), "include")
  eng <- .tc_resolve_plot_engine(engine)

  df <- x$ions
  if (include == "macro") {
    df <- df[df$category %in% c("macro_cation", "macro_anion"), , drop = FALSE]
  } else {
    pos <- df$concentration_mM > 0
    if (any(pos)) {
      df <- df[pos, , drop = FALSE]
    }
  }

  ord <- order(df$concentration_mM, df$ion)
  df <- df[ord, , drop = FALSE]
  df$ion_label <- factor(df$ion, levels = df$ion)
  df$group_label <- factor(
    .tc_ion_group_label(df$category),
    levels = c("Macro cation", "Macro anion", "Micro / chelate")
  )

  no3 <- x$ions$concentration_mM[match("NO3", x$ions$ion)]
  nh4 <- x$ions$concentration_mM[match("NH4", x$ions$ion)]
  ratio_txt <- .tc_format_n_ratio_short(no3, nh4, digits = 2L)
  m <- x$summary_metrics
  title_txt <- paste0("Ion Profile: ", x$source)
  subtitle_txt <- sprintf(
    "Total N = %.2f mM | %s | I = %.1f mM",
    m$total_N_mM,
    ratio_txt,
    m$ionic_strength_mM
  )

  pal <- c(
    "Macro cation" = "#0072B2",
    "Macro anion" = "#D55E00",
    "Micro / chelate" = "#009E73"
  )

  if (eng == "ggplot2") {
    p <- ggplot2::ggplot(
      df,
      ggplot2::aes(x = concentration_mM, y = ion_label, fill = group_label)
    ) +
      ggplot2::geom_col(width = 0.72) +
      ggplot2::scale_fill_manual(values = pal, drop = TRUE) +
      ggplot2::labs(
        title = title_txt,
        subtitle = subtitle_txt,
        x = "Concentration (mM)",
        y = "Ion",
        fill = "Ion group"
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(legend.position = "bottom")
    return(p)
  }

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  graphics::par(mar = c(4.5, 5.5, 4.0, 1.5))

  cols <- unname(pal[as.character(df$group_label)])
  present_groups <- unique(as.character(df$group_label))
  xmax <- max(df$concentration_mM, na.rm = TRUE)
  if (!is.finite(xmax) || xmax <= 0) {
    xmax <- 1
  }

  graphics::barplot(
    height = df$concentration_mM,
    names.arg = as.character(df$ion),
    horiz = TRUE,
    las = 1,
    col = cols,
    border = NA,
    xlim = c(0, xmax * 1.15),
    xlab = "Concentration (mM)",
    main = title_txt,
    ...
  )
  graphics::mtext(subtitle_txt, side = 3, line = 0.3, cex = 0.85)
  graphics::legend(
    "bottomright",
    legend = present_groups,
    fill = unname(pal[present_groups]),
    bty = "n",
    cex = 0.85
  )
  invisible(x)
}

#' @rdname plot.tcmedium
#' @export
plot.tc_lp_solution <- function(x,
                                engine = c("auto", "ggplot2", "base"),
                                ...) {
  if (!inherits(x, "tc_lp_solution")) {
    cli::cli_abort("{.arg x} must be a tc_lp_solution object.")
  }
  eng <- .tc_resolve_plot_engine(engine)

  fit <- x$ion_fit
  keep <- fit$target_balanced_mM > 0 |
    (!is.na(fit$achieved_mM) & fit$achieved_mM > 0)
  if (any(keep)) {
    fit <- fit[keep, , drop = FALSE]
  }

  ach_plot <- ifelse(is.na(fit$achieved_mM), 0, fit$achieved_mM)
  ord <- order(pmax(fit$target_balanced_mM, ach_plot), fit$ion)
  fit <- fit[ord, , drop = FALSE]
  ach_plot <- ach_plot[ord]

  title_txt <- "Inverse LP Ion Fit: Target vs Achieved"
  if (identical(x$status, "infeasible") ||
      is.na(x$diagnostics$max_abs_residual_mM)) {
    subtitle_txt <- sprintf(
      "Status: %s (%s mode) | No feasible salt solution",
      x$status, x$mode
    )
  } else {
    subtitle_txt <- sprintf(
      "Status: %s (%s mode) | Max |residual| = %.2e mM | L1 = %.3f mM",
      x$status,
      x$mode,
      x$diagnostics$max_abs_residual_mM,
      x$diagnostics$l1_residual_mM
    )
  }

  pal <- c("Target" = "#56B4E9", "Achieved" = "#0072B2")

  if (eng == "ggplot2") {
    long_df <- data.frame(
      ion_label = factor(rep(fit$ion, 2L), levels = fit$ion),
      series_label = factor(
        rep(c("Target", "Achieved"), each = nrow(fit)),
        levels = c("Target", "Achieved")
      ),
      value_mM = c(fit$target_balanced_mM, ach_plot),
      stringsAsFactors = FALSE
    )

    p <- ggplot2::ggplot(
      long_df,
      ggplot2::aes(x = value_mM, y = ion_label, fill = series_label)
    ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = 0.75),
        width = 0.68
      ) +
      ggplot2::scale_fill_manual(values = pal) +
      ggplot2::labs(
        title = title_txt,
        subtitle = subtitle_txt,
        x = "Concentration (mM)",
        y = "Ion",
        fill = "Series"
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(legend.position = "bottom")
    return(p)
  }

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  graphics::par(mar = c(4.5, 5.5, 4.0, 1.5))

  mat <- rbind(
    Target = fit$target_balanced_mM,
    Achieved = ach_plot
  )
  colnames(mat) <- fit$ion
  xmax <- max(mat, na.rm = TRUE)
  if (!is.finite(xmax) || xmax <= 0) {
    xmax <- 1
  }

  graphics::barplot(
    height = mat,
    beside = TRUE,
    horiz = TRUE,
    las = 1,
    col = unname(pal),
    border = NA,
    xlim = c(0, xmax * 1.15),
    xlab = "Concentration (mM)",
    main = title_txt,
    ...
  )
  graphics::mtext(subtitle_txt, side = 3, line = 0.3, cex = 0.85)
  graphics::legend(
    "bottomright",
    legend = names(pal),
    fill = unname(pal),
    bty = "n",
    cex = 0.85
  )
  invisible(x)
}

#' @rdname plot.tcmedium
#' @export
plot.tc_comparison <- function(x,
                               type = c("diff", "side_by_side"),
                               include = c("macro", "all"),
                               engine = c("auto", "ggplot2", "base"),
                               ...) {
  if (!inherits(x, "tc_comparison")) {
    cli::cli_abort("{.arg x} must be a tc_comparison object.")
  }
  type <- .tc_choice(type, c("diff", "side_by_side"), "type")
  include <- .tc_choice(include, c("macro", "all"), "include")
  eng <- .tc_resolve_plot_engine(engine)

  tbl <- x$table
  if (identical(x$by, "ions")) {
    if (include == "macro") {
      tbl <- tbl[tbl$category %in% c("macro_cation", "macro_anion"), ,
                 drop = FALSE]
    } else {
      pos <- tbl$a_mM > 0 | tbl$b_mM > 0
      if (any(pos)) {
        tbl <- tbl[pos, , drop = FALSE]
      }
    }
    items <- tbl$ion
    val_a <- tbl$a_mM
    val_b <- tbl$b_mM
    diff_v <- tbl$diff_b_minus_a_mM
    unit_lbl <- "mM"
    y_lbl <- "Ion"
  } else {
    if (include == "macro") {
      sub <- tbl[tbl$component_group == "macro", , drop = FALSE]
      if (nrow(sub) > 0L) {
        tbl <- sub
      }
    }
    items <- tbl$component_id
    val_a <- tbl$a_mg_l
    val_b <- tbl$b_mg_l
    diff_v <- tbl$diff_b_minus_a_mg_l
    unit_lbl <- "mg/L"
    y_lbl <- "Component"
  }

  lbl_a <- x$label_a
  lbl_b <- x$label_b
  if (identical(lbl_a, lbl_b)) {
    lbl_a <- paste0("A: ", lbl_a)
    lbl_b <- paste0("B: ", lbl_b)
  }

  if (type == "diff") {
    ord <- order(diff_v, items)
    items <- items[ord]
    diff_v <- diff_v[ord]
    dir_lbl <- ifelse(
      diff_v > 0, paste0("Higher in ", lbl_b),
      ifelse(diff_v < 0, paste0("Higher in ", lbl_a), "Equal")
    )
    pal <- stats::setNames(
      c("#009E73", "#D55E00", "#999999"),
      c(paste0("Higher in ", lbl_b), paste0("Higher in ", lbl_a), "Equal")
    )
    title_txt <- paste0(
      "Media Comparison (", lbl_b, " - ", lbl_a, ")"
    )
    subtitle_txt <- paste0(
      "Difference in ", x$by, " space (", unit_lbl, ")"
    )

    if (eng == "ggplot2") {
      df <- data.frame(
        item_label = factor(items, levels = items),
        diff_val = diff_v,
        direction_label = factor(dir_lbl, levels = names(pal)),
        stringsAsFactors = FALSE
      )
      p <- ggplot2::ggplot(
        df,
        ggplot2::aes(x = diff_val, y = item_label, fill = direction_label)
      ) +
        ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "#444444") +
        ggplot2::geom_col(width = 0.72) +
        ggplot2::scale_fill_manual(values = pal, drop = TRUE) +
        ggplot2::labs(
          title = title_txt,
          subtitle = subtitle_txt,
          x = paste0("Delta (", lbl_b, " - ", lbl_a, ", ", unit_lbl, ")"),
          y = y_lbl,
          fill = "Direction"
        ) +
        ggplot2::theme_minimal(base_size = 11) +
        ggplot2::theme(legend.position = "bottom")
      return(p)
    }

    old_par <- graphics::par(no.readonly = TRUE)
    on.exit(graphics::par(old_par), add = TRUE)
    graphics::par(mar = c(4.5, 6.5, 4.0, 1.5))

    rng <- range(c(0, diff_v), na.rm = TRUE)
    pad <- max(abs(rng)) * 0.15
    if (!is.finite(pad) || pad == 0) {
      pad <- 1
    }
    cols <- unname(pal[dir_lbl])
    present <- unique(dir_lbl)

    graphics::barplot(
      height = diff_v,
      names.arg = items,
      horiz = TRUE,
      las = 1,
      col = cols,
      border = NA,
      xlim = c(rng[[1L]] - pad, rng[[2L]] + pad),
      xlab = paste0("Delta (", lbl_b, " - ", lbl_a, ", ", unit_lbl, ")"),
      main = title_txt,
      ...
    )
    graphics::abline(v = 0, lty = 2, col = "#444444")
    graphics::mtext(subtitle_txt, side = 3, line = 0.3, cex = 0.85)
    graphics::legend(
      "bottomright",
      legend = present,
      fill = unname(pal[present]),
      bty = "n",
      cex = 0.85
    )
    return(invisible(x))
  }

  ord <- order(pmax(val_a, val_b), items)
  items <- items[ord]
  val_a <- val_a[ord]
  val_b <- val_b[ord]
  pal <- stats::setNames(c("#0072B2", "#E69F00"), c(lbl_a, lbl_b))
  title_txt <- paste0("Media Comparison: ", lbl_a, " vs ", lbl_b)
  subtitle_txt <- paste0("Side-by-side ", x$by, " comparison (", unit_lbl, ")")

  if (eng == "ggplot2") {
    long_df <- data.frame(
      item_label = factor(rep(items, 2L), levels = items),
      series_label = factor(
        rep(c(lbl_a, lbl_b), each = length(items)),
        levels = c(lbl_a, lbl_b)
      ),
      value_plot = c(val_a, val_b),
      stringsAsFactors = FALSE
    )
    p <- ggplot2::ggplot(
      long_df,
      ggplot2::aes(x = value_plot, y = item_label, fill = series_label)
    ) +
      ggplot2::geom_col(
        position = ggplot2::position_dodge(width = 0.75),
        width = 0.68
      ) +
      ggplot2::scale_fill_manual(values = pal) +
      ggplot2::labs(
        title = title_txt,
        subtitle = subtitle_txt,
        x = paste0("Concentration (", unit_lbl, ")"),
        y = y_lbl,
        fill = "Medium"
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(legend.position = "bottom")
    return(p)
  }

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)
  graphics::par(mar = c(4.5, 6.5, 4.0, 1.5))

  mat <- rbind(val_a, val_b)
  rownames(mat) <- c(lbl_a, lbl_b)
  colnames(mat) <- items
  xmax <- max(mat, na.rm = TRUE)
  if (!is.finite(xmax) || xmax <= 0) {
    xmax <- 1
  }

  graphics::barplot(
    height = mat,
    beside = TRUE,
    horiz = TRUE,
    las = 1,
    col = unname(pal),
    border = NA,
    xlim = c(0, xmax * 1.15),
    xlab = paste0("Concentration (", unit_lbl, ")"),
    main = title_txt,
    ...
  )
  graphics::mtext(subtitle_txt, side = 3, line = 0.3, cex = 0.85)
  graphics::legend(
    "bottomright",
    legend = names(pal),
    fill = unname(pal),
    bty = "n",
    cex = 0.85
  )
  invisible(x)
}
